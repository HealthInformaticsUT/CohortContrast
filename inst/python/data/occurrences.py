"""One occurrence projection shared by patient analyses, tables and exports."""

import json
import re

import numpy as np
import pandas as pd

OCCURRENCE_MODES = ("all", "first") + tuple(str(number) for number in range(2, 11))


def normalize_occurrence(value=None):
    """Normalize the public nullable integer selection and legacy text aliases."""
    if value is None or value is pd.NA or isinstance(value, float) and np.isnan(value):
        return "all"
    if isinstance(value, (bool, np.bool_)):
        raise ValueError("occurrence must be all or an integer from 1 to 10.")
    text = str(value).strip().lower()
    if text in {"all", "na", "nan", "none", ""}:
        return "all"
    if text in {"first", "1", "1.0"}:
        return "first"
    if text in OCCURRENCE_MODES:
        return text
    if isinstance(value, (int, float, np.integer, np.floating)) and float(value).is_integer() and 2 <= value <= 10:
        return str(int(value))
    raise ValueError("occurrence must be all or an integer from 1 to 10.")


def occurrence_number(value=None):
    mode = normalize_occurrence(value)
    return None if mode == "all" else 1 if mode == "first" else int(mode)


def occurrence_label(value=None):
    number = occurrence_number(value)
    return "All occurrences" if number is None else f"Occurrence {number} per patient"


def row_occurrence(row):
    value = (row.get("OCCURRENCE") if "OCCURRENCE" in row else row.get("occurrence")
             if "occurrence" in row else row.get("ORDINAL", row.get("ordinal")))
    try:
        number = int(value)
        return number if 1 <= number <= 10 else None
    except (TypeError, ValueError):
        return None


def concept_row_key(row):
    values = [row.get("CONCEPT_ID", row.get("concept_id", row.get("_concept_id"))),
              row.get("ABSTRACTION_LEVEL", -1), row.get("HERITAGE", row.get("heritage")), row_occurrence(row)]
    return tuple(None if value is None or pd.isna(value) else re.sub(r"\.0$", "", str(value)) for value in values)


def apply_occurrence_labels(figure, mode):
    number = occurrence_number(mode)
    figure.update_layout(meta={**(figure.layout.meta or {}), "occurrence_mode": normalize_occurrence(mode), "OCCURRENCE": number})
    if number is not None and number > 1:
        figure.layout.meta["timing"] = normalize_occurrence(mode)
    if number is not None:
        for axis in figure.layout:
            if axis.startswith("xaxis"):
                title = figure.layout[axis].title.text or ""
                if any(word in title.lower() for word in ("event", "occurrence")):
                    figure.layout[axis].title.text = f"Occurrence {number} within extracted window (days)"
        for annotation in figure.layout.annotations or []:
            if annotation.text in {"All occurrences", "First occurrence per patient"}:
                annotation.text = occurrence_label(mode)
    return figure


def row_identity(row, selection=None):
    """A private identity; clinical concept identifiers remain unchanged."""
    values = [row.get("CONCEPT_ID", row.get("concept_id")), row.get("ABSTRACTION_LEVEL"),
              row.get("HERITAGE", row.get("heritage")), row_occurrence(row),
              selection if selection is not None else row.get("_study_key")]
    return json.dumps([None if value is None or pd.isna(value) else str(value) for value in values], separators=(",", ":"))


def occurrence_columns(table, mode=None, derived=False):
    """Read old ordinal columns, then derive every compatibility alias once."""
    result = table.copy()
    if "CONCEPT_ID" not in result:
        return result
    if mode is not None:
        numbers = [occurrence_number(mode)] * len(result)
    else:
        numbers = [row_occurrence(row) for row in result.to_dict("records")]
    legacy = result.get("IS_ORDINAL", pd.Series(False, index=result.index)).map(
        lambda value: value.strip().lower() in {"true", "1", "yes", "y"} if isinstance(value, str)
        else bool(value) if value is not None and pd.notna(value) else False)
    if "ORIGINAL_CONCEPT_ID" in result:
        result.loc[legacy, "CONCEPT_ID"] = result.loc[legacy, "ORIGINAL_CONCEPT_ID"]
    result["OCCURRENCE"] = pd.array(numbers, dtype="Int64")
    result["ORDINAL"] = result["OCCURRENCE"].copy()
    result["ORIGINAL_CONCEPT_ID"] = result.CONCEPT_ID
    if "_concept_id" in result:
        result["_concept_id"] = result.CONCEPT_ID
    result["IS_ORDINAL"] = bool(derived) if mode is not None else legacy
    result["_row_id"] = [row_identity(row) for row in result.to_dict("records")]
    return result


def event_times(value):
    if isinstance(value, str):
        try:
            value = json.loads(value)
        except ValueError:
            value = [value]
    if not isinstance(value, (list, tuple, np.ndarray, pd.Series)):
        value = [value]
    try:
        numbers = np.asarray(value, dtype=float)
    except (TypeError, ValueError):
        numbers = pd.to_numeric(pd.Series(value, dtype=object), errors="coerce").to_numpy(dtype=float)
    return numbers[np.isfinite(numbers)].tolist()


def _project_unique_records(result, keys, number):
    """Avoid constructing a Series for every already-unique clinical record.

    Null grouping keys, temporal/extension dtypes and duplicate records keep the grouped
    legacy path below. Raw patient/concept values are never normalized here.
    """
    if (not keys or "TIME_TO_EVENT" not in result or result[keys].isna().any().any()
            or result.duplicated(keys).any()
            or any(pd.api.types.is_extension_array_dtype(result[column].dtype)
                   or result[column].dtype.kind in "mM"
                   for column in result if column != "OCCURRENCE")):
        return None
    times = [sorted(set(value for value in values if np.isfinite(value)))
             for values in result.TIME_TO_EVENT]
    eligible = np.ones(len(result), dtype=bool) if number == 1 else np.asarray([len(values) >= number for values in times])
    if not eligible.any():
        projected = pd.DataFrame(columns=result.columns)
    else:
        projected = result.loc[eligible].copy().reset_index(drop=True)
        projected["TIME_TO_EVENT"] = [[values[number - 1]] if len(values) >= number else [np.nan]
                                      for values, keep in zip(times, eligible) if keep]
        if "PREVALENCE" in result:
            present = pd.to_numeric(result.PREVALENCE, errors="coerce").gt(0).to_numpy()
            projected["PREVALENCE"] = present[eligible].astype(np.int64)
        # DataFrame(records-of-Series), used by the grouped path, infers plain
        # object scalars too; retain that inference without losing int32 fields.
        projected = projected.infer_objects(copy=False)
    projected["OCCURRENCE"] = pd.array([number] * len(projected), dtype="Int64")
    return projected


def _project_grouped_records(result, keys, number):
    records = []
    for _, group in result.groupby(keys, dropna=False, sort=False):
        row = group.iloc[0].copy()
        times = sorted(set(time for values in group.TIME_TO_EVENT for time in event_times(values)))
        if number > 1 and len(times) < number:
            continue
        present = (pd.to_numeric(group.PREVALENCE, errors="coerce").gt(0).any()
                   if "PREVALENCE" in group else bool(times))
        row["TIME_TO_EVENT"] = [times[number - 1]] if len(times) >= number else [np.nan]
        row["PREVALENCE"] = int(present)
        row["OCCURRENCE"] = number
        records.append(row)
    return pd.DataFrame(records, columns=result.columns).reset_index(drop=True)


def _project_sparse_duplicates(result, keys, number):
    # Keep uncommon null, extension, mixed-object and temporal metadata on the
    # original grouped path. In ordinary canonical data only a small fraction
    # of patient/family keys are duplicated after mapping.
    if (not keys or "TIME_TO_EVENT" not in result or result[keys].isna().any().any()
            or any(pd.api.types.is_extension_array_dtype(result[column].dtype)
                   or result[column].dtype.kind in "mM"
                   for column in result if column != "OCCURRENCE")):
        return None
    for column in result:
        if column != "TIME_TO_EVENT" and result[column].dtype == object:
            if pd.api.types.infer_dtype(result[column], skipna=True) not in {"string", "empty"}:
                return None
    duplicated = result.duplicated(keys, keep=False)
    if not duplicated.any() or duplicated.all():
        return None
    unique = _project_unique_records(result.loc[~duplicated], keys, number)
    if unique is None:
        return None
    grouped = _project_grouped_records(result.loc[duplicated], keys, number)
    parts = [part for part in (unique, grouped) if not part.empty]
    if not parts:
        return pd.DataFrame(columns=result.columns)
    projected = pd.concat(parts, ignore_index=True) if len(parts) > 1 else parts[0]
    first_groups = pd.MultiIndex.from_frame(result[keys].drop_duplicates())
    positions = first_groups.get_indexer(pd.MultiIndex.from_frame(projected[keys]))
    return projected.iloc[np.argsort(positions, kind="stable")].reset_index(drop=True)


def project_occurrences(patients, occurrence):
    occurrence = normalize_occurrence(occurrence)
    number = occurrence_number(occurrence)
    result = patients.copy(deep=True)
    if "TIME_TO_EVENT" in result:
        result["TIME_TO_EVENT"] = result.TIME_TO_EVENT.map(lambda value: event_times(value) or [np.nan])
    if number is not None and "OCCURRENCE" in result and not result.empty and result.OCCURRENCE.eq(number).fillna(False).all():
        result["OCCURRENCE"] = pd.array([number] * len(result), dtype="Int64")
        return result
    if occurrence == "all" or result.empty:
        result["OCCURRENCE"] = pd.array([pd.NA] * len(result), dtype="Int64")
        if number is not None:
            result["OCCURRENCE"] = pd.array([number] * len(result), dtype="Int64")
        return result
    keys = [column for column in ("COHORT_DEFINITION_ID", "PERSON_ID", "CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
            if column in result]
    unique = _project_unique_records(result, keys, number)
    if unique is not None:
        return unique
    projected = _project_sparse_duplicates(result, keys, number)
    if projected is None:
        projected = _project_grouped_records(result, keys, number)
    projected["OCCURRENCE"] = pd.array([number] * len(projected), dtype="Int64")
    return projected


def retained_patient_records(patients, initial, features):
    """Respect branch membership and concept exclusions before using shared raw data."""
    patients = patients.copy()
    labels = {"1": "control", "2": "target"}
    patients["COHORT_DEFINITION_ID"] = patients.COHORT_DEFINITION_ID.astype(str).replace(labels)
    membership = initial[["SUBJECT_ID", "COHORT_DEFINITION_ID"]].copy()
    membership["COHORT_DEFINITION_ID"] = membership.COHORT_DEFINITION_ID.astype(str).replace(labels)
    valid = set(zip(membership.COHORT_DEFINITION_ID, membership.SUBJECT_ID.astype(str)))
    patients = patients.loc[np.asarray([ (str(cohort), str(person)) in valid
                          for cohort, person in zip(patients.COHORT_DEFINITION_ID, patients.PERSON_ID) ], dtype=bool)].copy()
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
            if column in patients and column in features]
    def key_rows(table):
        return [tuple(None if pd.isna(value) else re.sub(r"\.0$", "", str(value)) for value in row)
                for row in table[keys].itertuples(index=False, name=None)]
    retained = set(key_rows(features))
    if not keys:
        return patients.loc[np.asarray([key in retained for key in key_rows(patients)], dtype=bool)].copy()
    normalized = []
    for column in keys:
        values = patients[column]
        kind = pd.api.types.infer_dtype(values, skipna=True)
        # Factorization equality must not collapse True/1, Decimal/int, or
        # float32 values before the historical scalar string normalization.
        if values.dtype == object and kind not in {"string", "empty"}:
            if not all(pd.api.types.is_scalar(value) for value in values):
                return patients.loc[np.asarray([key in retained for key in key_rows(patients)], dtype=bool)].copy()
            converted = [None if pd.isna(value) else re.sub(r"\.0$", "", str(value)) for value in values]
        else:
            codes, unique = pd.factorize(values, sort=False)
            labels = [re.sub(r"\.0$", "", str(value)) for value in unique.tolist()]
            converted = np.empty(len(values), dtype=object)
            converted[:] = None
            present = codes >= 0
            converted[present] = np.asarray(labels, dtype=object)[codes[present]]
        normalized.append(converted)
    lookup = pd.MultiIndex.from_tuples(list(retained), names=keys) if retained else None
    mask = pd.MultiIndex.from_arrays(normalized, names=keys).isin(lookup) if lookup is not None else np.zeros(len(patients), dtype=bool)
    return patients.loc[mask].copy()


def patient_rows_for_concept(patients, row, cohort="target"):
    result = patients.loc[patients.COHORT_DEFINITION_ID.astype(str) == cohort].copy()
    for column, fallback in (("CONCEPT_ID", "concept_id"), ("ABSTRACTION_LEVEL", "ABSTRACTION_LEVEL"), ("HERITAGE", "heritage")):
        value = row.get(column, row.get(fallback))
        if column in result and value is not None:
            if pd.isna(value):
                result = result.loc[result[column].isna()]
            else:
                result = result.loc[result[column].astype(str).str.replace(r"\.0$", "", regex=True) == re.sub(r"\.0$", "", str(value))]
    result = project_occurrences(result, row_occurrence(row))
    if "PREVALENCE" in result:
        result = result.loc[pd.to_numeric(result.PREVALENCE, errors="coerce").gt(0)]
    return result


def feature_occurrence_view(features, patients, occurrence):
    """Presence tests stay unchanged; target timing arrays follow the selected events."""
    result = occurrence_columns(features, normalize_occurrence(occurrence))
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
            if column in result and column in patients]
    target = patients[patients.COHORT_DEFINITION_ID.astype(str).isin(["target", "2"])]
    def key(values):
        return tuple(None if pd.isna(value) else re.sub(r"\.0$", "", str(value)) for value in values)
    times = {}
    if "TIME_TO_EVENT" in target:
        for values in target[keys + ["TIME_TO_EVENT"]].itertuples(index=False, name=None):
            recorded = values[-1]
            times.setdefault(key(values[:-1]), []).extend(
                recorded if isinstance(recorded, (list, tuple, np.ndarray)) else [recorded])
    else:
        # Preserve the legacy error/empty-frame behavior for malformed inputs.
        for _, row in target.iterrows():
            times.setdefault(key(row[column] for column in keys), []).extend(
                row.TIME_TO_EVENT if isinstance(row.TIME_TO_EVENT, (list, tuple, np.ndarray)) else [row.TIME_TO_EVENT])
    result["TIME_TO_EVENT"] = [times.get(key(values), []) for values in result[keys].itertuples(index=False, name=None)]
    return result
