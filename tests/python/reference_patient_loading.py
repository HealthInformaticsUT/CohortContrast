"""Frozen RC19 behavior oracle for exact loader optimizations.
Archive:5191c7b5840bac2d70aa2d4ec5b5f1ca2f61d9074f66ab1c8536b463af8b48b0.
Functions below are copied unchanged from the pre-optimization release candidate.
"""

import json,re,logging

from typing import List

import numpy as np

import pandas as pd

logger=logging.getLogger(__name__)

# Original module SHA256: 7c37097c653f5794b579ae6c04936e12c9c390600b57c585e7cba54ea4cd4a91

JSON_LIST_COLUMNS = ['TIME_TO_EVENT']

def deserialize_json_columns(df: pd.DataFrame, columns: List[str] = None) -> pd.DataFrame:
    """
    Deserialize JSON string columns back to Python lists/arrays.

    When parquet files are written by nanoparquet (R), list columns are
    serialized to JSON strings. This function converts them back.

    Args:
        df: DataFrame to process
        columns: List of column names to check. If None, uses known list columns.

    Returns:
        DataFrame with deserialized columns
    """
    if df.empty:
        return df

    # If no specific columns provided, use known list columns
    if columns is None:
        columns = JSON_LIST_COLUMNS

    for col in columns:
        if col not in df.columns:
            continue

        # Check if column contains JSON strings (starts with '[')
        sample = df[col].dropna().head(5)
        if sample.empty:
            continue

        # Check if the first value is a string that looks like a JSON array
        first_val = sample.iloc[0]
        if not isinstance(first_val, str):
            continue  # Already a list/array or other type, skip

        # Only deserialize if it clearly looks like a JSON array
        if not first_val.startswith('['):
            continue

        # Deserialize JSON strings to lists
        def parse_json_safe(val):
            if pd.isna(val) or val is None:
                return np.array([])
            if isinstance(val, str):
                if len(val) == 0 or val == '[]':
                    return np.array([])
                try:
                    parsed = json.loads(val)
                    if isinstance(parsed, list):
                        return np.array(parsed)
                    return parsed
                except (json.JSONDecodeError, TypeError):
                    return np.array([])
            # Already a list/array, return as is
            if isinstance(val, (list, np.ndarray)):
                return np.array(val)
            return val

        df = df.copy()  # Avoid SettingWithCopyWarning
        df[col] = df[col].apply(parse_json_safe)
        logger.info(f"  Deserialized JSON column: {col}")

    return df

# Original module SHA256: df289f835db09b78dce91ada9bfd1c1f9793a1b03005cd01e4c2806efa398e70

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
    projected = pd.DataFrame(records, columns=result.columns).reset_index(drop=True)
    if "OCCURRENCE" not in projected:
        projected["OCCURRENCE"] = number
    projected["OCCURRENCE"] = pd.array(projected.OCCURRENCE, dtype="Int64")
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
    return patients.loc[np.asarray([key in retained for key in key_rows(patients)], dtype=bool)].copy()


def row_occurrence(row):
    value = (row.get("OCCURRENCE") if "OCCURRENCE" in row else row.get("occurrence")
             if "occurrence" in row else row.get("ORDINAL", row.get("ordinal")))
    try:
        number = int(value)
        return number if 1 <= number <= 10 else None
    except (TypeError, ValueError):
        return None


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


def feature_occurrence_view(features, patients, occurrence):
    """Presence tests stay unchanged; target timing arrays follow the selected events."""
    result = occurrence_columns(features, normalize_occurrence(occurrence))
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
            if column in result and column in patients]
    target = patients[patients.COHORT_DEFINITION_ID.astype(str).isin(["target", "2"])]
    def key(values):
        return tuple(None if pd.isna(value) else re.sub(r"\.0$", "", str(value)) for value in values)
    times = {}
    for _, row in target.iterrows():
        times.setdefault(key(row[column] for column in keys), []).extend(
            row.TIME_TO_EVENT if isinstance(row.TIME_TO_EVENT, (list, tuple, np.ndarray)) else [row.TIME_TO_EVENT])
    result["TIME_TO_EVENT"] = [times.get(key(values), []) for values in result[keys].itertuples(index=False, name=None)]
    return result
