"""
Data processing functions for ContrastViewer.

This module contains functions for concept metrics and
ordinal concept construction from patient data.
"""

import pandas as pd

from utils.helpers import get_unique_occurrences, normalize_concept_id


def expand_time_to_event_column(data_patients: pd.DataFrame) -> pd.DataFrame:
    """
    Expand TIME_TO_EVENT column from lists/arrays to individual rows.
    
    Useful for detailed time analysis where each occurrence needs separate handling.
    
    Args:
        data_patients: DataFrame with TIME_TO_EVENT containing lists or arrays
        
    Returns:
        DataFrame with one row per time event
    """
    if 'TIME_TO_EVENT' not in data_patients.columns:
        return data_patients
    
    # Check if expansion is needed
    sample = data_patients['TIME_TO_EVENT'].dropna().iloc[0] if not data_patients['TIME_TO_EVENT'].dropna().empty else None
    if sample is None or not hasattr(sample, '__iter__') or isinstance(sample, str):
        return data_patients
    
    expanded = data_patients.explode('TIME_TO_EVENT')
    expanded['TIME_TO_EVENT'] = pd.to_numeric(expanded['TIME_TO_EVENT'], errors='coerce')
    
    return expanded.dropna(subset=['TIME_TO_EVENT'])


def get_concept_patient_counts(data_patients: pd.DataFrame) -> pd.DataFrame:
    """
    Count unique patients per concept in target cohort.
    
    Args:
        data_patients: Patient data DataFrame
        
    Returns:
        DataFrame with CONCEPT_ID and patient_count columns
    """
    target_df = data_patients[data_patients['COHORT_DEFINITION_ID'] == 'target']
    
    counts = target_df.groupby('CONCEPT_ID')['PERSON_ID'].nunique().reset_index()
    counts.columns = ['CONCEPT_ID', 'patient_count']
    
    return counts


def _factorized_feature_keys(frame, columns):
    """Normalize repeated scalar keys without changing mixed-value semantics."""
    import numpy as np
    if not frame.columns.is_unique:
        return None
    normalized = []
    for column in columns:
        series = frame[column]
        if pd.api.types.is_extension_array_dtype(series.dtype):
            return None
        values = series.tolist()
        if series.dtype.kind == "O":
            kinds = {type(value) for value in values}
            if len(kinds) > 1 or kinds - {str, int, float, bool}:
                return None
        elif series.dtype.kind not in "biuf":
            return None
        if series.dtype.kind == "f" or (values and type(values[0]) is float):
            # Equal signed zeros have different public normalized strings.
            zeros = [value for value in values if value == 0]
            if zeros and len({bool(np.signbit(value)) for value in zeros}) > 1:
                return None
        codes, unique = pd.factorize(series, sort=False, use_na_sentinel=False)
        tokens = np.asarray([normalize_concept_id(value) for value in unique.tolist()], dtype=object)
        normalized.append(tokens[codes])
    return normalized


class _PatientFeatureViews:
    """Projections and clinical-key indexes owned by one feature preparation."""
    def __init__(self, patients):
        self.patients = patients
        self.projections = {None: patients}
        self.indexes = {}

    def projection(self, number):
        if number not in self.projections:
            from data.occurrences import project_occurrences
            already = ("OCCURRENCE" in self.patients and not self.patients.empty
                       and self.patients.OCCURRENCE.eq(number).fillna(False).all())
            self.projections[number] = self.patients if already else project_occurrences(self.patients, number)
        return self.projections[number]

    def prepare_indexes(self, numbers, columns):
        """Prepare ordinary raw All statistics without materializing Nth frames.

        Raw grouping precedes clinical-key normalization. Unsupported scalar,
        null, metadata and projected representations keep the original evaluator.
        Every prepared index belongs solely to this operation and its input.
        """
        import numpy as np
        from data.occurrences import event_times
        frame = self.patients
        clinical = ["CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE"]
        grouping = ["COHORT_DEFINITION_ID", "PERSON_ID"] + clinical
        required = grouping + ["PREVALENCE", "TIME_TO_EVENT"]
        if (tuple(columns) != tuple(clinical) or frame.empty or not frame.columns.is_unique
                or not set(required).issubset(frame) or frame[grouping].isna().any().any()
                or ("OCCURRENCE" in frame and frame.OCCURRENCE.notna().any())):
            return False
        for column in frame:
            if column in ("TIME_TO_EVENT", "OCCURRENCE"):
                continue
            values = frame[column]
            if (pd.api.types.is_extension_array_dtype(values.dtype) or values.dtype.kind not in "biufO"
                    or values.dtype.kind == "f" and values.dtype.itemsize != 8):
                return False
            if values.dtype.kind == "O" and pd.api.types.infer_dtype(values, skipna=False) not in {
                    "string", "integer", "floating", "boolean", "empty"}:
                return False
        if frame.PREVALENCE.dtype.kind not in "biuf":
            return False
        roles = frame.COHORT_DEFINITION_ID.astype(str).to_numpy()
        if not set(roles).issubset({"target", "control"}):
            return False
        normalized = _factorized_feature_keys(frame, clinical)
        if normalized is None:
            return False
        def scalar(value):
            return value is None or isinstance(value, (bool, int, float, np.bool_, np.integer, np.floating))
        def ordinary(value):
            if isinstance(value, np.ndarray):
                return value.ndim <= 1 and (value.dtype.kind in "biuf" or
                    value.dtype.kind == "O" and all(scalar(item) for item in value.flat))
            return all(scalar(item) for item in value) if isinstance(value, (list, tuple)) else scalar(value)
        recorded = frame.TIME_TO_EVENT.to_numpy()
        if not all(ordinary(value) for value in recorded):
            return False
        # Match raw group first-seen order, including distinct numeric-string
        # aliases that normalize to the same queried clinical family.
        group_ids = frame.groupby(grouping, sort=False, dropna=False).ngroup().to_numpy()
        groups = [None] * (int(group_ids.max()) + 1)
        people = frame.PERSON_ID.astype(str).to_numpy()
        positive = pd.to_numeric(frame.PREVALENCE, errors="coerce").gt(0).to_numpy()
        numbers = set(numbers)
        prepared = {number: {} for number in numbers}
        public_keys = {}
        def entry(index, key):
            value = index.get(key)
            if value is None:
                value = {"target": set(), "control": set(), "times": []}
                index[key] = value
            return value
        for position, tokens in enumerate(zip(*normalized)):
            key = public_keys.get(tokens)
            if key is None:
                key = tuple((False, token) for token in tokens)
                public_keys[tokens] = key
            role, person = roles[position], people[position]
            times = event_times(recorded[position])
            if None in prepared:
                value = entry(prepared[None], key)
                if positive[position]:
                    value[role].add(person)
                if role == "target":
                    value["times"].extend(times)
            group = group_ids[position]
            previous = groups[group]
            if previous is None:
                groups[group] = [key, role, person, bool(positive[position]), times]
            else:
                previous[3] = previous[3] or bool(positive[position])
                previous[4].extend(times)
        ranks = sorted(number for number in numbers if number is not None)
        for key, role, person, present, times in groups:
            ordered = sorted(set(times))
            for number in ranks:
                if number > 1 and len(ordered) < number:
                    continue
                value = entry(prepared[number], key)
                if present:
                    value[role].add(person)
                if role == "target" and len(ordered) >= number:
                    value["times"].append(ordered[number - 1])
        for number, index in prepared.items():
            self.indexes[(number, tuple(columns))] = index
        return True

    @staticmethod
    def query(row, columns, original=False):
        values = [row.get("ORIGINAL_CONCEPT_ID", row[column]) if original and column == "CONCEPT_ID"
                  else row[column] for column in columns]
        return tuple((True, "") if pd.isna(value) else (False, normalize_concept_id(value)) for value in values)

    def index(self, number, columns):
        identity = (number, tuple(columns))
        if identity in self.indexes:
            return self.indexes[identity]
        from itertools import product, repeat
        from data.occurrences import event_times
        frame = self.projection(number)
        roles = frame.COHORT_DEFINITION_ID.astype(str).to_numpy()
        people = frame.PERSON_ID.astype(str).to_numpy()
        present = (pd.to_numeric(frame.PREVALENCE, errors="coerce").gt(0).to_numpy()
                   if "PREVALENCE" in frame else [True] * len(frame))
        recorded = frame.TIME_TO_EVENT.to_numpy() if "TIME_TO_EVENT" in frame else [None] * len(frame)
        indexed = {}
        missing = frame[list(columns)].isna().to_numpy()
        normalized = _factorized_feature_keys(frame, columns)
        key_rows = (zip(*normalized) if columns else repeat((), len(frame))) if normalized is not None else (
            frame[list(columns)].itertuples(index=False, name=None) if columns else repeat((), len(frame)))
        any_missing = missing.any()
        for position, values in enumerate(key_rows):
            # Null queries match isna(), while literal 'nan' / '' queries retain
            # the previous normalized-value matches, including missing scalars.
            tokens = values if normalized is not None else tuple(normalize_concept_id(value) for value in values)
            if any_missing:
                choices = [[(False, value)] + ([(True, "")] if missing[position, column] else [])
                           for column, value in enumerate(tokens)]
                keys = product(*choices)
            else:
                keys = (tuple((False, value) for value in tokens),)
            target_times = event_times(recorded[position]) if roles[position] == "target" else []
            for key in keys:
                entry = indexed.get(key)
                if entry is None:
                    entry = {"target": set(), "control": set(), "times": []}
                    indexed[key] = entry
                if present[position] and roles[position] in ("target", "control"):
                    entry[roles[position]].add(people[position])
                if target_times:
                    entry["times"].extend(target_times)
        self.indexes[identity] = indexed
        return indexed

    def statistics(self, number, row, columns, original=False):
        return self.index(number, columns).get(self.query(row, columns, original), {})


def calculate_concept_metrics_from_patients(data_patients, data_initial, concepts_df, *, _views=None):
    """Recount each public occurrence using full cohort membership denominators."""
    from data.occurrences import row_occurrence
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
            if column in concepts_df and column in data_patients]
    totals = {role: data_initial.loc[data_initial.COHORT_DEFINITION_ID.astype(str) == role, "SUBJECT_ID"].astype(str).nunique()
              for role in ("target", "control")}
    views = _views if _views is not None else _PatientFeatureViews(data_patients)
    rows = []
    for concept in concepts_df.to_dict("records"):
        number = row_occurrence(concept)
        statistics = views.statistics(number, concept, keys, original=True)
        counts = {role: len(statistics.get(role, ())) for role in totals}
        prevalence = {role: counts[role] / totals[role] if totals[role] else 0. for role in totals}
        ratio = (prevalence["target"] / prevalence["control"] if prevalence["control"] > 0
                 else 100. if prevalence["target"] > 0 else 0.)
        rows.append({**{column: concept[column] for column in keys}, "OCCURRENCE": number,
                     "TARGET_SUBJECT_COUNT": counts["target"], "CONTROL_SUBJECT_COUNT": counts["control"],
                     "TARGET_SUBJECT_PREVALENCE": prevalence["target"], "CONTROL_SUBJECT_PREVALENCE": prevalence["control"],
                     "PREVALENCE_DIFFERENCE_RATIO": ratio})
    columns = keys + ["OCCURRENCE", "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE",
                      "CONTROL_SUBJECT_PREVALENCE", "PREVALENCE_DIFFERENCE_RATIO"]
    result = pd.DataFrame(rows, columns=columns)
    result["OCCURRENCE"] = pd.array(result.OCCURRENCE, dtype="Int64")
    return result


def _grouped_ordinal_counts(target, keys):
    from data.occurrences import event_times
    counts = {}
    for values, group in target.groupby(keys + ["PERSON_ID"], dropna=False, sort=False):
        values = values if isinstance(values, tuple) else (values,)
        key = tuple(None if pd.isna(value) else normalize_concept_id(value) for value in values[:-1])
        count = len(set(time for value in group.TIME_TO_EVENT for time in event_times(value)))
        if count:
            counts.setdefault(key, []).append(count)
    return counts


def _sparse_ordinal_counts(target, keys):
    import numpy as np
    from data.occurrences import event_times
    patient_keys = keys + ["PERSON_ID"]
    if (not target.columns.is_unique or "TIME_TO_EVENT" not in target or not set(patient_keys).issubset(target)
            or target[patient_keys].isna().any().any()
            or any(target[column].dtype.kind == "f" and target[column].dtype.itemsize < 8
                   for column in patient_keys)):
        return None
    normalized = _factorized_feature_keys(target, patient_keys)
    if normalized is None:
        return None
    duplicated = target.duplicated(patient_keys, keep=False).to_numpy()
    if duplicated.sum() > len(target) * .1:
        return None
    recorded = target.TIME_TO_EVENT.to_numpy()
    # Exotic containers keep the grouped path and its conversion/error order.
    def numeric(value):
        return type(value) in (int, float, bool) or isinstance(value, np.generic) and value.dtype.kind in "biuf"
    def ordinary(value):
        if type(value) is np.ndarray:
            return value.ndim <= 1 and value.dtype.kind in "biuf"
        if type(value) in (list, tuple):
            return all(item is None or numeric(item) for item in value)
        return value is None or numeric(value)
    if not all(ordinary(value) for value in recorded):
        return None
    counts = {}
    from itertools import repeat
    family_keys = zip(*normalized[:-1]) if keys else repeat((), len(target))
    for position, key in enumerate(family_keys):
        if duplicated[position]:
            continue
        count = len(set(event_times(recorded[position])))
        if count:
            counts.setdefault(tuple(key), []).append(count)
    if duplicated.any():
        for key, values in _grouped_ordinal_counts(target.loc[duplicated], keys).items():
            counts.setdefault(key, []).extend(values)
    return counts


def create_ordinal_concepts(data_patients, df_features, occurrence_features=None, *, _supported_numbers=None):
    """Build supported repeat rows using original IDs and public OCCURRENCE.

    ORDINAL is a read compatibility alias. Repeated rows use exact saved nth
    statistics when supplied; they never inherit the all-occurrence tests.
    """
    import numpy as np
    from data.occurrences import event_times, occurrence_columns, occurrence_number
    base = occurrence_columns(df_features, "all")
    target = data_patients.loc[data_patients.COHORT_DEFINITION_ID.astype(str) == "target"]
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE") if column in base and column in target]
    counts = None
    if _supported_numbers is None:
        counts = _sparse_ordinal_counts(target, keys)
        if counts is None:
            counts = _grouped_ordinal_counts(target, keys)
    rows = []
    for feature in base.to_dict("records"):
        key = tuple(None if pd.isna(feature[column]) else normalize_concept_id(feature[column]) for column in keys)
        occurrences = counts.get(key, []) if counts is not None else []
        previous = len(occurrences)
        maximum = 0
        if _supported_numbers is not None:
            maximum = _supported_numbers.get(key, 0)
        elif occurrence_features:
            maximum = min(10, max(occurrences, default=0))
        for number in range(1, 11):
            if occurrence_features or _supported_numbers is not None:
                break
            following = sum(count >= number + 1 for count in occurrences)
            if not previous or following < previous * .5:
                break
            maximum, previous = number, following
        if maximum <= (0 if occurrence_features else 1):
            continue
        for number in range(1, maximum + 1):
            row = feature.copy()
            if number > 1:
                for column in ("CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE"):
                    row[column] = np.nan
            saved = (occurrence_features or {}).get("first" if number == 1 else str(number))
            if isinstance(saved, pd.DataFrame):
                matches = saved.copy()
                for column in keys:
                    value = feature[column]
                    matches = matches.loc[matches[column].isna() if pd.isna(value) else
                                          matches[column].map(normalize_concept_id).eq(normalize_concept_id(value))]
                if matches.empty:
                    continue
                row.update(matches.iloc[0].to_dict())
            suffix = {1: "st", 2: "nd", 3: "rd"}.get(number, "th")
            row.update(CONCEPT_ID=feature["CONCEPT_ID"], CONCEPT_NAME=f"{feature['CONCEPT_NAME']} {number}{suffix}",
                       ORIGINAL_CONCEPT_ID=feature["CONCEPT_ID"], OCCURRENCE=number, ORDINAL=number, IS_ORDINAL=True)
            rows.append(row)
    if rows:
        return occurrence_columns(pd.concat([base, pd.DataFrame(rows)], ignore_index=True))
    return base


def patient_feature_rows(patients, initial, features, mode="all", include_ordinals=True, occurrence_features=None, canonical_patients=None):
    """One patient table calculation shared by the UI and standalone exporter."""
    import numpy as np
    from data.occurrences import (normalize_occurrence, occurrence_columns, project_occurrences,
                                  row_occurrence, event_times)
    mode = normalize_occurrence(mode)
    result = occurrence_columns(features, mode)
    if mode == "all" and include_ordinals:
        result = create_ordinal_concepts(patients, result, occurrence_features)
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE") if column in patients and column in result]
    views = _PatientFeatureViews(patients)
    prepared = False
    if mode == "all" and not result.empty:
        needed = {row_occurrence(row) for row in result.to_dict("records")}
        needed.add(1)
        prepared = views.prepare_indexes(needed, keys)
    metrics = calculate_concept_metrics_from_patients(patients, initial, result, _views=views)
    for column in ("TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE",
                   "CONTROL_SUBJECT_PREVALENCE", "PREVALENCE_DIFFERENCE_RATIO"):
        result[column] = metrics[column].to_numpy()
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE") if column in patients and column in result]
    medians, first_medians = [], []
    first_source = canonical_patients if canonical_patients is not None else patients if mode in ("all", "first") else None
    first_views = views if first_source is patients else _PatientFeatureViews(first_source) if first_source is not None else None
    # The original pipeline projects this source even when no feature rows remain.
    if first_views is not None:
        first_columns = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
                         if column in first_source and column in result]
        first_prepared = prepared if first_views is views else (
            mode == "all" and not result.empty and first_views.prepare_indexes({1}, first_columns))
        if not first_prepared:
            first_views.projection(1)
    # Empty feature tables never read timing; nonempty invalid tables still fail.
    if not result.empty:
        patients.TIME_TO_EVENT
    first_keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
                  if first_source is not None and column in first_source and column in result]
    for row in result.to_dict("records"):
        values = views.statistics(row_occurrence(row), row, keys).get("times", [])
        medians.append(float(np.median(values)) if values else np.nan)
        first_values = first_views.statistics(1, row, first_keys).get("times", []) if first_views is not None else []
        first_medians.append(float(np.median(first_values)) if first_values else np.nan)
    result["MEDIAN_TIME_TO_EVENT"] = medians
    result["MEDIAN_FIRST_OCCURRENCE"] = first_medians
    return occurrence_columns(result)


def _feature_family_mask(frame, wanted):
    import numpy as np
    keys = ["CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE"]
    normalized = _factorized_feature_keys(frame, keys)
    if normalized is None:
        normalized = [frame[column].map(normalize_concept_id).to_numpy() for column in keys]
    return np.fromiter((tuple(values) in wanted for values in zip(*normalized)), dtype=bool, count=len(frame))


def incremental_patient_feature_rows(patients, initial, features, mode="all", *,
                                     occurrence_features=None, canonical_patients=None,
                                     previous=None, affected_keys=None, source_signature=None):
    """Reuse unchanged calculated rows; refresh current R metadata for every row.

    The registry supplies a scoped pre-display snapshot from the same immutable
    source and cumulative changed families. Unsupported/uncached views keep the
    complete calculation. No counts or timing values are approximated.
    """
    import numpy as np
    from data.occurrences import concept_row_key, normalize_occurrence, occurrence_columns, row_occurrence
    mode = normalize_occurrence(mode)
    keys = ["CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE"]
    derived = ["TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE",
               "CONTROL_SUBJECT_PREVALENCE", "PREVALENCE_DIFFERENCE_RATIO",
               "MEDIAN_TIME_TO_EVENT", "MEDIAN_FIRST_OCCURRENCE"]
    def full():
        return patient_feature_rows(patients, initial, features, mode,
            occurrence_features=occurrence_features, canonical_patients=canonical_patients)
    frames = [patients, features, previous] + ([canonical_patients] if canonical_patients is not None else [])
    if (not isinstance(previous, pd.DataFrame) or source_signature is None
            or previous.attrs.get("_original_source_signature") != source_signature
            or affected_keys is None or not occurrence_features
            or any(not isinstance(frame, pd.DataFrame) or not frame.columns.is_unique
                   or not set(keys).issubset(frame) or frame[keys].isna().any().any() for frame in frames)
            or not set(derived).issubset(previous) or features.empty):
        return full()
    affected = {tuple(None if value is None else normalize_concept_id(value) for value in values)
                for values in affected_keys}
    if any(len(values) != 3 for values in affected):
        return full()
    previous_rows = previous.to_dict("records")
    previous_families = {concept_row_key(row)[:3] for row in previous_rows}
    current_families = {concept_row_key(row)[:3] for row in features.to_dict("records")}
    affected.update(current_families - previous_families)
    changed_features = features.loc[_feature_family_mask(features, affected)]
    if changed_features.empty:
        changed = previous.iloc[:0].copy()
    else:
        changed_patients = patients.loc[_feature_family_mask(patients, affected)]
        changed_canonical = (canonical_patients.loc[_feature_family_mask(canonical_patients, affected)]
                             if canonical_patients is not None else None)
        changed_views = {name: table.loc[_feature_family_mask(table, affected)]
                         for name, table in occurrence_features.items()}
        changed = patient_feature_rows(changed_patients, initial, changed_features, mode,
            occurrence_features=changed_views, canonical_patients=changed_canonical)
    computed = {concept_row_key(row): row for row in previous_rows if concept_row_key(row)[:3] not in affected}
    computed.update({concept_row_key(row): row for row in changed.to_dict("records")})
    result = occurrence_columns(features, mode)
    if mode == "all":
        maxima = {}
        for key in computed:
            if key[3] is not None:
                maxima[key[:3]] = max(maxima.get(key[:3], 0), int(key[3]))
        result = create_ordinal_concepts(patients.iloc[:0], result, occurrence_features,
                                        _supported_numbers=maxima)
    ordered = [computed.get(concept_row_key(row)) for row in result.to_dict("records")]
    if any(row is None for row in ordered):
        return full()
    for column in derived:
        values = [row[column] for row in ordered]
        result[column] = np.asarray(values, dtype="int64" if column.endswith("_COUNT") else "float64")
    return occurrence_columns(result)
