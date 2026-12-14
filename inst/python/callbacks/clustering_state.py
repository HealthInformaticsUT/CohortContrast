"""Refresh cluster descriptions without fitting or changing patient assignments."""

import copy
from collections import defaultdict

import numpy as np
import pandas as pd

from data.occurrences import concept_row_key, event_times, project_occurrences, row_occurrence
from utils.helpers import normalize_concept_id, get_unique_occurrences


def clustering_scope(selected_study):
    parts = str(selected_study or "").split("/")
    def value(label, default):
        return parts[parts.index(label) + 1] if label in parts and parts.index(label) + 1 < len(parts) else default
    return value("comparisons", None), value("occurrences", "all")


def recluster_required(selected_study):
    return {"patient_assignments": [], "summary_matrix": [], "cluster_counts": {},
            "optimal_cluster_count": 0, "best_silhouette_score": None, "_mode": "patient",
            "_study_key": selected_study, "_clustering_status": "recluster_required"}


def refresh_preserved_clustering(parquet_data, dashboard_data, snapshot, selected_study):
    """Keep exact membership/labels, and recount the current mapped clinical rows.

    A model belongs to one comparator and occurrence. Membership must be identical,
    including patients without an event in the selected occurrence view.
    """
    if not isinstance(snapshot, dict):
        raise ValueError("No previous patient assignments are available for this view.")
    previous_scope = clustering_scope(snapshot.get("_study_key"))
    if snapshot.get("_study_key") and previous_scope != clustering_scope(selected_study):
        raise ValueError("Previous patient assignments belong to a different comparison or occurrence.")
    assignments = pd.DataFrame(snapshot.get("patient_assignments", []))
    initial = parquet_data.get("data_initial", pd.DataFrame())
    if not {"patient_id", "cluster"}.issubset(assignments) or not {"SUBJECT_ID", "COHORT_DEFINITION_ID"}.issubset(initial):
        raise ValueError("Previous patient assignments cannot be validated against this population.")
    population = {normalize_concept_id(value) for value in initial.loc[
        initial.COHORT_DEFINITION_ID.astype(str).eq("target"), "SUBJECT_ID"].dropna()}
    keys = assignments.patient_id.map(normalize_concept_id)
    if assignments.patient_id.isna().any() or keys.duplicated().any() or set(keys) != population:
        raise ValueError("Previous patient assignments do not match the complete target population.")
    k = snapshot.get("optimal_cluster_count")
    if isinstance(k, bool) or not isinstance(k, (int, np.integer)) or k <= 0:
        raise ValueError("Previous patient assignments have no valid cluster count.")
    labels = [f"C{index + 1}" for index in range(int(k))]
    if assignments.cluster.isna().any() or not set(assignments.cluster).issubset(labels):
        raise ValueError("Previous patient assignments have invalid cluster labels.")
    membership = dict(zip(keys, assignments.cluster))
    totals = {label: int(assignments.cluster.eq(label).sum()) for label in labels}
    patients = parquet_data.get("data_patients", pd.DataFrame())
    required = {"CONCEPT_ID", "PERSON_ID", "COHORT_DEFINITION_ID"}
    if not required.issubset(patients):
        raise ValueError("Mapped patient records are unavailable for cluster summaries.")
    target = patients.loc[patients.COHORT_DEFINITION_ID.astype(str).eq("target")].copy()
    # Encode only clinical columns, using the existing exact, typed key helper.
    from clustering.clustering import _patient_clinical_keys
    family_keys = _patient_clinical_keys(target, lambda row: concept_row_key({**row, "OCCURRENCE": None})[:3])
    positions = defaultdict(list)
    for position, key in enumerate(family_keys):
        positions[key].append(position)
    catalog = {}
    for row in dashboard_data or []:
        catalog.setdefault(concept_row_key(row), row)
    rows = []
    for family, members in _families(catalog):
        frame = target.iloc[positions.get(family, [])]
        if clustering_scope(selected_study)[1] == "all":
            fast = _all_family_summaries(frame, members, membership, labels, totals)
            if fast is not None:
                rows.extend(fast)
                continue
        for key, source in members:
            number = row_occurrence(source)
            already_projected = (number is not None and "OCCURRENCE" in frame
                                 and not frame.empty and frame.OCCURRENCE.eq(number).fillna(False).all())
            current = frame if already_projected else project_occurrences(frame, number)
            derived_row = bool(source.get("IS_ORDINAL", False))
            if derived_row and "PREVALENCE" in current:
                current = current.loc[pd.to_numeric(current.PREVALENCE, errors="coerce").gt(0)]
            grouped = {label: {} for label in labels}
            event_counts = {label: {} for label in labels}
            for record in current.itertuples(index=False):
                person = normalize_concept_id(record.PERSON_ID)
                label = membership.get(person)
                if label is not None:
                    recorded = getattr(record, "TIME_TO_EVENT", None)
                    grouped[label].setdefault(person, []).extend(event_times(recorded))
                    count = sum(pd.notna(value) for value in get_unique_occurrences(recorded))
                    event_counts[label][person] = event_counts[label].get(person, 0) + count
            for label in labels:
                per_person = grouped[label]
                times = [value for values in per_person.values() for value in values]
                counts = [len(set(values)) for values in per_person.values() if values]
                # Main rows keep the original fit-independent aggregation: it
                # counts observed timed patients regardless of PREVALENCE, and
                # its legacy category precedes unique-count detail correction.
                present = (len(per_person) if derived_row else
                           sum(count > 0 for count in event_counts[label].values()))
                category_counts = counts if derived_row else [count for count in event_counts[label].values() if count]
                category_count = float(np.median(category_counts)) if category_counts else None
                median = float(np.median(times)) if times else None
                count = float(np.median(counts)) if counts else None
                rows.append({"CONCEPT_ID": source.get("CONCEPT_ID"), "concept_id": source.get("CONCEPT_ID"),
                    "CONCEPT_NAME": source.get("CONCEPT_NAME"), "concept_name": source.get("CONCEPT_NAME"),
                    "HERITAGE": source.get("HERITAGE"), "ABSTRACTION_LEVEL": source.get("ABSTRACTION_LEVEL", -1),
                    "OCCURRENCE": number, "ORDINAL": number, "IS_ORDINAL": bool(source.get("IS_ORDINAL", False)),
                    "cluster": label, "prevalence": present / totals[label] if totals[label] else None,
                    "patient_count": present, "total_cluster_patients": totals[label],
                    "median_days": median, "time_median": median, "median_count": count,
                    "count_category": "1" if category_count is None or category_count <= 1 else "2" if category_count <= 2 else "3+"})
    result = copy.deepcopy(snapshot)
    result.update(summary_matrix=rows, patient_assignments=copy.deepcopy(snapshot["patient_assignments"]),
        cluster_counts=totals, best_silhouette_score=None, _study_key=selected_study, _mode="patient",
        _clustering_status="assignments_preserved")
    result.setdefault("historical_fit_silhouette", snapshot.get("best_silhouette_score"))
    result.setdefault("_fit_study_key", snapshot.get("_study_key"))
    return result


def _families(catalog):
    grouped = {}
    for key, source in catalog.items():
        grouped.setdefault(key[:3], []).append((key, source))
    return grouped.items()


def _all_family_summaries(frame, members, membership, labels, totals):
    """Aggregate a plain, unprojected All family once for every displayed rank.

    No old summary values are borrowed. Repeated identical raw person keys are
    combined once; aliases and unusual representations use the general evaluator.
    Main raw-record count categories retain their separate sum-of-counts rule.
    """
    columns = ("PERSON_ID", "CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE", "PREVALENCE", "TIME_TO_EVENT", "COHORT_DEFINITION_ID")
    if not frame.columns.is_unique or not set(columns).issubset(frame):
        return None
    if "OCCURRENCE" in frame and frame.OCCURRENCE.notna().any():
        return None
    grouping = list(columns[:4]) + ["COHORT_DEFINITION_ID"]
    if frame[grouping].isna().any().any():
        return None
    for column in grouping:
        values = frame[column]
        if pd.api.types.is_extension_array_dtype(values.dtype):
            return None
        if values.dtype.kind == "f" and values.dtype.itemsize != 8:
            return None
        if values.dtype.kind == "O" and pd.api.types.infer_dtype(values, skipna=False) not in {
            "string", "integer", "floating", "boolean", "empty"}:
            return None
        if values.dtype.kind not in "biufO":
            return None
    # Clinical aliases can normalize together while the established ordinal
    # projector groups their raw values independently. Never union such groups.
    if any(frame[column].nunique(dropna=False) > 1 for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE", "COHORT_DEFINITION_ID")) or not frame.COHORT_DEFINITION_ID.eq("target").all():
        return None
    prevalence = frame.PREVALENCE
    if pd.api.types.is_extension_array_dtype(prevalence.dtype) or prevalence.dtype.kind not in "biuf":
        return None
    numbers = []
    try:
        for _key, source in members:
            number = row_occurrence(source)
            if (number is None) != (not bool(source.get("IS_ORDINAL", False))):
                return None
            numbers.append(number)
    except (TypeError, ValueError):
        return None
    people = frame.PERSON_ID.map(normalize_concept_id)
    raw_people = frame.PERSON_ID.drop_duplicates()
    if raw_people.map(normalize_concept_id).duplicated().any():
        return None
    def plain_time(value):
        if value is None:
            return True
        if isinstance(value, np.ndarray):
            return value.ndim <= 1 and value.dtype.kind in "biuf"
        if isinstance(value, (list, tuple)):
            return all(item is None or isinstance(item, (bool, int, float, np.bool_, np.integer, np.floating)) for item in value)
        return isinstance(value, (bool, int, float, np.bool_, np.integer, np.floating))
    if not all(plain_time(value) for value in frame.TIME_TO_EVENT):
        return None
    # One normalization and parse per raw person/family record. Unknown dates
    # retain positive first presence; main All still ignores PREVALENCE.
    grouped = {label: {} for label in labels}
    positive = pd.to_numeric(prevalence, errors="coerce").gt(0).to_numpy()
    for person, present, recorded in zip(people, positive, frame.TIME_TO_EVENT):
        label = membership.get(person)
        if label is not None:
            times = event_times(recorded)
            unique = set(times)
            person_values = grouped[label].setdefault(person, [[], set(), False, 0])
            person_values[0].extend(times)
            person_values[1].update(unique)
            person_values[2] = person_values[2] or bool(present)
            person_values[3] += len(unique)
    grouped = {label: [(times, sorted(unique), positive, raw_count)
                       for times, unique, positive, raw_count in people.values()]
               for label, people in grouped.items()}
    result = []
    for (_key, source), number in zip(members, numbers):
        derived = bool(source.get("IS_ORDINAL", False))
        for label in labels:
            values = grouped[label]
            if number is None:
                times = [value for recorded, _unique, _positive, _raw_count in values for value in recorded]
                counts = [len(unique) for _recorded, unique, _positive, _raw_count in values if unique]
                category_counts = [raw_count for _recorded, _unique, _positive, raw_count in values if raw_count]
                present = len(counts)
                median = float(np.median(times)) if times else None
                count = float(np.median(counts)) if counts else None
                category_count = float(np.median(category_counts)) if category_counts else None
            else:
                eligible = [unique for _recorded, unique, positive, _raw_count in values
                            if positive and (number == 1 or len(unique) >= number)]
                times = [unique[number - 1] for unique in eligible if len(unique) >= number]
                present = len(eligible)
                median = float(np.median(times)) if times else None
                count = 1.0 if times else None
                category_count = count
            result.append({"CONCEPT_ID": source.get("CONCEPT_ID"), "concept_id": source.get("CONCEPT_ID"),
                "CONCEPT_NAME": source.get("CONCEPT_NAME"), "concept_name": source.get("CONCEPT_NAME"),
                "HERITAGE": source.get("HERITAGE"), "ABSTRACTION_LEVEL": source.get("ABSTRACTION_LEVEL", -1),
                "OCCURRENCE": number, "ORDINAL": number, "IS_ORDINAL": derived,
                "cluster": label, "prevalence": present / totals[label] if totals[label] else None,
                "patient_count": present, "total_cluster_patients": totals[label],
                "median_days": median, "time_median": median, "median_count": count,
                "count_category": "1" if category_count is None or category_count <= 1 else "2" if category_count <= 2 else "3+"})
    return result
