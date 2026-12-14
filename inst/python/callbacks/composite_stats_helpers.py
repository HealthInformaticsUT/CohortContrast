"""Statistics helpers for composite plot callbacks."""

from typing import Dict, List, Optional, Tuple

import numpy as np
import pandas as pd

from callbacks.composite_helpers import (
    count_occurrences as _count_occurrences,
    count_unique_occurrences as _count_unique_occurrences,
    expand_id_set as _expand_id_set,
    match_series_id as _match_series_id,
    normalize_id_loose as _normalize_id_loose,
)
from utils.helpers import normalize_concept_id as _normalize_concept_id
from data.occurrences import concept_row_key, row_occurrence, occurrence_columns, patient_rows_for_concept
from plots.male_proportion import summary_male_prop_stats, calculate_male_prop_stats
from plots.age import calculate_age_stats, age_stat_aliases
from plots.prevalence import prevalence_key, prevalence_entry, prevalence_aliases, prevalence_ratio, prevalence_values


def build_summary_cluster_overlay_data(
    *,
    clustering_summary_matrix: pd.DataFrame,
    selected_cluster: Optional[str],
    concept_summaries: pd.DataFrame,
    ordinal_summaries: pd.DataFrame,
) -> Tuple[Dict, Dict, Dict]:
    from scipy import stats as scipy_stats

    cluster_prevalence_data = {}
    cluster_age_stats_summary = {}
    cluster_male_prop_stats_summary = {}

    if clustering_summary_matrix.empty or selected_cluster is None:
        return (
            cluster_prevalence_data,
            cluster_age_stats_summary,
            cluster_male_prop_stats_summary,
        )

    concept_data_lookup = {}
    for table in (concept_summaries, ordinal_summaries):
        if isinstance(table, pd.DataFrame) and not table.empty:
            for source in occurrence_columns(table).to_dict("records"):
                concept_data_lookup[prevalence_key(source)] = source

    def cluster_label(value):
        text = _normalize_concept_id(value)
        return text if text.startswith("C") else "C" + text

    cluster_column = "cluster" if "cluster" in clustering_summary_matrix else "CLUSTER"
    filtered_cluster_rows = occurrence_columns(clustering_summary_matrix.loc[
        clustering_summary_matrix[cluster_column].map(cluster_label) == cluster_label(selected_cluster)
    ]).to_dict("records")
    male_rows = []

    for row in filtered_cluster_rows:
        concept_data = prevalence_entry(concept_data_lookup, row)
        key = prevalence_key(row)
        # Missing legacy scope can be filled from one matching family only.
        if concept_data is None and (key[1] is None or key[2] is None):
            continue
        concept_data = concept_data or {}
        key = tuple(value if value is not None else fallback
                    for value, fallback in zip(key, prevalence_key(concept_data)))
        cid, level, heritage, number = key
        lookup_concept_id_str = cid
        try:
            lookup_concept_id_int = int(cid)
        except (ValueError, TypeError):
            lookup_concept_id_int = cid
        ordinal = int(number) if number is not None else 0
        _, control_prevalence, _ = prevalence_values(concept_data)
        cluster_prev = row.get("prevalence", row.get("PREVALENCE"))
        cluster_enrichment = prevalence_ratio(cluster_prev, control_prevalence)
        entry = {"prevalence": cluster_prev, "enrichment": cluster_enrichment}
        if key in cluster_prevalence_data and cluster_prevalence_data[key] != entry:
            cluster_prevalence_data[key] = {"prevalence": None, "enrichment": None}
        else:
            cluster_prevalence_data[key] = entry
        key_int = (heritage, lookup_concept_id_int, ordinal)

        cluster_age_mean = row.get("age_mean")
        cluster_age_std = row.get("age_std")
        cluster_male_prop = row.get("male_proportion")
        # Concept support is not the number of patients with available ages or sex.
        if cluster_age_mean is not None and not pd.isna(cluster_age_mean):
            n = row.get("n_ages", np.nan)
            if pd.notna(n) and n > 1 and cluster_age_std is not None and not pd.isna(cluster_age_std):
                t_critical = scipy_stats.t.ppf(0.975, n - 1)
                margin = t_critical * (cluster_age_std / np.sqrt(n))
                cluster_age_stats_summary[key] = {
                    "mean_age": cluster_age_mean,
                    "ci_low": cluster_age_mean - margin,
                    "ci_high": cluster_age_mean + margin,
                    "n": n,
                }
            else:
                cluster_age_stats_summary[key] = {
                    "mean_age": cluster_age_mean,
                    "ci_low": np.nan,
                    "ci_high": np.nan,
                    "n": n,
                }

        male_row = {**row, "CONCEPT_ID": lookup_concept_id_str, "HERITAGE": heritage,
                    "OCCURRENCE": row_occurrence(row)}
        if "ABSTRACTION_LEVEL" not in male_row and "ABSTRACTION_LEVEL" in concept_data:
            male_row["ABSTRACTION_LEVEL"] = concept_data["ABSTRACTION_LEVEL"]
        male_rows.append(male_row)
    cluster_male_prop_stats_summary = summary_male_prop_stats(pd.DataFrame(male_rows))

    return (
        prevalence_aliases(cluster_prevalence_data),
        age_stat_aliases(cluster_age_stats_summary),
        cluster_male_prop_stats_summary,
    )


def build_summary_age_stats(
    active_concepts: List[Dict],
    concept_summaries: pd.DataFrame,
    ordinal_summaries: pd.DataFrame,
) -> Dict:
    from scipy import stats as scipy_stats

    active_ids = {prevalence_key(row)[0] for row in active_concepts}
    result = {}
    for table in (concept_summaries, ordinal_summaries):
        if not isinstance(table, pd.DataFrame) or table.empty:
            continue
        for row in occurrence_columns(table).to_dict('records'):
            key = prevalence_key(row)
            if key[0] not in active_ids:
                continue
            mean = row.get('age_mean', np.nan)
            deviation, n = row.get('age_std'), row.get('n_ages', np.nan)
            if mean is None or pd.isna(mean):
                mean = np.nan
            if pd.notna(mean) and pd.notna(n) and n > 1 and deviation is not None and pd.notna(deviation):
                margin = scipy_stats.t.ppf(.975,n-1) * deviation / np.sqrt(n)
                low, high = mean-margin, mean+margin
            else:
                low = high = np.nan
            result[key] = dict(mean_age=mean,ci_low=low,ci_high=high,n=n,male_proportion=row.get('male_proportion'))
    return age_stat_aliases(result)


def build_patient_cluster_prevalence_data(
    *,
    clustering_results: Dict,
    data_patients: pd.DataFrame,
    dashboard_data: List[Dict],
    active_concepts: List[Dict],
    selected_cluster: Optional[str],
) -> Dict:
    """Use full cluster membership, exact IDs and the selected clinical occurrence."""
    assignments = clustering_results.get("patient_assignments", [])
    assignments = pd.DataFrame(assignments) if isinstance(assignments, list) else assignments
    def cluster_label(value):
        text = _normalize_concept_id(value)
        return text if text.startswith("C") else "C" + text
    members = set()
    if isinstance(assignments, pd.DataFrame) and not assignments.empty and {"cluster", "patient_id"}.issubset(assignments):
        selected = assignments.loc[assignments.cluster.map(cluster_label) == cluster_label(selected_cluster)]
        members = {_normalize_concept_id(value) for value in selected.patient_id if pd.notna(value)}
    records = {prevalence_key(row): row for row in dashboard_data}
    families = set()
    if {"COHORT_DEFINITION_ID", "CONCEPT_ID"}.issubset(data_patients):
        target = data_patients.loc[data_patients.COHORT_DEFINITION_ID.astype(str) == "target"]
        columns = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE") if column in target]
        families = {prevalence_key(row)[:3] for row in target[columns].drop_duplicates().to_dict("records")}
    result = {}
    for source in active_concepts:
        key = prevalence_key(source)
        record = prevalence_entry(records, source) or source
        if key[1] is None or key[2] is None:
            matches = [family for family in families if family[0] == key[0]
                       and all(a is None or b is None or a == b for a,b in zip(family[1:3],key[1:3]))]
            if len(matches) != 1:
                result[key] = {"prevalence": None, "enrichment": None}
                continue
            key = (*matches[0], key[3])
        row = {**source, "CONCEPT_ID": key[0], "ABSTRACTION_LEVEL": key[1],
               "HERITAGE": key[2], "OCCURRENCE": int(key[3]) if key[3] is not None else None}
        prevalence = None
        if members and {"COHORT_DEFINITION_ID", "CONCEPT_ID", "PERSON_ID"}.issubset(data_patients):
            patients = patient_rows_for_concept(data_patients, row)
            holders = {_normalize_concept_id(value) for value in patients.PERSON_ID if pd.notna(value)}
            prevalence = len(holders & members) / len(members)
        _, control, _ = prevalence_values(record)
        result[key] = {"prevalence": prevalence, "enrichment": prevalence_ratio(prevalence, control)}
    return prevalence_aliases(result)


def build_patient_cluster_age_stats(
    *,
    heritage_groups_order: Dict,
    data_patients: pd.DataFrame,
    data_initial: pd.DataFrame,
    data_person: pd.DataFrame,
    cluster_patient_ids,
) -> Dict:
    if not cluster_patient_ids:
        return {}
    return calculate_age_stats([],data_patients,data_initial,data_person,heritage_groups_order,
                               filter_patient_ids=cluster_patient_ids,_clamp_ci=False)


def build_patient_cluster_male_prop_stats(
    *, heritage_groups_order: Dict, data_patients: pd.DataFrame,
    data_person: pd.DataFrame, cluster_patient_ids,
) -> Dict:
    """Use the patient calculation's same full occurrence keys for overlays."""
    if data_patients.empty or data_person.empty or not cluster_patient_ids:
        return {}
    return calculate_male_prop_stats([], data_patients, pd.DataFrame(), data_person,
                                    heritage_groups_order, filter_patient_ids=_expand_id_set(cluster_patient_ids))
