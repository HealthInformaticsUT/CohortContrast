"""Mappings tab callbacks for patient-mode concept merges."""

import json
import shutil
from pathlib import Path
from typing import Dict, List, Optional, Tuple
import time
import re
import platform
import subprocess
import uuid

import numpy as np
import pandas as pd
from dash import Input, Output, State, callback_context, no_update

from data.cache import get_or_load_parquet_data
from utils.helpers import (
    convert_list_columns_to_strings,
    get_min_time,
    get_unique_occurrences,
    normalize_concept_id,
    normalize_concept_id_series,
)


_TARGET_COHORT_LABELS = {"target", "2"}
_CONTROL_COHORT_LABELS = {"control", "1"}

_MAPPING_READ_ONLY = (
    "Mapping is read-only for this study. Use R applyConceptMapping() followed by "
    "saveCohortContrastStudy() to apply mappings and save the complete study "
    "with updated statistics, comparisons, and occurrence views."
)

_MAPPING_EDITABLE = (
    "Merges update this working study in memory, including every comparator and occurrence view. "
    "Changes remain unsaved and cluster assignments are retained. "
    "Use Save Study State Copy to write a complete study to a new folder."
)


def _base_concept_id_int(value) -> Optional[int]:
    """
    Parse concept ID into base integer ID.

    Rules:
    - Strip float suffixes (e.g. 9202.0 -> 9202)
    - Strip generated suffixes after "." or "_" if present
    - Return None when no integer-like base ID is available
    """
    if value is None:
        return None
    try:
        if pd.isna(value):
            return None
    except Exception:
        pass

    raw = normalize_concept_id(value).strip()
    if not raw:
        return None

    token = re.split(r"[._]", raw, maxsplit=1)[0].strip()
    if not token:
        return None

    try:
        return int(token)
    except (TypeError, ValueError):
        try:
            return int(float(token))
        except (TypeError, ValueError):
            return None


def _is_ordinal(row: Dict) -> bool:
    flag = row.get("IS_ORDINAL", False)
    if isinstance(flag, str):
        return flag.strip().lower() in {"true", "1", "yes", "y"}
    try:
        return bool(flag) and not pd.isna(flag)
    except Exception:
        return bool(flag)


def _build_candidate_rows(dashboard_data: Optional[List[Dict]]) -> List[Dict]:
    if not isinstance(dashboard_data, list):
        return []
    rows: List[Dict] = []
    for row in dashboard_data:
        if _is_ordinal(row):
            continue
        candidate = row.copy()
        candidate["_map"] = False
        rows.append(candidate)
    return rows


def _build_heritage_options(dashboard_data: Optional[List[Dict]]) -> List[Dict]:
    if not isinstance(dashboard_data, list):
        return []
    values = sorted({str(row.get("HERITAGE")) for row in dashboard_data if row.get("HERITAGE") is not None and str(row.get("HERITAGE")).strip()})
    return [{"label": v, "value": v} for v in values]


def _selected_map_rows(candidate_rows: Optional[List[Dict]]) -> List[Dict]:
    if not isinstance(candidate_rows, list):
        return []
    return [row for row in candidate_rows if (str(row.get("_map", False)).strip().lower() in {"true", "1"})]


def _active_main_rows(dashboard_data: Optional[List[Dict]]) -> List[Dict]:
    if not isinstance(dashboard_data, list):
        return []
    mains = [row for row in dashboard_data if not _is_ordinal(row)]
    active = [row for row in mains if bool(row.get("_show", False))]
    return active if active else mains


def _cohort_filter_target(df: pd.DataFrame) -> pd.DataFrame:
    if df.empty:
        return df
    if "COHORT_DEFINITION_ID" not in df.columns:
        return df
    cohort_norm = df["COHORT_DEFINITION_ID"].astype(str).str.strip().str.lower()
    return df[cohort_norm.isin(_TARGET_COHORT_LABELS)].copy()


def _to_float(value, default=0.0) -> float:
    try:
        if value is None or (isinstance(value, float) and np.isnan(value)):
            return float(default)
        return float(value)
    except Exception:
        return float(default)


_safe_float = _to_float


def _parse_source_concept_ids(value) -> List[str]:
    if value is None:
        return []
    text = str(value).strip()
    if not text:
        return []
    parts = [part.strip() for part in text.split(",") if part.strip()]
    return [normalize_concept_id(part) for part in parts]



def _preview_scope_message(dashboard_data, parquet_data=None):
    """CID-only legacy suggestions cannot distinguish multiple clinical families."""
    candidates = _active_main_rows(dashboard_data)
    selected_ids = {normalize_concept_id(row.get("CONCEPT_ID") or row.get("_concept_id"))
                    for row in candidates}
    selected_ids.discard("")
    if not selected_ids:
        return None
    families = {cid: set() for cid in selected_ids}

    def scope_value(value, default=""):
        if value is None or pd.isna(value):
            return default
        return normalize_concept_id(value)

    def add_rows(rows):
        for row in rows:
            cid = normalize_concept_id(row.get("CONCEPT_ID") or row.get("_concept_id"))
            if cid in families:
                families[cid].add((scope_value(row.get("HERITAGE")),
                                   scope_value(row.get("ABSTRACTION_LEVEL"), "-1")))

    # Include hidden dashboard families: selecting one domain must not hide a
    # conflicting domain from this CID-only preview's safety check.
    add_rows(row for row in (dashboard_data or []) if not _is_ordinal(row))
    patients = (parquet_data or {}).get("data_patients", pd.DataFrame())
    if isinstance(patients, pd.DataFrame) and not patients.empty and "CONCEPT_ID" in patients:
        # The loaded selected occurrence is authoritative. Canonical All records
        # would pool ranks and can introduce families absent from this view.
        patients = _cohort_filter_target(patients)
        columns = [column for column in ("CONCEPT_ID", "HERITAGE", "ABSTRACTION_LEVEL") if column in patients]
        add_rows(patients[columns].to_dict("records"))
    if any(len(values) > 1 for values in families.values()):
        return ("No suggestions computed: a candidate concept ID occurs in multiple domains or abstraction levels. "
                "These legacy previews cannot keep those clinical scopes separate. "
                "Use scoped manual selection in Candidates, or R applyConceptMapping() with HERITAGE and "
                "ABSTRACTION_LEVEL, then saveCohortContrastStudy().")
    return None


def _load_concept_ancestor_table(parquet_data: Dict, selected_study: str, data_dir: Path) -> pd.DataFrame:
    cached = parquet_data.get("concepts_concept_ancestor", pd.DataFrame())
    if isinstance(cached, pd.DataFrame) and not cached.empty:
        return cached

    folders = [parquet_data.get("_comparison_root"), parquet_data.get("_disease_folder"), data_dir / selected_study]
    for folder in folders:
        if folder is None:
            continue
        path = Path(folder) / "concepts_concept_ancestor.parquet"
        if not path.exists():
            continue
        try:
            loaded = pd.read_parquet(path)
        except Exception:
            continue
        parquet_data["concepts_concept_ancestor"] = loaded
        return loaded
    return pd.DataFrame()


def _build_hierarchy_suggestions(
    dashboard_data: Optional[List[Dict]],
    concept_ancestor_df: pd.DataFrame,
    min_depth: int = 1,
    allow_only_minors: bool = True,
) -> List[Dict]:
    if not isinstance(dashboard_data, list) or concept_ancestor_df.empty:
        return []
    if _preview_scope_message(dashboard_data):
        return []

    candidates = _active_main_rows(dashboard_data)
    if len(candidates) < 2:
        return []

    concept_meta: Dict[str, Dict] = {}
    for row in candidates:
        cid = normalize_concept_id(row.get("CONCEPT_ID") or row.get("_concept_id"))
        if not cid:
            continue
        prev = _to_float(row.get("TARGET_SUBJECT_PREVALENCE"), default=0.0)
        existing = concept_meta.get(cid)
        if existing is None or prev > _to_float(existing.get("TARGET_SUBJECT_PREVALENCE"), default=0.0):
            concept_meta[cid] = row

    if len(concept_meta) < 2:
        return []

    ancestor_col = None
    desc_col = None
    depth_col = None
    for col in ["ancestor_concept_id", "ANCESTOR_CONCEPT_ID"]:
        if col in concept_ancestor_df.columns:
            ancestor_col = col
            break
    for col in ["descendant_concept_id", "DESCENDANT_CONCEPT_ID"]:
        if col in concept_ancestor_df.columns:
            desc_col = col
            break
    for col in ["min_levels_of_separation", "MIN_LEVELS_OF_SEPARATION", "max_levels_of_separation", "MAX_LEVELS_OF_SEPARATION"]:
        if col in concept_ancestor_df.columns:
            depth_col = col
            break

    if ancestor_col is None or desc_col is None:
        return []

    working = concept_ancestor_df[[ancestor_col, desc_col] + ([depth_col] if depth_col else [])].copy()
    working["__ancestor"] = normalize_concept_id_series(working[ancestor_col])
    working["__desc"] = normalize_concept_id_series(working[desc_col])

    active_ids = set(concept_meta.keys())
    working = working[
        working["__ancestor"].isin(active_ids)
        & working["__desc"].isin(active_ids)
        & (working["__ancestor"] != working["__desc"])
    ].copy()
    if working.empty:
        return []

    if depth_col is not None:
        depth_min = max(int(_to_float(min_depth, default=1)), 1)
        depth_vals = pd.to_numeric(working[depth_col], errors="coerce").fillna(0)
        working = working[depth_vals >= depth_min].copy()
        if working.empty:
            return []

    suggestions = []
    for ancestor_id, group in working.groupby("__ancestor", sort=False):
        parent_row = concept_meta.get(ancestor_id)
        if parent_row is None:
            continue

        selected_ids = [ancestor_id] + sorted(set(group["__desc"].tolist()))
        parent_prev = _to_float(parent_row.get("TARGET_SUBJECT_PREVALENCE"), default=0.0)
        parent_heritage = str(parent_row.get("HERITAGE") or "")
        parent_level = normalize_concept_id(parent_row.get("ABSTRACTION_LEVEL", -1))

        selected_ids_filtered: List[str] = []
        for cid in selected_ids:
            row = concept_meta.get(cid)
            if row is None:
                continue
            if parent_heritage and str(row.get("HERITAGE") or "") != parent_heritage:
                continue
            if normalize_concept_id(row.get("ABSTRACTION_LEVEL", -1)) != parent_level:
                continue
            if allow_only_minors and cid != ancestor_id:
                if _to_float(row.get("TARGET_SUBJECT_PREVALENCE"), default=0.0) > parent_prev:
                    continue
            selected_ids_filtered.append(cid)

        selected_ids_filtered = list(dict.fromkeys(selected_ids_filtered))
        if len(selected_ids_filtered) < 2:
            continue

        selected_descendants = [cid for cid in selected_ids_filtered if cid != ancestor_id]
        max_hierarchy_depth = np.nan
        if depth_col is not None and selected_descendants:
            depth_subset = group[group["__desc"].isin(selected_descendants)]
            if not depth_subset.empty:
                depth_vals = pd.to_numeric(depth_subset[depth_col], errors="coerce").dropna()
                if not depth_vals.empty:
                    max_hierarchy_depth = int(depth_vals.max())

        selected_rows = [concept_meta[cid] for cid in selected_ids_filtered if cid in concept_meta]
        names = [str(row.get("CONCEPT_NAME") or row.get("CONCEPT_ID")) for row in selected_rows]
        source_names_text = " | ".join(names[:8]) + (" | ..." if len(names) > 8 else "")

        new_concept_id_int = _base_concept_id_int(ancestor_id)
        if new_concept_id_int is None:
            continue
        new_concept_name = str(parent_row.get("CONCEPT_NAME") or f"Concept {ancestor_id}")

        suggestions.append(
            {
                "_map": False,
                "NEW_CONCEPT_ID": str(new_concept_id_int),
                "NEW_CONCEPT_NAME": new_concept_name,
                "HERITAGE": parent_heritage,
                "ABSTRACTION_LEVEL": int(parent_level),
                "SOURCE_CONCEPT_IDS": ",".join(selected_ids_filtered),
                "SOURCE_CONCEPT_NAMES": source_names_text,
                "N_CONCEPTS": len(selected_ids_filtered),
                "SCORE": round(parent_prev * 100.0, 2),
                "AUX_VALUE": max_hierarchy_depth,
            }
        )

    suggestions.sort(key=lambda row: (int(row.get("N_CONCEPTS", 0)), float(row.get("SCORE", 0.0))), reverse=True)
    return suggestions[:250]


def _build_correlation_suggestions(
    parquet_data: Dict,
    dashboard_data: Optional[List[Dict]],
    min_correlation: float = 0.7,
    max_days_inbetween: float = 1.0,
    heritage_drift_allowed: bool = False,
) -> List[Dict]:
    if not isinstance(dashboard_data, list):
        return []
    if _preview_scope_message(dashboard_data, parquet_data):
        return []

    candidates = _active_main_rows(dashboard_data)
    if len(candidates) < 2:
        return []

    data_patients = parquet_data.get("data_patients", pd.DataFrame())
    if not isinstance(data_patients, pd.DataFrame) or data_patients.empty:
        return []
    if "CONCEPT_ID" not in data_patients.columns:
        return []
    person_col = "PERSON_ID" if "PERSON_ID" in data_patients.columns else ("SUBJECT_ID" if "SUBJECT_ID" in data_patients.columns else None)
    if person_col is None:
        return []

    concept_meta = {}
    active_ids = set()
    for row in candidates:
        cid = normalize_concept_id(row.get("CONCEPT_ID") or row.get("_concept_id"))
        if not cid:
            continue
        active_ids.add(cid)
        concept_meta[cid] = row

    if len(active_ids) < 2:
        return []

    target_rows = _cohort_filter_target(data_patients)
    if target_rows.empty:
        return []
    target_rows = target_rows.copy()
    target_rows["__concept_norm"] = normalize_concept_id_series(target_rows["CONCEPT_ID"])
    target_rows = target_rows[target_rows["__concept_norm"].isin(active_ids)].copy()
    if target_rows.empty:
        return []
    target_rows = target_rows[_presence_mask(target_rows)].copy()
    if target_rows.empty:
        return []

    presence = target_rows[[person_col, "__concept_norm"]].drop_duplicates().copy()
    presence["__present"] = 1.0
    binary = presence.pivot_table(index=person_col, columns="__concept_norm", values="__present", aggfunc="max", fill_value=0.0)
    if binary.shape[1] < 2:
        return []

    corr_matrix = binary.corr(method="pearson").fillna(0.0)
    corr_matrix.index = corr_matrix.index.astype(str)
    corr_matrix.columns = corr_matrix.columns.astype(str)
    corr_matrix.index.name = "cid1"
    corr_matrix.columns.name = "cid2"
    upper_mask = np.triu(np.ones(corr_matrix.shape), k=1).astype(bool)
    corr_pairs = corr_matrix.where(upper_mask).stack().reset_index(name="CORRELATION")
    if corr_pairs.empty:
        return []

    min_corr = max(0.0, min(1.0, _to_float(min_correlation, default=0.7)))
    corr_pairs = corr_pairs[pd.to_numeric(corr_pairs["CORRELATION"], errors="coerce").fillna(0.0) >= min_corr].copy()
    if corr_pairs.empty:
        return []

    if "TIME_TO_EVENT" in target_rows.columns:
        first_times = target_rows[[person_col, "__concept_norm", "TIME_TO_EVENT"]].copy()
        first_times["__first"] = first_times["TIME_TO_EVENT"].apply(get_min_time)
    else:
        first_times = target_rows[[person_col, "__concept_norm"]].copy()
        first_times["__first"] = np.nan
    first_per_person = (
        first_times.dropna(subset=["__first"])
        .groupby([person_col, "__concept_norm"], as_index=False)["__first"]
        .min()
        .pivot(index=person_col, columns="__concept_norm", values="__first")
    )

    suggestions = []
    max_days = max(0.0, _to_float(max_days_inbetween, default=1.0))
    for _, pair in corr_pairs.iterrows():
        cid1 = normalize_concept_id(pair["cid1"])
        cid2 = normalize_concept_id(pair["cid2"])
        row1 = concept_meta.get(cid1)
        row2 = concept_meta.get(cid2)
        if row1 is None or row2 is None:
            continue

        heritage1 = str(row1.get("HERITAGE") or "")
        heritage2 = str(row2.get("HERITAGE") or "")
        level1 = normalize_concept_id(row1.get("ABSTRACTION_LEVEL", -1))
        level2 = normalize_concept_id(row2.get("ABSTRACTION_LEVEL", -1))
        if level1 != level2:
            continue
        if not heritage_drift_allowed and heritage1 != heritage2:
            continue

        median_days = np.nan
        if not first_per_person.empty and cid1 in first_per_person.columns and cid2 in first_per_person.columns:
            pair_times = first_per_person[[cid1, cid2]].dropna()
            if not pair_times.empty:
                median_days = float(np.median(np.abs(pair_times[cid1] - pair_times[cid2])))
        if not np.isnan(median_days) and median_days > max_days:
            continue

        prev1 = _to_float(row1.get("TARGET_SUBJECT_PREVALENCE"), default=0.0)
        prev2 = _to_float(row2.get("TARGET_SUBJECT_PREVALENCE"), default=0.0)
        primary_row = row1 if prev1 >= prev2 else row2
        primary_id = cid1 if prev1 >= prev2 else cid2

        new_concept_id_int = _base_concept_id_int(primary_id)
        if new_concept_id_int is None:
            continue
        new_concept_name = f"{str(row1.get('CONCEPT_NAME') or cid1)} + {str(row2.get('CONCEPT_NAME') or cid2)}"
        corr_value = _to_float(pair["CORRELATION"], default=0.0)
        aux_value = round(float(median_days), 2) if not np.isnan(median_days) else np.nan

        suggestions.append(
            {
                "_map": False,
                "NEW_CONCEPT_ID": str(new_concept_id_int),
                "NEW_CONCEPT_NAME": new_concept_name,
                "HERITAGE": str(primary_row.get("HERITAGE") or heritage1 or heritage2),
                "ABSTRACTION_LEVEL": int(level1),
                "SOURCE_CONCEPT_IDS": f"{cid1},{cid2}",
                "SOURCE_CONCEPT_NAMES": f"{str(row1.get('CONCEPT_NAME') or cid1)} | {str(row2.get('CONCEPT_NAME') or cid2)}",
                "N_CONCEPTS": 2,
                "SCORE": round(corr_value, 4),
                "AUX_VALUE": aux_value,
            }
        )

    suggestions.sort(
        key=lambda row: (
            float(row.get("SCORE", 0.0)),
            -float(row.get("AUX_VALUE", np.inf)) if not pd.isna(row.get("AUX_VALUE")) else -999999.0,
        ),
        reverse=True,
    )
    return suggestions[:250]


def _execute_single_merge(
    parquet_data: Dict,
    existing_rows: List[Dict],
    selected_rows: List[Dict],
    new_concept_id_str: str,
    new_concept_name_str: str,
    new_heritage_str: str,
) -> List[Dict]:
    metrics = _compute_concept_metrics(parquet_data, new_concept_id_str, new_heritage_str)
    _apply_merge_to_patient_tables(
        parquet_data,
        selected_rows,
        new_concept_id_str,
        new_concept_name_str,
        new_heritage_str,
        metrics,
    )
    metrics = _compute_concept_metrics(parquet_data, new_concept_id_str, new_heritage_str)
    _sync_data_features_metrics(parquet_data, new_concept_id_str, new_heritage_str, metrics)
    updated_dashboard = _build_updated_dashboard_rows(
        existing_rows,
        selected_rows,
        new_concept_id_str,
        new_concept_name_str,
        new_heritage_str,
        metrics,
    )
    _append_mapping_history(parquet_data, selected_rows, new_concept_id_str, new_concept_name_str)
    return updated_dashboard


def _resolve_suggestion_source_rows(
    dashboard_rows: List[Dict],
    source_concept_ids: List[str],
) -> List[Dict]:
    main_rows = _active_main_rows(dashboard_rows)
    if not main_rows or not source_concept_ids:
        return []

    exact_lookup: Dict[str, Dict] = {}
    base_lookup: Dict[str, Dict] = {}
    for row in main_rows:
        cid = normalize_concept_id(row.get("CONCEPT_ID") or row.get("_concept_id"))
        if not cid:
            continue
        if cid not in exact_lookup:
            exact_lookup[cid] = row
        base_id_int = _base_concept_id_int(cid)
        if base_id_int is not None:
            base_key = str(base_id_int)
            if base_key not in base_lookup:
                base_lookup[base_key] = row

    selected_rows: List[Dict] = []
    seen_norm_ids = set()
    for source_id in source_concept_ids:
        source_norm = normalize_concept_id(source_id)
        if not source_norm:
            continue
        match = exact_lookup.get(source_norm)
        if match is None:
            source_base = _base_concept_id_int(source_norm)
            if source_base is not None:
                match = base_lookup.get(str(source_base))
        if match is None:
            continue
        match_norm = normalize_concept_id(match.get("CONCEPT_ID") or match.get("_concept_id"))
        if match_norm in seen_norm_ids:
            continue
        seen_norm_ids.add(match_norm)
        selected_rows.append(match)
    return selected_rows


def _derive_primary_merge_defaults(selected_rows: List[Dict]) -> Tuple[str, str]:
    if not selected_rows:
        return "", ""

    def _score(row: Dict) -> float:
        pct = row.get("TARGET_SUBJECT_PREVALENCE_PCT")
        if pct is not None:
            return _safe_float(pct, default=0.0)
        return _safe_float(row.get("TARGET_SUBJECT_PREVALENCE"), default=0.0) * 100.0

    primary = max(selected_rows, key=_score)
    default_name = str(primary.get("CONCEPT_NAME") or "")
    default_heritage = str(primary.get("HERITAGE") or "")
    return default_name, default_heritage


def _get_target_control_totals(parquet_data: Dict) -> Tuple[int, int]:
    data_initial = parquet_data.get("data_initial", pd.DataFrame())
    if isinstance(data_initial, pd.DataFrame) and not data_initial.empty:
        if "COHORT_DEFINITION_ID" in data_initial.columns:
            cohort_norm = data_initial["COHORT_DEFINITION_ID"].astype(str).str.strip().str.lower()
        else:
            cohort_norm = pd.Series(["target"] * len(data_initial), index=data_initial.index)

        subject_col = "SUBJECT_ID" if "SUBJECT_ID" in data_initial.columns else ("PERSON_ID" if "PERSON_ID" in data_initial.columns else None)
        if subject_col is not None:
            target_total = int(data_initial.loc[cohort_norm.isin(_TARGET_COHORT_LABELS), subject_col].nunique())
            control_total = int(data_initial.loc[cohort_norm.isin(_CONTROL_COHORT_LABELS), subject_col].nunique())
            return target_total, control_total

    data_patients = parquet_data.get("data_patients", pd.DataFrame())
    if isinstance(data_patients, pd.DataFrame) and not data_patients.empty and "PERSON_ID" in data_patients.columns:
        if "COHORT_DEFINITION_ID" in data_patients.columns:
            cohort_norm = data_patients["COHORT_DEFINITION_ID"].astype(str).str.strip().str.lower()
            target_total = int(data_patients.loc[cohort_norm.isin(_TARGET_COHORT_LABELS), "PERSON_ID"].nunique())
            control_total = int(data_patients.loc[cohort_norm.isin(_CONTROL_COHORT_LABELS), "PERSON_ID"].nunique())
            return target_total, control_total
    return 0, 0


def _presence_mask(df: pd.DataFrame) -> pd.Series:
    if df.empty:
        return pd.Series(dtype=bool)
    if "PREVALENCE" in df.columns:
        prevalence_num = pd.to_numeric(df["PREVALENCE"], errors="coerce").fillna(0)
        return prevalence_num > 0
    if "TIME_TO_EVENT" in df.columns:
        return df["TIME_TO_EVENT"].apply(lambda x: len(get_unique_occurrences(x)) > 0)
    return pd.Series([True] * len(df), index=df.index)


def _compute_concept_metrics(parquet_data: Dict, concept_id: str, heritage: Optional[str]) -> Dict:
    data_patients = parquet_data.get("data_patients", pd.DataFrame())
    if not isinstance(data_patients, pd.DataFrame) or data_patients.empty or "CONCEPT_ID" not in data_patients.columns:
        return {
            "target_subject_count": 0,
            "control_subject_count": 0,
            "target_subject_prevalence": 0.0,
            "control_subject_prevalence": 0.0,
            "prevalence_difference_ratio": 0.0,
            "median_first_occurrence": None,
        }

    working = data_patients.copy()
    working["__concept_norm"] = normalize_concept_id_series(working["CONCEPT_ID"])
    concept_norm = normalize_concept_id(concept_id)
    mask = working["__concept_norm"] == concept_norm
    if "HERITAGE" in working.columns and heritage is not None and str(heritage).strip():
        mask = mask & (working["HERITAGE"].astype(str) == str(heritage))

    concept_rows = working[mask].copy()
    if concept_rows.empty:
        return {
            "target_subject_count": 0,
            "control_subject_count": 0,
            "target_subject_prevalence": 0.0,
            "control_subject_prevalence": 0.0,
            "prevalence_difference_ratio": 0.0,
            "median_first_occurrence": None,
        }

    if "COHORT_DEFINITION_ID" in concept_rows.columns:
        cohort_norm = concept_rows["COHORT_DEFINITION_ID"].astype(str).str.strip().str.lower()
    else:
        cohort_norm = pd.Series(["target"] * len(concept_rows), index=concept_rows.index)

    present = _presence_mask(concept_rows)
    person_col = "PERSON_ID" if "PERSON_ID" in concept_rows.columns else ("SUBJECT_ID" if "SUBJECT_ID" in concept_rows.columns else None)
    if person_col is None:
        return {
            "target_subject_count": 0,
            "control_subject_count": 0,
            "target_subject_prevalence": 0.0,
            "control_subject_prevalence": 0.0,
            "prevalence_difference_ratio": 0.0,
            "median_first_occurrence": None,
        }

    target_rows = concept_rows[present & cohort_norm.isin(_TARGET_COHORT_LABELS)].copy()
    control_rows = concept_rows[present & cohort_norm.isin(_CONTROL_COHORT_LABELS)].copy()

    target_subject_count = int(target_rows[person_col].nunique()) if not target_rows.empty else 0
    control_subject_count = int(control_rows[person_col].nunique()) if not control_rows.empty else 0

    target_total, control_total = _get_target_control_totals(parquet_data)
    target_prev = (target_subject_count / target_total) if target_total > 0 else 0.0
    control_prev = (control_subject_count / control_total) if control_total > 0 else 0.0

    if control_prev > 0:
        ratio = target_prev / control_prev
    else:
        ratio = 100.0 if target_prev > 0 else 0.0

    median_first_occurrence = None
    if not target_rows.empty and "TIME_TO_EVENT" in target_rows.columns:
        target_rows["__first"] = target_rows["TIME_TO_EVENT"].apply(get_min_time)
        target_rows = target_rows[target_rows["__first"].notna()].copy()
        if not target_rows.empty:
            person_first = target_rows.groupby(person_col)["__first"].min()
            if not person_first.empty:
                median_first_occurrence = float(person_first.median())

    return {
        "target_subject_count": target_subject_count,
        "control_subject_count": control_subject_count,
        "target_subject_prevalence": float(target_prev),
        "control_subject_prevalence": float(control_prev),
        "prevalence_difference_ratio": float(ratio),
        "median_first_occurrence": median_first_occurrence,
    }


def _append_mapping_history(parquet_data: Dict, selected_rows: List[Dict], new_concept_id: str, new_concept_name: str) -> pd.DataFrame:
    history_df = parquet_data.get("complementaryMappingTable", pd.DataFrame())
    if not isinstance(history_df, pd.DataFrame):
        history_df = pd.DataFrame()

    new_rows = []
    for row in selected_rows:
        source_id_raw = row.get("ORIGINAL_CONCEPT_ID") or row.get("CONCEPT_ID") or row.get("_concept_id")
        source_id = _base_concept_id_int(source_id_raw)
        source_name = row.get("CONCEPT_NAME") or str(source_id)
        source_heritage = row.get("HERITAGE")
        new_rows.append(
            {
                "CONCEPT_ID": source_id,
                "CONCEPT_NAME": str(source_name),
                "NEW_CONCEPT_ID": _base_concept_id_int(new_concept_id),
                "NEW_CONCEPT_NAME": str(new_concept_name),
                "TYPE": "manual",
                "HERITAGE": source_heritage,
            }
        )

    new_rows_df = pd.DataFrame(new_rows)
    if history_df.empty:
        merged_history = new_rows_df
    else:
        merged_history = pd.concat([history_df, new_rows_df], ignore_index=True, sort=False)

    parquet_data["complementaryMappingTable"] = merged_history
    return merged_history


def _apply_merge_to_patient_tables(
    parquet_data: Dict,
    selected_rows: List[Dict],
    new_concept_id: str,
    new_concept_name: str,
    new_heritage: str,
    metrics: Dict,
) -> None:
    selected_concept_ids = {
        normalize_concept_id(row.get("CONCEPT_ID") or row.get("_concept_id"))
        for row in selected_rows
        if (row.get("CONCEPT_ID") or row.get("_concept_id")) is not None
    }

    data_patients = parquet_data.get("data_patients", pd.DataFrame())
    if isinstance(data_patients, pd.DataFrame) and not data_patients.empty and "CONCEPT_ID" in data_patients.columns:
        updated_patients = data_patients.copy()
        concept_norm = normalize_concept_id_series(updated_patients["CONCEPT_ID"])
        mask = concept_norm.isin(selected_concept_ids)
        if mask.any():
            updated_patients.loc[mask, "CONCEPT_ID"] = str(new_concept_id)
            if "HERITAGE" in updated_patients.columns:
                updated_patients.loc[mask, "HERITAGE"] = str(new_heritage)
        parquet_data["data_patients"] = updated_patients

    data_features = parquet_data.get("data_features", pd.DataFrame())
    if isinstance(data_features, pd.DataFrame) and not data_features.empty and "CONCEPT_ID" in data_features.columns:
        updated_features = data_features.copy()
        concept_norm = normalize_concept_id_series(updated_features["CONCEPT_ID"])
        drop_mask = concept_norm.isin(selected_concept_ids)

        if "IS_ORDINAL" in updated_features.columns and "ORIGINAL_CONCEPT_ID" in updated_features.columns:
            is_ordinal = updated_features["IS_ORDINAL"].fillna(False).astype(bool)
            original_norm = normalize_concept_id_series(updated_features["ORIGINAL_CONCEPT_ID"])
            drop_mask = drop_mask | (is_ordinal & original_norm.isin(selected_concept_ids))

        updated_features = updated_features[~drop_mask].copy()

        template = selected_rows[0] if selected_rows else {}
        new_feature = {col: pd.NA for col in data_features.columns}
        if "CONCEPT_ID" in new_feature:
            new_feature["CONCEPT_ID"] = str(new_concept_id)
        if "CONCEPT_NAME" in new_feature:
            new_feature["CONCEPT_NAME"] = str(new_concept_name)
        if "HERITAGE" in new_feature:
            new_feature["HERITAGE"] = str(new_heritage)
        if "IS_ORDINAL" in new_feature:
            new_feature["IS_ORDINAL"] = False
        if "ORIGINAL_CONCEPT_ID" in new_feature:
            new_feature["ORIGINAL_CONCEPT_ID"] = str(new_concept_id)
        if "ORDINAL" in new_feature:
            new_feature["ORDINAL"] = 0
        if "ABSTRACTION_LEVEL" in new_feature:
            new_feature["ABSTRACTION_LEVEL"] = -1
        if "TARGET_SUBJECT_PREVALENCE" in new_feature:
            new_feature["TARGET_SUBJECT_PREVALENCE"] = metrics.get("target_subject_prevalence", 0.0)
        if "PREVALENCE_DIFFERENCE_RATIO" in new_feature:
            new_feature["PREVALENCE_DIFFERENCE_RATIO"] = metrics.get("prevalence_difference_ratio", 0.0)
        if "TARGET_SUBJECT_COUNT" in new_feature:
            new_feature["TARGET_SUBJECT_COUNT"] = metrics.get("target_subject_count", 0)
        if "CONTROL_SUBJECT_COUNT" in new_feature:
            new_feature["CONTROL_SUBJECT_COUNT"] = metrics.get("control_subject_count", 0)
        if "MEDIAN_FIRST_OCCURRENCE" in new_feature:
            new_feature["MEDIAN_FIRST_OCCURRENCE"] = metrics.get("median_first_occurrence")

        if "CONCEPT_NAME" in template and "CONCEPT_NAME" in new_feature and (new_feature["CONCEPT_NAME"] is pd.NA or not str(new_feature["CONCEPT_NAME"]).strip()):
            new_feature["CONCEPT_NAME"] = template.get("CONCEPT_NAME")

        updated_features = pd.concat([updated_features, pd.DataFrame([new_feature])], ignore_index=True)
        parquet_data["data_features"] = updated_features


def _sync_data_features_metrics(parquet_data: Dict, new_concept_id: str, new_heritage: str, metrics: Dict) -> None:
    """Update merged concept metrics in data_features using post-merge values."""
    data_features = parquet_data.get("data_features", pd.DataFrame())
    if not isinstance(data_features, pd.DataFrame) or data_features.empty or "CONCEPT_ID" not in data_features.columns:
        return

    updated = data_features.copy()
    concept_norm = normalize_concept_id_series(updated["CONCEPT_ID"])
    mask = concept_norm == normalize_concept_id(new_concept_id)
    if "HERITAGE" in updated.columns and new_heritage:
        mask = mask & (updated["HERITAGE"].astype(str) == str(new_heritage))
    if not mask.any():
        return

    if "TARGET_SUBJECT_PREVALENCE" in updated.columns:
        updated.loc[mask, "TARGET_SUBJECT_PREVALENCE"] = float(metrics.get("target_subject_prevalence", 0.0))
    if "PREVALENCE_DIFFERENCE_RATIO" in updated.columns:
        updated.loc[mask, "PREVALENCE_DIFFERENCE_RATIO"] = float(metrics.get("prevalence_difference_ratio", 0.0))
    if "TARGET_SUBJECT_COUNT" in updated.columns:
        updated.loc[mask, "TARGET_SUBJECT_COUNT"] = int(metrics.get("target_subject_count", 0))
    if "CONTROL_SUBJECT_COUNT" in updated.columns:
        updated.loc[mask, "CONTROL_SUBJECT_COUNT"] = int(metrics.get("control_subject_count", 0))
    if "MEDIAN_FIRST_OCCURRENCE" in updated.columns:
        updated.loc[mask, "MEDIAN_FIRST_OCCURRENCE"] = metrics.get("median_first_occurrence")

    parquet_data["data_features"] = updated


def _build_updated_dashboard_rows(
    dashboard_data: List[Dict],
    selected_rows: List[Dict],
    new_concept_id: str,
    new_concept_name: str,
    new_heritage: str,
    metrics: Dict,
) -> List[Dict]:
    selected_concept_ids = {
        normalize_concept_id(row.get("CONCEPT_ID") or row.get("_concept_id"))
        for row in selected_rows
        if (row.get("CONCEPT_ID") or row.get("_concept_id")) is not None
    }

    kept_rows: List[Dict] = []
    for row in dashboard_data:
        row_copy = row.copy()
        concept_norm = normalize_concept_id(row_copy.get("CONCEPT_ID") or row_copy.get("_concept_id"))
        if concept_norm in selected_concept_ids:
            continue

        if _is_ordinal(row_copy):
            original_norm = normalize_concept_id(row_copy.get("ORIGINAL_CONCEPT_ID"))
            if original_norm in selected_concept_ids:
                continue

        row_copy["_map"] = False
        kept_rows.append(row_copy)

    def _prev_score(row: Dict) -> float:
        pct = row.get("TARGET_SUBJECT_PREVALENCE_PCT")
        if pct is not None:
            return _safe_float(pct, default=0.0)
        return _safe_float(row.get("TARGET_SUBJECT_PREVALENCE"), default=0.0) * 100.0

    primary_row = max(selected_rows, key=_prev_score)
    merged_row = primary_row.copy()

    ratio_value = _safe_float(metrics.get("prevalence_difference_ratio"), default=0.0)
    ratio_display = ratio_value
    if not np.isfinite(ratio_display) or ratio_display > 100.0:
        ratio_display = 100.0

    merged_row.update(
        {
            "CONCEPT_ID": str(new_concept_id),
            "_concept_id": str(new_concept_id),
            "CONCEPT_NAME": str(new_concept_name),
            "HERITAGE": str(new_heritage),
            "IS_ORDINAL": False,
            "ORIGINAL_CONCEPT_ID": str(new_concept_id),
            "ORDINAL": 0,
            "TARGET_SUBJECT_PREVALENCE": float(metrics.get("target_subject_prevalence", 0.0)),
            "TARGET_SUBJECT_PREVALENCE_PCT": float(metrics.get("target_subject_prevalence", 0.0)) * 100.0,
            "PREVALENCE_DIFFERENCE_RATIO": ratio_value,
            "PREVALENCE_DIFFERENCE_RATIO_DISPLAY": ratio_display,
            "MEDIAN_FIRST_OCCURRENCE": metrics.get("median_first_occurrence"),
            "_show": True,
            "_map": False,
        }
    )

    kept_rows.append(merged_row)
    return kept_rows


def _save_patient_study_state_copy(
    parquet_data: Dict,
    source_study_dir: Path,
    output_dir_raw: str,
) -> Tuple[Path, int]:
    def _sanitize_for_parquet_export(frame: pd.DataFrame) -> pd.DataFrame:
        """
        Normalize mixed-typed concept ID columns before parquet export.

        Mapping operations can introduce string IDs into columns that were previously
        numeric-only. Arrow may otherwise infer int64 and fail on mixed values.
        """
        out = frame.copy()
        for col in out.columns:
            col_name = str(col).upper()
            if not col_name.endswith("CONCEPT_ID"):
                continue

            source = out[col]
            null_mask = source.isna()
            normalized = normalize_concept_id_series(source)
            normalized = normalized.where(~null_mask, pd.NA).astype("string")
            out[col] = normalized
        return out

    output_dir = Path(output_dir_raw).expanduser()
    if not output_dir.is_absolute():
        output_dir = (Path.cwd() / output_dir).resolve()
    else:
        output_dir = output_dir.resolve()

    source_study_dir = source_study_dir.resolve()
    if output_dir == source_study_dir:
        raise ValueError("Output path must be different from the source study folder.")

    if output_dir.exists() and any(output_dir.iterdir()):
        raise ValueError("Output path already exists and is not empty.")
    output_dir.mkdir(parents=True, exist_ok=True)

    component_keys = [
        "data_initial",
        "data_person",
        "data_patients",
        "data_features",
        "complementaryMappingTable",
        "concepts_concept_ancestor",
    ]
    written_count = 0
    written_names = set()
    for key in component_keys:
        frame = parquet_data.get(key)
        if isinstance(frame, pd.DataFrame):
            target_path = output_dir / f"{key}.parquet"
            frame_to_write = _sanitize_for_parquet_export(frame)
            frame_to_write.to_parquet(target_path, index=False)
            written_count += 1
            written_names.add(target_path.name)

    # Copy any additional parquet artifacts that may exist in the source study.
    if source_study_dir.exists():
        for source_file in source_study_dir.glob("*.parquet"):
            if source_file.name in written_names:
                continue
            shutil.copy2(source_file, output_dir / source_file.name)
            written_count += 1

    source_metadata_path = source_study_dir / "metadata.json"
    metadata_payload = None
    metadata = parquet_data.get("_metadata")
    if isinstance(metadata, dict):
        metadata_payload = dict(metadata)
    elif source_metadata_path.exists():
        try:
            with open(source_metadata_path, "r", encoding="utf-8") as f:
                loaded_metadata = json.load(f)
            if isinstance(loaded_metadata, dict):
                metadata_payload = loaded_metadata
        except Exception:
            metadata_payload = None

    if isinstance(metadata_payload, dict):
        saved_study_name = output_dir.name
        metadata_payload["study"] = saved_study_name
        metadata_payload["study_name"] = saved_study_name
        with open(output_dir / "metadata.json", "w", encoding="utf-8") as f:
            json.dump(metadata_payload, f, indent=2)
    elif source_metadata_path.exists():
        shutil.copy2(source_metadata_path, output_dir / "metadata.json")

    if (source_study_dir / "desc.txt").exists():
        shutil.copy2(source_study_dir / "desc.txt", output_dir / "desc.txt")

    return output_dir, written_count


def _browse_for_directory(initial_dir: Path) -> Optional[str]:
    """Open a native folder chooser and return the selected path."""
    system_name = platform.system().lower()
    initial_dir_resolved = initial_dir.expanduser().resolve()

    if system_name == "darwin":
        safe_path = str(initial_dir_resolved).replace("\\", "\\\\").replace('"', '\\"')
        script = (
            'POSIX path of (choose folder with prompt "Select output folder for study state copy" '
            f'default location POSIX file "{safe_path}")'
        )
        result = subprocess.run(
            ["osascript", "-e", script],
            check=False,
            capture_output=True,
            text=True,
        )
        if result.returncode != 0:
            return None
        selected = result.stdout.strip()
        return selected or None

    if system_name == "windows":
        safe_path = str(initial_dir_resolved).replace("\\", "\\\\").replace('"', '\\"')
        ps_script = (
            "[System.Reflection.Assembly]::LoadWithPartialName('System.Windows.Forms') | Out-Null; "
            "$dialog = New-Object System.Windows.Forms.FolderBrowserDialog; "
            f'$dialog.SelectedPath = "{safe_path}"; '
            "if ($dialog.ShowDialog() -eq [System.Windows.Forms.DialogResult]::OK) "
            "{ Write-Output $dialog.SelectedPath }"
        )
        result = subprocess.run(
            ["powershell", "-NoProfile", "-Command", ps_script],
            check=False,
            capture_output=True,
            text=True,
        )
        if result.returncode != 0:
            return None
        selected = result.stdout.strip()
        return selected or None

    if shutil.which("zenity"):
        filename_arg = str(initial_dir_resolved) + "/"
        result = subprocess.run(
            [
                "zenity",
                "--file-selection",
                "--directory",
                "--title=Select output folder for study state copy",
                f"--filename={filename_arg}",
            ],
            check=False,
            capture_output=True,
            text=True,
        )
        if result.returncode != 0:
            return None
        selected = result.stdout.strip()
        return selected or None

    return None


def _exact_mapping_id(value):
    if isinstance(value, (bool, np.bool_)) or not isinstance(value, (str, int, np.integer)):
        raise ValueError("New Concept ID must be an exact integer string, without decimals or scientific notation.")
    text = str(value).strip()
    if not re.fullmatch(r"[+-]?[0-9]+", text):
        raise ValueError("New Concept ID must be an exact integer string, without decimals or scientific notation.")
    return str(int(text))


def _mapping_family(row):
    cid = _exact_mapping_id(normalize_concept_id(row.get("CONCEPT_ID", row.get("_concept_id"))))
    heritage = row.get("HERITAGE")
    if not isinstance(heritage, str) or not heritage.strip():
        raise ValueError("Every selected concept needs its clinical domain.")
    level = row.get("ABSTRACTION_LEVEL", -1)
    if isinstance(level, (bool, np.bool_)):
        raise ValueError("Every selected concept needs a whole abstraction level.")
    try:
        number = float(level)
        if not np.isfinite(number) or not number.is_integer():
            raise ValueError()
    except (TypeError, ValueError, OverflowError):
        raise ValueError("Every selected concept needs a whole abstraction level.") from None
    return cid, heritage.strip(), int(number)


def _manual_mapping_rows(selected_rows, dashboard_rows, new_id, new_name, new_heritage, study):
    if not isinstance(dashboard_rows, list) or not dashboard_rows:
        raise ValueError("Study data are still loading; wait before applying a mapping.")
    if any(row.get("_study_key") != study for row in dashboard_rows):
        raise ValueError("Study data changed. Reopen Mappings after the new view has loaded.")
    trusted = {_mapping_family(row): row for row in dashboard_rows if not _is_ordinal(row)}
    selected = {}
    for row in _selected_map_rows(selected_rows):
        if row.get("_study_key") != study:
            raise ValueError("The selected mapping rows belong to an older study view.")
        key = _mapping_family(row)
        if key not in trusted:
            raise ValueError("A selected concept is no longer available. Reload the mapping candidates.")
        selected[key] = trusted[key]
    if len(selected) < 2:
        raise ValueError("Select at least two distinct concepts to merge.")
    scopes = {(key[1], key[2]) for key in selected}
    if len(scopes) != 1:
        raise ValueError("Select concepts from the same clinical domain and abstraction level.")
    heritage, level = next(iter(scopes))
    if new_heritage != heritage:
        raise ValueError("The merged concept must keep the selected clinical domain.")
    destination = _exact_mapping_id(new_id)
    if not isinstance(new_name, str) or not new_name.strip():
        raise ValueError("New Concept Name is required.")
    return [dict(CONCEPT_ID=key[0], NEW_CONCEPT_ID=destination,
                 NEW_CONCEPT_NAME=new_name.strip(), HERITAGE=heritage,
                 NEW_HERITAGE=heritage, ABSTRACTION_LEVEL=level) for key in selected]


def _suggestion_mapping_rows(suggestions, dashboard_rows, study):
    selected = _selected_map_rows(suggestions)
    if not selected:
        raise ValueError("Select at least one suggestion to merge.")
    families = {}
    for row in dashboard_rows or []:
        if not _is_ordinal(row):
            families.setdefault(_mapping_family(row)[0], []).append(row)
    batch = {}
    for suggestion in selected:
        if suggestion.get("_study_key") != study:
            raise ValueError("These suggestions belong to an older study view. Update suggestions again.")
        sources = _parse_source_concept_ids(suggestion.get("SOURCE_CONCEPT_IDS"))
        rows = []
        for source in sources:
            matches = families.get(_exact_mapping_id(source), [])
            if len(matches) != 1:
                raise ValueError("A suggestion source is missing or ambiguous across domains or levels. Use scoped manual selection.")
            rows.append(dict(matches[0], _map=True))
        mapped = _manual_mapping_rows(rows, dashboard_rows, suggestion.get("NEW_CONCEPT_ID"),
            suggestion.get("NEW_CONCEPT_NAME"), suggestion.get("HERITAGE"), study)
        for row in mapped:
            key = row["CONCEPT_ID"], row["HERITAGE"], row["ABSTRACTION_LEVEL"]
            if key in batch and batch[key] != row:
                raise ValueError("Selected suggestions overlap with different destinations. Apply them in separate steps.")
            batch[key] = row
    return list(batch.values())


def _patient_mapping_capability(data_dir, study, session_id, data_mode="patient"):
    if data_mode != "patient":
        return dict(available=False, reason="Summary studies are read-only; patient records are required for mapping.")
    if not study or not session_id:
        return dict(available=False, reason="Select a patient study and wait for the session to load.")
    try:
        from data.study_drafts import capability_patient_study
        return capability_patient_study(data_dir, study, session_id)
    except Exception as exc:
        return dict(available=False, reason=f"R mapping backend unavailable: {exc}. {_MAPPING_READ_ONLY}")


def _mapping_result_matches(result, study, session_id):
    if not isinstance(result, dict) or result.get("session_id") != session_id:
        return False
    if result.get("selected_study", result.get("source_study")) == study:
        return True
    alias = result.get("draft_alias")
    return bool(alias and study and (study == alias or study.startswith(alias + "/")))


def _mapping_action_js(action, grid_id=None, fields=()):
    # Capture edited checkbox values when the action is clicked, before emitting
    # its causal request. A separate mirror callback would race the action.
    return """
function(clicks, study, session, mode, pending, ...values) {
    const unchanged = window.dash_clientside.no_update;
    if (!clicks) return [unchanged, unchanged];
    const local = window.__cohortcontrast_mapping_pending;
    if ((pending && pending.pending && pending.session_id === session) ||
        (local && local.pending && local.session_id === session)) return [unchanged, unchanged];
    const request = {action: ACTION, study: study, session_id: session, mode: mode,
        request_id: Date.now().toString(36) + '-' + Math.random().toString(36).slice(2)};
    const state = {action: ACTION, study: study, session_id: session,
        request_id: request.request_id, pending: ACTION !== 'open'};
    // Claim before reading the grid, so a second click cannot enqueue more R work.
    if (ACTION !== 'open') window.__cohortcontrast_mapping_pending = state;
    FIELDS.forEach((name, index) => { request[name] = values[index]; });
    try {
        if (GRID) {
            const api = window.dash_ag_grid.getApi(GRID);
            if (api.stopEditing) api.stopEditing();
            request.rows = [];
            api.forEachNode(node => { if (node.data) request.rows.push({...node.data}); });
        }
    } catch (error) { request.error = 'Could not read the current mapping selection: ' + String(error); }
    return [request, state];
}
""".replace("ACTION", json.dumps(action)).replace("FIELDS", json.dumps(list(fields))).replace("GRID", json.dumps(grid_id))


def _mapping_state_js():
    return """
function(result, session, state) {
    const unchanged = window.dash_clientside.no_update;
    if (!state || !state.pending) return unchanged;
    if (session && state.session_id !== session) {
        const local = window.__cohortcontrast_mapping_pending;
        if (local && local.request_id === state.request_id) window.__cohortcontrast_mapping_pending = null;
        return unchanged;
    }
    if (!result || result.action === 'open' || result.session_id !== session ||
        result.request_id !== state.request_id) return unchanged;
    const local = window.__cohortcontrast_mapping_pending;
    if (local && local.request_id === state.request_id) window.__cohortcontrast_mapping_pending = null;
    return {...state, pending: false, status: result.status};
}
"""


def _mapping_progress_text_js():
    return """function(p) {
 const labels={bootstrap:'Starting R',load_study:'Loading complete study',select_view:'Selecting view',
 validate_mapping:'Validating mapping',apply_mapping:'Applying mapping',validate_membership:'Checking membership',
 save_study:'Saving complete study',reload_study:'Reloading saved study',validate_roundtrip:'Checking saved study',
 publish_study:'Publishing study',complete:'Finishing'};
 const seconds=n=>Math.max(0,Math.floor(Number(n)||0));
 let text=(p.status==='cancelling'?'Cancelling operation':labels[p.stage]||'Preparing operation')+
 ' · '+seconds(p.elapsed_seconds)+' s elapsed · stage '+seconds(p.stage_elapsed_seconds)+' s';
 if(p.deadline_seconds===null)text+=' · No deadline';
 else if(Number.isFinite(p.deadline_seconds))text+=' · Limit '+seconds(p.deadline_seconds)+' s';
 if(['comparisons','occurrence_views'].includes(p.unit)&&Number.isInteger(p.completed)&&Number.isInteger(p.total)&&
 p.completed>=0&&p.completed<=p.total&&p.total<=10000)text+=' · '+(p.unit==='comparisons'?'Comparisons':'Occurrence views')+' '+p.completed+'/'+p.total;
 if(p.heartbeat_age_seconds>10)text+=' · Waiting for next update';
 if(typeof p.diagnostic_id==='string'&&/^[0-9a-f]{32}$/.test(p.diagnostic_id))text+=' · Diagnostic '+p.diagnostic_id;
 return text;
}"""


def _mapping_progress_ui_js():
    return """function(progress,state,session) {
 const pending=state&&state.pending&&state.session_id===session;
 const matches=progress&&progress.session_id===session&&(!pending||progress.request_id===state.request_id);
 const active=matches&&['running','cancelling'].includes(progress.status);
 if(!active&&!pending)return ['',{display:'none'},true];
 let text=active?(__TEXT__)(progress):'Preparing operation…';
 const selected=progress&&progress.selected_job;
 if(active&&selected&&selected.session_id===session&&selected.request_id!==progress.request_id){
  text+=' · Current study: '+(selected.status==='complete'?
   (selected.result?.status==='success'?'complete':'stopped'):(__TEXT__)(selected));
 }
 return [text,{display:'block',padding:'10px 20px',backgroundColor:'#edf4fa',color:'#35506b'},
 !active||progress.status==='cancelling'];
}""".replace("__TEXT__", _mapping_progress_text_js())


def _mapping_progress_result_js():
    return """function(progress,state,result,session) {
 const nu=window.dash_clientside.no_update;
 if(!progress||progress.session_id!==session)return [nu,nu];
 const own=state&&state.session_id===session;
 if(own&&state.request_id&&state.request_id!==progress.request_id)return [nu,nu];
 if(['running','cancelling'].includes(progress.status)){
  if(own&&state.pending)return [nu,nu];
  const restored={pending:true,request_id:progress.request_id,session_id:session,
   study:progress.selected_study,action:progress.kind};
  window.__cohortcontrast_mapping_pending=restored;
  return [nu,restored];
 }
 if(progress.status==='complete'&&progress.result&&(!result||result.request_id!==progress.request_id))return [progress.result,nu];
 return [nu,nu];
}"""


def _mapping_feedback_js():
    return """
function(state, capability, result, study, session, mode, tab, progress) {
    const root = value => typeof value === 'string' ? value.split('/')[0] : '';
    const progressRoots = progress ? [progress.source_study, progress.view_root, progress.selected_study,
        progress.result?.draft_alias].map(root).filter(Boolean) : [];
    const contextual = Boolean(progress&&progress.status==='complete'&&progress.session_id===session&&
        progress.result&&state&&state.session_id===session&&!state.pending&&
        !progressRoots.includes(root(state.study))&&progressRoots.includes(root(study)));
    if(contextual)result=progress.result;
    const busy = Boolean(state && state.pending && state.session_id === session);
    const current = Boolean(capability && capability.study === study &&
        capability.session_id === session && capability.mode === mode);
    const enabled = current && capability.available && mode === 'patient';
    const canSave = enabled && capability.can_save !== false;
    const preview = Boolean(study && session && mode === 'patient');
    const disabled = busy ? Array(11).fill(true) : [!enabled, !enabled, !enabled,
        !enabled, !canSave, true, !preview, !preview, !enabled, !enabled, !canSave];
    let style = {fontSize:'13px', marginBottom:'10px', color:'#4a4a4a'};
    let actionMessage = '', saveMessage = '', hierarchyMessage = '', correlationMessage = '';
    if (busy) {
        let message = state.action === 'save' ? 'Saving study copy… Please wait.' : 'Merging concepts… Please wait.';
        if(progress&&progress.session_id===session&&progress.request_id===state.request_id&&
           ['running','cancelling'].includes(progress.status))message+=' '+(__TEXT__)(progress);
        style = {...style, color:'#35506b'};
        actionMessage = saveMessage = hierarchyMessage = correlationMessage = message;
    } else {
        const alias = result && result.draft_alias;
        const errorRoots = result && result.status === 'error' ?
            [result.view_root, result.selected_study, result.source_study, alias].map(root).filter(Boolean) : [];
        const sameErrorStudy = Boolean(study && errorRoots.includes(root(study)));
        const latest = contextual || !state || state.session_id !== session || !state.request_id ||
            (result && result.request_id === state.request_id);
        const matches = latest && result && result.session_id === session &&
            ((result.selected_study || result.source_study) === study ||
             (alias && study && (study === alias || study.startsWith(alias + '/'))) || sameErrorStudy);
        if (matches) {
            const success = ['success','complete','saved'].includes(result.status);
            style = {...style, color:result.status === 'info' ? '#35506b' : success ? '#24713b' : '#a52828'};
            const message = result.message || (result.kind === 'save' ? 'Study copy saved.' : 'Private draft updated.');
            if (result.kind === 'save') saveMessage = message;
            else {
                actionMessage = message;
                if (result.action === 'hierarchy') hierarchyMessage = message;
                if (result.action === 'correlation') correlationMessage = message;
            }
        }
    }
    return [...disabled, actionMessage, style, saveMessage, {...style, marginBottom:'8px'},
        hierarchyMessage, correlationMessage];
}
""".replace("__TEXT__", _mapping_progress_text_js())


def _mapping_form_js():
    return """
function(result, study, session, state) {
    const unchanged = Array(4).fill(window.dash_clientside.no_update);
    if (!result || result.action !== 'open' || result.selected_study !== study ||
        result.session_id !== session || !Array.isArray(result.form) || result.form.length !== 4)
        return unchanged;
    if (state && state.session_id === session && state.request_id !== result.request_id) return unchanged;
    return result.form;
}
"""


def register_mappings_callbacks(
    app, *, logger_obj, data_dir: Path, cache_store,
    loaded_parquet_data_store: Dict[str, Dict[str, pd.DataFrame]],
) -> None:
    """Edit canonical patient studies through the private, session-owned R registry."""
    logger = logger_obj
    DATA_DIR = data_dir
    cache = cache_store
    loaded_parquet_data = loaded_parquet_data_store

    @app.callback(Output("mapping-progress-store", "data"),
        Input("mapping-progress-interval", "n_intervals"),
        [State("mapping-operation-state-store", "data"), State("selected-study-store", "data"), State("session-id-store", "data")])
    def poll_mapping_progress(tick, state, selected_study, session_id):
        if not session_id or not selected_study:
            return None
        pending = isinstance(state, dict) and state.get("pending") and state.get("session_id") == session_id
        scope = state.get("study") if pending else selected_study
        request = state.get("request_id") if pending else None
        try:
            from data.study_drafts import patient_study_progress
            value = patient_study_progress(DATA_DIR, scope, session_id, request)
            if pending and value:
                selected = patient_study_progress(DATA_DIR, selected_study, session_id)
                if selected and selected["request_id"] != value["request_id"]:
                    value["selected_job"] = selected
            return value
        except ValueError:
            return None

    @app.callback(Output("mapping-progress-store", "data", allow_duplicate=True),
        Input("mapping-cancel-job-btn", "n_clicks"),
        [State("mapping-progress-store", "data"), State("session-id-store", "data")], prevent_initial_call=True)
    def cancel_mapping_job(clicks, progress, session_id):
        if not clicks or not isinstance(progress, dict) or progress.get("session_id") != session_id:
            return no_update
        from data.study_drafts import cancel_patient_study, patient_study_progress
        if cancel_patient_study(DATA_DIR, progress.get("selected_study"), session_id, progress.get("request_id")):
            return patient_study_progress(DATA_DIR, progress.get("selected_study"), session_id, progress.get("request_id"))
        return no_update

    app.clientside_callback(_mapping_progress_ui_js(),
        [Output("mapping-progress-text", "children"), Output("mapping-progress-panel", "style"),
         Output("mapping-cancel-job-btn", "disabled")],
        [Input("mapping-progress-store", "data"), Input("mapping-operation-state-store", "data"), Input("session-id-store", "data")])
    app.clientside_callback(_mapping_progress_result_js(),
        [Output("mapping-operation-result-store", "data", allow_duplicate=True),
         Output("mapping-operation-state-store", "data", allow_duplicate=True)],
        [Input("mapping-progress-store", "data")],
        [State("mapping-operation-state-store", "data"), State("mapping-operation-result-store", "data"),
         State("session-id-store", "data")], prevent_initial_call=True)

    app.clientside_callback(_mapping_state_js(),
        Output("mapping-operation-state-store", "data", allow_duplicate=True),
        [Input("mapping-operation-result-store", "data"), Input("session-id-store", "data")],
        State("mapping-operation-state-store", "data"), prevent_initial_call=True)
    app.clientside_callback(_mapping_feedback_js(),
        [Output(component, "disabled") for component in (
            "open-merge-mapping-btn", "execute-merge-mapping-btn", "execute-hierarchy-suggestions-btn",
            "execute-correlation-suggestions-btn", "save-study-state-btn", "browse-save-study-path-btn",
            "refresh-hierarchy-suggestions-btn", "refresh-correlation-suggestions-btn",
            "merge-new-concept-id", "merge-new-concept-name", "save-study-path-input")]
        + [Output("mappings-action-status", "children"), Output("mappings-action-status", "style"),
           Output("mappings-save-state-status", "children"), Output("mappings-save-state-status", "style"),
           Output("hierarchy-suggestion-status", "children"), Output("correlation-suggestion-status", "children")],
        [Input("mapping-operation-state-store", "data"), Input("mapping-capability-store", "data"),
         Input("mapping-operation-result-store", "data"), Input("selected-study-store", "data"),
         Input("session-id-store", "data"), Input("data-mode-store", "data"), Input("main-tabs", "value"),
         Input("mapping-progress-store", "data")],
        prevent_initial_call=False)
    app.clientside_callback(_mapping_form_js(),
        [Output("mappings-merge-form", "style"), Output("merge-new-concept-id", "value"),
         Output("merge-new-concept-name", "value"), Output("merge-new-heritage", "value")],
        [Input("mapping-operation-result-store", "data"), Input("selected-study-store", "data"),
         Input("session-id-store", "data"), Input("mapping-operation-state-store", "data")],
        prevent_initial_call=False)

    action_specs = [
        ("open", "open-merge-mapping-btn", "mappings-candidate-table", ()),
        ("merge", "execute-merge-mapping-btn", "mappings-candidate-table",
            (("new_id", "merge-new-concept-id"), ("new_name", "merge-new-concept-name"), ("heritage", "merge-new-heritage"))),
        ("hierarchy", "execute-hierarchy-suggestions-btn", "hierarchy-suggestion-table", ()),
        ("correlation", "execute-correlation-suggestions-btn", "correlation-suggestion-table", ()),
        ("save", "save-study-state-btn", None, (("output_path", "save-study-path-input"),)),
    ]
    for action, button, grid, fields in action_specs:
        app.clientside_callback(_mapping_action_js(action, grid, [name for name, _ in fields]),
            [Output("mapping-action-request-store", "data", allow_duplicate=True),
             Output("mapping-operation-state-store", "data", allow_duplicate=True)],
            Input(button, "n_clicks"),
            [State("selected-study-store", "data"), State("session-id-store", "data"),
             State("data-mode-store", "data"), State("mapping-operation-state-store", "data")]
             + [State(component, "value") for _, component in fields],
            prevent_initial_call=True)

    @app.callback(Output("save-study-path-input", "value"), Input("browse-save-study-path-btn", "n_clicks"),
        [State("selected-study-store", "data"), State("save-study-path-input", "value")], prevent_initial_call=True)
    def browse_save_study_path(n_clicks, selected_study, current_value):
        # Text paths keep server/headless operation free of native dialogs.
        return no_update

    @app.callback(Output("mapping-capability-store", "data"),
        [Input("selected-study-store", "data"), Input("data-mode-store", "data"),
         Input("session-id-store", "data"), Input("mapping-operation-result-store", "data")],
        prevent_initial_call=False)
    def refresh_mapping_capability(selected_study, data_mode, session_id=None, operation=None):
        capability = _patient_mapping_capability(DATA_DIR, selected_study, session_id, data_mode)
        return dict(study=selected_study, session_id=session_id, mode=data_mode,
            available=bool(capability.get("available")), can_save=bool(capability.get("can_save", True)))

    @app.callback(
        [Output("mappings-candidate-table", "rowData"), Output("merge-new-heritage", "options"),
         Output("mappings-history-table", "rowData"), Output("mappings-history-count", "children"),
         Output("mappings-candidate-section", "style"), Output("mappings-summary-note", "style"),
         Output("mappings-summary-note", "children")],
        [Input("selected-study-store", "data"), Input("dashboard-data-store", "data"),
         Input("data-mode-store", "data"), Input("session-id-store", "data"),
         Input("mapping-operation-result-store", "data")], prevent_initial_call=False)
    def refresh_mappings_tab(selected_study, dashboard_data, data_mode, session_id=None, operation=None):
        patient = data_mode == "patient"
        capability = _patient_mapping_capability(DATA_DIR, selected_study, session_id, data_mode)
        enabled = bool(capability.get("available"))
        candidates = _build_candidate_rows(dashboard_data if patient else [])
        history_rows = []
        if selected_study:
            parquet_data = loaded_parquet_data.get(selected_study)
            if parquet_data is None:
                parquet_data = get_or_load_parquet_data(selected_study, DATA_DIR, cache)
                if parquet_data is not None:
                    loaded_parquet_data[selected_study] = parquet_data
            if parquet_data is not None:
                history = parquet_data.get("complementaryMappingTable", pd.DataFrame())
                if isinstance(history, pd.DataFrame) and not history.empty:
                    history_rows = convert_list_columns_to_strings(history.copy()).to_dict("records")
        note = _MAPPING_EDITABLE if enabled else str(capability.get("reason") or _MAPPING_READ_ONLY)
        if enabled and (capability.get("is_draft") or capability.get("draft_alias")):
            note = ("Private draft saved as a new study copy. " if capability.get("saved") else "Unsaved private draft. ") + note
        try:
            if callback_context.triggered_id == "mapping-operation-result-store":
                candidates = no_update  # A failed operation must not clear checkbox edits.
        except Exception:
            pass
        return (candidates, _build_heritage_options(dashboard_data if patient else []), history_rows,
            f"Showing {len(history_rows)} mapping entries", {"display": "block" if patient else "none"},
            {"display": "block"}, note)


    @app.callback(
        [Output("hierarchy-suggestion-table", "rowData"),
         Output("hierarchy-suggestion-note", "children")],
        [Input("selected-study-store", "data"),
         Input("data-mode-store", "data"),
         Input("dashboard-data-store", "data"),
         Input("refresh-hierarchy-suggestions-btn", "n_clicks")],
        [State("hierarchy-min-depth-input", "value"),
         State("hierarchy-only-minors-checkbox", "value")],
        prevent_initial_call=False,
    )
    def refresh_hierarchy_suggestions(
        selected_study: Optional[str],
        data_mode: Optional[str],
        dashboard_data: Optional[List[Dict]],
        refresh_clicks: Optional[int],
        min_depth_value,
        hierarchy_flags: Optional[List[str]],
    ):
        ctx = callback_context
        trigger = getattr(ctx, "triggered_id", None)
        if trigger is None and ctx.triggered:
            trigger = str(ctx.triggered[0].get("prop_id", "")).split(".")[0]

        if data_mode != "patient":
            return [], "Hierarchy suggestions are available only in patient-level mode."
        if not selected_study:
            return [], "Select a study to generate hierarchy suggestions."
        if trigger != "refresh-hierarchy-suggestions-btn":
            return [], "Set hierarchy parameters, then click 'Update Hierarchy Suggestions'."
        if not refresh_clicks:
            return [], "Set hierarchy parameters, then click 'Update Hierarchy Suggestions'."

        parquet_data = loaded_parquet_data.get(selected_study)
        if parquet_data is None:
            parquet_data = get_or_load_parquet_data(selected_study, DATA_DIR, cache)
            if parquet_data is not None:
                loaded_parquet_data[selected_study] = parquet_data
        if parquet_data is None:
            return [], "Unable to load study data."

        scope_message = _preview_scope_message(dashboard_data, parquet_data)
        if scope_message:
            return [], scope_message

        concept_ancestor_df = _load_concept_ancestor_table(parquet_data, selected_study, DATA_DIR)
        if concept_ancestor_df.empty:
            return [], "No hierarchy source file found (concepts_concept_ancestor.parquet)."

        min_depth = int(max(1, _to_float(min_depth_value, default=1)))
        allow_only_minors = isinstance(hierarchy_flags, list) and ("only_minors" in hierarchy_flags)

        suggestions = _build_hierarchy_suggestions(
            dashboard_data=dashboard_data,
            concept_ancestor_df=concept_ancestor_df,
            min_depth=min_depth,
            allow_only_minors=allow_only_minors,
        )
        note = f"Showing {len(suggestions)} hierarchy suggestion(s) (min depth: {min_depth}, only minors: {allow_only_minors})."
        return [dict(row, _study_key=selected_study) for row in suggestions], note

    @app.callback(
        [Output("correlation-suggestion-table", "rowData"),
         Output("correlation-suggestion-note", "children")],
        [Input("selected-study-store", "data"),
         Input("data-mode-store", "data"),
         Input("dashboard-data-store", "data"),
         Input("refresh-correlation-suggestions-btn", "n_clicks")],
        [State("correlation-min-input", "value"),
         State("correlation-max-days-input", "value"),
         State("correlation-heritage-drift-checkbox", "value")],
        prevent_initial_call=False,
    )
    def refresh_correlation_suggestions(
        selected_study: Optional[str],
        data_mode: Optional[str],
        dashboard_data: Optional[List[Dict]],
        refresh_clicks: Optional[int],
        min_corr_value,
        max_days_value,
        correlation_flags: Optional[List[str]],
    ):
        ctx = callback_context
        trigger = getattr(ctx, "triggered_id", None)
        if trigger is None and ctx.triggered:
            trigger = str(ctx.triggered[0].get("prop_id", "")).split(".")[0]

        if data_mode != "patient":
            return [], "Correlation suggestions are available only in patient-level mode."
        if not selected_study:
            return [], "Select a study to generate correlation suggestions."
        if trigger != "refresh-correlation-suggestions-btn":
            return [], "Set correlation parameters, then click 'Update Correlation Suggestions'."
        if not refresh_clicks:
            return [], "Set correlation parameters, then click 'Update Correlation Suggestions'."

        parquet_data = loaded_parquet_data.get(selected_study)
        if parquet_data is None:
            parquet_data = get_or_load_parquet_data(selected_study, DATA_DIR, cache)
            if parquet_data is not None:
                loaded_parquet_data[selected_study] = parquet_data
        if parquet_data is None:
            return [], "Unable to load study data."

        scope_message = _preview_scope_message(dashboard_data, parquet_data)
        if scope_message:
            return [], scope_message

        min_corr = max(0.0, min(1.0, _to_float(min_corr_value, default=0.7)))
        max_days = max(0.0, _to_float(max_days_value, default=1.0))
        allow_drift = isinstance(correlation_flags, list) and ("allow_drift" in correlation_flags)

        suggestions = _build_correlation_suggestions(
            parquet_data=parquet_data,
            dashboard_data=dashboard_data,
            min_correlation=min_corr,
            max_days_inbetween=max_days,
            heritage_drift_allowed=allow_drift,
        )
        note = f"Showing {len(suggestions)} correlation suggestion(s) (min corr: {min_corr:.2f}, max days: {max_days:.2f}, heritage drift: {allow_drift})."
        return [dict(row, _study_key=selected_study) for row in suggestions], note


    def open_merge_form(request, selected_study, data_mode, session_id, dashboard_data):
        if not isinstance(request, dict) or request.get("action") != "open":
            return no_update
        def form_result(status, message):
            return dict(status=status, kind="form", action="open", message=message,
                request_id=request.get("request_id"), selected_study=selected_study, session_id=session_id)
        try:
            capability = validate_request(request, selected_study, data_mode, session_id)
            if request.get("error"):
                raise ValueError(request["error"])
            rows = _selected_map_rows(request.get("rows"))
            name, heritage = _derive_primary_merge_defaults(rows)
            proposed = capability.get("suggested_concept_id")
            proposed = _exact_mapping_id(proposed) if proposed is not None else ""
            mapped = _manual_mapping_rows(rows, dashboard_data, proposed or "0", name or "Merged concept", heritage, selected_study)
            note = (f"Merge {len(mapped)} concepts in {heritage}, level {mapped[0]['ABSTRACTION_LEVEL']}. "
                    "This applies to all records, comparisons and occurrence analyses in a private draft.")
            result = form_result("info", note)
            result["form"] = [{"display": "block", "border": "1px solid #d9e2ec", "borderRadius": "8px",
                "padding": "12px", "backgroundColor": "#f8fbff", "marginBottom": "12px"},
                proposed, name, heritage]
            return result
        except Exception as exc:
            result = form_result("error", str(exc))
            result["form"] = [{"display": "none"}, "", "", None]
            return result

    def validate_request(request, selected_study, data_mode, session_id):
        if request.get("study") != selected_study or request.get("session_id") != session_id:
            raise ValueError("The study or session changed. Select concepts again in the current view.")
        capability = _patient_mapping_capability(DATA_DIR, selected_study, session_id, data_mode)
        if not capability.get("available"):
            raise ValueError(capability.get("reason") or _MAPPING_READ_ONLY)
        return capability

    @app.callback(Output("mapping-operation-result-store", "data", allow_duplicate=True),
        Input("mapping-action-request-store", "data"),
        [State("selected-study-store", "data"), State("data-mode-store", "data"),
         State("session-id-store", "data"), State("dashboard-data-store", "data"),
         State("clustering-results-store", "data")], prevent_initial_call=True)
    def execute_mapping_operation(request, selected_study, data_mode, session_id, dashboard_data,
                                  clustering_results=None):
        if not isinstance(request, dict) or request.get("action") not in {"open", "merge", "hierarchy", "correlation", "save"}:
            return no_update
        action = request["action"]
        if action == "open":
            return open_merge_form(request, selected_study, data_mode, session_id, dashboard_data)
        kind = "save" if action == "save" else "merge"
        try:
            capability = validate_request(request, selected_study, data_mode, session_id)
            if request.get("error"):
                raise ValueError(request["error"])
            if action == "save":
                if not capability.get("can_save", True):
                    raise ValueError("Saving study copies is disabled for this viewer.")
                output = request.get("output_path")
                if not isinstance(output, str) or not output.strip():
                    raise ValueError("Enter a new output folder path before saving the study copy.")
                from data.study_drafts import save_patient_study
                result = save_patient_study(DATA_DIR, selected_study, session_id, output.strip(), request_id=request.get("request_id"))
            else:
                if action == "merge":
                    rows = _manual_mapping_rows(request.get("rows"), dashboard_data,
                        request.get("new_id"), request.get("new_name"), request.get("heritage"), selected_study)
                else:
                    rows = _suggestion_mapping_rows(request.get("rows"), dashboard_data, selected_study)
                if (isinstance(clustering_results, dict)
                        and clustering_results.get("_study_key") == selected_study
                        and clustering_results.get("patient_assignments")):
                    from data.study_drafts import remember_patient_clustering
                    remember_patient_clustering(DATA_DIR, selected_study, session_id, clustering_results)
                from data.study_drafts import merge_patient_study
                result = merge_patient_study(DATA_DIR, selected_study, session_id, rows, request_id=request.get("request_id"))
            result = dict(result)
            client_request = request.get("request_id") or uuid.uuid4().hex
            if result.get("request_id") and result["request_id"] != client_request:
                result["backend_request_id"] = result["request_id"]
            result["request_id"] = client_request
            result.setdefault("session_id", session_id)
            result.setdefault("selected_study", selected_study)
            result.setdefault("kind", kind)
            result["action"] = action
            return result
        except Exception as exc:
            logger.warning("Patient mapping %s was rejected: %s", action, exc)
            return dict(status="error", kind=kind, action=action, message=str(exc),
                request_id=request.get("request_id") or uuid.uuid4().hex,
                selected_study=selected_study, source_study=(selected_study or "").split("/")[0],
                view_root=(selected_study or "").split("/")[0], session_id=session_id)
