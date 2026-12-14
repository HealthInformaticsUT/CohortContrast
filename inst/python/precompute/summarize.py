"""
Pre-computation module for generating summary data without patient-level information.

Optimized version with:
- Vectorized operations (no row-by-row iteration)
- Pre-computed shared data structures
- Comprehensive logging
- Support for concept_limit=None (use all concepts)
"""

import json
import copy
import logging
import math
import re
import time
from pathlib import Path
from typing import Dict, List, Optional, Tuple
import warnings

import numpy as np
import pandas as pd
from scipy import stats

from clustering.clustering import build_patient_feature_matrix, cluster_patient_features
from data.time_origin import has_time_origin, read_time_origin, read_time_origin_files

from precompute.generator_tables import (
    compute_occurrence_counts, compute_patient_burden_values, compute_patient_burden,
)
from precompute.pair_timing import compute_pairwise_timing
from precompute.first_occurrence import compute_first_occurrence_summaries

logger = logging.getLogger(__name__)

PARQUET_ENGINE = 'pyarrow'
DEFAULT_MIN_CELL_COUNT = 0
DEFAULT_CLUSTER_FEATURE_MATRIX_CELL_THRESHOLD = 50000000
FEATURES_PER_CLUSTER_CONCEPT = 3
DEFAULT_PAIRWISE_OVERLAP_MAX_CONCEPTS = 500
_DEFAULT_OVERLAP_LIMIT = object()
NORMAL_95_Z = float(stats.norm.ppf(.975))


def validate_overlap_options(overlap_concept_limit=500, overlap_occurrences=None):
    """Normalize coverage settings without creating or changing any output."""
    def whole(value, name):
        if isinstance(value, (bool, np.bool_)):
            raise ValueError(f"{name} must contain whole numbers, not booleans.")
        if isinstance(value, (int, np.integer)):
            return int(value)
        if isinstance(value, (float, np.floating)) and np.isfinite(value) and float(value).is_integer():
            return int(value)
        raise ValueError(f"{name} must contain finite whole numbers.")
    limit = overlap_concept_limit
    if limit is not None:
        limit = whole(limit, "overlap_concept_limit")
        if limit < 1:
            raise ValueError("overlap_concept_limit must be positive, or None for unlimited coverage.")
    ranks = overlap_occurrences
    if ranks is not None:
        if isinstance(ranks, (int, float, np.integer, np.floating, bool, np.bool_)):
            ranks = [ranks]
        if not isinstance(ranks, (list, tuple, np.ndarray)) or isinstance(ranks, np.ndarray) and ranks.ndim != 1:
            raise ValueError("overlap_occurrences must be None or a sequence of whole ranks from 1 to 10.")
        ranks = sorted(set(whole(value, "overlap_occurrences") for value in ranks))
        if any(value < 1 or value > 10 for value in ranks):
            raise ValueError("overlap_occurrences ranks must be from 1 to 10.")
    return limit, ranks


def select_overlap_rows(concept_patients, main_occurrence, limit, ranks):
    """Choose pairs only; every available row still receives its diagonal."""
    from data.occurrences import occurrence_number
    main = occurrence_number(main_occurrence)
    identities = list(concept_patients)
    is_main = lambda cid: not isinstance(cid, tuple) or cid[1] == main
    available = sorted({cid[1] for cid in identities if isinstance(cid, tuple) and cid[1] is not None})
    if main is not None:
        required = [cid for cid in identities if is_main(cid)]
    elif ranks is None:
        required = identities
    else:
        required = [cid for cid in identities if is_main(cid) or cid[1] in ranks]
    selected = required
    truncated = limit is not None and len(required) > limit
    if ranks is not None and truncated:
        mains = sum(is_main(cid) for cid in required)
        raise ValueError(
            f"Requested Overlap coverage needs {len(required)} concept rows ({mains} main and "
            f"{len(required)-mains} selected occurrence rows), but overlap_concept_limit={limit}. "
            "Increase overlapConceptLimit (overlap_concept_limit), use Inf in R / None in Python, "
            "or narrow overlapOccurrences (overlap_occurrences). Existing summaries were not replaced."
        )
    if truncated:
        selected = sorted(required, key=lambda cid: (not is_main(cid), -len(concept_patients[cid])))[:limit]
        logger.warning("Pairwise overlap is bounded from %s to %s concept rows; all diagonals remain available.",
                       len(required), limit)
    effective = sorted({cid[1] for cid in selected if isinstance(cid, tuple) and cid[1] is not None})
    coverage = dict(version=1, concept_rows=len(identities), pairwise_concept_rows=len(selected),
        limit=limit, complete=len(selected)==len(identities), selection="auto" if ranks is None else "explicit",
        requested_occurrences=ranks, effective_occurrences=effective, requested_complete=not truncated,
        truncated=truncated, excluded_by_selection=len(identities)-len(required),
        main_rows=sum(is_main(cid) for cid in identities), required_count=len(required),
        available_occurrences=available, unavailable_occurrences=[] if ranks is None else sorted(set(ranks)-set(available)),
        uncomputed_pairs=len(identities)*(len(identities)-1)//2-len(selected)*(len(selected)-1)//2)
    return selected, coverage


def setup_logging(verbose: bool = True) -> None:
    """Configure logging for the precompute module."""
    level = logging.INFO if verbose else logging.WARNING
    logging.basicConfig(
        level=level,
        format='%(asctime)s [%(levelname)s] %(message)s',
        datefmt='%H:%M:%S'
    )


class Timer:
    """Context manager for timing code blocks."""
    def __init__(self, description: str):
        self.description = description
        self.start_time = None
        self.elapsed = 0
    
    def __enter__(self):
        self.start_time = time.time()
        logger.info(f"Starting: {self.description}")
        return self
    
    def __exit__(self, *args):
        self.elapsed = time.time() - self.start_time
        logger.info(f"Completed: {self.description} ({self.elapsed:.2f}s)")


def apply_small_cell_suppression(count: int, min_cell_count: int = DEFAULT_MIN_CELL_COUNT) -> int:
    """Apply small cell suppression rule for privacy protection."""
    if min_cell_count <= 1:
        return count
    if count <= 0:
        return 0
    elif count < min_cell_count:
        return min_cell_count
    else:
        return count


def apply_suppression_to_series(series: pd.Series, min_cell_count: int) -> pd.Series:
    """Vectorized small cell suppression for a pandas Series."""
    if min_cell_count <= 1:
        return series
    result = series.copy()
    mask = (result > 0) & (result < min_cell_count)
    result.loc[mask] = min_cell_count
    return result


def deserialize_json_column_vectorized(series: pd.Series) -> pd.Series:
    """Vectorized deserialization of JSON string column to numpy arrays."""
    if series.empty:
        return series
    
    sample = series.dropna().head(5)
    if sample.empty:
        return series
    
    first_val = sample.iloc[0]
    if not isinstance(first_val, str) or not first_val.startswith('['):
        return series
    
    logger.debug(f"Deserializing JSON column with {len(series)} values")
    
    def parse_json_fast(val):
        if pd.isna(val) or val is None:
            return np.array([], dtype=float)
        if isinstance(val, str):
            if len(val) == 0 or val == '[]':
                return np.array([], dtype=float)
            try:
                return np.array(json.loads(val), dtype=float)
            except (json.JSONDecodeError, TypeError, ValueError):
                return np.array([], dtype=float)
        if isinstance(val, (list, np.ndarray)):
            return np.array(val, dtype=float)
        return np.array([val], dtype=float) if not pd.isna(val) else np.array([], dtype=float)
    
    return series.map(parse_json_fast)


def deserialize_json_columns(df: pd.DataFrame, columns: List[str] = None) -> pd.DataFrame:
    """Deserialize JSON string columns back to Python lists/arrays."""
    if df.empty:
        return df
    
    JSON_LIST_COLUMNS = ['TIME_TO_EVENT']
    if columns is None:
        columns = JSON_LIST_COLUMNS
    
    df = df.copy()
    for col in columns:
        if col in df.columns:
            df[col] = deserialize_json_column_vectorized(df[col])
            logger.debug(f"Deserialized column: {col}")
    
    return df


class PreprocessedData:
    """Container for pre-computed data structures used across multiple functions."""
    
    def __init__(self, df_target, df_exploded, person_with_ages, total_target_patients, concept_name_lookup, feature_lookup, total_control_patients=0):
        self.df_target = df_target
        self.df_exploded = df_exploded
        self.person_with_ages = person_with_ages
        self.total_target_patients = total_target_patients
        self.concept_name_lookup = concept_name_lookup
        self.feature_lookup = feature_lookup
        self.total_control_patients = total_control_patients


def stamp_time_origin(table, preprocessed):
    """Record display coordinates without translating already shifted values."""
    if isinstance(table, pd.DataFrame) and getattr(preprocessed, "time_origin_recorded", False):
        table.attrs["time_origin_days"] = preprocessed.time_origin_days
    return table


def preprocess_data(data_patients, data_features, data_person, data_initial,
                    preserve_target_population=False) -> PreprocessedData:
    """Pre-compute shared structures, optionally retaining featureless target members."""
    if not isinstance(preserve_target_population, bool):
        raise TypeError("preserve_target_population must be True or False.")
    with Timer("Pre-processing data"):
        logger.info("Filtering target cohort...")
        df_target = data_patients[data_patients["COHORT_DEFINITION_ID"] == "target"].copy()
        total_target_patients = df_target["PERSON_ID"].nunique()
        logger.info(f"Target cohort: {total_target_patients:,} patients, {len(df_target):,} rows")
        
        logger.info("Exploding TIME_TO_EVENT arrays...")
        df_exploded = df_target.explode("TIME_TO_EVENT")
        df_exploded["TIME_TO_EVENT"] = pd.to_numeric(df_exploded["TIME_TO_EVENT"], errors='coerce')
        df_exploded = df_exploded.dropna(subset=["TIME_TO_EVENT"])
        
        # Filter to only concepts that exist in data_features
        if not data_features.empty and "CONCEPT_ID" in data_features.columns:
            valid_concepts = set(data_features["CONCEPT_ID"].unique())  # Already string from loading
            # Convert and clean CONCEPT_ID (remove trailing .0 from float conversion)
            df_exploded["CONCEPT_ID"] = df_exploded["CONCEPT_ID"].astype(str).str.replace(r'\.0$', '', regex=True)
            original_count = len(df_exploded)
            df_exploded = df_exploded[df_exploded["CONCEPT_ID"].isin(valid_concepts)]
            logger.info(f"Filtered to {len(valid_concepts):,} concepts from data_features ({original_count:,} -> {len(df_exploded):,} events)")
        
        logger.info(f"Exploded data: {len(df_exploded):,} individual events")
        
        logger.info("Computing patient ages...")
        person_with_ages = pd.DataFrame()
        person_with_gender = pd.DataFrame()
        if data_person is not None and not data_person.empty:
            target_person_ids = df_target["PERSON_ID"].unique()
            if preserve_target_population and data_initial is not None and not data_initial.empty:
                target_initial = data_initial[
                    data_initial["COHORT_DEFINITION_ID"].astype(str).isin(["target", "2"])
                ].copy()
                target_person_ids = target_initial["SUBJECT_ID"].dropna().unique()
            person_with_ages = data_person[data_person["PERSON_ID"].isin(target_person_ids)].copy()
            # Gender support must not depend on age availability or the number
            # of cohort intervals introduced by the age/date join below.
            person_with_gender = person_with_ages.copy()
            
            if "YEAR_OF_BIRTH" in person_with_ages.columns and data_initial is not None and not data_initial.empty:
                if not preserve_target_population:
                    target_initial = data_initial[data_initial["COHORT_DEFINITION_ID"] == "target"].copy()
                target_initial["COHORT_START_DATE"] = pd.to_datetime(target_initial["COHORT_START_DATE"])
                
                person_with_ages = person_with_ages.merge(
                    target_initial[["SUBJECT_ID", "COHORT_START_DATE"]],
                    left_on="PERSON_ID", right_on="SUBJECT_ID", how="inner"
                )
                
                if not person_with_ages.empty:
                    person_with_ages["AGE"] = person_with_ages["COHORT_START_DATE"].dt.year - person_with_ages["YEAR_OF_BIRTH"]
                    person_with_ages = person_with_ages[(person_with_ages["AGE"] >= 0) & (person_with_ages["AGE"] <= 150)]
            
            logger.info(f"Computed ages for {len(person_with_ages):,} patients")
        
        logger.info("Building concept lookups...")
        concept_name_lookup = {}
        if "CONCEPT_NAME" in data_features.columns:
            concept_name_lookup = dict(zip(data_features["CONCEPT_ID"].astype(str), data_features["CONCEPT_NAME"]))
        
        # Get CONCEPT_NAME and counts from data_features
        # Counts will be used for enrichment calculation with suppression applied
        # Note: HERITAGE comes from the data itself via groupby, not from feature_lookup
        lookup_keys = (["CONCEPT_ID"] + [column for column in ("ABSTRACTION_LEVEL", "HERITAGE")
                       if column in data_features and column in df_exploded]
                       if preserve_target_population else ["CONCEPT_ID"])
        feature_cols = lookup_keys + ["CONCEPT_NAME", "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT"]
        feature_cols = [c for c in feature_cols if c in data_features.columns]
        feature_lookup = data_features[feature_cols].copy() if feature_cols else pd.DataFrame()
        if not feature_lookup.empty and "CONCEPT_ID" in feature_lookup.columns:
            feature_lookup["CONCEPT_ID"] = feature_lookup["CONCEPT_ID"].astype(str)
            # Deduplicate to one row per CONCEPT_ID (data_features may have multiple per HERITAGE)
            feature_lookup = feature_lookup.drop_duplicates(subset=lookup_keys, keep="first")
        
        # Get total target and control patients from data_initial (consistent with R code)
        # data_initial has unique patients per cohort, so we count SUBJECT_ID
        if data_initial is not None and not data_initial.empty:
            # Convert COHORT_DEFINITION_ID to string for consistent comparison
            data_initial_copy = data_initial.copy()
            data_initial_copy["COHORT_DEFINITION_ID"] = data_initial_copy["COHORT_DEFINITION_ID"].astype(str)
            
            # Count unique subjects per cohort
            total_target_from_initial = data_initial_copy[
                data_initial_copy["COHORT_DEFINITION_ID"].isin(["target", "2"])
            ]["SUBJECT_ID"].nunique()
            total_control_patients = data_initial_copy[
                data_initial_copy["COHORT_DEFINITION_ID"].isin(["control", "1"])
            ]["SUBJECT_ID"].nunique()
            
            # Use data_initial count if available, otherwise fall back to data_patients count
            if total_target_from_initial > 0:
                total_target_patients = total_target_from_initial
            
            logger.info(f"From data_initial - Target: {total_target_patients:,}, Control: {total_control_patients:,} patients")
        else:
            # Fallback to data_patients if data_initial not available
            total_control_patients = data_patients[data_patients["COHORT_DEFINITION_ID"] == "control"]["PERSON_ID"].nunique()
            logger.info(f"Control cohort (from data_patients): {total_control_patients:,} patients")
        
        result = PreprocessedData(df_target, df_exploded, person_with_ages, total_target_patients, concept_name_lookup, feature_lookup, total_control_patients)
        result.unified_occurrences = preserve_target_population
        result.person_with_gender = person_with_gender
        result.time_origin_days = read_time_origin(data_patients.attrs, data_features.attrs)
        result.time_origin_recorded = has_time_origin(data_patients.attrs) or has_time_origin(data_features.attrs)
        return result


def summary_concept_keys(preprocessed):
    frame = preprocessed.df_exploded
    keys = ["CONCEPT_ID"]
    if getattr(preprocessed, "unified_occurrences", False) and "ABSTRACTION_LEVEL" in frame:
        keys.append("ABSTRACTION_LEVEL")
    if "HERITAGE" in frame and frame.HERITAGE.notna().any():
        keys.append("HERITAGE")
    return keys


def recount_occurrence_features(features, patients, initial):
    """Recount raw Python projections; R-marked views retain their exact tests."""
    result = features.copy()
    keys = [column for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
            if column in features and column in patients]
    def key(values):
        return tuple(None if pd.isna(value) else re.sub(r"\.0$", "", str(value)) for value in values)
    for role, labels in (("TARGET", ("target", "2")), ("CONTROL", ("control", "1"))):
        population = patients.loc[patients.COHORT_DEFINITION_ID.astype(str).isin(labels)].copy()
        if "PREVALENCE" in population:
            population = population.loc[pd.to_numeric(population.PREVALENCE, errors="coerce").gt(0)]
        holders = {}
        for values in population[keys + ["PERSON_ID"]].itertuples(index=False, name=None):
            holders.setdefault(key(values[:-1]), set()).add(str(values[-1]))
        count = np.asarray([len(holders.get(key(values), set()))
                            for values in result[keys].itertuples(index=False, name=None)], dtype=int)
        result[f"{role}_SUBJECT_COUNT"] = count
        denominator = (initial.loc[initial.COHORT_DEFINITION_ID.astype(str).isin(labels), "SUBJECT_ID"].nunique()
                       if initial is not None and not initial.empty else population.PERSON_ID.nunique())
        result[f"{role}_SUBJECT_PREVALENCE"] = count / denominator if denominator else 0.
    return result


def normalize_summary_occurrences(table, mode="all", ordinal=False):
    """Expose clinical identifiers and nullable occurrence keys in named bundles."""
    from data.occurrences import occurrence_columns
    if table.empty:
        return table
    result = occurrence_columns(table, None if ordinal else mode)
    return result.drop(columns=["_row_id"], errors="ignore")


def selected_timing_summaries(preprocessed, min_cell_count):
    """Keep the dedicated timing table's concept keys in named occurrence views."""
    if not getattr(preprocessed, "unified_occurrences", False):
        return compute_first_occurrence_summaries(preprocessed, min_cell_count)
    frame = preprocessed.df_exploded
    tables = []
    groups = frame.groupby("ABSTRACTION_LEVEL", dropna=False) if "ABSTRACTION_LEVEL" in frame else [(None, frame)]
    for level, events in groups:
        prepared = copy.copy(preprocessed)
        prepared.df_exploded = events
        table = compute_first_occurrence_summaries(prepared, min_cell_count)
        if "ABSTRACTION_LEVEL" in frame:
            table["ABSTRACTION_LEVEL"] = level
        tables.append(table)
    if not tables:
        tables = [compute_first_occurrence_summaries(preprocessed, min_cell_count)]
    result = pd.concat(tables, ignore_index=True)
    keys = [column for column in summary_concept_keys(preprocessed) if column in result and column in preprocessed.feature_lookup]
    if "CONCEPT_NAME" in preprocessed.feature_lookup and keys:
        result = result.drop(columns=["CONCEPT_NAME"]).merge(
            preprocessed.feature_lookup[keys + ["CONCEPT_NAME"]].drop_duplicates(keys), on=keys, how="left")
    mode = getattr(preprocessed, "occurrence_mode", "all")
    result = normalize_summary_occurrences(result, "first" if mode == "all" else mode)
    if mode not in {"all", "first"}:
        result["timing_basis"] = f"occurrence_{mode}"
    return result


def compute_time_stats_vectorized(times: np.ndarray) -> Dict:
    """Compute time distribution statistics."""
    if len(times) == 0:
        return {"count": 0, "min": None, "max": None, "mean": None, "median": None, "std": None,
                "q1": None, "q3": None, "iqr": None, "histogram_bins": [], "histogram_counts": [], "kde_x": [], "kde_y": []}
    
    times = times[~np.isnan(times)]
    if len(times) == 0:
        return {"count": 0, "min": None, "max": None, "mean": None, "median": None, "std": None,
                "q1": None, "q3": None, "iqr": None, "histogram_bins": [], "histogram_counts": [], "kde_x": [], "kde_y": []}
    
    q1, median, q3 = np.percentile(times, [25, 50, 75])
    result = {
        "count": int(len(times)), "min": float(np.min(times)), "max": float(np.max(times)),
        "mean": float(np.mean(times)), "median": float(median), "std": float(np.std(times)),
        "q1": float(q1), "q3": float(q3), "iqr": float(q3 - q1),
    }
    
    try:
        hist_counts, hist_bins = np.histogram(times, bins=50)
        result["histogram_bins"] = hist_bins.tolist()
        result["histogram_counts"] = hist_counts.tolist()
    except Exception:
        result["histogram_bins"] = []
        result["histogram_counts"] = []
    
    try:
        if len(times) > 3 and np.std(times) > 0:
            kde = stats.gaussian_kde(times)
            x_range = np.linspace(np.min(times), np.max(times), 100)
            result["kde_x"] = x_range.tolist()
            result["kde_y"] = kde(x_range).tolist()
        else:
            result["kde_x"] = []
            result["kde_y"] = []
    except Exception:
        result["kde_x"] = []
        result["kde_y"] = []
    
    return result


def withhold_unsupported_occurrence_timing(table, actual_patient_count, min_cell_count, occurrence_mode):
    """Apply the selected-occurrence timing floor before legacy count rounding.

    Counts for presence/prevalence retain their existing disclosure policy.
    Timing support comes from distinct patients with finite event times, never
    occurrence totals or a count already raised to the configured minimum.
    """
    unsupported = actual_patient_count < max(5, min_cell_count)
    for column in table.columns:
        if not column.startswith("time_"):
            continue
        if column in {"time_kde_x", "time_kde_y", "time_histogram_bins", "time_histogram_counts"}:
            table.loc[unsupported, column] = "[]"
        else:
            table.loc[unsupported, column] = np.nan
    from data.occurrences import occurrence_number
    table["OCCURRENCE"] = pd.array([occurrence_number(occurrence_mode)] * len(table), dtype="Int64")
    return table


def summary_male_statistics(people, min_cell_count=DEFAULT_MIN_CELL_COUNT):
    """Use recorded gender from distinct people, before any count suppression."""
    result = {"male_proportion": np.nan, "male_ci_low": np.nan, "male_ci_high": np.nan}
    if people.empty or not {"PERSON_ID", "GENDER_CONCEPT_ID"}.issubset(people.columns):
        return result
    # Patient-mode lookups keep the last person record, including a missing
    # final gender value. Match that policy before omitting missing genders.
    recorded = people.dropna(subset=["PERSON_ID"]).drop_duplicates("PERSON_ID", keep="last")
    recorded = recorded.dropna(subset=["GENDER_CONCEPT_ID"])
    n = len(recorded)
    if not n:
        return result
    p = float(recorded.GENDER_CONCEPT_ID.eq(8507).mean())
    result["male_proportion"] = p
    if n >= max(5, min_cell_count):
        margin = NORMAL_95_Z * np.sqrt(p * (1 - p) / n)
        result["male_ci_low"] = max(0., p - margin)
        result["male_ci_high"] = min(1., p + margin)
    return result


def compute_concept_summaries_vectorized(preprocessed: PreprocessedData, data_features: pd.DataFrame, min_cell_count: int = DEFAULT_MIN_CELL_COUNT) -> pd.DataFrame:
    """Compute per-concept summary statistics using fully vectorized operations."""
    with Timer("Computing concept summaries (vectorized)"):
        df_exploded = preprocessed.df_exploded
        if getattr(preprocessed, "occurrence_mode", "all") != "all":
            df_exploded = df_exploded[np.isfinite(df_exploded["TIME_TO_EVENT"])].copy()
        person_with_ages = preprocessed.person_with_ages
        person_with_gender = getattr(preprocessed, "person_with_gender", person_with_ages)
        
        if df_exploded.empty:
            return pd.DataFrame()
    
        group_cols = summary_concept_keys(preprocessed)
        
        logger.info(f"Computing summaries for {df_exploded['CONCEPT_ID'].nunique():,} concepts...")
        
        time_agg = df_exploded.groupby(group_cols)["TIME_TO_EVENT"].agg([
            ('time_count', 'count'), ('time_min', 'min'), ('time_max', 'max'),
            ('time_mean', 'mean'), ('time_median', 'median'), ('time_std', 'std'),
        ]).reset_index()
        
        quartiles = df_exploded.groupby(group_cols)["TIME_TO_EVENT"].quantile([0.25, 0.75]).unstack()
        quartiles.columns = ['time_q1', 'time_q3']
        quartiles = quartiles.reset_index()
        
        time_agg = time_agg.merge(quartiles, on=group_cols, how='left')
        time_agg['time_iqr'] = time_agg['time_q3'] - time_agg['time_q1']
        
        patient_counts = df_exploded.groupby(group_cols)["PERSON_ID"].nunique().reset_index(name='patient_count')
        summaries = time_agg.merge(patient_counts, on=group_cols, how='outer')
        
        if not preprocessed.feature_lookup.empty:
            lookup_keys = [column for column in group_cols if column in preprocessed.feature_lookup]
            summaries = summaries.merge(preprocessed.feature_lookup, on=lookup_keys, how="left")
        
        logger.info("Computing histograms and KDE distributions...")
        histogram_data = []
        for group_key, group_df in df_exploded.groupby(group_cols):
            times = group_df["TIME_TO_EVENT"].values
            time_stats = compute_time_stats_vectorized(times)
            row_data = {col: val for col, val in zip(group_cols, [group_key] if len(group_cols) == 1 else group_key)}
            row_data["time_histogram_bins"] = json.dumps(time_stats["histogram_bins"])
            row_data["time_histogram_counts"] = json.dumps([apply_small_cell_suppression(int(c), min_cell_count) for c in time_stats["histogram_counts"]])
            row_data["time_kde_x"] = json.dumps(time_stats["kde_x"])
            row_data["time_kde_y"] = json.dumps(time_stats["kde_y"])
            histogram_data.append(row_data)
        
        histogram_df = pd.DataFrame(histogram_data)
        summaries = summaries.merge(histogram_df, on=group_cols, how='left')
        
        if not person_with_ages.empty or not person_with_gender.empty:
            logger.info("Computing demographics per concept...")
            patient_ids_per_concept = df_exploded.groupby(group_cols)["PERSON_ID"].apply(set).reset_index()
            patient_ids_per_concept.columns = list(group_cols) + ["patient_ids"]
            
            age_stats_list = []
            for _, row in patient_ids_per_concept.iterrows():
                patient_ids = row["patient_ids"]
                patient_demo = person_with_ages[person_with_ages["PERSON_ID"].isin(patient_ids)]
                age_data = {col: row[col] for col in group_cols}
                
                if not patient_demo.empty and "AGE" in patient_demo.columns:
                    ages = patient_demo["AGE"].dropna()
                    if len(ages) > 0:
                        age_data["age_mean"] = float(ages.mean())
                        age_data["age_median"] = float(ages.median())
                        age_data["age_std"] = float(ages.std()) if len(ages) > 1 else 0.0
                        age_data["age_q1"] = float(ages.quantile(0.25))
                        age_data["age_q3"] = float(ages.quantile(0.75))
                        age_data["n_ages"] = apply_small_cell_suppression(len(ages), min_cell_count)
                
                if "GENDER_CONCEPT_ID" in person_with_gender:
                    age_data.update(summary_male_statistics(
                        person_with_gender[person_with_gender.PERSON_ID.isin(patient_ids)], min_cell_count))
                
                age_stats_list.append(age_data)
            
            age_stats_df = pd.DataFrame(age_stats_list)
            summaries = summaries.merge(age_stats_df, on=group_cols, how='left')

        
        if getattr(preprocessed, "occurrence_mode", "all") != "all":
            summaries = withhold_unsupported_occurrence_timing(
                summaries, summaries["patient_count"], min_cell_count, preprocessed.occurrence_mode
            )

        # Apply small cell suppression to all count columns FIRST
        # IMPORTANT: Suppression must happen BEFORE calculating prevalences to ensure privacy protection
        summaries["patient_count"] = apply_suppression_to_series(summaries["patient_count"], min_cell_count)
        summaries["time_count"] = apply_suppression_to_series(summaries["time_count"], min_cell_count)
        
        # Apply suppression to target/control counts BEFORE using them for prevalence calculations
        # This ensures any counts in the suppression interval are raised to min_cell_count
        if "TARGET_SUBJECT_COUNT" in summaries.columns:
            summaries["TARGET_SUBJECT_COUNT"] = apply_suppression_to_series(summaries["TARGET_SUBJECT_COUNT"], min_cell_count)
        if "CONTROL_SUBJECT_COUNT" in summaries.columns:
            summaries["CONTROL_SUBJECT_COUNT"] = apply_suppression_to_series(summaries["CONTROL_SUBJECT_COUNT"], min_cell_count)
        
        # Calculate prevalences AFTER suppression using suppressed counts
        # The suppressed counts are used here to ensure privacy-protected prevalences
        total_target_patients = preprocessed.total_target_patients
        total_control_patients = preprocessed.total_control_patients
        
        # Calculate target prevalence from suppressed TARGET_SUBJECT_COUNT
        if "TARGET_SUBJECT_COUNT" in summaries.columns and total_target_patients > 0:
            summaries["TARGET_SUBJECT_PREVALENCE"] = summaries["TARGET_SUBJECT_COUNT"] / total_target_patients
        elif total_target_patients > 0:
            # Fallback to patient_count if TARGET_SUBJECT_COUNT not available
            summaries["TARGET_SUBJECT_PREVALENCE"] = summaries["patient_count"] / total_target_patients
        else:
            summaries["TARGET_SUBJECT_PREVALENCE"] = 0.0
        
        # Calculate control prevalence from suppressed CONTROL_SUBJECT_COUNT
        if "CONTROL_SUBJECT_COUNT" in summaries.columns and total_control_patients > 0:
            summaries["CONTROL_SUBJECT_PREVALENCE"] = summaries["CONTROL_SUBJECT_COUNT"] / total_control_patients
        else:
            summaries["CONTROL_SUBJECT_PREVALENCE"] = 0.0
        
        # Calculate enrichment (PREVALENCE_DIFFERENCE_RATIO) = TARGET / CONTROL prevalence
        # Handle edge cases: 0 target → 0, 0 control → 100 (capped enrichment)
        def calc_enrichment(row):
            target_prev = row.get("TARGET_SUBJECT_PREVALENCE", 0)
            control_prev = row.get("CONTROL_SUBJECT_PREVALENCE", 0)
            if target_prev == 0:
                return 0.0
            elif control_prev == 0:
                return 100.0  # Capped enrichment when control is 0
            else:
                return target_prev / control_prev
        
        summaries["PREVALENCE_DIFFERENCE_RATIO"] = summaries.apply(calc_enrichment, axis=1)
        
        # Drop TARGET_SUBJECT_COUNT and CONTROL_SUBJECT_COUNT - they were only used for intermediate calculations
        # The prevalences are what we need, not the raw counts
        summaries = summaries.drop(columns=["TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT"], errors="ignore")
        
        if getattr(preprocessed, "unified_occurrences", False):
            summaries = normalize_summary_occurrences(summaries, getattr(preprocessed, "occurrence_mode", "all"))
        logger.info(f"Generated {len(summaries):,} concept summaries")
        return summaries


def compute_ordinal_summaries_vectorized(preprocessed: PreprocessedData, data_features: pd.DataFrame, data_patients: pd.DataFrame, min_cell_count: int = DEFAULT_MIN_CELL_COUNT) -> pd.DataFrame:
    """Compute ordinal concept summaries (1st, 2nd, 3rd occurrence) using vectorized operations."""
    with Timer("Computing ordinal summaries (vectorized)"):
        df_exploded = preprocessed.df_exploded
        if getattr(preprocessed, "unified_occurrences", False):
            df_exploded = df_exploded[np.isfinite(df_exploded["TIME_TO_EVENT"])].copy()
        person_with_ages = preprocessed.person_with_ages
        person_with_gender = getattr(preprocessed, "person_with_gender", person_with_ages)
        total_target_patients = preprocessed.total_target_patients
        
        if df_exploded.empty:
            return pd.DataFrame()
    
        has_heritage = "HERITAGE" in df_exploded.columns and df_exploded["HERITAGE"].notna().any()
        group_cols = summary_concept_keys(preprocessed)
        
        logger.info("Assigning ordinals to events...")
        df_sorted = df_exploded.sort_values(["PERSON_ID"] + group_cols + ["TIME_TO_EVENT"]).copy()
        df_sorted["_rank_key"] = df_sorted.groupby(["PERSON_ID"] + group_cols)["TIME_TO_EVENT"].rank(method='dense')
        df_sorted["ORDINAL"] = df_sorted["_rank_key"].astype(int)
        df_ordinals = df_sorted.drop_duplicates(subset=["PERSON_ID"] + group_cols + ["ORDINAL"])
        
        logger.info(f"Found {df_ordinals['ORDINAL'].max():.0f} max ordinal across all concepts")
        
        if getattr(preprocessed, "unified_occurrences", False):
            df_ordinals = df_ordinals[df_ordinals["ORDINAL"] <= 10]
        else:
            ordinal_counts = df_ordinals.groupby(group_cols + ["ORDINAL"])["PERSON_ID"].nunique().reset_index(name="count")
            ordinal_pivot = ordinal_counts.pivot_table(index=group_cols, columns="ORDINAL", values="count", fill_value=0)

            def calc_max_ordinal(row):
                max_ord = 0
                prev_count = row.get(1, 0)
                for ordinal in range(1, 11):
                    if ordinal not in row or prev_count == 0:
                        break
                    next_count = row.get(ordinal + 1, 0)
                    if next_count >= prev_count * 0.5:
                        max_ord = ordinal
                        prev_count = next_count
                    else:
                        break
                return max_ord
        
            max_ordinals = ordinal_pivot.apply(calc_max_ordinal, axis=1).reset_index(name="max_ordinal")
        
            df_ordinals = df_ordinals.merge(max_ordinals, on=group_cols, how='left')
            df_ordinals = df_ordinals[df_ordinals["ORDINAL"] <= df_ordinals["max_ordinal"]]
            df_ordinals = df_ordinals[df_ordinals["max_ordinal"] > 0]
        
        if df_ordinals.empty:
            logger.info("No valid ordinals found (50% threshold not met)")
            return pd.DataFrame()
        
        logger.info(f"Computing stats for {df_ordinals[group_cols + ['ORDINAL']].drop_duplicates().shape[0]:,} ordinal groups")
        
        ordinal_group_cols = group_cols + ["ORDINAL"]
        
        time_agg = df_ordinals.groupby(ordinal_group_cols)["TIME_TO_EVENT"].agg([
            ('time_count', 'count'), ('time_min', 'min'), ('time_max', 'max'),
            ('time_mean', 'mean'), ('time_median', 'median'), ('time_std', 'std'),
        ]).reset_index()
        
        quartiles = df_ordinals.groupby(ordinal_group_cols)["TIME_TO_EVENT"].quantile([0.25, 0.75]).unstack()
        quartiles.columns = ['time_q1', 'time_q3']
        quartiles = quartiles.reset_index()
        
        time_agg = time_agg.merge(quartiles, on=ordinal_group_cols, how='left')
        time_agg['time_iqr'] = time_agg['time_q3'] - time_agg['time_q1']
        
        patient_counts = df_ordinals.groupby(ordinal_group_cols)["PERSON_ID"].nunique().reset_index(name='patient_count')
        ordinal_summaries = time_agg.merge(patient_counts, on=ordinal_group_cols, how='outer')
        
        # NOTE: We do NOT merge TARGET_SUBJECT_COUNT and CONTROL_SUBJECT_COUNT from feature_lookup
        # because ordinal summaries use patient_count for prevalence calculation, not these columns.
        # These columns are not needed and would require suppression if included.
        
        # Add age and gender statistics per ordinal group
        if not person_with_ages.empty or not person_with_gender.empty:
            logger.info("Computing demographics per ordinal group...")
            patient_ids_per_ordinal = df_ordinals.groupby(ordinal_group_cols)["PERSON_ID"].apply(set).reset_index()
            patient_ids_per_ordinal.columns = list(ordinal_group_cols) + ["patient_ids"]
            
            ordinal_demo_list = []
            for _, row in patient_ids_per_ordinal.iterrows():
                patient_ids = row["patient_ids"]
                patient_demo = person_with_ages[person_with_ages["PERSON_ID"].isin(patient_ids)]
                demo_data = {col: row[col] for col in ordinal_group_cols}
                
                if not patient_demo.empty and "AGE" in patient_demo.columns:
                    ages = patient_demo["AGE"].dropna()
                    if len(ages) > 0:
                        demo_data["age_mean"] = float(ages.mean())
                        demo_data["age_median"] = float(ages.median())
                        demo_data["age_std"] = float(ages.std()) if len(ages) > 1 else 0.0
                        demo_data["age_q1"] = float(ages.quantile(0.25))
                        demo_data["age_q3"] = float(ages.quantile(0.75))
                        demo_data["n_ages"] = apply_small_cell_suppression(len(ages), min_cell_count)
                
                if "GENDER_CONCEPT_ID" in person_with_gender:
                    demo_data.update(summary_male_statistics(
                        person_with_gender[person_with_gender.PERSON_ID.isin(patient_ids)], min_cell_count))
                
                ordinal_demo_list.append(demo_data)
            
            if ordinal_demo_list:
                ordinal_demo_df = pd.DataFrame(ordinal_demo_list)
                ordinal_summaries = ordinal_summaries.merge(ordinal_demo_df, on=ordinal_group_cols, how='left')
        
        ordinal_suffix_map = {1: "st", 2: "nd", 3: "rd"}
        ordinal_summaries["ordinal_name_suffix"] = ordinal_summaries["ORDINAL"].apply(lambda x: f"{x}{ordinal_suffix_map.get(x, 'th')}")
        # Save ORIGINAL_CONCEPT_ID before modifying CONCEPT_ID (clean .0 suffix for consistency)
        ordinal_summaries["ORIGINAL_CONCEPT_ID"] = ordinal_summaries["CONCEPT_ID"].astype(str).str.replace(r'\.0$', '', regex=True)
        
        # Add CONCEPT_NAME from data_features if not already present
        if "CONCEPT_NAME" not in ordinal_summaries.columns:
            if "CONCEPT_NAME" in data_features.columns:
                name_keys = ([column for column in group_cols if column in data_features]
                             if getattr(preprocessed, "unified_occurrences", False) else ["CONCEPT_ID"])
                name_lookup = data_features[name_keys + ["CONCEPT_NAME"]].drop_duplicates()
                ordinal_summaries = ordinal_summaries.merge(name_lookup, on=name_keys, how="left")
            if "CONCEPT_NAME" not in ordinal_summaries.columns:
                ordinal_summaries["CONCEPT_NAME"] = "Concept"
        
        # Create unique ordinal concept ID using string concatenation for robustness
        ordinal_summaries["CONCEPT_ID"] = ordinal_summaries["CONCEPT_ID"].astype(str).str.replace(r'\.0$', '', regex=True) + "_" + ordinal_summaries["ORDINAL"].astype(str)
        ordinal_summaries["CONCEPT_NAME"] = ordinal_summaries["CONCEPT_NAME"].fillna("Concept")
        if not getattr(preprocessed, "unified_occurrences", False):
            ordinal_summaries["CONCEPT_NAME"] += " " + ordinal_summaries["ordinal_name_suffix"]
        ordinal_summaries["IS_ORDINAL"] = True
        # NOTE: TARGET_SUBJECT_PREVALENCE calculated AFTER suppression below
        
        histogram_data = []
        for group_key, group_df in df_ordinals.groupby(ordinal_group_cols):
            times = group_df["TIME_TO_EVENT"].values
            time_stats = compute_time_stats_vectorized(times)
            row_data = {col: val for col, val in zip(ordinal_group_cols, group_key)}
            row_data["time_histogram_bins"] = json.dumps(time_stats["histogram_bins"])
            row_data["time_histogram_counts"] = json.dumps([apply_small_cell_suppression(int(c), min_cell_count) for c in time_stats["histogram_counts"]])
            row_data["time_kde_x"] = json.dumps(time_stats["kde_x"])
            row_data["time_kde_y"] = json.dumps(time_stats["kde_y"])
            histogram_data.append(row_data)
        
        histogram_df = pd.DataFrame(histogram_data)
        histogram_df["CONCEPT_ID"] = histogram_df["CONCEPT_ID"].astype(str).str.replace(r'\.0$', '', regex=True) + "_" + histogram_df["ORDINAL"].astype(str)
        histogram_keys = (group_cols if getattr(preprocessed, "unified_occurrences", False) else ["CONCEPT_ID"])
        ordinal_summaries = ordinal_summaries.merge(
            histogram_df[histogram_keys + ["time_histogram_bins", "time_histogram_counts", "time_kde_x", "time_kde_y"]],
            on=histogram_keys, how="left"
        )
        
        # Calculate target and control patient counts for each ordinal occurrence
        # This is needed to calculate PREVALENCE_DIFFERENCE_RATIO correctly
        logger.info("Calculating target and control ordinal occurrence counts...")
        
        # Save unsuppressed target counts before suppression
        ordinal_summaries["TARGET_SUBJECT_COUNT"] = ordinal_summaries["patient_count"]
        
        # Process control cohort to get ordinal occurrence counts
        # For control cohort, count ALL ordinals that exist (no 50% threshold applied)
        # The 50% threshold only applies to target cohort to determine which ordinals are statistically meaningful
        total_control_patients = preprocessed.total_control_patients
        
        # Initialize CONTROL_SUBJECT_COUNT to 0 for all rows
        ordinal_summaries["CONTROL_SUBJECT_COUNT"] = 0
        
        if not data_patients.empty and total_control_patients > 0:
            # Filter control cohort
            df_control = data_patients[data_patients["COHORT_DEFINITION_ID"] == "control"].copy()
            
            if not df_control.empty:
                # Filter to only concepts that exist in ordinal summaries (use ORIGINAL_CONCEPT_ID)
                valid_concepts = set(ordinal_summaries["ORIGINAL_CONCEPT_ID"].unique())
                df_control["CONCEPT_ID"] = df_control["CONCEPT_ID"].astype(str).str.replace(r'\.0$', '', regex=True)
                df_control = df_control[df_control["CONCEPT_ID"].isin(valid_concepts)]
                
                if not df_control.empty:
                    # Explode TIME_TO_EVENT for control cohort
                    df_control_exploded = df_control.explode("TIME_TO_EVENT")
                    df_control_exploded["TIME_TO_EVENT"] = pd.to_numeric(df_control_exploded["TIME_TO_EVENT"], errors='coerce')
                    df_control_exploded = df_control_exploded.dropna(subset=["TIME_TO_EVENT"])
                    
                    if not df_control_exploded.empty:
                        logger.info("Processing control cohort ordinals (counting all ordinals, no 50% threshold)...")
                        # Assign ordinals to control events (same logic as target)
                        df_control_sorted = df_control_exploded.sort_values(["PERSON_ID"] + group_cols + ["TIME_TO_EVENT"]).copy()
                        df_control_sorted["_rank_key"] = df_control_sorted.groupby(["PERSON_ID"] + group_cols)["TIME_TO_EVENT"].rank(method='dense')
                        df_control_sorted["ORDINAL"] = df_control_sorted["_rank_key"].astype(int)
                        df_control_ordinals = df_control_sorted.drop_duplicates(subset=["PERSON_ID"] + group_cols + ["ORDINAL"])
                        
                        # For control cohort, count ALL ordinals that exist (no 50% threshold)
                        # Only limit to ordinals 1-10 to match target cohort range
                        df_control_ordinals = df_control_ordinals[df_control_ordinals["ORDINAL"] <= 10]
                        
                        if not df_control_ordinals.empty:
                            logger.info(f"Found {df_control_ordinals[group_cols + ['ORDINAL']].drop_duplicates().shape[0]:,} control ordinal groups (all ordinals counted)")
                            
                            # Count control patients per ordinal group
                            control_counts = df_control_ordinals.groupby(ordinal_group_cols)["PERSON_ID"].nunique().reset_index(name="CONTROL_SUBJECT_COUNT")
                            
                            # Match control ordinals with target ordinals for comparison
                            # Use ORIGINAL_CONCEPT_ID for matching since CONCEPT_ID in ordinal_summaries has been modified with ordinal suffix
                            # Rename CONCEPT_ID to ORIGINAL_CONCEPT_ID for merging with ordinal_summaries
                            control_counts = control_counts.rename(columns={"CONCEPT_ID": "ORIGINAL_CONCEPT_ID"})
                            # Merge with ordinal_summaries using ORIGINAL_CONCEPT_ID, ORDINAL (and HERITAGE if applicable)
                            merge_cols = ["ORIGINAL_CONCEPT_ID", "ORDINAL"] + [column for column in group_cols if column != "CONCEPT_ID"]
                            ordinal_summaries = ordinal_summaries.merge(control_counts[merge_cols + ["CONTROL_SUBJECT_COUNT"]], on=merge_cols, how="left", suffixes=("", "_new"))
                            # Update CONTROL_SUBJECT_COUNT where we have matches, keep 0 where we don't
                            ordinal_summaries["CONTROL_SUBJECT_COUNT"] = ordinal_summaries["CONTROL_SUBJECT_COUNT_new"].fillna(ordinal_summaries["CONTROL_SUBJECT_COUNT"]).astype(int)
                            ordinal_summaries = ordinal_summaries.drop(columns=["CONTROL_SUBJECT_COUNT_new"], errors="ignore")
                            logger.info(f"Matched {ordinal_summaries[ordinal_summaries['CONTROL_SUBJECT_COUNT'] > 0].shape[0]:,} target ordinal groups with control data")
                        else:
                            logger.warning("No valid control ordinals found")
                    else:
                        logger.warning("Control cohort had no valid TIME_TO_EVENT after exploding")
                else:
                    logger.warning(f"Control cohort had no concepts matching ordinal summaries (valid concepts: {len(valid_concepts)})")
            else:
                logger.warning("Control cohort was empty")
        else:
            logger.warning(f"No control data available (data_patients empty: {data_patients.empty}, total_control_patients: {total_control_patients})")
        
        if getattr(preprocessed, "unified_occurrences", False):
            ordinal_summaries = withhold_unsupported_occurrence_timing(
                ordinal_summaries, ordinal_summaries["patient_count"], min_cell_count, "first")
            ordinal_summaries["OCCURRENCE"] = pd.array(ordinal_summaries.ORDINAL, dtype="Int64")

        # Apply small cell suppression to all count columns BEFORE calculating prevalences
        # IMPORTANT: Suppression must happen BEFORE calculating prevalences to ensure privacy protection
        ordinal_summaries["patient_count"] = apply_suppression_to_series(ordinal_summaries["patient_count"], min_cell_count)
        ordinal_summaries["TARGET_SUBJECT_COUNT"] = apply_suppression_to_series(ordinal_summaries["TARGET_SUBJECT_COUNT"], min_cell_count)
        ordinal_summaries["CONTROL_SUBJECT_COUNT"] = apply_suppression_to_series(ordinal_summaries["CONTROL_SUBJECT_COUNT"], min_cell_count)
        
        # Calculate prevalence AFTER suppression using suppressed counts
        if total_target_patients > 0:
            ordinal_summaries["TARGET_SUBJECT_PREVALENCE"] = ordinal_summaries["TARGET_SUBJECT_COUNT"] / total_target_patients
        else:
            ordinal_summaries["TARGET_SUBJECT_PREVALENCE"] = 0.0
        
        # Calculate control prevalence from suppressed CONTROL_SUBJECT_COUNT
        if total_control_patients > 0:
            ordinal_summaries["CONTROL_SUBJECT_PREVALENCE"] = ordinal_summaries["CONTROL_SUBJECT_COUNT"] / total_control_patients
        else:
            ordinal_summaries["CONTROL_SUBJECT_PREVALENCE"] = 0.0
        
        # Calculate PREVALENCE_DIFFERENCE_RATIO from suppressed target and control prevalences
        # Handle edge cases: 0 target → 0, 0 control → 100 (capped enrichment)
        def calc_enrichment(row):
            target_prev = row.get("TARGET_SUBJECT_PREVALENCE", 0)
            control_prev = row.get("CONTROL_SUBJECT_PREVALENCE", 0)
            if target_prev == 0:
                return 0.0
            elif control_prev == 0:
                return 100.0  # Capped enrichment when control is 0
            else:
                return target_prev / control_prev
        
        ordinal_summaries["PREVALENCE_DIFFERENCE_RATIO"] = ordinal_summaries.apply(calc_enrichment, axis=1)
        
        # Drop TARGET_SUBJECT_COUNT and CONTROL_SUBJECT_COUNT - they should not be in ordinal summaries
        # This is a safety measure to ensure they're never saved in the parquet file
        ordinal_summaries = ordinal_summaries.drop(columns=["TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT"], errors="ignore")
        
        if getattr(preprocessed, "unified_occurrences", False):
            ordinal_summaries = normalize_summary_occurrences(ordinal_summaries, ordinal=True)
        logger.info(f"Generated {len(ordinal_summaries):,} ordinal summaries")
        return ordinal_summaries


def add_cluster_frequency_statistics(table, events, keys, min_cell_count):
    """Median distinct retained timings per positive patient, before rounding.

    New frequency detail needs actual contributing patients; a published count
    rounded up to the minimum cannot establish its support.
    """
    finite = events.loc[np.isfinite(pd.to_numeric(events.TIME_TO_EVENT, errors="coerce"))]
    if finite.empty:
        table["median_count"] = np.nan
        return table
    counts = (finite.drop_duplicates(keys + ["PERSON_ID", "TIME_TO_EVENT"])
              .groupby(keys + ["PERSON_ID"], dropna=False).size().rename("occurrences").reset_index())
    frequency = counts.groupby(keys, dropna=False).agg(
        median_count=("occurrences", "median"), contributors=("PERSON_ID", "nunique")).reset_index()
    frequency.loc[frequency.contributors < max(5, min_cell_count), "median_count"] = np.nan
    return table.merge(frequency[keys + ["median_count"]], on=keys, how="left")


def compute_named_clustering(preprocessed, data_features, data_initial, data_person, **options):
    """Use a private full-key identity internally, then restore clinical IDs."""
    keys = [column for column in summary_concept_keys(preprocessed) if column in data_features]
    def key(values):
        return tuple(None if pd.isna(value) else re.sub(r"\.0$", "", str(value)) for value in values)
    source = pd.concat([data_features[keys], preprocessed.df_exploded[keys]], ignore_index=True).drop_duplicates()
    identities = [key(values) for values in source.itertuples(index=False, name=None)]
    encoded = {values: f"cc_key_{index}" for index, values in enumerate(identities)}
    decoded = {encoded[values]: row.to_dict() for values, (_, row) in zip(identities, source.iterrows())}
    names = {encoded[key(values[:-1])]: values[-1]
             for values in data_features[keys + ["CONCEPT_NAME"]].itertuples(index=False, name=None)} if "CONCEPT_NAME" in data_features else {}
    def encode(frame):
        result = frame.copy()
        result["CONCEPT_ID"] = [encoded[key(values)] for values in frame[keys].itertuples(index=False, name=None)]
        return result
    prepared = copy.copy(preprocessed)
    prepared.df_exploded = encode(preprocessed.df_exploded.loc[np.isfinite(preprocessed.df_exploded.TIME_TO_EVENT)])
    prepared.df_target = encode(preprocessed.df_target)
    prepared.unified_occurrences = False
    prepared.unified_occurrence_rows = True
    result = compute_clustering_for_k(prepared, encode(data_features), data_initial, data_person, **options)
    if result is None:
        return None
    table = result["summary_matrix"].copy()
    identities = table.get("ORIGINAL_CONCEPT_ID", table.CONCEPT_ID).astype(str)
    for column in keys:
        table[column] = [decoded[value][column] for value in identities]
    if names:
        table["CONCEPT_NAME"] = [names.get(value, decoded[value]["CONCEPT_ID"]) for value in identities]
    table["ORIGINAL_CONCEPT_ID"] = table.CONCEPT_ID
    result["summary_matrix"] = normalize_summary_occurrences(table, ordinal=True)
    overlap = result["pairwise_overlap"].copy()
    for side in (1, 2):
        column = f"concept_id_{side}"
        values = overlap[column].astype(str)
        for field in keys:
            name = column if field == "CONCEPT_ID" else f"{field.lower()}_{side}"
            overlap[name] = [decoded[value][field] for value in values]
        from data.occurrences import occurrence_number
        occurrence_column = f"occurrence_{side}"
        overlap[occurrence_column] = pd.array(overlap[occurrence_column] if occurrence_column in overlap else
            [occurrence_number(getattr(preprocessed, "occurrence_mode", "all"))] * len(overlap), dtype="Int64")
    result["pairwise_overlap"] = overlap
    result["concepts_used"] = [decoded[value]["CONCEPT_ID"] for value in result["concepts_used"]]
    return result


def compute_clustering_for_k(
    preprocessed: PreprocessedData,
    data_features: pd.DataFrame,
    data_initial,
    data_person,
    k: int,
    concept_limit: Optional[int] = 60,
    min_cell_count: int = DEFAULT_MIN_CELL_COUNT,
    minibatch_kmeans_cutoff_patients: int = 50000,
    generator_tables: bool = True,
    patient_burden_values: Optional[pd.DataFrame] = None,
    clustering_status: Optional[Dict] = None,
    overlap_concept_limit=500,
    overlap_occurrences=None,
) -> Optional[Dict]:
    """Compute clustering results for a specific k value using vectorized operations."""
    overlap_concept_limit, overlap_occurrences = validate_overlap_options(overlap_concept_limit, overlap_occurrences)
    if getattr(preprocessed, "unified_occurrences", False) and not data_features.empty:
        return compute_named_clustering(preprocessed, data_features, data_initial, data_person,
            k=k, concept_limit=concept_limit, min_cell_count=min_cell_count,
            minibatch_kmeans_cutoff_patients=minibatch_kmeans_cutoff_patients,
            generator_tables=generator_tables, patient_burden_values=patient_burden_values,
            clustering_status=clustering_status, overlap_concept_limit=overlap_concept_limit,
            overlap_occurrences=overlap_occurrences)
    df_exploded = preprocessed.df_exploded
    if getattr(preprocessed, "occurrence_mode", "all") != "all":
        df_exploded = df_exploded[np.isfinite(df_exploded["TIME_TO_EVENT"])].copy()

    def unavailable(status, reason):
        if clustering_status is not None:
            clustering_status[k] = {"status": status, "reason": reason}
        return None

    if df_exploded.empty:
        return unavailable("skipped", "No retained target events.")
    
    # Get concepts from data_features (already filtered in preprocessing)
    if not data_features.empty and "CONCEPT_ID" in data_features.columns:
        available_concepts = len(data_features)
    else:
        available_concepts = df_exploded["CONCEPT_ID"].nunique()
    
    if concept_limit is None:
        concept_limit = available_concepts
    else:
        concept_limit = min(concept_limit, available_concepts)
    
    # Always use data_features for concept selection when available (ensures consistent ordering)
    if not data_features.empty and "TARGET_SUBJECT_PREVALENCE" in data_features.columns:
        top_concepts = data_features.nlargest(concept_limit, "TARGET_SUBJECT_PREVALENCE")["CONCEPT_ID"].astype(str).tolist()
    elif not data_features.empty and "CONCEPT_ID" in data_features.columns:
        top_concepts = data_features["CONCEPT_ID"].astype(str).head(concept_limit).tolist()
    else:
        top_concepts = df_exploded.groupby("CONCEPT_ID")["PERSON_ID"].nunique().nlargest(concept_limit).index.tolist()
    
    all_patients = sorted(df_exploded["PERSON_ID"].unique())
    if len(all_patients) < k:
        return unavailable("skipped", "Fewer patients than requested clusters.")

    # Guardrail: cap concepts so patient x feature matrix stays within a manageable size.
    max_concepts_by_matrix = max(
        2,
        DEFAULT_CLUSTER_FEATURE_MATRIX_CELL_THRESHOLD // max(1, len(all_patients) * FEATURES_PER_CLUSTER_CONCEPT),
    )
    if len(top_concepts) > max_concepts_by_matrix:
        logger.warning(
            "Capping clustering concepts from %s to %s for memory safety (%s patients).",
            len(top_concepts),
            max_concepts_by_matrix,
            len(all_patients),
        )
        top_concepts = top_concepts[:max_concepts_by_matrix]

    events_df = df_exploded[df_exploded["CONCEPT_ID"].isin(top_concepts)].copy()
    if events_df.empty:
        return unavailable("skipped", "No events among the clustering concepts.")

    feature_df = build_patient_feature_matrix(events_df, all_patients, time_col="TIME_TO_EVENT",
                                             time_origin_days=getattr(preprocessed, "time_origin_days", 0))
    if feature_df.empty or len(feature_df.columns) == 0:
        return unavailable("skipped", "No clustering features.")

    feature_matrix = events_df.groupby(["PERSON_ID", "CONCEPT_ID"]).size().unstack(fill_value=0)
    feature_matrix = (feature_matrix > 0).astype(int)
    feature_matrix = feature_matrix.reindex(pd.Index(all_patients, name="PERSON_ID"), fill_value=0)

    try:
        clustering_result = cluster_patient_features(
            feature_df,
            cluster_range=(k, k),
            pca_components=20,
            k_value=k,
            minibatch_kmeans_cutoff_patients=minibatch_kmeans_cutoff_patients,
        )
    except Exception as e:
        warnings.warn(f"Clustering failed for k={k}: {e}")
        return unavailable("failed", "Clustering computation failed. See the local warning.")

    cluster_labels = clustering_result["cluster_labels"]
    silhouette = float(clustering_result["best_silhouette_score"])
    patient_assignments = pd.DataFrame({'PERSON_ID': feature_matrix.index, 'cluster': [f'C{i+1}' for i in cluster_labels]})
    raw_cluster_sizes = patient_assignments['cluster'].value_counts().to_dict()
    if generator_tables and (
        len(raw_cluster_sizes) < k
        or min(raw_cluster_sizes.values()) < max(min_cell_count, 20)
    ):
        warnings.warn(f"Skipping k={k}: at least one cluster is below the minimum size.")
        return unavailable("skipped", "At least one cluster is below the minimum size.")
    cluster_sizes = {k_name: apply_small_cell_suppression(v, min_cell_count) for k_name, v in raw_cluster_sizes.items()}
    
    events_with_cluster = df_exploded.merge(patient_assignments, on='PERSON_ID', how='inner')
    
    # Main concept cluster stats
    cluster_stats = events_with_cluster.groupby(["CONCEPT_ID", "cluster"]).agg({
        'PERSON_ID': 'nunique',
        'TIME_TO_EVENT': ['median', lambda x: x.quantile(0.25), lambda x: x.quantile(0.75), 'min', 'max']
    })
    cluster_stats.columns = ['patient_count', 'time_median', 'time_q1', 'time_q3', 'time_min', 'time_max']
    cluster_stats = cluster_stats.reset_index()
    cluster_stats = add_cluster_frequency_statistics(
        cluster_stats, events_with_cluster, ["CONCEPT_ID", "cluster"], min_cell_count)
    
    cluster_totals = patient_assignments.groupby('cluster')['PERSON_ID'].count().to_dict()
    cluster_stats['total_cluster_patients'] = cluster_stats['cluster'].map(cluster_totals)
    # NOTE: prevalence calculated AFTER suppression below
    
    # Add CONCEPT_NAME if available in data_features
    if not data_features.empty and "CONCEPT_ID" in data_features.columns and "CONCEPT_NAME" in data_features.columns:
        name_lookup = data_features[["CONCEPT_ID", "CONCEPT_NAME"]].drop_duplicates()
        cluster_stats = cluster_stats.merge(name_lookup, on="CONCEPT_ID", how="left")
    if "CONCEPT_NAME" not in cluster_stats.columns:
        cluster_stats["CONCEPT_NAME"] = cluster_stats["CONCEPT_ID"].astype(str)
    else:
        cluster_stats["CONCEPT_NAME"] = cluster_stats["CONCEPT_NAME"].fillna(cluster_stats["CONCEPT_ID"].astype(str))
    cluster_stats["ORIGINAL_CONCEPT_ID"] = cluster_stats["CONCEPT_ID"]
    cluster_stats["ORDINAL"] = 0
    cluster_stats["IS_ORDINAL"] = False
    
    # Add age and gender stats for main concepts per cluster
    person_with_gender = getattr(preprocessed, "person_with_gender", preprocessed.person_with_ages)
    if not preprocessed.person_with_ages.empty or not person_with_gender.empty:
        logger.debug("Computing demographics for main concept cluster stats...")
        patient_ids_by_concept_cluster = events_with_cluster.groupby(["CONCEPT_ID", "cluster"])["PERSON_ID"].apply(set).reset_index()
        patient_ids_by_concept_cluster.columns = ["CONCEPT_ID", "cluster", "patient_ids"]
        
        demo_stats_list = []
        for _, row in patient_ids_by_concept_cluster.iterrows():
            patient_ids = row["patient_ids"]
            patient_demo = preprocessed.person_with_ages[preprocessed.person_with_ages["PERSON_ID"].isin(patient_ids)]
            demo_data = {"CONCEPT_ID": row["CONCEPT_ID"], "cluster": row["cluster"]}
            if not patient_demo.empty:
                if "AGE" in patient_demo.columns:
                    ages = patient_demo["AGE"].dropna()
                    if len(ages) > 0:
                        demo_data["age_mean"] = float(ages.mean())
                        demo_data["age_std"] = float(ages.std()) if len(ages) > 1 else 0.0
            if "GENDER_CONCEPT_ID" in person_with_gender:
                demo_data.update(summary_male_statistics(
                    person_with_gender[person_with_gender.PERSON_ID.isin(patient_ids)], min_cell_count))
            demo_stats_list.append(demo_data)
        
        if demo_stats_list:
            demo_stats_df = pd.DataFrame(demo_stats_list)
            cluster_stats = cluster_stats.merge(demo_stats_df, on=["CONCEPT_ID", "cluster"], how="left")
    
    if getattr(preprocessed, "occurrence_mode", "all") != "all":
        cluster_stats = withhold_unsupported_occurrence_timing(
            cluster_stats, cluster_stats["patient_count"], min_cell_count, preprocessed.occurrence_mode
        )

    # Apply small cell suppression to count columns FIRST
    cluster_stats["patient_count"] = apply_suppression_to_series(cluster_stats["patient_count"], min_cell_count)
    cluster_stats["total_cluster_patients"] = apply_suppression_to_series(cluster_stats["total_cluster_patients"], min_cell_count)
    
    # Calculate prevalence AFTER suppression using suppressed counts
    cluster_stats['prevalence'] = cluster_stats['patient_count'] / cluster_stats['total_cluster_patients']
    
    # Ordinal cluster stats
    logger.debug("Computing ordinal cluster statistics...")
    events_sorted = events_with_cluster.sort_values(["PERSON_ID", "CONCEPT_ID", "TIME_TO_EVENT"]).copy()
    events_sorted["_rank"] = events_sorted.groupby(["PERSON_ID", "CONCEPT_ID"])["TIME_TO_EVENT"].rank(method='dense')
    events_sorted["ORDINAL"] = events_sorted["_rank"].astype(int)
    events_ordinal = events_sorted.drop_duplicates(subset=["PERSON_ID", "CONCEPT_ID", "ORDINAL", "cluster"])
    
    if getattr(preprocessed, "unified_occurrence_rows", False):
        events_ordinal = events_ordinal[events_ordinal["ORDINAL"] <= 10]
    else:
        ordinal_patient_counts = events_ordinal.groupby(["CONCEPT_ID", "ORDINAL"])["PERSON_ID"].nunique().reset_index(name="count")
        ordinal_pivot = ordinal_patient_counts.pivot_table(index="CONCEPT_ID", columns="ORDINAL", values="count", fill_value=0)

        def calc_max_ordinal(row):
            max_ord = 0
            prev_count = row.get(1, 0)
            for ordinal in range(1, 11):
                if ordinal not in row or prev_count == 0:
                    break
                next_count = row.get(ordinal + 1, 0)
                if next_count >= prev_count * 0.5:
                    max_ord = ordinal
                    prev_count = next_count
                else:
                    break
            return max_ord
    
        max_ordinals = ordinal_pivot.apply(calc_max_ordinal, axis=1).reset_index(name="max_ordinal")
        events_ordinal = events_ordinal.merge(max_ordinals, on="CONCEPT_ID", how="left")
        events_ordinal = events_ordinal[events_ordinal["ORDINAL"] <= events_ordinal["max_ordinal"]]
        events_ordinal = events_ordinal[events_ordinal["max_ordinal"] > 0]
    
    if not events_ordinal.empty and getattr(preprocessed, "occurrence_mode", "all") == "all":
        ordinal_cluster_stats = events_ordinal.groupby(["CONCEPT_ID", "ORDINAL", "cluster"]).agg({
            'PERSON_ID': 'nunique',
            'TIME_TO_EVENT': ['median', lambda x: x.quantile(0.25), lambda x: x.quantile(0.75), 'min', 'max']
        })
        ordinal_cluster_stats.columns = ['patient_count', 'time_median', 'time_q1', 'time_q3', 'time_min', 'time_max']
        ordinal_cluster_stats = ordinal_cluster_stats.reset_index()
        ordinal_cluster_stats = add_cluster_frequency_statistics(
            ordinal_cluster_stats, events_ordinal, ["CONCEPT_ID", "ORDINAL", "cluster"], min_cell_count)
        ordinal_cluster_stats['total_cluster_patients'] = ordinal_cluster_stats['cluster'].map(cluster_totals)
        # NOTE: prevalence calculated AFTER suppression below
        
        # Add CONCEPT_NAME if available in data_features
        if not data_features.empty and "CONCEPT_ID" in data_features.columns and "CONCEPT_NAME" in data_features.columns:
            name_lookup = data_features[["CONCEPT_ID", "CONCEPT_NAME"]].drop_duplicates()
            ordinal_cluster_stats = ordinal_cluster_stats.merge(name_lookup, on="CONCEPT_ID", how="left")
        if "CONCEPT_NAME" not in ordinal_cluster_stats.columns:
            ordinal_cluster_stats["CONCEPT_NAME"] = ordinal_cluster_stats["CONCEPT_ID"].astype(str)
        else:
            ordinal_cluster_stats["CONCEPT_NAME"] = ordinal_cluster_stats["CONCEPT_NAME"].fillna(ordinal_cluster_stats["CONCEPT_ID"].astype(str))
        
        # Add age and gender stats for ordinal concepts per cluster
        if not preprocessed.person_with_ages.empty or not person_with_gender.empty:
            logger.debug("Computing demographics for ordinal cluster stats...")
            ordinal_patient_ids = events_ordinal.groupby(["CONCEPT_ID", "ORDINAL", "cluster"])["PERSON_ID"].apply(set).reset_index()
            ordinal_patient_ids.columns = ["CONCEPT_ID", "ORDINAL", "cluster", "patient_ids"]
            
            ordinal_demo_list = []
            for _, row in ordinal_patient_ids.iterrows():
                patient_ids = row["patient_ids"]
                patient_demo = preprocessed.person_with_ages[preprocessed.person_with_ages["PERSON_ID"].isin(patient_ids)]
                demo_data = {"CONCEPT_ID": row["CONCEPT_ID"], "ORDINAL": row["ORDINAL"], "cluster": row["cluster"]}
                if not patient_demo.empty:
                    if "AGE" in patient_demo.columns:
                        ages = patient_demo["AGE"].dropna()
                        if len(ages) > 0:
                            demo_data["age_mean"] = float(ages.mean())
                            demo_data["age_std"] = float(ages.std()) if len(ages) > 1 else 0.0
                if "GENDER_CONCEPT_ID" in person_with_gender:
                    demo_data.update(summary_male_statistics(
                        person_with_gender[person_with_gender.PERSON_ID.isin(patient_ids)], min_cell_count))
                ordinal_demo_list.append(demo_data)
            
            if ordinal_demo_list:
                ordinal_demo_df = pd.DataFrame(ordinal_demo_list)
                ordinal_cluster_stats = ordinal_cluster_stats.merge(ordinal_demo_df, on=["CONCEPT_ID", "ORDINAL", "cluster"], how="left")
        
        ordinal_suffix_map = {1: "st", 2: "nd", 3: "rd"}
        ordinal_cluster_stats["ordinal_name_suffix"] = ordinal_cluster_stats["ORDINAL"].apply(lambda x: f"{x}{ordinal_suffix_map.get(x, 'th')}")
        ordinal_cluster_stats["ORIGINAL_CONCEPT_ID"] = ordinal_cluster_stats["CONCEPT_ID"]
        ordinal_cluster_stats["CONCEPT_ID"] = ordinal_cluster_stats["CONCEPT_ID"].astype(str).str.replace(r'\.0$', '', regex=True) + "_" + ordinal_cluster_stats["ORDINAL"].astype(str)
        ordinal_cluster_stats["CONCEPT_NAME"] = ordinal_cluster_stats["CONCEPT_NAME"] + " " + ordinal_cluster_stats["ordinal_name_suffix"]
        ordinal_cluster_stats["IS_ORDINAL"] = True
        
        if getattr(preprocessed, "unified_occurrence_rows", False):
            ordinal_cluster_stats = withhold_unsupported_occurrence_timing(
                ordinal_cluster_stats, ordinal_cluster_stats["patient_count"], min_cell_count, "first")
            ordinal_cluster_stats["OCCURRENCE"] = pd.array(ordinal_cluster_stats.ORDINAL, dtype="Int64")

        # Apply small cell suppression to count columns FIRST
        ordinal_cluster_stats["patient_count"] = apply_suppression_to_series(ordinal_cluster_stats["patient_count"], min_cell_count)
        ordinal_cluster_stats["total_cluster_patients"] = apply_suppression_to_series(ordinal_cluster_stats["total_cluster_patients"], min_cell_count)
        
        # Calculate prevalence AFTER suppression using suppressed counts
        ordinal_cluster_stats['prevalence'] = ordinal_cluster_stats['patient_count'] / ordinal_cluster_stats['total_cluster_patients']
        
        ordinal_cluster_stats = ordinal_cluster_stats.drop(columns=["ordinal_name_suffix"], errors="ignore")
        
        for col in cluster_stats.columns:
            if col not in ordinal_cluster_stats.columns:
                ordinal_cluster_stats[col] = None
        for col in ordinal_cluster_stats.columns:
            if col not in cluster_stats.columns:
                cluster_stats[col] = None
        
        if getattr(preprocessed, "unified_occurrence_rows", False):
            cluster_stats = normalize_summary_occurrences(cluster_stats)
            ordinal_cluster_stats = normalize_summary_occurrences(ordinal_cluster_stats, ordinal=True)
        summary_matrix = pd.concat([cluster_stats, ordinal_cluster_stats], ignore_index=True)
        logger.debug(f"Added {len(ordinal_cluster_stats):,} ordinal cluster rows")
    else:
        summary_matrix = cluster_stats
    
    pairwise_overlap = compute_pairwise_overlap_vectorized(
        feature_matrix,
        list(data_features["CONCEPT_ID"]) if "CONCEPT_ID" in data_features else top_concepts,
        patient_assignments,
        min_cell_count,
        concept_patients=overlap_patient_presence(preprocessed, data_features, summary_matrix, feature_matrix.index,
                                                 feature_matrix.columns),
        main_occurrence=getattr(preprocessed, "occurrence_mode", "all"),
        overlap_concept_limit=overlap_concept_limit,
        overlap_occurrences=overlap_occurrences,
    )
    
    result = {
        "k": k, "silhouette_score": silhouette, "cluster_sizes": cluster_sizes,
        "summary_matrix": summary_matrix, "pairwise_overlap": pairwise_overlap,
        "concepts_used": top_concepts, "total_patients": apply_small_cell_suppression(len(all_patients), min_cell_count),
        "patient_assignments": patient_assignments,
        "sampled": clustering_result.get("sampled", False),
        "algorithm": clustering_result.get("algorithm", "kmedoids"),
    }
    if generator_tables:
        try:
            with Timer(f"Computing patient burden for k={k}"):
                values = patient_burden_values
                if values is None:
                    values = compute_patient_burden_values(
                        df_exploded, preprocessed.df_target["PERSON_ID"]
                    )
                result["patient_burden"] = compute_patient_burden(
                    values, patient_assignments, min_cell_count
                )
        except Exception as exc:
            warnings.warn(f"Could not compute patient burden for k={k}: {exc}")
    return result


def overlap_patient_presence(preprocessed, data_features, summary_matrix, population, model_concepts=()):
    """Sparse presence for every retained main and actually saved ordinal row.

    Model feature selection controls fitting only. It must not remove concepts
    from the overlap export. Membership is still the fitted population, so the
    existing phi/diagonal population definitions remain unchanged.
    """
    from data.occurrences import occurrence_number, row_occurrence
    mode = occurrence_number(getattr(preprocessed, "occurrence_mode", "all"))
    target = preprocessed.df_target.copy()
    target["CONCEPT_ID"] = target.CONCEPT_ID.astype(str).str.replace(r"\.0$", "", regex=True)
    if "PREVALENCE" in target:
        target = target.loc[pd.to_numeric(target.PREVALENCE, errors="coerce").gt(0)]
    retained = (data_features.CONCEPT_ID if "CONCEPT_ID" in data_features else target.CONCEPT_ID)
    retained = [re.sub(r"\.0$", "", str(cid)) for cid in retained]
    # Keep every pre-existing model pair in its original orientation/order.
    ids = list(dict.fromkeys([str(cid) for cid in model_concepts] + retained))
    retained = set(ids)
    members = set(population)
    by_concept = {cid: set(group.PERSON_ID) & members for cid, group in target.groupby("CONCEPT_ID", sort=False)}
    result = {(cid, mode): by_concept.get(cid, set()) for cid in ids}
    if mode is not None or summary_matrix.empty:
        return result
    # The clustering summary already applies the actual-view ordinal eligibility
    # rule. Reuse those identities instead of inventing unexported repeat rows.
    requested = set()
    for row in summary_matrix.to_dict("records"):
        flag = row.get("IS_ORDINAL", False)
        derived = flag.strip().lower() in {"true", "1", "yes"} if isinstance(flag, str) else bool(flag) if pd.notna(flag) else False
        number = row_occurrence(row)
        if derived and number is not None:
            cid = re.sub(r"\.0$", "", str(row.get("ORIGINAL_CONCEPT_ID", row["CONCEPT_ID"])))
            if cid in retained:
                requested.add((cid, number))
    if requested:
        events = preprocessed.df_exploded
        events = events.loc[np.isfinite(pd.to_numeric(events.TIME_TO_EVENT, errors="coerce"))]
        counts = events.groupby(["CONCEPT_ID", "PERSON_ID"])["TIME_TO_EVENT"].nunique()
        counts_by_concept = {}
        for (cid, person), count in counts.items():
            counts_by_concept.setdefault(str(cid), []).append((person, count))
        for cid, number in sorted(requested):
            result[(cid, number)] = {person for person, count in counts_by_concept.get(cid, [])
                                     if count >= number and person in by_concept.get(cid, set())}
    return result


def compute_pairwise_overlap_vectorized(
    feature_matrix,
    concept_list,
    patient_assignments,
    min_cell_count,
    concept_patients=None,
    main_occurrence="all",
    overlap_concept_limit=_DEFAULT_OVERLAP_LIMIT,
    overlap_occurrences=None,
) -> pd.DataFrame:
    """Compute pairwise overlap coefficient, Jaccard and phi by distinct patient.
    
    Computes overlap for:
    - "overall": all patients
    - Per-cluster: patients in each cluster (C1, C2, etc.)
    """
    if overlap_concept_limit is _DEFAULT_OVERLAP_LIMIT:
        overlap_concept_limit = DEFAULT_PAIRWISE_OVERLAP_MAX_CONCEPTS
    overlap_concept_limit, overlap_occurrences = validate_overlap_options(overlap_concept_limit, overlap_occurrences)
    if concept_patients is None:
        concept_patients = {cid: set(feature_matrix[feature_matrix[cid] > 0].index) for cid in feature_matrix.columns}
    all_patient_ids = set(feature_matrix.index)
    concept_patients = {cid: set(people) & all_patient_ids for cid, people in concept_patients.items()}
    concept_ids = list(concept_patients)
    selected_concepts, coverage = select_overlap_rows(concept_patients, main_occurrence,
                                                     overlap_concept_limit, overlap_occurrences)
    pairwise_ids = set(selected_concepts)
    pairwise_positions = [(index, cid) for index, cid in enumerate(concept_ids) if cid in pairwise_ids]
    n_total = len(feature_matrix)
    pairwise_rows = []
    def fields(record, first, second):
        for side, cid in ((1, first), (2, second)):
            record[f"concept_id_{side}"] = cid[0] if isinstance(cid, tuple) else cid
            if isinstance(cid, tuple):
                record[f"occurrence_{side}"] = cid[1]
        return record
    
    # Helper function to compute overlap metrics for a set of patients
    def compute_overlap_for_group(group_name, group_patient_ids, group_size):
        rows = []
        for i, cid_i in enumerate(concept_ids):
            # Get patients with concept i that are in this group
            patients_i = concept_patients[cid_i] & group_patient_ids
            count_i = len(patients_i)
            
            # Self-overlap (diagonal)
            suppressed_count_i = apply_small_cell_suppression(count_i, min_cell_count)
            permitted_count_i = count_i if count_i == 0 or count_i >= min_cell_count else None
            rows.append(fields({
                "concept_id_1": cid_i, "concept_id_2": cid_i, "jaccard": 1.0, "phi_correlation": 1.0,
                "prevalence": suppressed_count_i / group_size if group_size > 0 else 0,
                "patient_count": suppressed_count_i, "patient_count_permitted": permitted_count_i,
                "group": group_name
            }, cid_i, cid_i))
            
            # Pairwise overlap with other concepts
            # Only the bounded pair family is quadratic; all other concepts
            # need just one diagonal record per group.
            for j, cid_j in pairwise_positions if cid_i in pairwise_ids else ():
                if j <= i:
                    continue
                patients_j = concept_patients[cid_j] & group_patient_ids
                
                intersection = len(patients_i & patients_j)
                union = len(patients_i | patients_j)
                jaccard = intersection / union if union > 0 else 0
                smaller = min(count_i, len(patients_j))
                permitted_shared = intersection if intersection == 0 or intersection >= min_cell_count else None
                permitted_smaller = smaller if smaller == 0 or smaller >= min_cell_count else None
                coefficient = (intersection / smaller if smaller > 0 and
                               permitted_shared is not None and permitted_smaller is not None else None)
                
                # Phi correlation calculation
                n_11 = intersection
                n_10 = len(patients_i - patients_j)
                n_01 = len(patients_j - patients_i)
                n_00 = group_size - n_11 - n_10 - n_01
                denom_term = (n_11 + n_10) * (n_11 + n_01) * (n_00 + n_10) * (n_00 + n_01)
                denom = math.sqrt(float(denom_term)) if denom_term > 0 else 0.0
                phi = (n_11 * n_00 - n_10 * n_01) / denom if denom > 0 else 0
                
                rows.append(fields({
                    "concept_id_1": cid_i, "concept_id_2": cid_j, 
                    "jaccard": float(jaccard), "phi_correlation": float(phi),
                    "overlap_coefficient": coefficient,
                    "co_occurrence_permitted": permitted_shared,
                    "smaller_concept_count": permitted_smaller,
                    "co_occurrence": apply_small_cell_suppression(int(intersection), min_cell_count),
                    "union": apply_small_cell_suppression(int(union), min_cell_count), 
                    "group": group_name
                }, cid_i, cid_j))
        return rows
    
    # Compute overall overlap
    pairwise_rows.extend(compute_overlap_for_group("overall", all_patient_ids, n_total))
    
    # Compute per-cluster overlap
    if patient_assignments is not None and not patient_assignments.empty:
        clusters = patient_assignments["cluster"].unique()
        for cluster in clusters:
            cluster_patient_ids = set(patient_assignments[patient_assignments["cluster"] == cluster]["PERSON_ID"])
            cluster_size = len(cluster_patient_ids)
            if cluster_size > 0:
                pairwise_rows.extend(compute_overlap_for_group(cluster, cluster_patient_ids, cluster_size))
        
    result = pd.DataFrame(pairwise_rows)
    result.attrs["overlap_count_policy"] = "actual-permitted-v1"
    result.attrs["min_cell_count"] = int(min_cell_count)
    result.attrs["pairwise_coverage"] = coverage
    return result
    

def compute_all_clusterings_parallel(
    preprocessed,
    data_features,
    data_initial,
    data_person,
    k_values,
    concept_limit,
    min_cell_count,
    max_parallel_jobs: int = 2,
    minibatch_kmeans_cutoff_patients: int = 50000,
    generator_tables: bool = True,
    patient_burden_values: Optional[pd.DataFrame] = None,
    clustering_status: Optional[Dict] = None,
    overlap_concept_limit=500,
    overlap_occurrences=None,
) -> Dict[int, Dict]:
    """Compute clustering for multiple k values.
    
    Args:
        max_parallel_jobs: Maximum number of parallel jobs. Set to 1 to disable parallelism
                          (useful for memory-constrained environments). Default is 2 to balance
                          speed and memory usage.
    """
    overlap_concept_limit, overlap_occurrences = validate_overlap_options(overlap_concept_limit, overlap_occurrences)
    # Sequential execution is more memory-efficient for large datasets
    # Each clustering run can use significant memory, so we limit parallelism
    if max_parallel_jobs > 1 and len(k_values) > 1:
        try:
            from joblib import Parallel, delayed
            # Limit to max_parallel_jobs to avoid OOM on servers
            n_jobs = min(max_parallel_jobs, len(k_values))
            logger.info(f"Computing clustering for k={k_values} with {n_jobs} parallel jobs...")
            results = Parallel(n_jobs=n_jobs, prefer="threads")(
                delayed(compute_clustering_for_k)(
                    preprocessed,
                    data_features,
                    data_initial,
                    data_person,
                    k,
                    concept_limit,
                    min_cell_count,
                    minibatch_kmeans_cutoff_patients,
                    generator_tables,
                    patient_burden_values,
                    clustering_status,
                    overlap_concept_limit,
                    overlap_occurrences,
                )
                for k in k_values
            )
            return {k: r for k, r in zip(k_values, results) if r is not None}
        except ImportError:
            logger.info("joblib not available, falling back to sequential execution")
    
    # Sequential execution (default for memory safety)
    results = {}
    for k in k_values:
        logger.info(f"Computing clustering for k={k}...")
        result = compute_clustering_for_k(
            preprocessed,
            data_features,
            data_initial,
            data_person,
            k,
            concept_limit,
            min_cell_count,
            minibatch_kmeans_cutoff_patients,
            generator_tables,
            patient_burden_values,
            clustering_status,
            overlap_concept_limit,
            overlap_occurrences,
        )
        if result is not None:
            results[k] = result
    return results


def compute_cluster_demographics_for_assignments(
    person_with_ages: pd.DataFrame,
    patient_assignments: Optional[pd.DataFrame],
    min_cell_count: int = DEFAULT_MIN_CELL_COUNT,
    person_with_gender: Optional[pd.DataFrame] = None,
) -> Dict[str, Dict]:
    """
    Compute per-cluster demographic summaries from patient assignments.

    Returns:
        Dict keyed by cluster label (e.g., "C1"), with patient_count, age stats, n, and male_proportion.
    """
    if (
        patient_assignments is None
        or patient_assignments.empty
        or "PERSON_ID" not in patient_assignments.columns
        or "cluster" not in patient_assignments.columns
    ):
        return {}
    if person_with_ages is None:
        person_with_ages = pd.DataFrame()
    if person_with_gender is None:
        person_with_gender = person_with_ages
    if person_with_ages.empty and person_with_gender.empty:
        return {}
    
    cluster_demographics = {}
    
    for cluster in sorted(patient_assignments["cluster"].dropna().unique()):
        cluster_patient_ids = patient_assignments[patient_assignments["cluster"] == cluster]["PERSON_ID"]
        if cluster_patient_ids.empty:
            continue
        
        cluster_persons = (person_with_ages[person_with_ages["PERSON_ID"].isin(cluster_patient_ids)]
                           if "PERSON_ID" in person_with_ages else pd.DataFrame())
        cluster_gender = (person_with_gender[person_with_gender["PERSON_ID"].isin(cluster_patient_ids)]
                          if "PERSON_ID" in person_with_gender else pd.DataFrame())
        if cluster_persons.empty and cluster_gender.empty:
            continue
        
        cluster_summary = {
            "patient_count": apply_small_cell_suppression(int(cluster_patient_ids.nunique()), min_cell_count)
        }
        
        if "AGE" in cluster_persons.columns:
            cluster_ages = cluster_persons["AGE"].dropna().values
            if len(cluster_ages) > 0:
                q1, q3 = np.percentile(cluster_ages, [25, 75])
                cluster_summary.update({
                    "age_mean": float(np.mean(cluster_ages)),
                    "age_median": float(np.median(cluster_ages)),
                    "age_std": float(np.std(cluster_ages)) if len(cluster_ages) > 1 else 0.0,
                    "age_q1": float(q1),
                    "age_q3": float(q3),
                    "n": apply_small_cell_suppression(int(len(cluster_ages)), min_cell_count)
                })
        
        male = summary_male_statistics(cluster_gender, min_cell_count)["male_proportion"]
        if np.isfinite(male):
            cluster_summary["male_proportion"] = male
        
        cluster_demographics[str(cluster)] = cluster_summary
    
    return cluster_demographics


def precompute_study_summary(
    study_path: str,
    output_path: Optional[str] = None,
    cluster_k_values: List[int] = [2, 3, 4, 5],
    concept_limit: Optional[int] = None,
    min_cell_count: int = DEFAULT_MIN_CELL_COUNT,
    max_parallel_jobs: int = 1,
    minibatch_kmeans_cutoff_patients: int = 50000,
    generator_tables: bool = True,
    preserve_target_population: bool = False,
    occurrence_mode: str = "all",
    time_origin_days: Optional[int] = None,
    overlap_concept_limit=500,
    overlap_occurrences=None,
) -> Dict:
    """Pre-compute all summary data for a study, removing patient-level information."""
    overlap_concept_limit, overlap_occurrences = validate_overlap_options(overlap_concept_limit, overlap_occurrences)
    if not isinstance(generator_tables, bool):
        raise TypeError("generator_tables must be True or False.")
    if not isinstance(preserve_target_population, bool):
        raise TypeError("preserve_target_population must be True or False.")
    from data.occurrences import normalize_occurrence, occurrence_number
    try:
        occurrence_mode = normalize_occurrence(occurrence_mode)
    except (TypeError, ValueError) as exc:
        raise ValueError("occurrence_mode must be 'all' or an occurrence from 1 to 10.") from exc
    setup_logging(verbose=True)
    total_start = time.time()
    
    study_path = Path(study_path)
    original_study_name = study_path.name
    declared_origin = {} if time_origin_days is None else {"time_origin_days": time_origin_days}
    origin, origin_recorded = read_time_origin_files(study_path, declared_origin)
    
    if output_path is None:
        output_path = study_path.parent / f"{original_study_name}_summary"
    else:
        output_path = Path(output_path)
    
    if output_path.resolve() == study_path.resolve():
        raise ValueError("Summary output must use a different folder from the patient-level input.")
    expected_csv_name = f"{output_path.name}.csv"
    if output_path.exists() and any(path.name != expected_csv_name for path in output_path.glob("*.csv")):
        raise ValueError("The output folder contains unrecognised CSV files. Use an empty output folder; existing files were not changed.")
    summary_study_name = output_path.name
    
    logger.info("=" * 60)
    logger.info(f"Pre-computing summary for: {study_path}")
    logger.info(f"Output directory: {output_path}")
    logger.info(f"Concept limit: {'all' if concept_limit is None else concept_limit}")
    logger.info(f"Min cell count: {min_cell_count}")
    logger.info(f"MiniBatchKMeans cutoff patients: {minibatch_kmeans_cutoff_patients}")
    logger.info("=" * 60)
    
    data_patients, data_features, data_initial, data_person, mapping_table = None, None, None, None, None
    
    with Timer("Loading parquet files"):
        if (study_path / "data_patients.parquet").exists():
            data_patients = pd.read_parquet(study_path / "data_patients.parquet", engine=PARQUET_ENGINE)
            data_patients = deserialize_json_columns(data_patients)
            logger.info(f"  data_patients: {len(data_patients):,} rows")
        if (study_path / "data_features.parquet").exists():
            data_features = pd.read_parquet(study_path / "data_features.parquet", engine=PARQUET_ENGINE)
            # Convert CONCEPT_ID to string for consistent merging throughout
            if "CONCEPT_ID" in data_features.columns:
                data_features["CONCEPT_ID"] = data_features["CONCEPT_ID"].astype(str).str.replace(r'\.0$', '', regex=True)
            logger.info(f"  data_features: {len(data_features):,} rows")
        if (study_path / "data_initial.parquet").exists():
            data_initial = pd.read_parquet(study_path / "data_initial.parquet", engine=PARQUET_ENGINE)
            logger.info(f"  data_initial: {len(data_initial):,} rows")
        if (study_path / "data_person.parquet").exists():
            data_person = pd.read_parquet(study_path / "data_person.parquet", engine=PARQUET_ENGINE)
            logger.info(f"  data_person: {len(data_person):,} rows")
        if (study_path / "complementaryMappingTable.parquet").exists():
            mapping_table = pd.read_parquet(study_path / "complementaryMappingTable.parquet", engine=PARQUET_ENGINE)
            logger.info(f"  complementaryMappingTable: {len(mapping_table):,} rows")
    
    if data_patients is None:
        raise ValueError(f"data_patients.parquet not found in {study_path}")
    if data_features is None:
        data_features = pd.DataFrame()
    if occurrence_mode != "all":
        # R writes an explicitly marked projection. Raw Python callers are
        # projected here as well; ranking a marked nth projection twice would
        # otherwise discard every record for n > 1.
        from data.occurrences import project_occurrences, feature_occurrence_view
        marked = data_patients.get("OCCURRENCE")
        projected = marked is not None and (data_patients.empty or marked.notna().any())
        if projected:
            if not (marked.notna() & marked.eq(occurrence_number(occurrence_mode))).all():
                raise ValueError("Patient OCCURRENCE values do not match occurrence_mode; use canonical raw records.")
        else:
            data_patients = project_occurrences(data_patients, occurrence_mode)
        if "CONCEPT_ID" in data_features:
            data_features = feature_occurrence_view(data_features, data_patients, occurrence_mode)
            if not projected:
                data_features = recount_occurrence_features(data_features, data_patients, data_initial)

    preprocessed = preprocess_data(data_patients, data_features, data_person, data_initial,
                                   preserve_target_population=preserve_target_population or occurrence_mode != "all")
    preprocessed.occurrence_mode = occurrence_mode
    preprocessed.time_origin_days = origin
    preprocessed.time_origin_recorded = origin_recorded

    # An explicit finite request is a completeness promise. Compute its exact
    # model population and saved ordinal family before touching any output;
    # reuse these results below rather than fitting a second model.
    clustering_status = {}
    preflight_results = None
    if overlap_occurrences is not None and overlap_concept_limit is not None:
        preflight_results = compute_all_clusterings_parallel(
            preprocessed, data_features, data_initial, data_person, cluster_k_values,
            concept_limit, min_cell_count, max_parallel_jobs,
            minibatch_kmeans_cutoff_patients=minibatch_kmeans_cutoff_patients,
            generator_tables=generator_tables, clustering_status=clustering_status,
            overlap_concept_limit=overlap_concept_limit, overlap_occurrences=overlap_occurrences,
        )

    generated_files = {}
    generator_files = []
    output_status = {}

    def record_output(name, status, reason=""):
        output_status[name] = {"name": name, "status": status, "reason": reason}

    output_path.mkdir(parents=True, exist_ok=True)
    (output_path / expected_csv_name).unlink(missing_ok=True)

    # Remove only files owned by these additions so a retry cannot publish stale tables.
    for name in ("first_occurrence_summaries.parquet", "occurrence_counts.parquet", "patient_burden.parquet", "pairwise_timing.parquet"):
        (output_path / name).unlink(missing_ok=True)
    for path in output_path.glob("clustering_k*_patient_burden.parquet"):
        if re.fullmatch(r"clustering_k[0-9]+_patient_burden\.parquet", path.name):
            path.unlink()

    def write_additional_table(name, build_table, generator=False):
        path = output_path / f"{name}.parquet"
        temporary = path.with_suffix(".parquet.tmp")
        try:
            with Timer(f"Generating {path.name}"):
                table = build_table()
                stamp_time_origin(table, preprocessed)
                table.to_parquet(temporary, engine=PARQUET_ENGINE, index=False)
                temporary.replace(path)
            generated_files[name] = str(path)
            if generator:
                generator_files.append(path.name)
            record_output(name, "written")
        except Exception as exc:
            temporary.unlink(missing_ok=True)
            record_output(name, "failed", "Generation failed. See the local warning.")
            warnings.warn(f"Could not export {path.name}: {exc}")

    if mapping_table is not None:
        mapping_table.to_parquet(output_path / "complementaryMappingTable.parquet", engine=PARQUET_ENGINE)
        generated_files["mapping_table"] = str(output_path / "complementaryMappingTable.parquet")
        record_output("mapping_table", "written")
        logger.info("✓ Copied complementaryMappingTable.parquet")
    
    # NOTE: data_features.parquet is intentionally NOT copied to summary output
    # It contains patient-level data that is not privacy-safe.
    # All needed aggregated data is in concept_summaries.parquet with small cell suppression applied.
    
    concept_summaries = compute_concept_summaries_vectorized(preprocessed, data_features, min_cell_count)
    stamp_time_origin(concept_summaries, preprocessed)
    if not concept_summaries.empty:
        concept_summaries.to_parquet(output_path / "concept_summaries.parquet", engine=PARQUET_ENGINE)
        generated_files["concept_summaries"] = str(output_path / "concept_summaries.parquet")
        logger.info(f"✓ Generated concept_summaries.parquet: {len(concept_summaries):,} rows")
        record_output("concept_summaries", "written")
    else:
        record_output("concept_summaries", "skipped", "No retained target events.")
    
    ordinal_summaries = (pd.DataFrame() if occurrence_mode != "all" else
                        compute_ordinal_summaries_vectorized(preprocessed, data_features, data_patients, min_cell_count))
    stamp_time_origin(ordinal_summaries, preprocessed)
    if not ordinal_summaries.empty:
        ordinal_summaries.to_parquet(output_path / "ordinal_summaries.parquet", engine=PARQUET_ENGINE)
        generated_files["ordinal_summaries"] = str(output_path / "ordinal_summaries.parquet")
        logger.info(f"✓ Generated ordinal_summaries.parquet: {len(ordinal_summaries):,} rows")
        record_output("ordinal_summaries", "written")
    else:
        record_output("ordinal_summaries", "skipped", "No repeated occurrences meet the ordinal rule.")

    write_additional_table("first_occurrence_summaries", lambda: selected_timing_summaries(
        preprocessed, min_cell_count
    ))

    patient_burden_values = None
    if generator_tables:
        write_additional_table("occurrence_counts", lambda: compute_occurrence_counts(
            preprocessed.df_exploded, min_cell_count
        ), generator=True)
        try:
            with Timer("Computing patient burden measures"):
                patient_burden_values = compute_patient_burden_values(
                    preprocessed.df_exploded, preprocessed.df_target["PERSON_ID"]
                )
        except Exception as exc:
            record_output("patient_burden", "failed", "Patient burden computation failed. See the local warning.")
            warnings.warn(f"Could not compute patient burden measures: {exc}")
        if patient_burden_values is not None:
            write_additional_table("patient_burden", lambda: compute_patient_burden(
                patient_burden_values, min_cell_count=min_cell_count
            ), generator=True)
        write_additional_table("pairwise_timing", lambda: compute_pairwise_timing(
            preprocessed.df_exploded, min_cell_count
        ), generator=True)
    else:
        record_output("generator_tables", "skipped", "Disabled by generator_tables=False.")

    with Timer("Computing study demographics"):
        study_demographics = {"target_patients": preprocessed.total_target_patients}
        study_demographics["control_patients"] = data_patients[data_patients["COHORT_DEFINITION_ID"] == "control"]["PERSON_ID"].nunique()
        if not preprocessed.person_with_ages.empty and "AGE" in preprocessed.person_with_ages.columns:
            ages = preprocessed.person_with_ages["AGE"].dropna()
            if len(ages) > 0:
                study_demographics["age_mean"] = float(ages.mean())
                study_demographics["age_median"] = float(ages.median())
                study_demographics["age_std"] = float(ages.std())
        male = summary_male_statistics(preprocessed.person_with_gender, min_cell_count)["male_proportion"]
        if np.isfinite(male):
            study_demographics["male_proportion"] = male
    
    with Timer(f"Computing clustering for k={cluster_k_values}"):
        if preflight_results is None:
            clustering_results = compute_all_clusterings_parallel(
                preprocessed,
                data_features,
                data_initial,
                data_person,
                cluster_k_values,
                concept_limit,
                min_cell_count,
                max_parallel_jobs,
                minibatch_kmeans_cutoff_patients=minibatch_kmeans_cutoff_patients,
                generator_tables=generator_tables,
                patient_burden_values=patient_burden_values,
                clustering_status=clustering_status,
                overlap_concept_limit=overlap_concept_limit,
                overlap_occurrences=overlap_occurrences,
            )
        else:
            clustering_results = preflight_results
        for k in cluster_k_values:
            if k not in clustering_results:
                outcome = clustering_status.get(k, {"status": "failed", "reason": "No clustering output was produced."})
                record_output(f"clustering_k{k}", outcome["status"], outcome["reason"])
        if generator_tables:
            # The viewer discovers k values from filenames as well as metadata.
            for path in output_path.glob("clustering_k*.parquet"):
                match = re.fullmatch(
                    r"clustering_k([0-9]+)_(summary|pairwise_overlap|patient_burden)\.parquet",
                    path.name,
                )
                if match and int(match.group(1)) not in clustering_results:
                    path.unlink()
        for k, result in clustering_results.items():
            # Ensure CONCEPT_ID is string to avoid mixed type issues with PyArrow
            summary_df = result["summary_matrix"].copy()
            stamp_time_origin(summary_df, preprocessed)
            if "CONCEPT_ID" in summary_df.columns:
                summary_df["CONCEPT_ID"] = summary_df["CONCEPT_ID"].astype(str)
            if "ORIGINAL_CONCEPT_ID" in summary_df.columns:
                summary_df["ORIGINAL_CONCEPT_ID"] = summary_df["ORIGINAL_CONCEPT_ID"].astype(str)
            summary_df.to_parquet(output_path / f"clustering_k{k}_summary.parquet", engine=PARQUET_ENGINE)
            generated_files[f"clustering_k{k}_summary"] = str(output_path / f"clustering_k{k}_summary.parquet")
            record_output(f"clustering_k{k}_summary", "written")
            if "pairwise_overlap" in result and not result["pairwise_overlap"].empty:
                stamp_time_origin(result["pairwise_overlap"], preprocessed)
                result["pairwise_overlap"].to_parquet(output_path / f"clustering_k{k}_pairwise_overlap.parquet", engine=PARQUET_ENGINE)
                generated_files[f"clustering_k{k}_pairwise_overlap"] = str(output_path / f"clustering_k{k}_pairwise_overlap.parquet")
                record_output(f"clustering_k{k}_pairwise_overlap", "written")
            if generator_tables and "patient_burden" in result:
                write_additional_table(f"clustering_k{k}_patient_burden", lambda: result["patient_burden"], generator=True)
            elif generator_tables:
                record_output(f"clustering_k{k}_patient_burden", "failed", "Patient burden computation failed. See the local warning.")
            logger.info(f"✓ k={k}: silhouette={result['silhouette_score']:.3f}, patients={result['total_patients']}")
        clustering_metadata = {
            k: {
                "silhouette_score": r["silhouette_score"],
                "cluster_sizes": r["cluster_sizes"],
                "total_patients": r["total_patients"],
                "concepts_used_count": len(r["concepts_used"]),
                "sampled": bool(r.get("sampled", False)),
                "algorithm": str(r.get("algorithm", "kmedoids")),
                "overlap_coverage": r.get("pairwise_overlap", pd.DataFrame()).attrs.get("pairwise_coverage", {}),
            }
            for k, r in clustering_results.items()
        }
    
    demographics_data = {"overall": {}, "clusters": {}, "clusters_by_k": {}, "clusters_best_k": None}
    if not preprocessed.person_with_ages.empty or not preprocessed.person_with_gender.empty:
        with Timer("Computing demographic distributions"):
            if "AGE" in preprocessed.person_with_ages.columns:
                ages = preprocessed.person_with_ages["AGE"].dropna().values
                if len(ages) > 0:
                    age_bins = list(range(0, 110, 10))
                    age_hist, _ = np.histogram(ages, bins=age_bins)
                    q1, q3 = np.percentile(ages, [25, 75])
                    demographics_data["overall"]["age_histogram"] = {
                        "bins": [f"{age_bins[i]}-{age_bins[i+1]}" for i in range(len(age_bins)-1)],
                        "counts": [apply_small_cell_suppression(int(c), min_cell_count) for c in age_hist],
                        "mean": float(np.mean(ages)), "median": float(np.median(ages)), "std": float(np.std(ages)),
                        "q1": float(q1), "q3": float(q3), "n": apply_small_cell_suppression(len(ages), min_cell_count)
                    }
            if "GENDER_CONCEPT_ID" in preprocessed.person_with_gender.columns:
                person_df = preprocessed.person_with_gender.dropna(subset=["PERSON_ID"]).drop_duplicates("PERSON_ID", keep="last")
                person_df = person_df.dropna(subset=["GENDER_CONCEPT_ID"])
                demographics_data["overall"]["sex_distribution"] = {
                    "male": apply_small_cell_suppression(int((person_df["GENDER_CONCEPT_ID"] == 8507).sum()), min_cell_count),
                    "female": apply_small_cell_suppression(int((person_df["GENDER_CONCEPT_ID"] == 8532).sum()), min_cell_count),
                    "total": apply_small_cell_suppression(len(person_df), min_cell_count)
                }
            if clustering_results:
                best_k = max(clustering_results.keys(), key=lambda k: clustering_results[k].get("silhouette_score", 0))
                demographics_data["clusters_best_k"] = int(best_k)
                
                for k, result in clustering_results.items():
                    patient_assignments = result.get("patient_assignments")
                    cluster_demo = compute_cluster_demographics_for_assignments(
                        preprocessed.person_with_ages,
                        patient_assignments,
                        min_cell_count,
                        person_with_gender=preprocessed.person_with_gender,
                    )
                    if cluster_demo:
                        demographics_data["clusters_by_k"][str(k)] = cluster_demo
                
                # Backward compatibility: keep top-level "clusters" as best-k demographics.
                best_k_key = str(best_k)
                if best_k_key in demographics_data["clusters_by_k"]:
                    demographics_data["clusters"] = demographics_data["clusters_by_k"][best_k_key]
    
    study_demographics["distributions"] = demographics_data
    
    # Calculate number of unique main concepts (non-ordinal)
    # concept_summaries only contains main concepts (ordinals are in ordinal_summaries)
    # Count unique CONCEPT_ID values (same concept may appear multiple times if it has multiple HERITAGE values)
    significant_concepts_count = 0
    if not concept_summaries.empty and "CONCEPT_ID" in concept_summaries.columns:
        # Count unique CONCEPT_ID values (main concepts only)
        # Note: same CONCEPT_ID may appear multiple times with different HERITAGE values
        significant_concepts_count = concept_summaries["CONCEPT_ID"].nunique()
        logger.info(f"Counted {significant_concepts_count:,} unique main concepts (significant concepts)")
    
    with Timer("Saving metadata"):
        metadata = {
            "study_name": summary_study_name, "original_study_name": original_study_name, "source_path": str(study_path),
            "mode": "summary", "demographics": study_demographics, "clustering": clustering_metadata,
            "cluster_k_values": ([k for k in cluster_k_values if k in clustering_results]
                                 if generator_tables else cluster_k_values),
            "concept_limit": concept_limit, "min_cell_count": min_cell_count,
            "overlap_coverage": {"concept_limit": overlap_concept_limit, "occurrences": overlap_occurrences},
            "significant_concepts": significant_concepts_count,
            "minibatch_kmeans_cutoff_patients": int(minibatch_kmeans_cutoff_patients),
        }
        if occurrence_mode != "all" or preserve_target_population:
            metadata["occurrence_mode"] = occurrence_mode
        if origin_recorded:
            metadata["time_origin_days"] = origin
        if generator_tables:
            metadata["generator_tables"] = {"version": 1, "files": sorted(generator_files)}
        metadata["timing_views"] = {
            timing: f"{table}.parquet"
            for timing, table in (("all", "concept_summaries"), ("first", "first_occurrence_summaries"))
            if table in generated_files
        }
    
    # Only the package's legacy, one-row study metadata CSV may be copied.
    metadata_csv = study_path / f"{original_study_name}.csv"
    expected_columns = ["study", "target_patients", "control_patients", "chi2y_count"]
    if metadata_csv.exists():
        try:
            csv_df = pd.read_csv(metadata_csv)
            if len(csv_df) != 1 or set(csv_df.columns) != set(expected_columns):
                raise ValueError("Expected one row with the four study metadata columns.")
            if csv_df.iloc[0]["study"] != original_study_name:
                raise ValueError("Study label does not match the input folder.")
            counts = csv_df[expected_columns[1:]].apply(pd.to_numeric, errors="raise")
            numeric = counts.to_numpy(dtype=float)
            if not np.isfinite(numeric).all() or (numeric < 0).any() or (numeric != np.floor(numeric)).any():
                raise ValueError("Study counts must be nonnegative whole numbers.")
            csv_df = csv_df[expected_columns].copy()
            csv_df["study"] = summary_study_name
            output_csv = output_path / f"{summary_study_name}.csv"
            csv_df.to_csv(output_csv, index=False)
            generated_files["csv"] = str(output_csv)
            record_output("csv", "written")
        except Exception as exc:
            record_output("csv", "failed", "Study metadata CSV failed validation and was not copied.")
            warnings.warn(f"Study metadata CSV was not copied: {exc}")
    if any(path != metadata_csv for path in study_path.glob("*.csv")):
        record_output("ancillary_csv", "skipped", "Unrecognised CSV files were not copied.")

    desc_file = study_path / "desc.txt"
    if desc_file.exists():
        import shutil
        shutil.copy(desc_file, output_path / "desc.txt")
        generated_files["desc"] = str(output_path / "desc.txt")
        record_output("desc", "written")
        logger.info("✓ Copied desc.txt")
    
    record_output("metadata", "written")
    partial = any(row["status"] == "failed" for row in output_status.values()) or any(
        row["name"].startswith("clustering_k") and row["status"] == "skipped"
        for row in output_status.values()
    )
    status = {"state": "partial" if partial else "complete", "outputs": list(output_status.values())}
    metadata["export_status"] = status
    with open(output_path / "metadata.json", "w") as f:
        json.dump(metadata, f, indent=2)
    generated_files["metadata"] = str(output_path / "metadata.json")
    logger.info("✓ Generated metadata.json")

    total_elapsed = time.time() - total_start
    logger.info("=" * 60)
    logger.info("Summary export %s.", status["state"])
    logger.info(f"Output: {output_path}")
    logger.info(f"Files generated: {len(generated_files)}")
    logger.info(f"Total time: {total_elapsed:.2f}s")
    logger.info("=" * 60)
    
    print(f"Pre-computing summary for: {study_path}")
    print(f"Output directory: {output_path}")
    
    return {"output_path": str(output_path), "files": generated_files, "metadata": metadata, "status": status}


# Legacy wrappers
def compute_time_distribution_summary(times: np.ndarray, n_bins: int = 50) -> Dict:
    return compute_time_stats_vectorized(times)


def compute_concept_summaries(data_patients, data_features, data_person, data_initial=None, min_cell_count=DEFAULT_MIN_CELL_COUNT):
    data_patients = deserialize_json_columns(data_patients)
    preprocessed = preprocess_data(data_patients, data_features, data_person, data_initial)
    return compute_concept_summaries_vectorized(preprocessed, data_features, min_cell_count)


def compute_ordinal_summaries(data_patients, data_features, data_person, data_initial=None, min_cell_count=DEFAULT_MIN_CELL_COUNT):
    data_patients = deserialize_json_columns(data_patients)
    preprocessed = preprocess_data(data_patients, data_features, data_person, data_initial)
    return compute_ordinal_summaries_vectorized(preprocessed, data_features, data_patients, min_cell_count)


if __name__ == "__main__":
    import sys
    if len(sys.argv) < 2:
        print("Usage: python -m precompute.summarize <study_path> [output_path]")
        sys.exit(1)
    study_path = sys.argv[1]
    output_path = sys.argv[2] if len(sys.argv) > 2 else None
    result = precompute_study_summary(study_path, output_path)
    print(f"\nGenerated files: {list(result['files'].keys())}")
