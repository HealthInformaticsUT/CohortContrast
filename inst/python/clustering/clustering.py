"""
Patient clustering functions.
"""

from typing import TYPE_CHECKING, Dict, List, Optional, Tuple
import hashlib
import json
import numpy as np
import pandas as pd

if TYPE_CHECKING:
    from sklearn.decomposition import PCA
    from sklearn.preprocessing import StandardScaler

from config.constants import CLUSTER_COLORS
from utils.helpers import normalize_concept_id, get_unique_occurrences
from data.time_origin import validate_time_origin


# =============================================================================
# Clustering Cache
# =============================================================================

_clustering_cache: Dict[str, Dict] = {}
_MAX_CACHE_SIZE = 10  # Keep last 10 clustering results
_LARGE_COHORT_PATIENT_THRESHOLD = 20000
_LARGE_COHORT_MATRIX_THRESHOLD = 50000000
_MIN_SAMPLED_CLUSTERING_SAMPLE_SIZE = 3000
_CLUSTER_ASSIGN_BATCH_SIZE = 5000
_CLUSTERING_RANDOM_STATE = 42
_MINIBATCH_KMEANS_CUTOFF_PATIENTS = 50000
_MINIBATCH_KMEANS_BATCH_SIZE = 4096


def _compute_cache_key(
    data_patients: pd.DataFrame,
    dashboard_data: List[Dict],
    concept_limit: int,
    cluster_range: Tuple[int, int],
    time_window: int,
    k_value: Optional[int]
) -> str:
    """
    Compute a hash key for caching clustering results.
    
    Args:
        data_patients: Patient data DataFrame
        dashboard_data: List of concept dictionaries
        concept_limit: Number of concepts to use
        cluster_range: Range of cluster counts to try
        time_window: Time window for events
        k_value: Fixed k value (if any)
        
    Returns:
        Hash string for cache lookup
    """
    # Create a hashable representation of inputs
    hash_parts = []
    
    # Hash data_patients shape and sample of content
    hash_parts.append(f"patients:{len(data_patients)}")
    if not data_patients.empty:
        # Use sorted unique concept IDs and patient count as proxy
        concept_ids = sorted(data_patients['CONCEPT_ID'].astype(str).unique()[:100].tolist())
        hash_parts.append(f"concepts:{','.join(concept_ids)}")
        patient_count = data_patients['PERSON_ID'].nunique()
        hash_parts.append(f"patient_count:{patient_count}")
    
    # Hash dashboard_data (concept IDs that are active)
    active_ids = sorted([
        str(item.get('CONCEPT_ID') or item.get('_concept_id', ''))
        for item in dashboard_data
        if item.get('_show', True)
    ][:100])
    hash_parts.append(f"active:{','.join(active_ids)}")
    
    # Hash parameters
    hash_parts.append(f"limit:{concept_limit}")
    hash_parts.append(f"range:{cluster_range}")
    hash_parts.append(f"window:{time_window}")
    hash_parts.append(f"k:{k_value}")
    hash_parts.append("sampling:v2")
    
    # Compute hash
    hash_string = "|".join(hash_parts)
    return hashlib.md5(hash_string.encode()).hexdigest()


def clear_clustering_cache():
    """Clear the clustering cache."""
    global _clustering_cache
    _clustering_cache.clear()


def build_patient_feature_matrix(
    events_df: pd.DataFrame,
    all_patients: List[int],
    time_col: str = "TIME_OFFSET",
    time_origin_days: int = 0,
) -> pd.DataFrame:
    """Build unweighted clustering features from patient event data.

    For each concept, this produces three patient-level features:
    presence, log-count, and earliness based on first occurrence time.
    """
    time_origin_days = validate_time_origin(time_origin_days)
    if events_df.empty:
        return pd.DataFrame(index=pd.Index(all_patients, name="PERSON_ID"))

    grouped = events_df.groupby(["PERSON_ID", "CONCEPT_ID"])

    count_df = grouped.size().reset_index(name="count")
    first_time_df = grouped[time_col].min().reset_index(name="first_time")
    stats_df = count_df.merge(first_time_df, on=["PERSON_ID", "CONCEPT_ID"])

    stats_df["presence"] = 1.0
    stats_df["log_count"] = np.log1p(stats_df["count"])
    reference_time = stats_df["first_time"] + time_origin_days
    stats_df["earliness"] = 1.0 / (1.0 + reference_time / 30.0)

    presence_pivot = stats_df.pivot_table(
        index="PERSON_ID",
        columns="CONCEPT_ID",
        values="presence",
        fill_value=0.0,
    )
    presence_pivot.columns = [f"presence_{c}" for c in presence_pivot.columns]

    logcount_pivot = stats_df.pivot_table(
        index="PERSON_ID",
        columns="CONCEPT_ID",
        values="log_count",
        fill_value=0.0,
    )
    logcount_pivot.columns = [f"logcount_{c}" for c in logcount_pivot.columns]

    earliness_pivot = stats_df.pivot_table(
        index="PERSON_ID",
        columns="CONCEPT_ID",
        values="earliness",
        fill_value=0.0,
    )
    earliness_pivot.columns = [f"earliness_{c}" for c in earliness_pivot.columns]

    feature_df = pd.concat([presence_pivot, logcount_pivot, earliness_pivot], axis=1)
    all_patients_index = pd.Index(all_patients, name="PERSON_ID")
    feature_df = feature_df.reindex(all_patients_index, fill_value=0.0)

    feature_df = feature_df.loc[:, feature_df.std() > 1e-10]
    return feature_df.astype(np.float32)


def _should_use_sampled_clustering(num_patients: int, num_features: int) -> bool:
    """Detect cohorts that are too large for full PAM clustering."""
    return (
        num_patients > _LARGE_COHORT_PATIENT_THRESHOLD
        or (num_patients * max(num_features, 1)) > _LARGE_COHORT_MATRIX_THRESHOLD
    )


def _compute_sample_size(num_patients: int, num_features: int) -> int:
    """Choose the largest sample that stays within the matrix-size threshold."""
    if num_features <= 0:
        return min(num_patients, _MIN_SAMPLED_CLUSTERING_SAMPLE_SIZE)

    max_threshold_sample = max(2, _LARGE_COHORT_MATRIX_THRESHOLD // num_features)
    return min(
        num_patients,
        max(_MIN_SAMPLED_CLUSTERING_SAMPLE_SIZE, int(max_threshold_sample)),
    )


def _select_training_indices(num_patients: int, num_features: int, sampled: bool) -> np.ndarray:
    """Select the patient indices used to fit the clustering model."""
    sample_size = _compute_sample_size(num_patients, num_features)
    if not sampled or num_patients <= sample_size:
        return np.arange(num_patients)

    rng = np.random.default_rng(_CLUSTERING_RANDOM_STATE)
    return np.sort(rng.choice(num_patients, size=sample_size, replace=False))


def _nearest_representative_labels(points: np.ndarray, representatives: np.ndarray) -> np.ndarray:
    """Assign rows to the nearest representative in Euclidean PCA space."""
    deltas = points[:, None, :] - representatives[None, :, :]
    distances = np.sum(deltas * deltas, axis=2)
    return np.argmin(distances, axis=1)


def _assign_sampled_clusters_to_full_cohort(
    feature_df: pd.DataFrame,
    scaler: "StandardScaler",
    pca: "PCA",
    representatives: np.ndarray,
    batch_size: int = _CLUSTER_ASSIGN_BATCH_SIZE,
) -> np.ndarray:
    """Transform the full cohort in batches and assign to learned representatives."""
    labels = []

    for start in range(0, len(feature_df), batch_size):
        batch = feature_df.iloc[start:start + batch_size].to_numpy(dtype=np.float32, copy=False)
        batch_scaled = scaler.transform(batch)
        batch_pca = pca.transform(batch_scaled)
        labels.append(_nearest_representative_labels(batch_pca, representatives))

    return np.concatenate(labels) if labels else np.array([], dtype=int)


def _cluster_feature_matrix_once(
    feature_df: pd.DataFrame,
    cluster_range: Tuple[int, int],
    pca_components: int,
    k_value: Optional[int],
    sampled: bool,
) -> Dict:
    """Cluster a feature matrix, optionally training on a sampled subset only."""
    from sklearn.decomposition import PCA
    from sklearn.preprocessing import StandardScaler
    from sklearn_extra.cluster import KMedoids
    from sklearn.metrics import silhouette_score

    num_patients = len(feature_df)
    if num_patients < 2:
        raise ValueError("Need at least two patients for clustering")

    train_indices = _select_training_indices(num_patients, len(feature_df.columns), sampled)
    train_df = feature_df.iloc[train_indices]
    X_train = train_df.to_numpy(dtype=np.float32, copy=False)

    scaler = StandardScaler()
    X_scaled_train = scaler.fit_transform(X_train)

    n_components = min(pca_components, X_scaled_train.shape[1], X_scaled_train.shape[0] - 1)
    if n_components < 1:
        raise ValueError("Need at least one PCA component for clustering")

    pca = PCA(n_components=n_components)
    X_pca_train = pca.fit_transform(X_scaled_train)

    if k_value is not None:
        optimal_k = k_value
        best_silhouette = None
    else:
        min_k, max_k = cluster_range
        silhouette_scores = []

        for k in range(min_k, max_k + 1):
            if k >= len(train_indices):
                break
            try:
                model = KMedoids(n_clusters=k, random_state=_CLUSTERING_RANDOM_STATE, method="pam")
                labels = model.fit_predict(X_pca_train)
                if len(set(labels)) > 1:
                    silhouette_scores.append((k, float(silhouette_score(X_pca_train, labels))))
            except Exception:
                continue

        if silhouette_scores:
            optimal_k, best_silhouette = max(silhouette_scores, key=lambda x: x[1])
        else:
            optimal_k = min_k
            best_silhouette = 0.0

    if optimal_k >= len(train_indices):
        optimal_k = max(2, len(train_indices) - 1)
    if optimal_k < 2:
        raise ValueError("Need at least two training patients for clustering")

    kmedoids = KMedoids(n_clusters=optimal_k, random_state=_CLUSTERING_RANDOM_STATE, method="pam")

    if sampled:
        kmedoids.fit(X_pca_train)
        training_labels = kmedoids.labels_
        representatives = getattr(kmedoids, "cluster_centers_", None)
        if representatives is None:
            representatives = X_pca_train[kmedoids.medoid_indices_]
        full_labels = _assign_sampled_clusters_to_full_cohort(feature_df, scaler, pca, np.asarray(representatives))
    else:
        full_labels = kmedoids.fit_predict(X_pca_train)
        training_labels = full_labels

    if best_silhouette is None:
        if len(set(training_labels)) > 1 and len(X_pca_train) > len(set(training_labels)):
            best_silhouette = float(silhouette_score(X_pca_train, training_labels))
        else:
            best_silhouette = 0.0

    return {
        "cluster_labels": full_labels,
        "best_silhouette_score": best_silhouette,
        "optimal_cluster_count": optimal_k,
        "sampled": sampled,
        "algorithm": "kmedoids",
    }


def _cluster_feature_matrix_minibatch(
    feature_df: pd.DataFrame,
    cluster_range: Tuple[int, int],
    pca_components: int,
    k_value: Optional[int],
) -> Dict:
    """Cluster a feature matrix with MiniBatchKMeans for large cohorts."""
    from sklearn.decomposition import PCA
    from sklearn.preprocessing import StandardScaler
    from sklearn.cluster import MiniBatchKMeans
    from sklearn.metrics import silhouette_score

    num_patients = len(feature_df)
    if num_patients < 2:
        raise ValueError("Need at least two patients for clustering")

    X = feature_df.to_numpy(dtype=np.float32, copy=False)
    scaler = StandardScaler()
    X_scaled = scaler.fit_transform(X)

    n_components = min(pca_components, X_scaled.shape[1], X_scaled.shape[0] - 1)
    if n_components < 1:
        raise ValueError("Need at least one PCA component for clustering")

    pca = PCA(n_components=n_components)
    X_pca = pca.fit_transform(X_scaled)

    if k_value is not None:
        candidate_k = [k_value]
    else:
        min_k, max_k = cluster_range
        candidate_k = list(range(min_k, max_k + 1))

    best = None
    best_score = float("-inf")
    batch_size = min(_MINIBATCH_KMEANS_BATCH_SIZE, max(1024, len(X_pca) // 20))

    for k in candidate_k:
        if k <= 1 or k >= len(X_pca):
            continue
        model = MiniBatchKMeans(
            n_clusters=k,
            random_state=_CLUSTERING_RANDOM_STATE,
            batch_size=batch_size,
            n_init=10,
            reassignment_ratio=0.01,
        )
        labels = model.fit_predict(X_pca)
        if len(set(labels)) > 1 and len(X_pca) > len(set(labels)):
            score = float(silhouette_score(X_pca, labels))
        else:
            score = 0.0

        if k_value is not None:
            return {
                "cluster_labels": labels,
                "best_silhouette_score": score,
                "optimal_cluster_count": k,
                "sampled": False,
                "algorithm": "minibatch_kmeans",
            }

        if score > best_score:
            best_score = score
            best = (k, labels)

    if best is None:
        raise ValueError("No valid k found for MiniBatchKMeans clustering")

    optimal_k, cluster_labels = best
    return {
        "cluster_labels": cluster_labels,
        "best_silhouette_score": best_score,
        "optimal_cluster_count": optimal_k,
        "sampled": False,
        "algorithm": "minibatch_kmeans",
    }


def cluster_patient_features(
    feature_df: pd.DataFrame,
    cluster_range: Tuple[int, int] = (2, 5),
    pca_components: int = 20,
    k_value: Optional[int] = None,
    minibatch_kmeans_cutoff_patients: int = _MINIBATCH_KMEANS_CUTOFF_PATIENTS,
) -> Dict:
    """Cluster patient features with automatic algorithm selection by cohort size."""
    if feature_df.empty or len(feature_df.columns) == 0:
        return {
            "cluster_labels": np.array([], dtype=int),
            "best_silhouette_score": 0.0,
            "optimal_cluster_count": 2,
            "sampled": False,
            "algorithm": "kmedoids",
        }

    if len(feature_df) > minibatch_kmeans_cutoff_patients:
        return _cluster_feature_matrix_minibatch(
            feature_df,
            cluster_range=cluster_range,
            pca_components=pca_components,
            k_value=k_value,
        )

    prefer_sampled = _should_use_sampled_clustering(len(feature_df), len(feature_df.columns))
    mode_candidates = [True] if prefer_sampled else [False, True]
    last_error = None

    for sampled in mode_candidates:
        try:
            return _cluster_feature_matrix_once(
                feature_df,
                cluster_range=cluster_range,
                pca_components=pca_components,
                k_value=k_value,
                sampled=sampled,
            )
        except Exception as exc:
            last_error = exc
            if sampled:
                raise

    if last_error is not None:
        raise last_error

    return {
        "cluster_labels": np.array([], dtype=int),
        "best_silhouette_score": 0.0,
        "optimal_cluster_count": 2,
        "sampled": False,
        "algorithm": "kmedoids",
    }


def _patient_clinical_keys(patients, clinical_key):
    """Normalize repeated plain clinical triples without copying whole rows."""
    columns = ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE")
    def original():
        return [clinical_key(row) for row in patients.to_dict("records")]
    if (type(patients) is not pd.DataFrame or patients.empty or
            not patients.columns.is_unique or not all(column in patients for column in columns)):
        return original()
    values = [patients[column].tolist() for column in columns]
    # Keep mixed types, nulls, extension/custom scalars and signed zero on the
    # established path. Raw equality must never collapse distinct text keys.
    for items in values:
        types = {type(value) for value in items}
        if len(types) != 1 or next(iter(types)) not in (str, int, float, bool):
            return original()
        if float in types and any(np.isnan(value) or value == 0 and np.signbit(value) for value in items):
            return original()
    normalized = {}
    result = []
    for key in zip(*values):
        if key not in normalized:
            normalized[key] = clinical_key(dict(zip(columns, key)))
        result.append(normalized[key])
    return result


def _clustering_event_positions(events):
    """Index plain event IDs once, preserving exact-before-alias matching."""
    if (type(events) is not pd.DataFrame or not events.columns.is_unique
            or "CONCEPT_ID" not in events
            or not all(type(value) is str for value in events.CONCEPT_ID.drop_duplicates())):
        return None
    exact = events.groupby("CONCEPT_ID", sort=False).indices
    normalized = events.CONCEPT_ID.str.replace('.0', '', regex=False)
    aliases = events.groupby(normalized, sort=False).indices
    return exact, aliases


def _all_clustering_timing_rows(patients):
    """Read All timing inputs once; unusual scalar boxing keeps the old path."""
    columns = ("CONCEPT_ID", "PERSON_ID", "TIME_TO_EVENT")
    if (type(patients) is not pd.DataFrame or not patients.columns.is_unique
            or not all(column in patients for column in columns)
            or patients.PERSON_ID.dtype.kind not in "iu"):
        return None
    plain = (type(None), str, bool, int, float, list, tuple, np.ndarray, pd.Series,
             np.bool_, np.int8, np.int16, np.int32, np.int64,
             np.uint8, np.uint16, np.uint32, np.uint64, np.float16, np.float32, np.float64)
    if not all(type(value) in plain for value in patients.TIME_TO_EVENT):
        return None
    return zip(patients.CONCEPT_ID, patients.PERSON_ID, patients.TIME_TO_EVENT)


def perform_patient_clustering(data_patients, data_initial, dashboard_data, concept_limit=60,
                               cluster_range=(2, 5), pca_components=20, time_window=180, k_value=None,
                               occurrence_mode=None, named_comparison=False, comparison_scope=None,
                               time_origin_days=0):
    """Keep full membership and clinical feature keys for named/numbered views."""
    from data.occurrences import (normalize_occurrence, occurrence_number, concept_row_key, event_times, project_occurrences)
    time_origin_days = validate_time_origin(time_origin_days)
    if occurrence_mode is None and "OCCURRENCE" in data_patients:
        marks = data_patients.OCCURRENCE.dropna().unique()
        occurrence_mode = marks[0] if len(marks) == 1 else None
    mode = normalize_occurrence(occurrence_mode)
    if mode == "all" and not named_comparison:
        return _perform_patient_clustering_legacy(data_patients, data_initial, dashboard_data,
            concept_limit, cluster_range, pca_components, time_window, k_value,
            time_origin_days=time_origin_days,
            _cache_scope=({"time_origin_days": time_origin_days, "comparison": comparison_scope}
                          if time_origin_days else None))
    initial = data_initial.loc[data_initial.COHORT_DEFINITION_ID.astype(str) == "target"].copy()
    public_ids = {normalize_concept_id(value): value for value in initial.SUBJECT_ID.drop_duplicates()}
    internal_ids = {value: index for index, value in enumerate(public_ids)}
    catalog = {}
    def clinical_key(row):
        return concept_row_key({**row, "OCCURRENCE": None})[:3]
    def encode(key):
        return json.dumps(key, separators=(",", ":"))
    for row in dashboard_data:
        if mode == "all" and row.get("IS_ORDINAL", False):
            continue
        key = clinical_key(row)
        if key not in catalog or not row.get("IS_ORDINAL", False):
            catalog[key] = row
    patients = data_patients.loc[data_patients.COHORT_DEFINITION_ID.astype(str) == "target"].copy()
    patients["_clinical_key"] = _patient_clinical_keys(patients, clinical_key)
    patients = patients.loc[patients._clinical_key.isin(catalog)].copy()
    encoded_keys = {key: encode(key) for key in catalog}
    patients["CONCEPT_ID"] = patients._clinical_key.map(encoded_keys.__getitem__)
    patients["PERSON_ID"] = patients.PERSON_ID.map(lambda value: internal_ids.get(normalize_concept_id(value)))
    patients = patients.loc[patients.PERSON_ID.notna()].copy()
    patients["PERSON_ID"] = patients.PERSON_ID.astype(int)
    encoded_features = [{**row, "CONCEPT_ID": encode(key), "_concept_id": encode(key),
                         "IS_ORDINAL": False, "ORDINAL": 0} for key, row in catalog.items()]
    result = _perform_patient_clustering_legacy(patients, initial, encoded_features,
        concept_limit, cluster_range, pca_components, time_window, k_value,
        _all_patients=list(internal_ids.values()),
        _cache_scope={"comparison": comparison_scope, "mode": mode, "members": list(public_ids),
                      **({"time_origin_days": time_origin_days} if time_origin_days else {})},
        time_origin_days=time_origin_days)
    assignments = result["patient_assignments"].copy()
    if not assignments.empty:
        decoded_ids = {index: public_ids[value] for value, index in internal_ids.items()}
        assignments["patient_id"] = assignments.patient_id.map(decoded_ids)
    summary = result["summary_matrix"].copy()
    if not summary.empty:
        metadata = {encode(key): row for key, row in catalog.items()}
        source_ids = summary.concept_id.copy()
        for column in ("CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE"):
            summary[column] = source_ids.map(lambda value: metadata[value].get(column, -1 if column == "ABSTRACTION_LEVEL" else None))
        summary["concept_id"] = summary.CONCEPT_ID
        summary["concept_name"] = source_ids.map(lambda value: metadata[value].get("CONCEPT_NAME", metadata[value]["CONCEPT_ID"]))
        summary["OCCURRENCE"] = pd.array([occurrence_number(mode)] * len(summary), dtype="Int64")
        summary["ORDINAL"] = summary.OCCURRENCE.copy()
        summary["IS_ORDINAL"] = False
        cluster_lookup = dict(zip(result["patient_assignments"].patient_id, result["patient_assignments"].cluster))
        timing = {}
        frequency = {}
        timing_rows = _all_clustering_timing_rows(patients) if mode == "all" else None
        if timing_rows is None:
            timing_rows = ((row["CONCEPT_ID"], row["PERSON_ID"], row["TIME_TO_EVENT"])
                           for row in project_occurrences(patients, mode).to_dict("records"))
        for concept, person, recorded in timing_rows:
            key = (concept, cluster_lookup.get(person))
            times = event_times(recorded)
            timing.setdefault(key, []).extend(times)
            frequency.setdefault(key, {}).setdefault(person, set()).update(times)
        summary["median_days"] = [float(np.median(timing[(cid, cluster)])) if timing.get((cid, cluster)) else np.nan
                                  for cid, cluster in zip(source_ids, summary.cluster)]
        summary["time_median"] = summary.median_days
        summary["median_count"] = [float(np.median([len(times) for times in frequency.get((cid, cluster), {}).values() if times]))
                                   if any(frequency.get((cid, cluster), {}).values()) else np.nan
                                   for cid, cluster in zip(source_ids, summary.cluster)]
    return {**result, "summary_matrix": summary, "patient_assignments": assignments}


def _perform_patient_clustering_legacy(
    data_patients: pd.DataFrame,
    data_initial: pd.DataFrame,
    dashboard_data: List[Dict],
    concept_limit: int = 60,
    cluster_range: Tuple[int, int] = (2, 5),
    pca_components: int = 20,
    time_window: int = 180,  # Kept for API compatibility but no longer used for filtering
    k_value: Optional[int] = None,
    _all_patients=None,
    _cache_scope=None,
    time_origin_days=0,
) -> Dict:
    """
    Perform patient clustering based on concept occurrence patterns.
    
    Results are cached based on input parameters to avoid redundant computation.
    
    NOTE: All events are included regardless of time - no time_window filtering
    is applied. This ensures prevalence calculations are consistent across
    the application (composite plot, trajectories tab, etc.).
    
    Args:
        data_patients: DataFrame with patient-concept data
        data_initial: DataFrame with patient index dates
        dashboard_data: List of concept dictionaries with metadata
        concept_limit: Number of most prevalent concepts to use
        cluster_range: (min_k, max_k) for cluster count optimization
        pca_components: Number of PCA components
        time_window: Deprecated - kept for API compatibility, no longer used
        k_value: Fixed k value (if None, optimize using silhouette)
        
    Returns:
        Dictionary with summary_matrix, patient_assignments, best_silhouette_score, optimal_cluster_count
    """
    global _clustering_cache
    time_origin_days = validate_time_origin(time_origin_days)
    
    # Check cache first
    cache_key = _compute_cache_key(
        data_patients, dashboard_data, concept_limit, 
        cluster_range, time_window, k_value
    )
    
    if _all_patients is not None:
        cache_key += ":membership:" + hashlib.sha256(json.dumps(list(_all_patients)).encode()).hexdigest()
    if _cache_scope is not None:
        cache_key += ":scope:" + hashlib.sha256(json.dumps(_cache_scope, sort_keys=True).encode()).hexdigest()
    if time_origin_days:
        cache_key += f":time_origin_days:{time_origin_days}"
    if cache_key in _clustering_cache:
        return _clustering_cache[cache_key]
    
    # Step 1: Expand event times (vectorized)
    # IMPORTANT: Only use target cohort patients for clustering
    # NOTE: No time_window filtering - use ALL events for consistent prevalence calculations
    df_target_clustering = data_patients[data_patients["COHORT_DEFINITION_ID"] == "target"].copy()
    
    if df_target_clustering.empty:
        return {
            'summary_matrix': pd.DataFrame(),
            'patient_assignments': pd.DataFrame(),
            'best_silhouette_score': 0.0,
            'optimal_cluster_count': 2
        }
    
    # Extract all unique occurrences (no time window filtering)
    df_target_clustering["VALID_TIMES"] = df_target_clustering["TIME_TO_EVENT"].apply(get_unique_occurrences)
    df_target_clustering["CONCEPT_ID"] = df_target_clustering["CONCEPT_ID"].astype(str)
    
    # Filter out rows with no valid times
    df_target_clustering = df_target_clustering[df_target_clustering["VALID_TIMES"].apply(len) > 0].copy()
    
    if df_target_clustering.empty:
        return {
            'summary_matrix': pd.DataFrame(),
            'patient_assignments': pd.DataFrame(),
            'best_silhouette_score': 0.0,
            'optimal_cluster_count': 2
        }
    
    # Explode to get one row per event (vectorized)
    events_df = df_target_clustering[["PERSON_ID", "CONCEPT_ID", "VALID_TIMES"]].explode("VALID_TIMES")
    events_df = events_df.rename(columns={"VALID_TIMES": "TIME_OFFSET"})
    events_df["TIME_OFFSET"] = events_df["TIME_OFFSET"].astype(float)
    events_df["PERSON_ID"] = events_df["PERSON_ID"].astype(int)
    events_df = events_df.dropna(subset=["TIME_OFFSET"])
    
    if events_df.empty:
        return {
            'summary_matrix': pd.DataFrame(),
            'patient_assignments': pd.DataFrame(),
            'best_silhouette_score': 0.0,
            'optimal_cluster_count': 2
        }
    
    # Step 2: Filter to only include concepts that are in dashboard_data (active concepts)
    # Get concept IDs from dashboard_data
    active_concept_ids = set()
    for item in dashboard_data:
        concept_id = item.get('CONCEPT_ID') or item.get('_concept_id')
        if concept_id is not None:
            # Normalize to remove .0 suffix for consistent matching
            norm_id = str(concept_id).replace('.0', '')
            active_concept_ids.add(norm_id)
    
    
    # Filter events to only include active concepts
    if active_concept_ids:
        # Convert CONCEPT_ID to string for comparison
        events_df['CONCEPT_ID_STR'] = events_df['CONCEPT_ID'].astype(str).str.replace('.0', '', regex=False)
        events_df = events_df[events_df['CONCEPT_ID_STR'].isin(active_concept_ids)].copy()
    
    if events_df.empty:
        return {
            'summary_matrix': pd.DataFrame(),
            'patient_assignments': pd.DataFrame(),
            'best_silhouette_score': 0.0,
            'optimal_cluster_count': 2
        }
    
    # Select top N most prevalent concepts from the active ones
    concept_counts = events_df.groupby('CONCEPT_ID')['PERSON_ID'].nunique().sort_values(ascending=False)
    top_concepts = concept_counts.head(concept_limit).index.tolist()
    
    if not top_concepts:
        return {
            'summary_matrix': pd.DataFrame(),
            'patient_assignments': pd.DataFrame(),
            'best_silhouette_score': 0.0,
            'optimal_cluster_count': 2
        }
    
    # Step 3: Build patient × concept feature matrix (vectorized)
    all_patients = list(_all_patients) if _all_patients is not None else sorted(events_df['PERSON_ID'].unique())
    
    # Filter events to top concepts only
    top_concepts_set = set(top_concepts)
    events_top = events_df[events_df['CONCEPT_ID'].isin(top_concepts_set)].copy()
    feature_df = build_patient_feature_matrix(events_top, all_patients, time_col="TIME_OFFSET",
                                             time_origin_days=time_origin_days)
    
    if feature_df.empty or len(feature_df.columns) == 0:
        return {
            'summary_matrix': pd.DataFrame(),
            'patient_assignments': pd.DataFrame(),
            'best_silhouette_score': 0.0,
            'optimal_cluster_count': 2
        }
    
    clustering_result = cluster_patient_features(
        feature_df,
        cluster_range=cluster_range,
        pca_components=pca_components,
        k_value=k_value,
    )
    cluster_labels = clustering_result["cluster_labels"]
    best_silhouette = clustering_result["best_silhouette_score"]
    optimal_k = clustering_result["optimal_cluster_count"]
    
    # Create patient assignments
    patient_assignments = pd.DataFrame({
        'patient_id': all_patients,
        'cluster': [f'C{i+1}' for i in cluster_labels]
    })
    
    # Step 7: Build summary matrix (vectorized)
    # Build concept name lookup from dashboard_data
    concept_name_map = {}
    for item in dashboard_data:
        cid = str(item.get('CONCEPT_ID') or item.get('_concept_id', ''))
        if cid:
            concept_name_map[cid] = item.get('CONCEPT_NAME', cid)
    
    # Add cluster assignment to events
    events_with_cluster = events_df.merge(
        patient_assignments,
        left_on='PERSON_ID',
        right_on='patient_id',
        how='left'
    )
    
    # Filter to top concepts
    events_with_cluster = events_with_cluster[events_with_cluster['CONCEPT_ID'].isin(top_concepts)]
    
    # Calculate statistics per concept-cluster combination
    if events_with_cluster.empty:
        summary_matrix = pd.DataFrame(columns=['concept_id', 'concept_name', 'cluster', 'prevalence', 'count_category', 'median_days', 'time_median', 'median_count'])
    else:
        # Group by concept and cluster
        grouped = events_with_cluster.groupby(['CONCEPT_ID', 'cluster'])
        
        # Count unique patients per concept-cluster
        patient_counts = grouped['PERSON_ID'].nunique().reset_index(name='patients_with_concept')
        
        # Calculate first occurrence per patient, then median
        first_occurrence = events_with_cluster.groupby(['CONCEPT_ID', 'cluster', 'PERSON_ID'])['TIME_OFFSET'].min()
        median_days_df = first_occurrence.groupby(['CONCEPT_ID', 'cluster']).median().reset_index(name='median_days')
        time_median_df = grouped['TIME_OFFSET'].median().reset_index(name='time_median')
        
        # Calculate occurrence count per patient, then median
        occurrence_counts = events_with_cluster.groupby(['CONCEPT_ID', 'cluster', 'PERSON_ID']).size()
        median_count_df = occurrence_counts.groupby(['CONCEPT_ID', 'cluster']).median().reset_index(name='median_count')
        
        # Merge all statistics
        summary_stats = patient_counts.merge(median_days_df, on=['CONCEPT_ID', 'cluster'], how='outer')
        summary_stats = summary_stats.merge(time_median_df, on=['CONCEPT_ID', 'cluster'], how='outer')
        summary_stats = summary_stats.merge(median_count_df, on=['CONCEPT_ID', 'cluster'], how='outer')
        
        # Calculate total patients per cluster
        cluster_totals = patient_assignments.groupby('cluster')['patient_id'].count().reset_index(name='total_patients')
        summary_stats = summary_stats.merge(cluster_totals, on='cluster', how='left')
        
        # Calculate prevalence
        summary_stats['prevalence'] = summary_stats['patients_with_concept'] / summary_stats['total_patients']
        summary_stats['prevalence'] = summary_stats['prevalence'].fillna(0.0)
        
        # Calculate count category
        def get_count_category(median_count):
            if pd.isna(median_count) or median_count <= 1:
                return "1"
            elif median_count <= 2:
                return "2"
            else:
                return "3+"
        
        summary_stats['count_category'] = summary_stats['median_count'].apply(get_count_category)
        # Preserve the legacy coarse category, while the new numeric detail
        # follows the shared unique-timing occurrence definition across records.
        distinct_counts = events_with_cluster.groupby(['CONCEPT_ID', 'cluster', 'PERSON_ID'])['TIME_OFFSET'].nunique()
        distinct_medians = distinct_counts.groupby(['CONCEPT_ID', 'cluster']).median()
        summary_stats['median_count'] = [distinct_medians.loc[(cid, cluster)]
                                         for cid, cluster in zip(summary_stats.CONCEPT_ID, summary_stats.cluster)]
        
        # Add concept names
        summary_stats['concept_id'] = summary_stats['CONCEPT_ID']
        summary_stats['concept_name'] = summary_stats['CONCEPT_ID'].map(concept_name_map).fillna(summary_stats['CONCEPT_ID'])
        
        # Ensure all concept-cluster combinations exist
        all_combinations = pd.DataFrame([
            {'CONCEPT_ID': cid, 'cluster': f'C{i+1}'} 
            for cid in top_concepts 
            for i in range(optimal_k)
        ])
        
        summary_matrix = all_combinations.merge(
            summary_stats[['CONCEPT_ID', 'cluster', 'prevalence', 'count_category', 'median_days', 'time_median', 'median_count', 'concept_name']],
            on=['CONCEPT_ID', 'cluster'],
            how='left'
        )
        summary_matrix['prevalence'] = summary_matrix['prevalence'].fillna(0.0)
        summary_matrix['count_category'] = summary_matrix['count_category'].fillna("1")
        summary_matrix['concept_id'] = summary_matrix['CONCEPT_ID']
        summary_matrix['concept_name'] = summary_matrix['CONCEPT_ID'].map(concept_name_map).fillna(summary_matrix['CONCEPT_ID'])
        summary_matrix = summary_matrix[['concept_id', 'concept_name', 'cluster', 'prevalence', 'count_category', 'median_days', 'time_median', 'median_count']]
    
    # Step 8: Add ALL main concepts from dashboard_data to summary matrix (not just top_concepts)
    # This ensures all active main concepts are included in the clustering plot
    # Note: Ordinals are handled separately after this step
    # Normalize concept IDs (remove .0 suffix) for consistent comparison
    all_concept_ids_in_summary = set(str(cid).replace('.0', '') for cid in summary_matrix['concept_id'].unique())
    
    # Get all unique MAIN concept IDs from dashboard_data (skip ordinals)
    all_dashboard_concept_ids = set()
    for item in dashboard_data:
        is_ordinal = item.get('IS_ORDINAL', False)
        if is_ordinal:
            continue  # Skip ordinals - they're handled separately
        concept_id = item.get('CONCEPT_ID') or item.get('_concept_id')
        if concept_id is not None:
            # Normalize to remove .0 suffix
            norm_id = str(concept_id).replace('.0', '')
            all_dashboard_concept_ids.add(norm_id)
    
    
    # Add missing main concepts to summary matrix
    missing_concept_ids = all_dashboard_concept_ids - all_concept_ids_in_summary
    
    if missing_concept_ids:
        # Collect additional rows for missing concepts
        additional_rows = []
        event_positions = _clustering_event_positions(events_df)
        
        for concept_id in missing_concept_ids:
            # Try multiple ID formats for matching
            if event_positions is None:
                concept_events = events_df[events_df['CONCEPT_ID'].astype(str) == str(concept_id)]
                if concept_events.empty:
                    # Try without .0
                    norm_id = str(concept_id).replace('.0', '')
                    concept_events = events_df[events_df['CONCEPT_ID'].astype(str).str.replace('.0', '', regex=False) == norm_id]
            else:
                exact, aliases = event_positions
                positions = exact.get(str(concept_id))
                if positions is None:
                    positions = aliases.get(str(concept_id).replace('.0', ''), [])
                concept_events = events_df.iloc[positions]
            
            
            for cluster_label in [f'C{i+1}' for i in range(optimal_k)]:
                cluster_patients = patient_assignments[patient_assignments['cluster'] == cluster_label]['patient_id'].tolist()
                cluster_events = concept_events[concept_events['PERSON_ID'].isin(cluster_patients)]
                
                # Prevalence
                patients_with_concept = cluster_events['PERSON_ID'].nunique()
                total_patients = len(cluster_patients)
                prevalence = patients_with_concept / total_patients if total_patients > 0 else 0.0
                
                # Median days and count
                if len(cluster_events) > 0:
                    median_days = cluster_events.groupby('PERSON_ID')['TIME_OFFSET'].min().median()
                    median_count = cluster_events.groupby('PERSON_ID').size().median()
                    
                    if median_count <= 1:
                        count_category = "1"
                    elif median_count <= 2:
                        count_category = "2"
                    else:
                        count_category = "3+"
                    median_count = cluster_events.groupby('PERSON_ID')['TIME_OFFSET'].nunique().median()
                else:
                    median_days = np.nan
                    median_count = np.nan
                    count_category = "1"
                
                # Get concept name from dashboard_data
                concept_name = concept_id
                for item in dashboard_data:
                    item_concept_id = str(item.get('CONCEPT_ID') or item.get('_concept_id', '')).replace('.0', '')
                    if item_concept_id == concept_id:
                        concept_name = item.get('CONCEPT_NAME', concept_id)
                        break
                
                additional_rows.append({
                    'concept_id': concept_id,
                    'concept_name': concept_name,
                    'cluster': cluster_label,
                    'prevalence': prevalence,
                    'count_category': count_category,
                    'median_days': median_days,
                    'time_median': cluster_events['TIME_OFFSET'].median() if len(cluster_events) else np.nan,
                    'median_count': median_count,
                })
        
        # Append additional rows to summary matrix
        if additional_rows:
            additional_df = pd.DataFrame(additional_rows)
            summary_matrix = pd.concat([summary_matrix, additional_df], ignore_index=True)
    
    result = {
        'summary_matrix': summary_matrix,
        'patient_assignments': patient_assignments,
        'best_silhouette_score': best_silhouette if best_silhouette is not None else 0.0,
        'optimal_cluster_count': optimal_k,
        'sampled': clustering_result.get('sampled', False),
        'algorithm': clustering_result.get('algorithm', 'kmedoids'),
    }
    
    # Store in cache (with size limit)
    if len(_clustering_cache) >= _MAX_CACHE_SIZE:
        # Remove oldest entry (first key)
        oldest_key = next(iter(_clustering_cache))
        del _clustering_cache[oldest_key]
    
    _clustering_cache[cache_key] = result
    
    return result
