"""
Helper utility functions for ContrastViewer.
"""

import os
from typing import Dict, List, Union, Tuple, Optional
import pandas as pd
import numpy as np
import plotly.graph_objects as go

from config.constants import HERITAGE_LABELS


# =============================================================================
# Runtime / Casting Helpers
# =============================================================================

def is_env_flag_enabled(env_name: str, default: str = "1") -> bool:
    """Parse common boolean-style environment flags."""
    return os.environ.get(env_name, default).strip().lower() not in {
        "0", "false", "no", "off"
    }


def is_exports_enabled() -> bool:
    """Return whether viewer export actions are enabled for this session."""
    return is_env_flag_enabled("CONTRAST_VIEWER_ALLOW_EXPORTS", default="1")


def safe_float(value, default=None):
    """Safely convert values to float while tolerating None/NA-like inputs."""
    try:
        if value is None or (isinstance(value, float) and np.isnan(value)):
            return default
        if pd.isna(value):
            return default
    except Exception:
        pass
    try:
        return float(value)
    except (TypeError, ValueError):
        return default


def get_percentage_axis_config(
    range_min: Optional[float],
    range_max: Optional[float],
    *,
    tight_tick_count: int = 4,
) -> Dict:
    """Return Plotly x-axis config for percentage axes.

    For very tight ranges, whole-percent formatting can collapse distinct tick
    positions into duplicate labels like ``99% 99% 100% 100%``. In those cases
    we switch to explicitly positioned ticks with decimal precision.
    """
    if range_min is None or range_max is None:
        return {"tickformat": ".0%"}

    try:
        min_value = float(range_min)
        max_value = float(range_max)
    except (TypeError, ValueError):
        return {"tickformat": ".0%"}

    if not np.isfinite(min_value) or not np.isfinite(max_value):
        return {"tickformat": ".0%"}

    if max_value < min_value:
        min_value, max_value = max_value, min_value

    span = max_value - min_value
    if span <= 0:
        return {
            "tickmode": "array",
            "tickvals": [round(min_value, 6)],
            "ticktext": [f"{min_value * 100:.1f}%"],
        }

    intervals = max(1, tight_tick_count - 1)
    percent_step = (span * 100.0) / intervals
    if percent_step >= 1.0:
        return {"tickformat": ".0%"}

    tick_values = np.linspace(min_value, max_value, tight_tick_count)
    decimals = 1
    while decimals <= 4:
        tick_labels = [f"{tick * 100:.{decimals}f}%" for tick in tick_values]
        if len(set(tick_labels)) == len(tick_labels):
            break
        decimals += 1

    return {
        "tickmode": "array",
        "tickvals": [round(float(tick), 6) for tick in tick_values],
        "ticktext": [f"{tick * 100:.{decimals}f}%" for tick in tick_values],
    }


# =============================================================================
# Empty Figure Helpers
# =============================================================================

def create_empty_figure(message: str = "No data available.") -> go.Figure:
    """
    Create an empty Plotly figure with a centered message.
    
    Args:
        message: Text to display in the center of the figure
        
    Returns:
        Empty Plotly figure with annotation
    """
    fig = go.Figure()
    fig.add_annotation(
        text=message,
        xref="paper", yref="paper",
        x=0.5, y=0.5, showarrow=False,
        font=dict(size=16, color="#666")
    )
    fig.update_layout(
        xaxis=dict(visible=False),
        yaxis=dict(visible=False),
        plot_bgcolor="white"
    )
    return fig


def create_empty_figure_with_style(
    message: str = "No data available.",
    height: int = 400
) -> Tuple[go.Figure, Dict]:
    """
    Create an empty Plotly figure with a centered message and container style.
    
    Args:
        message: Text to display in the center of the figure
        height: Height in pixels for the container
        
    Returns:
        Tuple of (empty figure, container style dict)
    """
    fig = create_empty_figure(message)
    container_style = get_default_container_style(height)
    return fig, container_style


def get_default_container_style(height: int = 400) -> Dict:
    """
    Get the default container style for plot containers.
    
    Args:
        height: Height in pixels
        
    Returns:
        Container style dictionary
    """
    return {
        "width": "100%",
        "maxWidth": "100%",
        "marginBottom": "20px",
        "overflowX": "auto",
        "overflowY": "visible",
        "height": "auto",
        "minHeight": "0",
        "boxSizing": "border-box",
    }


# =============================================================================
# Cluster Prevalence Filtering
# =============================================================================

def build_cluster_prevalence_lookup(
    clustering_summary_matrix: pd.DataFrame,
    selected_cluster: str
) -> Dict[str, float]:
    """
    Build a lookup dictionary of concept prevalence for a specific cluster.
    
    Args:
        clustering_summary_matrix: DataFrame with cluster summary data
        selected_cluster: The cluster ID (e.g., "C1", "C2")
        
    Returns:
        Dictionary mapping normalized concept IDs to prevalence percentages
    """
    lookup = {}
    for _, row in clustering_summary_matrix.iterrows():
        if row.get("cluster") == selected_cluster:
            cid = row.get("CONCEPT_ID")
            prevalence_pct = row.get("prevalence", 0) * 100  # Convert to percentage
            
            # Store with multiple key formats for robust lookup
            norm_id = normalize_concept_id(cid)
            lookup[norm_id] = prevalence_pct
            lookup[str(cid)] = prevalence_pct
            if isinstance(cid, (int, float)):
                try:
                    lookup[int(cid)] = prevalence_pct
                except (ValueError, TypeError):
                    pass
    return lookup


def filter_concepts_by_cluster_prevalence(
    concepts: List[Dict],
    cluster_prevalence_lookup: Dict[str, float],
    threshold: float
) -> List[Dict]:
    """
    Filter concepts based on cluster prevalence threshold.
    
    Args:
        concepts: List of concept dictionaries
        cluster_prevalence_lookup: Dict mapping concept IDs to prevalence %
        threshold: Minimum prevalence percentage to include
        
    Returns:
        Filtered list of concepts meeting the threshold
    """
    filtered = []
    for concept in concepts:
        concept_id = concept.get("_concept_id") or concept.get("CONCEPT_ID")
        concept_prev = 0
        
        if concept_id:
            # Try normalized ID first
            norm_id = normalize_concept_id(concept_id)
            concept_prev = cluster_prevalence_lookup.get(norm_id, 0)
            
            # If not found, try string version
            if concept_prev == 0:
                concept_prev = cluster_prevalence_lookup.get(str(concept_id), 0)
            
            # If still not found and this is an ordinal, try the CONCEPT_ID directly
            if concept_prev == 0 and concept.get("IS_ORDINAL"):
                raw_cid = concept.get("CONCEPT_ID")
                if raw_cid:
                    concept_prev = cluster_prevalence_lookup.get(normalize_concept_id(raw_cid), 0)
        
        if concept_prev >= threshold:
            filtered.append(concept)
    
    return filtered


def _sd_cluster_label(value):
    if value is None or pd.isna(value):
        return None
    label = normalize_concept_id(value).strip()
    if not label:
        return None
    if label.isdigit():
        return f"C{int(label)}"
    if label.upper().startswith("C") and label[1:].isdigit():
        return f"C{int(label[1:])}"
    return label


def _sd_row(row, *, reference=False):
    """Normalize aliases without losing public occurrence or clinical scope."""
    from data.occurrences import concept_row_key, row_occurrence

    canonical = dict(row)
    for name, aliases in {
        "CONCEPT_ID": ("CONCEPT_ID", "concept_id", "_concept_id"),
        "ABSTRACTION_LEVEL": ("ABSTRACTION_LEVEL", "abstraction_level"),
        "HERITAGE": ("HERITAGE", "heritage"),
    }.items():
        canonical[name] = next((row.get(alias) for alias in aliases
                                if row.get(alias) is not None and pd.notna(row.get(alias))), None)
    if reference and canonical["ABSTRACTION_LEVEL"] is None:
        canonical["ABSTRACTION_LEVEL"] = -1
    flag = row.get("IS_ORDINAL", row.get("is_ordinal", False))
    ordinal = (flag.strip().lower() in {"true", "1", "yes", "y"} if isinstance(flag, str)
               else bool(flag) if flag is not None and pd.notna(flag) else False)
    original = row.get("ORIGINAL_CONCEPT_ID", row.get("original_concept_id"))
    if ordinal and original is not None and pd.notna(original):
        canonical["CONCEPT_ID"] = original
    key = concept_row_key(canonical)
    # An explicitly derived row with no valid public rank cannot stand in for All.
    if ordinal and row_occurrence(canonical) is None:
        return None, ordinal
    return key, ordinal


def _sd_resolve_scope(key, references):
    if key is None or key[0] is None:
        return None
    matches = [candidate for candidate in references
               if candidate[0] == key[0] and candidate[3] == key[3]
               and all(left is None or right is None or left == right
                       for left, right in zip(key[1:3], candidate[1:3]))]
    result = list(key)
    for index in (1, 2):
        if result[index] is None:
            known = {candidate[index] for candidate in matches if candidate[index] is not None}
            if len(known) > 1:
                return None
            if known:
                result[index] = next(iter(known))
                matches = [candidate for candidate in matches
                           if candidate[index] is None or candidate[index] == result[index]]
    return tuple(result)


def filter_top_n_concepts_by_sd(
    concepts: List[Dict],
    clustering_summary_matrix: pd.DataFrame,
    top_n: int,
    selected_clusters: Optional[List[str]] = None,
    reference_concepts: Optional[List[Dict]] = None,
) -> List[Dict]:
    """Select up to N main rows by population SD of stored cluster prevalences.

    Concept, domain, abstraction level and public occurrence form one row key.
    A complete finite vector over at least two clusters is required. Identical
    repeated estimates do not add weight; conflicting estimates are unavailable.
    Zero SD is valid and fills remaining slots after positive scores. Ties keep
    input order. Fewer than two valid selected clusters falls back to all.
    """
    if top_n <= 0:
        return concepts
    top_n = int(top_n)
    if clustering_summary_matrix is None or clustering_summary_matrix.empty:
        return []
    matrix = clustering_summary_matrix
    prevalence_col = next((column for column in ("prevalence", "PREVALENCE") if column in matrix), None)
    cluster_col = next((column for column in ("cluster", "CLUSTER") if column in matrix), None)
    if prevalence_col is None or cluster_col is None:
        return []

    sources = []
    for row in matrix.to_dict("records"):
        key, _ = _sd_row(row)
        cluster = _sd_cluster_label(row.get(cluster_col))
        if key is not None and key[0] is not None and cluster is not None:
            sources.append((key, cluster, row.get(prevalence_col)))
    available_clusters = {cluster for _, cluster, _ in sources}
    requested = {_sd_cluster_label(cluster) for cluster in (selected_clusters or [])}
    selected = requested & available_clusters
    clusters = sorted(selected if len(selected) >= 2 else available_clusters)
    if len(clusters) < 2:
        return []

    references = [_sd_row(row, reference=True)[0] for row in
                  (reference_concepts if reference_concepts is not None else concepts)]
    references = {key for key in references if key is not None}
    scope = {}
    for key in references | {key for key, _, _ in sources}:
        scope.setdefault((key[0], key[3]), set()).add(key)
    entries = {}
    for raw_key, cluster, value in sources:
        key = _sd_resolve_scope(raw_key, scope.get((raw_key[0], raw_key[3]), ()))
        if key is None:
            continue
        try:
            value = float(value)
        except (TypeError, ValueError):
            value = None
        if value is not None and (not np.isfinite(value) or not 0 <= value <= 1):
            value = None
        identity = key, cluster
        if identity not in entries:
            entries[identity] = value
        elif entries[identity] != value:
            entries[identity] = None

    scored = []
    seen = set()
    for row in concepts:
        original_key, ordinal = _sd_row(row, reference=True)
        if ordinal or original_key is None or original_key in seen:
            continue
        seen.add(original_key)
        key = _sd_resolve_scope(original_key, scope.get((original_key[0], original_key[3]), ()))
        values = [entries.get((key, cluster)) for cluster in clusters] if key is not None else []
        if not values or any(value is None for value in values):
            continue
        # Center on an observed value first: identical fractions must have true
        # SD zero, without floating-point noise from their calculated mean.
        values = np.asarray(values, dtype=float)
        score = float(np.std(values - values[0], ddof=0))
        scored.append((original_key, row, score))
    selected_keys = {key for key, _, _ in sorted(scored, key=lambda entry: entry[2], reverse=True)[:top_n]}
    return [row for key, row, _ in scored if key in selected_keys]


# =============================================================================
# X-Axis Range Calculation
# =============================================================================

def extend_range_with_stats(
    current_min: Optional[float],
    current_max: Optional[float],
    stats_dict: Dict,
    mean_key: str = "mean",
    ci_low_key: str = "ci_low",
    ci_high_key: str = "ci_high",
    padding_ratio: float = 0.1,
    default_padding: float = 5.0
) -> Tuple[Optional[float], Optional[float]]:
    """
    Extend x-axis range to include all values from a stats dictionary.
    
    Args:
        current_min: Current minimum of range
        current_max: Current maximum of range
        stats_dict: Dictionary mapping keys to stat dicts with mean/ci values
        mean_key: Key name for mean value in stat dicts
        ci_low_key: Key name for CI low value
        ci_high_key: Key name for CI high value
        padding_ratio: Ratio of range to add as padding
        default_padding: Default padding when range is 0
        
    Returns:
        Tuple of (new_min, new_max)
    """
    if current_min is None or current_max is None:
        return current_min, current_max
    
    all_values = []
    for stats in stats_dict.values():
        if stats.get(mean_key) is not None:
            all_values.append(stats[mean_key])
        if stats.get(ci_low_key) is not None:
            all_values.append(stats[ci_low_key])
        if stats.get(ci_high_key) is not None:
            all_values.append(stats[ci_high_key])
    
    if not all_values:
        return current_min, current_max
    
    stats_min = min(all_values)
    stats_max = max(all_values)
    stats_range = stats_max - stats_min if stats_max > stats_min else default_padding
    
    new_min = min(current_min, stats_min - stats_range * padding_ratio)
    new_max = max(current_max, stats_max + stats_range * padding_ratio)
    
    return new_min, new_max


# =============================================================================
# Time/Occurrence Processing Functions
# =============================================================================

def get_unique_occurrences(time_list) -> List[float]:
    """
    Extract unique, sorted occurrence times from a TIME_TO_EVENT value.
    
    Handles various input formats: numpy arrays, lists, tuples, or single values.
    Filters out NaN and None values.
    
    Args:
        time_list: A single value, list, tuple, or numpy array of time values
        
    Returns:
        Sorted list of unique, valid time values
    """
    if time_list is None:
        return []
    
    if isinstance(time_list, np.ndarray):
        if time_list.size == 0:
            return []
        # Filter out NaN values and get unique sorted values
        valid_times = time_list[~np.isnan(time_list)]
        return sorted(np.unique(valid_times).tolist())
    
    if isinstance(time_list, (list, tuple)):
        if len(time_list) == 0:
            return []
        # Filter out None/NaN and get unique sorted values
        valid_times = [
            t for t in time_list 
            if t is not None and not (isinstance(t, (int, float)) and pd.isna(t))
        ]
        return sorted(list(set(valid_times)))
    
    # Single value
    if isinstance(time_list, (int, float)) and not pd.isna(time_list):
        return [float(time_list)]
    
    return []


def get_min_time(time_list) -> Union[float, None]:
    """
    Get the minimum time from a TIME_TO_EVENT value.
    
    Handles various input formats: numpy arrays, lists, tuples, or single values.
    Filters out NaN and None values before finding minimum.
    
    Args:
        time_list: A single value, list, tuple, or numpy array of time values
        
    Returns:
        Minimum valid time value, or None if no valid times
    """
    if time_list is None:
        return None
    
    if isinstance(time_list, np.ndarray):
        if time_list.size == 0:
            return None
        valid_times = time_list[~np.isnan(time_list)]
        if len(valid_times) == 0:
            return None
        return float(np.min(valid_times))
    
    if isinstance(time_list, (list, tuple)):
        if len(time_list) == 0:
            return None
        valid_times = [
            t for t in time_list 
            if t is not None and not (isinstance(t, (int, float)) and pd.isna(t))
        ]
        return min(valid_times) if valid_times else None
    
    # Single value - check if it's NaN
    if isinstance(time_list, (int, float)) and pd.isna(time_list):
        return None
    
    try:
        return float(time_list)
    except (ValueError, TypeError):
        return None


def normalize_concept_name(name) -> str:
    """
    Normalize a concept name by removing line breaks and normalizing whitespace.
    
    Args:
        name: The concept name to normalize
        
    Returns:
        Normalized concept name string
    """
    if not name or pd.isna(name):
        return ""
    name_str = str(name)
    # Remove line breaks and normalize whitespace
    name_str = name_str.replace('\n', ' ').replace('\r', ' ')
    name_str = ' '.join(name_str.split())  # Normalize whitespace
    return name_str.strip()


def format_column_name(col_name: str) -> str:
    """
    Convert SNAKE_CASE column names to Title Case with spaces.
    
    Examples:
        COHORT_DEFINITION_ID -> Cohort Definition Id
        PERSON_ID -> Person Id
        TARGET_SUBJECT_PREVALENCE -> Target Subject Prevalence
    """
    formatted = col_name.replace("_", " ").title()
    return formatted


def format_heritage_label(heritage: str) -> str:
    """
    Convert heritage values to user-friendly labels.
    
    Examples:
        procedure_occurrence -> Procedures
        condition_occurrence -> Conditions
        drug_exposure -> Drug Exposures
        measurement -> Measurements
    """
    # Check if we have a direct mapping
    if heritage.lower() in HERITAGE_LABELS:
        return HERITAGE_LABELS[heritage.lower()]
    
    # Otherwise, convert snake_case to Title Case
    formatted = heritage.replace("_", " ").title()
    return formatted


def normalize_concept_id(concept_id) -> str:
    """
    Normalize concept ID to string, removing .0 suffix from floats.
    
    Args:
        concept_id: The concept ID to normalize (can be int, float, or str)
        
    Returns:
        Normalized string representation of the concept ID
    """
    if concept_id is None:
        return ""
    # Handle float that is a whole number
    if isinstance(concept_id, float) and concept_id.is_integer():
        return str(int(concept_id))
    # Convert to string
    s = str(concept_id)
    # Remove ".0" suffix if present (but NOT using rstrip which removes ALL trailing 0s!)
    if s.endswith('.0'):
        return s[:-2]
    return s


def normalize_concept_id_series(concept_id_series: pd.Series) -> pd.Series:
    """
    Vectorized normalization of concept IDs in a pandas Series.
    Much faster than applying normalize_concept_id row-by-row.
    
    Args:
        concept_id_series: Series of concept IDs (can be int, float, or str)
        
    Returns:
        Series of normalized string concept IDs
    """
    # Convert to string, handling NaN
    result = concept_id_series.astype(str)
    # Replace ".0" suffix (but not other trailing zeros)
    result = result.str.replace(r'\.0$', '', regex=True)
    # Handle NaN strings
    result = result.replace('nan', '')
    return result


def convert_list_columns_to_strings(df: pd.DataFrame) -> pd.DataFrame:
    """
    Convert list/array columns to string representations for DataTable compatibility.
    
    DataTable only accepts string, number, or boolean values. This function
    converts any columns containing lists/arrays to string representations.
    
    Args:
        df: DataFrame that may contain list/array columns
        
    Returns:
        DataFrame with list/array columns converted to strings
    """
    df_copy = df.copy()
    
    for col in df_copy.columns:
        # Check if column contains list-like values
        non_null_values = df_copy[col].dropna()
        if len(non_null_values) > 0:
            sample_value = non_null_values.iloc[0]
            
            # Check if it's a list, array, or other iterable (but not a string)
            is_list_like = (
                isinstance(sample_value, (list, tuple, np.ndarray)) or
                (hasattr(sample_value, '__iter__') and 
                 not isinstance(sample_value, (str, bytes, int, float, bool)))
            )
            
            if is_list_like:
                # Convert list/array values to string representation
                def convert_value(x):
                    # Handle numpy arrays first
                    if isinstance(x, np.ndarray):
                        return str(x.tolist())
                    # Handle lists and tuples
                    if isinstance(x, (list, tuple)):
                        return str(list(x))
                    # Check for NaN/None
                    if not isinstance(x, (np.ndarray, list, tuple)):
                        try:
                            if pd.isna(x):
                                return None
                        except (ValueError, TypeError):
                            pass
                    # Handle other iterables
                    if hasattr(x, '__iter__') and not isinstance(x, (str, bytes, int, float, bool, np.ndarray, list, tuple)):
                        try:
                            return str(list(x))
                        except (TypeError, ValueError):
                            return str(x)
                    return str(x) if x is not None else None
                
                df_copy[col] = df_copy[col].apply(convert_value)
    
    return df_copy


def is_ordinal_concept(row: Dict) -> bool:
    """
    Check if a row represents an ordinal concept.
    
    Args:
        row: Dictionary containing concept data
        
    Returns:
        True if the concept is an ordinal (1st, 2nd, etc. occurrence)
    """
    # Global selected occurrences are main rows; the flag is view context.
    if "IS_ORDINAL" in row:
        value = row.get("IS_ORDINAL")
        if isinstance(value, str):
            return value.strip().lower() in {"true", "1", "yes", "y"}
        return bool(value) if value is not None and pd.notna(value) else False

    # Check ORDINAL safely (NaN/empty should not be treated as ordinal).
    ordinal = row.get("ORDINAL")
    if ordinal is None:
        return False

    if isinstance(ordinal, str):
        normalized_ordinal = ordinal.strip().lower()
        if normalized_ordinal in {"", "nan", "none"}:
            return False
        try:
            ordinal = float(normalized_ordinal)
        except ValueError:
            return False

    try:
        if pd.isna(ordinal):
            return False
    except (TypeError, ValueError):
        return False

    try:
        return float(ordinal) != 0.0
    except (TypeError, ValueError):
        return False
