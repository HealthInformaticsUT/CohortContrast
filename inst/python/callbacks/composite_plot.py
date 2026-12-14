"""Composite plot callback registration."""

from datetime import datetime
import hashlib
from pathlib import Path
from typing import Dict, List, Optional, Tuple

import numpy as np
import pandas as pd
import plotly.graph_objects as go
from dash import Input, Output, State, callback_context, no_update

from callbacks.composite_helpers import (
    apply_passed_concept_filter_to_table as _apply_passed_concept_filter_to_table,
    build_passed_concept_ids as _build_passed_concept_ids,
    restore_top_n_candidates,
    extract_first_time as _extract_first_time,
    expand_id_set as _expand_id_set,
)
from callbacks.composite_stats_helpers import (
    build_patient_cluster_age_stats as _build_patient_cluster_age_stats,
    build_patient_cluster_male_prop_stats as _build_patient_cluster_male_prop_stats,
    build_patient_cluster_prevalence_data as _build_patient_cluster_prevalence_data,
    build_summary_age_stats as _build_summary_age_stats,
    build_summary_cluster_overlay_data as _build_summary_cluster_overlay_data,
)
from callbacks.common import load_study_parquet_data, records_match_study, clustering_for_study
from data.comparisons import annotate_comparison
from data.occurrences import row_occurrence, apply_occurrence_labels, occurrence_columns, patient_rows_for_concept, event_times, normalize_occurrence, concept_row_key
from data.time_origin import read_time_origin, has_time_origin, apply_time_origin_labels
from config.constants import HERITAGE_ORDER
from data.loader import get_available_cluster_k_values, load_clustering_file
from plots.age import calculate_age_stats, create_age_plot, age_stat_entry
from plots.composite import create_composite_plot
from plots.composite_layout import assemble_composite
from plots.male_proportion import calculate_male_prop_stats, create_male_prop_plot, summary_male_prop_stats, male_stat_entry
from plots.prevalence import create_prevalence_plot, filter_by_cluster_prevalence
from utils.helpers import (
    create_empty_figure,
    filter_top_n_concepts_by_sd,
    get_unique_occurrences,
    get_default_container_style,
    is_exports_enabled,
    normalize_concept_id as _normalize_concept_id,
    safe_float,
)


def _safe_float(value) -> float:
    return safe_float(value, default=np.nan)


def _normalize_cluster_label(label) -> str:
    if label is None:
        return ""
    text = str(label).strip()
    if text.isdigit():
        return f"C{int(text)}"
    upper = text.upper()
    if upper.startswith("C") and upper[1:].isdigit():
        return f"C{int(upper[1:])}"
    return text


def _cluster_sort_key(label: str):
    normalized = _normalize_cluster_label(label)
    if normalized.startswith("C") and normalized[1:].isdigit():
        return (0, int(normalized[1:]))
    return (1, normalized)


def _first_existing_column(df: pd.DataFrame, candidates: List[str]) -> Optional[str]:
    for candidate in candidates:
        if candidate in df.columns:
            return candidate
    return None


def _build_export_heritage_groups(active_concepts: List[Dict]) -> Dict[str, List[Dict]]:
    grouped: Dict[str, List[Dict]] = {}
    for concept in active_concepts:
        heritage = concept.get("HERITAGE") or concept.get("heritage") or "unknown"
        grouped.setdefault(str(heritage), []).append(concept)

    ordered: Dict[str, List[Dict]] = {}
    for heritage in HERITAGE_ORDER:
        if heritage in grouped:
            ordered[heritage] = grouped[heritage]
    for heritage, items in grouped.items():
        if heritage not in ordered:
            ordered[heritage] = items
    return ordered


def _extract_ordinal_number(concept: Dict) -> int:
    if "OCCURRENCE" in concept or "occurrence" in concept:
        return row_occurrence(concept) or 0
    ordinal_raw = concept.get("ORDINAL")
    if ordinal_raw is None:
        ordinal_raw = concept.get("ordinal")
    if ordinal_raw is None:
        return 0
    ordinal_val = _safe_float(ordinal_raw)
    if np.isnan(ordinal_val):
        return 0
    return int(ordinal_val)


def _is_ordinal_concept_row(concept: Dict) -> bool:
    flag = concept.get("IS_ORDINAL")
    if flag is None:
        flag = concept.get("is_ordinal")
    if isinstance(flag, str):
        return flag.strip().lower() in {"true", "1", "yes", "y"}
    try:
        return bool(flag) and not pd.isna(flag)
    except Exception:
        return bool(flag)


def _concept_stat_lookup_keys(concept: Dict) -> List[Tuple[str, object, int]]:
    """Build robust stat lookup keys (str/int concept-id variants)."""
    heritage = concept.get("HERITAGE") or concept.get("heritage") or "unknown"
    heritage_candidates = [str(heritage)]
    if "unknown" not in heritage_candidates:
        heritage_candidates.append("unknown")
    if "ALL" not in heritage_candidates:
        heritage_candidates.append("ALL")
    concept_id = concept.get("_concept_id") or concept.get("CONCEPT_ID") or concept.get("concept_id")
    original_concept_id = concept.get("ORIGINAL_CONCEPT_ID") or concept.get("original_concept_id")
    ordinal = _extract_ordinal_number(concept)
    is_ordinal = _is_ordinal_concept_row(concept)

    lookup_values = []
    primary_lookup_id = original_concept_id if is_ordinal and original_concept_id is not None else concept_id
    if primary_lookup_id is not None:
        lookup_values.append(primary_lookup_id)
    if concept_id is not None:
        lookup_values.append(concept_id)
    if original_concept_id is not None:
        lookup_values.append(original_concept_id)

    keys: List[Tuple[str, object, int]] = []
    seen = set()
    for raw_id in lookup_values:
        norm_str = _normalize_concept_id(raw_id)
        candidates: List[object] = [norm_str]
        if norm_str and norm_str.lstrip("-").isdigit():
            try:
                candidates.append(int(norm_str))
            except ValueError:
                pass
        for heritage_candidate in heritage_candidates:
            for candidate in candidates:
                key = (heritage_candidate, candidate, ordinal)
                if key not in seen:
                    seen.add(key)
                    keys.append(key)
    return keys


def _resolve_concept_stat_entry(stats: Dict, concept: Dict) -> Dict:
    """Resolve concept stats using tolerant key matching for export."""
    if not stats:
        return {}
    for key in _concept_stat_lookup_keys(concept):
        entry = stats.get(key)
        if entry is not None:
            return entry
    return {}


def _format_ci(low, high, *, decimals: int = 2) -> str:
    low_val = _safe_float(low)
    high_val = _safe_float(high)
    if np.isnan(low_val) or np.isnan(high_val):
        return ""
    return f"[{low_val:.{decimals}f}, {high_val:.{decimals}f}]"


def _normalize_person_id(value) -> str:
    if value is None:
        return ""
    return _normalize_concept_id(value)


def _compute_patient_cluster_metrics_for_concept(
    concept: Dict,
    *,
    cluster_patients: set,
    target_patients_df: pd.DataFrame,
    concept_col: str,
    person_col: str,
    time_col: str,
    heritage_col: Optional[str],
) -> Tuple[float, float]:
    total_cluster_patients = len(cluster_patients)
    if total_cluster_patients == 0:
        return 0.0, np.nan

    source = target_patients_df.rename(columns={concept_col: "CONCEPT_ID", person_col: "PERSON_ID", time_col: "TIME_TO_EVENT"})
    if heritage_col and heritage_col != "HERITAGE":
        source = source.rename(columns={heritage_col: "HERITAGE"})
    source["COHORT_DEFINITION_ID"] = "target"
    lookup = dict(concept)
    if _is_ordinal_concept_row(concept) and concept.get("ORIGINAL_CONCEPT_ID") is not None:
        lookup["CONCEPT_ID"] = concept["ORIGINAL_CONCEPT_ID"]
    selected = patient_rows_for_concept(source, lookup)
    selected = selected.loc[selected.PERSON_ID.map(_normalize_person_id).isin(cluster_patients)]
    patient_count = selected.PERSON_ID.map(_normalize_person_id).nunique()
    times = [time for recorded in selected.TIME_TO_EVENT for time in event_times(recorded)]
    return patient_count / total_cluster_patients * 100, float(np.median(times)) if times else np.nan


def register_composite_plot_callbacks(
    app,
    *,
    data_dir: Path,
    cache_store,
    loaded_parquet_data_store: Dict[str, Dict[str, pd.DataFrame]],
    plot_figure_cache_store,
    max_plot_cache_size: int,
    logger_obj,
) -> None:
    """Register callbacks responsible for composite plot rendering."""
    DATA_DIR = data_dir
    cache = cache_store
    loaded_parquet_data = loaded_parquet_data_store
    plot_figure_cache = plot_figure_cache_store
    MAX_PLOT_CACHE_SIZE = max_plot_cache_size
    logger = logger_obj
    exports_enabled = is_exports_enabled()
    @app.callback(
        [Output("composite-plot", "figure"),
         Output("composite-plot-container", "style"),
         Output("dashboard-table", "rowData", allow_duplicate=True)],  # Update table when top N SD filter is applied
        [Input("plots-update-trigger-store", "data"),
         Input("selected-study-store", "data"),
         Input("dashboard-data-store", "data"),
         Input("clustering-results-store", "data"),
         Input("cluster-view-store", "data"),
         Input("composite-columns", "value")],
        [State("dashboard-table-state", "data"),
         State("cluster-prevalence-slider", "value"),
         State("top-n-sd-filter", "value"),
         State("divergence-cluster-scope", "value"),
         State("show-ordinal-checkbox", "value")],
        running=[
            (Output("loading-message-store", "data"), "Rendering dashboard plot...", "")
        ],
        prevent_initial_call='initial_duplicate'  # Required when using allow_duplicate=True
    )
    def update_composite_plot(
        _plots_trigger: Optional[object],
        selected_study: Optional[str],
        dashboard_data_store: Optional[List[Dict]],
        clustering_results: Optional[Dict],
        selected_cluster: Optional[str],
        selected_columns: Optional[List[str]],
        row_data: Optional[List[Dict]],
        cluster_prevalence_threshold: int,
        top_n_sd_filter: Optional[int],
        divergence_cluster_scope: Optional[List[str]],
        _show_ordinal_checkbox: Optional[List[str]],
    ) -> Tuple[go.Figure, Dict, any]:  # Returns (figure, container_style, table_data or no_update)
        """
        Update the composite plot based on active concepts.
        Triggered by Apply Filters button or data/study changes.
        
        Args:
            selected_study: Currently selected study
            dashboard_data_store: Full dashboard data from store
            clustering_results: Clustering results from store
            row_data: Current table row data
            selected_cluster: Selected cluster view ("all" or "C1", "C2", etc.)
            cluster_prevalence_threshold: Minimum cluster prevalence % to show concept (0-100)
            top_n_sd_filter: Number of top concepts to show by SD of prevalence across clusters (0 = disabled)
            divergence_cluster_scope: Optional list of clusters used for SD divergence ranking
            
        Returns:
            Plotly figure
        """
        selected_columns = set(selected_columns if selected_columns is not None else ["clusters"])
        manual_selection = (isinstance(_plots_trigger, dict)
                            and _plots_trigger.get("action") == "manual"
                            and _plots_trigger.get("study") == selected_study)
        if manual_selection:
            top_n_sd_filter = 0
            cluster_prevalence_threshold = 0
        show_age = "age" in selected_columns
        show_male = "male" in selected_columns
        show_clusters = "clusters" in selected_columns

        # Check which input triggered this callback
        ctx = callback_context
        trigger_id = None
        dashboard_store_triggered = False
        if ctx.triggered:
            trigger_id = ctx.triggered[0]["prop_id"].split(".")[0]
            if trigger_id == "dashboard-data-store":
                dashboard_store_triggered = True
        
        # When dashboard-data-store changes (e.g., after initial load), update table to match it
        # The dashboard_data_store already has the ordinal checkbox state applied from load_study_data
        # Only update if top N SD filter is not active (it will set updated_table_data later)
        updated_table_data = None
        if dashboard_store_triggered and dashboard_data_store and not (top_n_sd_filter and top_n_sd_filter > 0):
            # Update table to match dashboard_data_store (which respects ordinal checkbox state)
            # This ensures the table reflects the filters and ordinal checkbox state after initial load
            updated_table_data = [row.copy() for row in dashboard_data_store]
        
        # Use current table rowData as the source of truth for active concepts.
        # Fall back to dashboard_data_store only when table data is not available yet.
        data_to_use = (dashboard_data_store if dashboard_store_triggered and dashboard_data_store
                       else row_data if row_data else dashboard_data_store)
        # A selection action publishes its rows with the trigger. The grid's
        # persistent mirror can arrive one client callback later and must not
        # make this render use the previous checkbox state.
        if (not dashboard_store_triggered and isinstance(_plots_trigger, dict)
                and _plots_trigger.get("study") == selected_study
                and isinstance(_plots_trigger.get("rows"), list)):
            data_to_use = _plots_trigger["rows"]
        if not records_match_study(data_to_use, selected_study):
            return create_empty_figure("Loading the selected comparison…"), get_default_container_style(), no_update
        clustering_results = clustering_for_study(clustering_results, selected_study)

        if data_to_use:
            had_top_n = any("_top_n_base_show" in row for row in data_to_use)
            if manual_selection:
                data_to_use = [dict(row) for row in data_to_use]
                for row in data_to_use:
                    row.pop("_top_n_base_show", None)
                    row.pop("_top_n_show", None)
            else:
                data_to_use = restore_top_n_candidates(data_to_use)
            if had_top_n and not (top_n_sd_filter and top_n_sd_filter > 0):
                updated_table_data = data_to_use
        
        if not data_to_use or not selected_study:
            # Transitional state during initial load/study switch:
            # keep existing figure to avoid transient blank plot flashes.
            return no_update, no_update, (updated_table_data if updated_table_data is not None else no_update)
        
        active_concepts = [row.copy() for row in data_to_use if row.get("_show") is True]
        
        if not active_concepts:
            # If this came from explicit filter/apply action, show empty-state message.
            # Otherwise keep existing figure during transitional updates.
            if trigger_id in ("plots-update-trigger-store", "composite-columns",
                              "dashboard-data-store", "selected-study-store"):
                return create_empty_figure("No active concepts. Check concepts in the table to display them."), get_default_container_style(), (updated_table_data if updated_table_data is not None else no_update)
            return no_update, no_update, (updated_table_data if updated_table_data is not None else no_update)

        selected_divergence_clusters = (
            [str(cluster).strip() for cluster in divergence_cluster_scope if str(cluster).strip()]
            if isinstance(divergence_cluster_scope, list)
            else []
        )
        sd_cluster_scope = selected_divergence_clusters if len(selected_divergence_clusters) >= 2 else None
        
        # Get data_patients from loaded parquet data
        # Since load_study_data is a background callback, loaded_parquet_data might not be
        # accessible in this process. Check if we have the data, and if not, try to access it.
        # If dashboard_data_store exists, data should be loaded
        if not dashboard_data_store:
            # Data is still loading in background: keep current figure to avoid blank flash.
            return no_update, no_update, (updated_table_data if updated_table_data is not None else no_update)
        
        # Try to get parquet data using centralized cache (works across background callbacks)
        parquet_data = load_study_parquet_data(
            selected_study,
            DATA_DIR,
            cache,
            loaded_parquet_data,
        )
        if parquet_data is None:
            # During load transitions, parquet may not yet be available in this worker.
            # Keep current plot instead of flashing an error/empty figure.
            return no_update, no_update, (updated_table_data if updated_table_data is not None else no_update)

        # The sidebar chooses one complete study view. Render only that loaded
        # occurrence scope, without a second timing control or intermediate state.
        timing = "first" if normalize_occurrence(parquet_data.get("_occurrence_mode", "all")) == "first" else "all"
        time_origin = read_time_origin(parquet_data)
        time_origin_recorded = parquet_data.get("_time_origin_recorded", has_time_origin(parquet_data))
        if timing == "first":
            active_concepts = [row for row in active_concepts if not _is_ordinal_concept_row(row)]
            if not active_concepts:
                return create_empty_figure("No active concepts. Check concepts in the table to display them."), get_default_container_style(), no_update
        
        # Check data mode
        data_mode = parquet_data.get("_mode", "patient")
        
        # Get dashboard data for concept info
        dashboard_data = data_to_use
        
        # Get mapping data for hover tooltips
        mapping_data = parquet_data.get("complementaryMappingTable")
        
        # Note: updated_table_data may already be set if dashboard-data-store was triggered
        
        # Initialize cache_key for summary mode caching (set later after filters are applied)
        cache_key = None
        
        if data_mode == "summary":
            # SUMMARY MODE: Use pre-computed distributions
            summary_key = "first_occurrence_summaries" if timing == "first" else "concept_summaries"
            concept_summaries = parquet_data.get(summary_key, pd.DataFrame())
            if timing == "first" and parquet_data.get("_occurrence_mode", "all") == "all":
                concept_summaries = occurrence_columns(concept_summaries, "all")
            if parquet_data.get("_occurrence_mode") == "first":
                concept_summaries.attrs["occurrence_mode"] = "first"
            if timing == "first" and concept_summaries.empty:
                message = ("First-occurrence timing is unavailable in this saved summary. "
                           "Recreate the summary or choose All occurrences.")
                return create_empty_figure(message), get_default_container_style(), no_update
            ordinal_summaries = parquet_data.get("ordinal_summaries", pd.DataFrame())
            
            if concept_summaries.empty:
                return create_empty_figure("Summary data not available."), get_default_container_style(), no_update
            
            # Import summary mode function
            from plots.composite import create_composite_plot_from_summary
            
            # Get clustering summary matrix for cluster overlay in summary mode
            # Load clustering data if clustering_results exists OR if top_n_sd_filter is set (even when "all" is selected)
            clustering_summary_matrix = None
            show_cluster_overlay = False
            
            # Determine k_value - use from clustering_results if available, otherwise default to 3
            k_value = 3
            if clustering_results:
                k_value = (
                    clustering_results.get("optimal_cluster_count")
                    or clustering_results.get("optimal_k")
                    or clustering_results.get("n_clusters")
                    or 3
                )
            elif top_n_sd_filter and top_n_sd_filter > 0:
                # If top_n_sd_filter is set but clustering_results is None, try to find available k
                available_k = get_available_cluster_k_values(parquet_data)
                if available_k:
                    k_value = min(available_k)  # Use smallest available k
            
            # Load clustering summary matrix if we have clustering_results OR if top_n_sd_filter is set
            if clustering_results or (top_n_sd_filter and top_n_sd_filter > 0):
                summary_key = f"clustering_k{k_value}_summary"
                if summary_key in parquet_data:
                    clustering_summary_matrix = parquet_data[summary_key]
                else:
                    # Try to load clustering file on demand
                    disease_folder = parquet_data.get("_disease_folder") or (DATA_DIR / selected_study)
                    clustering_summary_matrix = load_clustering_file(disease_folder, k_value, "summary")
                    if clustering_summary_matrix is not None:
                        # Cache it in parquet_data for future use
                        parquet_data[summary_key] = clustering_summary_matrix
                
                # Only show overlay when a specific cluster is selected (not "all")
                if selected_cluster and selected_cluster != "all":
                    show_cluster_overlay = True
            
            # Apply cluster prevalence filter when a specific cluster is selected
            # This filter is applied BEFORE the top N SD filter
            if show_cluster_overlay and clustering_summary_matrix is not None and cluster_prevalence_threshold and cluster_prevalence_threshold > 0:
                cluster_prevalence_lookup, _, _ = _build_summary_cluster_overlay_data(
                    clustering_summary_matrix=clustering_summary_matrix, selected_cluster=selected_cluster,
                    concept_summaries=parquet_data.get("concept_summaries", pd.DataFrame()),
                    ordinal_summaries=ordinal_summaries,
                )
                original_count = len(active_concepts)
                active_concepts = filter_by_cluster_prevalence(active_concepts, cluster_prevalence_lookup, cluster_prevalence_threshold)
                logger.info(f"  Cluster prevalence filter: {original_count} -> {len(active_concepts)} concepts (threshold: {cluster_prevalence_threshold}%)")
                
                if not active_concepts:
                    return create_empty_figure(f"No concepts with ≥{cluster_prevalence_threshold}% prevalence in Cluster {selected_cluster}."), get_default_container_style(), no_update
            
            # Apply top N SD filter LAST - after all other filters (target prevalence, ratio, heritage, cluster prevalence)
            # This ensures the top N selection is based on the concepts that passed all previous filters
            # Works for both "all" and specific cluster views
            if top_n_sd_filter and top_n_sd_filter > 0:
                active_concepts = filter_top_n_concepts_by_sd(
                    active_concepts, clustering_summary_matrix, top_n_sd_filter,
                    selected_clusters=sd_cluster_scope, reference_concepts=dashboard_data,
                )
                updated_table_data = _apply_passed_concept_filter_to_table(
                    data_to_use, _build_passed_concept_ids(active_concepts)
                )
                if not active_concepts:
                    return create_empty_figure(
                        "Top N by SD needs known prevalences for at least two clusters. "
                        "No eligible concepts are available for this scope."
                    ), get_default_container_style(), updated_table_data

            # Check if any concepts remain after all filters are applied
            # This handles the case where filters result in 0 active concepts
            if not active_concepts:
                return create_empty_figure("After filtering, no concepts remain. Please use more lenient filters."), get_default_container_style(), (updated_table_data if updated_table_data is not None else no_update)
            
            # Generate cache key AFTER all filters are applied (cluster prevalence, top N SD)
            # Use the FINAL active_concepts list to ensure cache key matches the actual plot
            # Note: Don't use cache when top_n_sd_filter is applied, as table needs updating
            if not (top_n_sd_filter and top_n_sd_filter > 0):
                # Create deterministic cache key from final active concepts, cluster selection, and threshold
                active_concept_ids = [str((concept_row_key(row), row.get("CONCEPT_NAME", ""))) for row in active_concepts]
                cache_key_parts = [
                    selected_study,
                    str(parquet_data.get("_source_signature", "")),
                    ",".join(active_concept_ids),
                    str(k_value),  # Include selected cluster count (k) for summary mode
                    str(selected_cluster or "all"),
                    str(cluster_prevalence_threshold),
                    str(data_mode), timing, str((show_age, show_male, show_clusters)),
                    str((time_origin, time_origin_recorded)),
                    str(top_n_sd_filter or 0)  # Include top_n_sd_filter in cache key
                ]
                cache_key = hashlib.md5("|".join(cache_key_parts).encode()).hexdigest()
                
                # Check cache BEFORE creating plot - early return if found
                if cache_key in plot_figure_cache:
                    # Move to end (most recently used)
                    plot_figure_cache.move_to_end(cache_key)
                    cached_fig, cached_style = plot_figure_cache[cache_key]
                    # Return cached figure with updated table data if needed
                    return cached_fig, cached_style, (updated_table_data if updated_table_data is not None else no_update)
            
            try:
                fig_composite, y_labels_order, heritage_groups_order = create_composite_plot_from_summary(
                    active_concepts, concept_summaries, dashboard_data,
                    ordinal_summaries=ordinal_summaries,
                    mapping_data=mapping_data,
                    selected_cluster=selected_cluster,  # Pass the actual selected_cluster (can be "all" or specific cluster)
                    clustering_summary_matrix=clustering_summary_matrix,
                    timing=timing,
                )
            except Exception as e:
                logger.error(f"Error creating summary plot: {e}", exc_info=True)
                raise
            
            # Initialize variables needed for later code (not used in summary mode but required to exist)
            cluster_patient_ids = None
            data_patients = pd.DataFrame()  # Empty placeholder
            data_initial = pd.DataFrame()
            data_person = pd.DataFrame()
        else:
            # PATIENT MODE: Use patient-level data
            if "data_patients" not in parquet_data:
                return create_empty_figure("Patient data not available."), get_default_container_style(), no_update
            
            data_patients = parquet_data["data_patients"]
            data_initial = parquet_data.get("data_initial", pd.DataFrame())
            data_person = parquet_data.get("data_person", pd.DataFrame())
            
            # Get cluster patient IDs if a specific cluster is selected
            cluster_patient_ids = None  # Primary cluster (red overlay)
            show_cluster_overlay = False
            
            if selected_cluster and selected_cluster != "all" and clustering_results:
                patient_assignments = clustering_results.get('patient_assignments', [])
                if patient_assignments:
                    if isinstance(patient_assignments, list):
                        df_assignments = pd.DataFrame(patient_assignments)
                    else:
                        df_assignments = patient_assignments
                    
                    if not df_assignments.empty and 'cluster' in df_assignments.columns and 'patient_id' in df_assignments.columns:
                        # Get raw cluster patient IDs for primary cluster (red)
                        raw_cluster_ids = df_assignments[df_assignments['cluster'] == selected_cluster]['patient_id'].tolist()
                        
                        # Normalize cluster_patient_ids for robust matching with data_patients
                        cluster_patient_ids = _expand_id_set(raw_cluster_ids, include_float=True)
                        
                        show_cluster_overlay = True
            
            # Apply cluster prevalence filter for patient mode when a specific cluster is selected
            if show_cluster_overlay and cluster_patient_ids and cluster_prevalence_threshold and cluster_prevalence_threshold > 0:
                cluster_prevalence_lookup = _build_patient_cluster_prevalence_data(
                    clustering_results=clustering_results, data_patients=data_patients,
                    dashboard_data=dashboard_data, active_concepts=active_concepts,
                    selected_cluster=selected_cluster,
                )
                original_count = len(active_concepts)
                active_concepts = filter_by_cluster_prevalence(active_concepts, cluster_prevalence_lookup, cluster_prevalence_threshold)
                logger.info(f"  Patient mode cluster prevalence filter: {original_count} -> {len(active_concepts)} concepts (threshold: {cluster_prevalence_threshold}%)")
                
                if not active_concepts:
                    return create_empty_figure(f"No concepts with ≥{cluster_prevalence_threshold}% prevalence in Cluster {selected_cluster}."), get_default_container_style(), no_update
            
            # Apply top N SD filter LAST for patient mode - after all other filters
            # This ensures the top N selection is based on the concepts that passed all previous filters
            if top_n_sd_filter and top_n_sd_filter > 0:
                matrix = (clustering_results or {}).get("summary_matrix")
                if isinstance(matrix, list):
                    matrix = pd.DataFrame(matrix)
                if not isinstance(matrix, pd.DataFrame):
                    matrix = None
                active_concepts = filter_top_n_concepts_by_sd(
                    active_concepts, matrix, top_n_sd_filter,
                    selected_clusters=sd_cluster_scope, reference_concepts=dashboard_data,
                )
                updated_table_data = _apply_passed_concept_filter_to_table(
                    data_to_use, _build_passed_concept_ids(active_concepts)
                )
                if not active_concepts:
                    return create_empty_figure(
                        "Top N by SD needs known prevalences for at least two clusters. "
                        "No eligible concepts are available for this scope."
                    ), get_default_container_style(), updated_table_data

            # Check if any concepts remain after all filters are applied (PATIENT MODE)
            # This handles the case where filters result in 0 active concepts
            if not active_concepts:
                return create_empty_figure("After filtering, no concepts remain. Please use more lenient filters."), get_default_container_style(), (updated_table_data if updated_table_data is not None else no_update)
            
            # Create the composite plot and get ordering information (PATIENT MODE)
            fig_composite, y_labels_order, heritage_groups_order = create_composite_plot(
                active_concepts, data_patients, dashboard_data,
                cluster_patient_ids=cluster_patient_ids,
                show_all_background=show_cluster_overlay,
                mapping_data=mapping_data,
                timing=timing,
            )
        
        # Set flag for patient data availability
        has_patient_data = data_mode != "summary" and not data_patients.empty
        
        # Build cluster prevalence data for prevalence plot
        # Key structure must match: (heritage, original_concept_id_for_ordinals OR concept_id_for_main, ordinal)
        cluster_prevalence_data = None
        cluster_age_stats_summary = {}  # For summary mode cluster age stats
        cluster_male_prop_stats_summary = {}  # For summary mode cluster male prop stats
        
        # Initialize clustering_summary_matrix for patient mode to avoid NameError
        if data_mode != "summary":
            clustering_summary_matrix = None
        
        if (
            show_cluster_overlay
            and clustering_results
            and data_mode == "summary"
            and clustering_summary_matrix is not None
        ):
            (
                cluster_prevalence_data,
                cluster_age_stats_summary,
                cluster_male_prop_stats_summary,
            ) = _build_summary_cluster_overlay_data(
                clustering_summary_matrix=clustering_summary_matrix,
                selected_cluster=selected_cluster,
                concept_summaries=parquet_data.get("concept_summaries", pd.DataFrame()),
                ordinal_summaries=ordinal_summaries,
            )

        
        if show_cluster_overlay and clustering_results and has_patient_data:
            cluster_prevalence_data = _build_patient_cluster_prevalence_data(
                clustering_results=clustering_results,
                data_patients=data_patients,
                dashboard_data=dashboard_data,
                active_concepts=active_concepts,
                selected_cluster=selected_cluster,
            )
        
        # Create the prevalence plot using the same ordering
        fig_prevalence = create_prevalence_plot(
            active_concepts, dashboard_data, y_labels_order, heritage_groups_order,
            cluster_prevalence_data=cluster_prevalence_data,
            show_all_background=show_cluster_overlay
        )
        
        # Calculate age statistics
        if has_patient_data:
            age_stats = calculate_age_stats(
                active_concepts, data_patients, data_initial, data_person, heritage_groups_order
            )
        else:
            concept_summaries = parquet_data.get("concept_summaries", pd.DataFrame())
            ordinal_summaries = parquet_data.get("ordinal_summaries", pd.DataFrame())
            age_stats = _build_summary_age_stats(
                active_concepts,
                concept_summaries,
                ordinal_summaries,
            )
        
        # The timing panel already uses one range across all heritage groups.
        time_x_min, time_x_max = fig_composite.layout.xaxis.range or (None, None)

        prevalence_x_min = 0.0
        prevalence_x_max = 1.0  # 100% = 1.0
        
        # Try to extract from prevalence plot if available
        if hasattr(fig_prevalence.layout, 'xaxis') and hasattr(fig_prevalence.layout.xaxis, 'range'):
            prev_range = fig_prevalence.layout.xaxis.range
            if prev_range:
                prevalence_x_min = prev_range[0]
                prevalence_x_max = prev_range[1]
        
        # 3. Age (Column 3) - calculate from age statistics
        age_x_min = None
        age_x_max = None
        overall_avg_age = None
        
        if age_stats and not data_patients.empty and not data_initial.empty and not data_person.empty:
            # Calculate overall average age from all unique people in the target cohort
            # This is the true study average, not person-concept combinations
            all_mean_ages = []
            
            # Create mappings for age calculation
            # IMPORTANT: Filter to target cohort first to avoid using control cohort dates
            target_initial = data_initial[data_initial['COHORT_DEFINITION_ID'] == 'target']
            initial_map = target_initial.set_index('SUBJECT_ID')['COHORT_START_DATE'].to_dict()
            person_map = data_person.set_index('PERSON_ID')['YEAR_OF_BIRTH'].to_dict()
            
            # Get all unique people in the target cohort
            target_patients = data_initial[data_initial['COHORT_DEFINITION_ID'] == 'target']['SUBJECT_ID'].unique()
            
            # Calculate ages for all unique people in target cohort
            all_individual_ages = []
            for person_id in target_patients:
                birth_year = person_map.get(person_id)
                if birth_year is None or pd.isna(birth_year):
                    continue
                
                cohort_start = initial_map.get(person_id)
                if cohort_start is None or pd.isna(cohort_start):
                    continue
                
                try:
                    cohort_date = pd.to_datetime(cohort_start)
                    birth_year_int = int(birth_year)
                    age = cohort_date.year - birth_year_int
                    
                    if age >= 0 and age <= 150:
                        all_individual_ages.append(age)
                except (ValueError, TypeError, AttributeError):
                    continue
            
            # Calculate overall average from all unique people in target cohort
            if all_individual_ages:
                overall_avg_age = np.mean(all_individual_ages)
            
        elif age_stats and data_mode == "summary":
            # SUMMARY MODE: Read overall_avg_age from metadata
            metadata = parquet_data.get("_metadata", {})
            demographics = metadata.get("demographics", {})
            overall_avg_age = demographics.get("age_mean")
            
        
        cluster_age_stats = {}
        if show_cluster_overlay and cluster_patient_ids:
            cluster_age_stats = _build_patient_cluster_age_stats(
                heritage_groups_order=heritage_groups_order,
                data_patients=data_patients,
                data_initial=data_initial,
                data_person=data_person,
                cluster_patient_ids=cluster_patient_ids,
            )
        
        # Create the age plot using the same ordering
        # Use cluster_age_stats_summary for summary mode, cluster_age_stats for patient mode
        effective_cluster_age_stats = None
        if show_cluster_overlay:
            if data_mode == "summary" and cluster_age_stats_summary:
                effective_cluster_age_stats = cluster_age_stats_summary
            elif cluster_age_stats:
                effective_cluster_age_stats = cluster_age_stats
        
        fig_age = create_age_plot(
            heritage_groups_order, age_stats, overall_avg_age,
            cluster_age_stats=effective_cluster_age_stats,
            show_cluster_overlay=show_cluster_overlay,
            show_error_bars=True  # Always show error bars (same as patient mode)
        )
        if fig_age.layout.xaxis.range:
            age_x_min, age_x_max = fig_age.layout.xaxis.range
        
        # Calculate male proportion statistics
        if has_patient_data:
            male_prop_stats = calculate_male_prop_stats(
                active_concepts, data_patients, data_initial, data_person, heritage_groups_order
            )
        else:
            male_prop_stats = summary_male_prop_stats(concept_summaries, ordinal_summaries)

        # Calculate overall average male proportion from all unique people in the target cohort
        overall_avg_male_prop = None
        male_prop_x_min = 0.0
        male_prop_x_max = 1.0
        
        if male_prop_stats and has_patient_data and not data_patients.empty and not data_person.empty:
            # Get all unique people in the target cohort
            target_patients = data_initial[data_initial['COHORT_DEFINITION_ID'] == 'target']['SUBJECT_ID'].unique()
            
            # Create mapping from PERSON_ID to GENDER_CONCEPT_ID
            person_map = data_person.set_index('PERSON_ID')['GENDER_CONCEPT_ID'].to_dict()
            
            # Calculate male proportions for all unique people in target cohort
            all_male_indicators = []
            for person_id in target_patients:
                gender_concept_id = person_map.get(person_id)
                if gender_concept_id is None or pd.isna(gender_concept_id):
                    continue
                # 8507 = male
                is_male = (gender_concept_id == 8507)
                all_male_indicators.append(1 if is_male else 0)
            
            # Calculate overall average from all unique people in target cohort
            if all_male_indicators:
                overall_avg_male_prop = np.mean(all_male_indicators)
            
        elif male_prop_stats and data_mode == "summary":
            # SUMMARY MODE: Read overall_avg_male_prop from metadata
            metadata = parquet_data.get("_metadata", {})
            demographics = metadata.get("demographics", {})
            overall_avg_male_prop = demographics.get("male_proportion")
            
        cluster_male_prop_stats = {}
        if show_cluster_overlay and cluster_patient_ids:
            cluster_male_prop_stats = _build_patient_cluster_male_prop_stats(
                heritage_groups_order=heritage_groups_order,
                data_patients=data_patients,
                data_person=data_person,
                cluster_patient_ids=cluster_patient_ids,
            )
        
        # Create the male proportion plot using the same ordering
        # Use cluster_male_prop_stats_summary for summary mode, cluster_male_prop_stats for patient mode
        effective_cluster_male_prop_stats = None
        if show_cluster_overlay:
            if data_mode == "summary" and cluster_male_prop_stats_summary:
                effective_cluster_male_prop_stats = cluster_male_prop_stats_summary
            elif cluster_male_prop_stats:
                effective_cluster_male_prop_stats = cluster_male_prop_stats
        
        fig_male_prop, male_prop_x_min, male_prop_x_max, _ = create_male_prop_plot(
            heritage_groups_order, male_prop_stats, overall_avg_male_prop,
            cluster_male_prop_stats=effective_cluster_male_prop_stats,
            show_cluster_overlay=show_cluster_overlay,
            show_error_bars=True  # Always show error bars (same as patient mode)
        )
        if fig_male_prop.layout.xaxis.range:
            male_prop_x_min, male_prop_x_max = fig_male_prop.layout.xaxis.range

        # Calculate row heights based on concepts per heritage (30px per concept)
        concepts_per_heritage = {}
        for heritage, items in heritage_groups_order.items():
            concepts_per_heritage[heritage] = len(items)
        
        # Get heritages in order (only those that have data AND have at least 1 concept)
        heritages_with_data = [h for h in HERITAGE_ORDER if h in heritage_groups_order and concepts_per_heritage.get(h, 0) > 0]
        num_rows = len(heritages_with_data)
        
        # Also remove empty heritages from heritage_groups_order to keep consistent
        heritage_groups_order = {h: heritage_groups_order[h] for h in heritages_with_data}
        
        # Handle case where no heritages have concepts
        if num_rows == 0:
            return create_empty_figure("No concepts to display after filtering."), get_default_container_style(), (updated_table_data if updated_table_data is not None else no_update)
        
        # Calculate row heights: use actual item count from heritage_groups_order for accurate heights
        # This ensures the height reflects the filtered concepts, not the original counts
        row_heights = []
        for h in heritages_with_data:
            item_count = len(heritage_groups_order.get(h, []))
            row_heights.append(max(1, item_count) * 30)  # Ensure at least 30px per row to avoid zero height
        
        # Check if clustering results are available.
        # Be tolerant to differing payload schemas (optimal_cluster_count vs optimal_k/n_clusters).
        effective_clustering_results = clustering_results
        optimal_k = 0
        cluster_data_available = False

        # Summary-mode fallback: build minimal clustering payload from loaded summary matrix.
        if (
            effective_clustering_results is None
            and data_mode == "summary"
            and clustering_summary_matrix is not None
            and not clustering_summary_matrix.empty
        ):
            cluster_col = "cluster" if "cluster" in clustering_summary_matrix.columns else (
                "CLUSTER" if "CLUSTER" in clustering_summary_matrix.columns else None
            )
            if cluster_col:
                unique_clusters = [str(c) for c in clustering_summary_matrix[cluster_col].dropna().unique().tolist()]
                cluster_counts = {}
                count_col = "total_cluster_patients" if "total_cluster_patients" in clustering_summary_matrix.columns else (
                    "TOTAL_CLUSTER_PATIENTS" if "TOTAL_CLUSTER_PATIENTS" in clustering_summary_matrix.columns else None
                )
                if count_col:
                    for cluster_label in unique_clusters:
                        cluster_rows = clustering_summary_matrix[
                            clustering_summary_matrix[cluster_col].astype(str) == cluster_label
                        ]
                        if not cluster_rows.empty:
                            try:
                                cluster_counts[cluster_label] = int(cluster_rows[count_col].iloc[0])
                            except Exception:
                                continue

                effective_clustering_results = {
                    "summary_matrix": clustering_summary_matrix.to_dict("records"),
                    "patient_assignments": [],
                    "cluster_counts": cluster_counts,
                    "optimal_cluster_count": len(unique_clusters),
                    "_mode": "summary",
                }

        if effective_clustering_results:
            optimal_k = (
                effective_clustering_results.get('optimal_cluster_count')
                or effective_clustering_results.get('optimal_k')
                or effective_clustering_results.get('n_clusters')
                or 0
            )
            summary_matrix_data = effective_clustering_results.get('summary_matrix', [])
            has_summary = (not summary_matrix_data.empty if isinstance(summary_matrix_data, pd.DataFrame)
                           else bool(summary_matrix_data))
            if not optimal_k and has_summary:
                try:
                    summary_df_tmp = pd.DataFrame(summary_matrix_data)
                    cluster_col = "cluster" if "cluster" in summary_df_tmp.columns else ("CLUSTER" if "CLUSTER" in summary_df_tmp.columns else None)
                    if cluster_col:
                        optimal_k = int(summary_df_tmp[cluster_col].nunique())
                except Exception:
                    optimal_k = 0
            if optimal_k > 0 and has_summary:
                cluster_data_available = True
        
        fig_combined = assemble_composite(
            fig_composite, fig_prevalence, heritage_groups_order,
            dashboard_data=dashboard_data, data_patients=data_patients,
            clustering_results=effective_clustering_results,
            show_clusters=show_clusters and cluster_data_available,
            age=fig_age if show_age else None, male=fig_male_prop if show_male else None,
            age_range=[age_x_min, age_x_max], male_range=[male_prop_x_min, male_prop_x_max],
            overall_age=overall_avg_age, overall_male=overall_avg_male_prop,
            time_range=[time_x_min, time_x_max],
            prevalence_range=[prevalence_x_min, prevalence_x_max],
            show_cluster_overlay=show_cluster_overlay, timing=timing,
        )

        apply_occurrence_labels(fig_combined, parquet_data.get("_occurrence_mode", "all"))
        apply_time_origin_labels(fig_combined, time_origin, recorded=time_origin_recorded)
        annotate_comparison(fig_combined, {"study": parquet_data.get("_base_study"),
                            "comparison": parquet_data.get("_comparison"),
                            "revision": parquet_data.get("_comparison_revision"),
                            "occurrence_mode": parquet_data.get("_occurrence_mode")})

        # Plot height and optional-column width come from the shared assembler.
        # The client controller sizes only the inner graph; controls and legend
        # contribute their natural height rather than a fixed allowance.
        container_style = get_default_container_style()
        
        # Store in cache (LRU eviction) - cache the complete combined figure
        # Cache key was generated earlier (before plot creation) for summary mode
        # Only store if cache_key exists (summary mode and not using top_n_sd_filter)
        if data_mode == "summary" and cache_key is not None:
            # Remove oldest entry if cache is full
            if len(plot_figure_cache) >= MAX_PLOT_CACHE_SIZE:
                plot_figure_cache.popitem(last=False)  # Remove oldest (first) item
            # Store new figure and move to end (most recently used)
            plot_figure_cache[cache_key] = (fig_combined, container_style)
            plot_figure_cache.move_to_end(cache_key)
        
        # Return figure, container style, and updated table data (if top N SD filter was applied)
        return fig_combined, container_style, (updated_table_data if updated_table_data is not None else no_update)

    @app.callback(
        Output("dashboard-export-download", "data"),
        Input("download-dashboard-tsv-btn", "n_clicks"),
        [
            State("dashboard-table-state", "data"),
            State("dashboard-data-store", "data"),
            State("selected-study-store", "data"),
            State("clustering-results-store", "data"),
            State("data-mode-store", "data"),
        ],
        prevent_initial_call=True,
    )
    def export_active_concepts_tsv(
        n_clicks: Optional[int],
        row_data: Optional[List[Dict]],
        dashboard_data_store: Optional[List[Dict]],
        selected_study: Optional[str],
        clustering_results: Optional[Dict],
        data_mode_store: Optional[str],
    ):
        if not exports_enabled:
            return no_update
        if not n_clicks or not selected_study:
            return no_update

        data_to_use = row_data if row_data else dashboard_data_store
        if not records_match_study(data_to_use, selected_study):
            return no_update
        clustering_results = clustering_for_study(clustering_results, selected_study)
        if not data_to_use:
            return no_update

        active_concepts = [row.copy() for row in data_to_use if row.get("_show") is True]
        if not active_concepts:
            return no_update

        parquet_data = load_study_parquet_data(
            selected_study,
            DATA_DIR,
            cache,
            loaded_parquet_data,
        )
        if parquet_data is None:
            return no_update

        data_mode = parquet_data.get("_mode", data_mode_store or "patient")
        heritage_groups_order = _build_export_heritage_groups(active_concepts)

        age_stats = {}
        male_prop_stats = {}

        if data_mode == "summary":
            concept_summaries = parquet_data.get("concept_summaries", pd.DataFrame())
            ordinal_summaries = parquet_data.get("ordinal_summaries", pd.DataFrame())
            age_stats = _build_summary_age_stats(
                active_concepts,
                concept_summaries,
                ordinal_summaries,
            )
            male_prop_stats = summary_male_prop_stats(concept_summaries, ordinal_summaries)
        else:
            data_patients = parquet_data.get("data_patients", pd.DataFrame())
            data_initial = parquet_data.get("data_initial", pd.DataFrame())
            data_person = parquet_data.get("data_person", pd.DataFrame())
            if not data_patients.empty and not data_initial.empty and not data_person.empty:
                age_stats = calculate_age_stats(
                    active_concepts, data_patients, data_initial, data_person, heritage_groups_order
                )
                male_prop_stats = calculate_male_prop_stats(
                    active_concepts, data_patients, data_initial, data_person, heritage_groups_order
                )

        summary_matrix = pd.DataFrame()
        if clustering_results and clustering_results.get("summary_matrix"):
            summary_data = clustering_results.get("summary_matrix", [])
            summary_matrix = pd.DataFrame(summary_data) if isinstance(summary_data, list) else summary_data

        if summary_matrix is None or summary_matrix.empty:
            summary_matrix = pd.DataFrame()
            if data_mode == "summary":
                k_value = 3
                if clustering_results:
                    k_value = (
                        clustering_results.get("optimal_cluster_count")
                        or clustering_results.get("optimal_k")
                        or clustering_results.get("n_clusters")
                        or 3
                    )
                else:
                    available_k = get_available_cluster_k_values(parquet_data)
                    if available_k:
                        k_value = min(available_k)
                summary_key = f"clustering_k{k_value}_summary"
                summary_matrix = parquet_data.get(summary_key, pd.DataFrame())
                if summary_matrix is None or summary_matrix.empty:
                    disease_folder = parquet_data.get("_disease_folder") or (DATA_DIR / selected_study)
                    loaded_summary = load_clustering_file(disease_folder, k_value, "summary")
                    if loaded_summary is not None:
                        summary_matrix = loaded_summary

        summary_matrix = summary_matrix if isinstance(summary_matrix, pd.DataFrame) else pd.DataFrame()

        summary_concept_col = _first_existing_column(summary_matrix, ["CONCEPT_ID", "concept_id"])
        summary_cluster_col = _first_existing_column(summary_matrix, ["cluster", "CLUSTER"])
        summary_prevalence_col = _first_existing_column(summary_matrix, ["prevalence", "PREVALENCE"])
        summary_median_col = _first_existing_column(
            summary_matrix,
            ["time_median", "median_days", "MEDIAN_FIRST_OCCURRENCE", "TIME_MEDIAN", "MEDIAN_DAYS"],
        )
        summary_ordinal_col = _first_existing_column(summary_matrix, ["ORDINAL", "ordinal"])

        if not summary_matrix.empty and summary_concept_col and summary_cluster_col:
            summary_matrix = summary_matrix.copy()
            summary_matrix["__concept_norm"] = summary_matrix[summary_concept_col].apply(
                lambda cid: str(_normalize_concept_id(cid))
            )
            summary_matrix["__cluster_norm"] = summary_matrix[summary_cluster_col].apply(_normalize_cluster_label)
            summary_matrix["__ordinal_num"] = [row_occurrence(row) or 0 for row in summary_matrix.to_dict("records")]

        cluster_labels: List[str] = []
        if not summary_matrix.empty and "__cluster_norm" in summary_matrix.columns:
            cluster_labels = sorted(
                [c for c in summary_matrix["__cluster_norm"].dropna().unique().tolist() if c],
                key=_cluster_sort_key,
            )
        elif clustering_results:
            cluster_counts = clustering_results.get("cluster_counts", {})
            if cluster_counts:
                cluster_labels = sorted(
                    [_normalize_cluster_label(label) for label in cluster_counts.keys()],
                    key=_cluster_sort_key,
                )
            if not cluster_labels:
                k_val = (
                    clustering_results.get("optimal_cluster_count")
                    or clustering_results.get("optimal_k")
                    or clustering_results.get("n_clusters")
                    or 0
                )
                if k_val:
                    cluster_labels = [f"C{i + 1}" for i in range(int(k_val))]

        cluster_labels = [label for label in cluster_labels if label]

        cluster_patient_map: Dict[str, set] = {}
        target_patients_df = pd.DataFrame()
        patient_concept_col = None
        patient_person_col = None
        patient_time_col = None
        patient_heritage_col = None

        if cluster_labels and data_mode != "summary" and clustering_results:
            data_patients = parquet_data.get("data_patients", pd.DataFrame())
            patient_assignments_data = clustering_results.get("patient_assignments", [])
            patient_assignments_df = (
                pd.DataFrame(patient_assignments_data)
                if isinstance(patient_assignments_data, list)
                else patient_assignments_data
            )
            if not isinstance(patient_assignments_df, pd.DataFrame):
                patient_assignments_df = pd.DataFrame()

            assignment_patient_col = _first_existing_column(
                patient_assignments_df, ["patient_id", "PERSON_ID", "person_id", "SUBJECT_ID", "subject_id"]
            )
            assignment_cluster_col = _first_existing_column(patient_assignments_df, ["cluster", "CLUSTER"])

            cohort_col = _first_existing_column(data_patients, ["COHORT_DEFINITION_ID", "cohort_definition_id"])
            patient_concept_col = _first_existing_column(data_patients, ["CONCEPT_ID", "concept_id"])
            patient_person_col = _first_existing_column(
                data_patients, ["PERSON_ID", "person_id", "SUBJECT_ID", "subject_id", "patient_id"]
            )
            patient_time_col = _first_existing_column(data_patients, ["TIME_TO_EVENT", "time_to_event"])
            patient_heritage_col = _first_existing_column(data_patients, ["HERITAGE", "heritage"])

            if (
                not data_patients.empty
                and not patient_assignments_df.empty
                and assignment_patient_col
                and assignment_cluster_col
                and cohort_col
                and patient_concept_col
                and patient_person_col
                and patient_time_col
            ):
                target_patients_df = data_patients[
                    data_patients[cohort_col].astype(str).str.lower() == "target"
                ].copy()
                if not target_patients_df.empty:
                    target_patients_df["__concept_norm"] = target_patients_df[patient_concept_col].apply(
                        lambda cid: str(_normalize_concept_id(cid))
                    )
                    target_patients_df["__person_norm"] = target_patients_df[patient_person_col].apply(
                        _normalize_person_id
                    )

                    patient_assignments_df = patient_assignments_df.copy()
                    patient_assignments_df["__person_norm"] = patient_assignments_df[assignment_patient_col].apply(
                        _normalize_person_id
                    )
                    patient_assignments_df["__cluster_norm"] = patient_assignments_df[assignment_cluster_col].apply(
                        _normalize_cluster_label
                    )
                    for cluster_label in cluster_labels:
                        cluster_patient_map[cluster_label] = set(
                            patient_assignments_df[
                                patient_assignments_df["__cluster_norm"] == cluster_label
                            ]["__person_norm"].tolist()
                        )

        export_rows = []
        for concept in active_concepts:
            concept_name = concept.get("CONCEPT_NAME") or concept.get("concept_name") or ""
            concept_id = concept.get("CONCEPT_ID") or concept.get("_concept_id") or concept.get("concept_id")
            heritage = concept.get("HERITAGE") or concept.get("heritage") or ""
            ordinal_number = _extract_ordinal_number(concept)

            age_entry = age_stat_entry(age_stats, concept) or {}
            male_entry = male_stat_entry(male_prop_stats, concept) or {}

            target_prev_pct = _safe_float(concept.get("TARGET_SUBJECT_PREVALENCE_PCT"))
            if np.isnan(target_prev_pct):
                base_prev = _safe_float(concept.get("TARGET_SUBJECT_PREVALENCE"))
                if not np.isnan(base_prev):
                    target_prev_pct = base_prev * 100

            enrichment_ratio = _safe_float(concept.get("PREVALENCE_DIFFERENCE_RATIO_DISPLAY"))
            if np.isnan(enrichment_ratio):
                enrichment_ratio = _safe_float(concept.get("PREVALENCE_DIFFERENCE_RATIO"))

            mean_age = _safe_float(age_entry.get("mean_age"))
            age_ci_low = _safe_float(age_entry.get("ci_low"))
            age_ci_high = _safe_float(age_entry.get("ci_high"))

            male_prop = _safe_float(male_entry.get("mean_male_prop"))
            male_ci_low = _safe_float(male_entry.get("ci_low"))
            male_ci_high = _safe_float(male_entry.get("ci_high"))

            row = {
                "Concept Name": concept_name,
                "Concept ID": concept_id,
                "Domain": heritage,
                "Level": concept.get("ABSTRACTION_LEVEL"),
                "OCCURRENCE": row_occurrence(concept),
                "Median occurrence time (days)": _safe_float(concept.get("MEDIAN_TIME_TO_EVENT")),
                "Target Prevalence (%)": target_prev_pct,
                "Enrichment Ratio (Target vs Control)": enrichment_ratio,
                "Mean Age (Years)": mean_age,
                "Age 95% CI Lower (Years)": age_ci_low,
                "Age 95% CI Upper (Years)": age_ci_high,
                "Age 95% CI (Years)": _format_ci(age_ci_low, age_ci_high),
                "Male Proportion (%)": male_prop * 100 if not np.isnan(male_prop) else np.nan,
                "Male Proportion 95% CI Lower (%)": male_ci_low * 100 if not np.isnan(male_ci_low) else np.nan,
                "Male Proportion 95% CI Upper (%)": male_ci_high * 100 if not np.isnan(male_ci_high) else np.nan,
                "Male Proportion 95% CI (%)": _format_ci(
                    male_ci_low * 100 if not np.isnan(male_ci_low) else np.nan,
                    male_ci_high * 100 if not np.isnan(male_ci_high) else np.nan,
                ),
            }

            for cluster_label in cluster_labels:
                prevalence_pct = np.nan
                median_days = np.nan

                if not summary_matrix.empty and summary_concept_col and summary_cluster_col:
                    is_ordinal = _is_ordinal_concept_row(concept)
                    original_concept_id = concept.get("ORIGINAL_CONCEPT_ID") or concept.get("original_concept_id")
                    concept_candidates = [
                        concept.get("CONCEPT_ID"),
                        concept.get("_concept_id"),
                        concept.get("concept_id"),
                    ]
                    if original_concept_id is not None:
                        concept_candidates.append(original_concept_id)
                    concept_candidates = [
                        str(_normalize_concept_id(candidate))
                        for candidate in concept_candidates
                        if candidate is not None
                    ]
                    concept_candidates = list(dict.fromkeys(concept_candidates))

                    concept_subset = summary_matrix[
                        (summary_matrix["__cluster_norm"] == cluster_label)
                        & (summary_matrix["__concept_norm"].isin(concept_candidates))
                    ]

                    concept_subset = concept_subset.loc[concept_subset["__ordinal_num"] == (row_occurrence(concept) or 0)]
                    if "HERITAGE" in concept_subset and heritage:
                        concept_subset = concept_subset.loc[concept_subset.HERITAGE.astype(str) == str(heritage)]
                    if "ABSTRACTION_LEVEL" in concept_subset and "ABSTRACTION_LEVEL" in concept:
                        concept_subset = concept_subset.loc[concept_subset.ABSTRACTION_LEVEL == concept["ABSTRACTION_LEVEL"]]

                    if not concept_subset.empty:
                        selected_row = concept_subset.iloc[0]
                        if summary_prevalence_col:
                            prevalence_raw = _safe_float(selected_row.get(summary_prevalence_col))
                            if not np.isnan(prevalence_raw):
                                prevalence_pct = prevalence_raw * 100 if prevalence_raw <= 1 else prevalence_raw
                        if summary_median_col:
                            median_days = _safe_float(selected_row.get(summary_median_col))

                if (
                    (np.isnan(prevalence_pct) or np.isnan(median_days))
                    and not target_patients_df.empty
                    and cluster_label in cluster_patient_map
                    and patient_concept_col
                    and patient_person_col
                    and patient_time_col
                ):
                    patient_prev, patient_median = _compute_patient_cluster_metrics_for_concept(
                        concept,
                        cluster_patients=cluster_patient_map[cluster_label],
                        target_patients_df=target_patients_df,
                        concept_col=patient_concept_col,
                        person_col=patient_person_col,
                        time_col=patient_time_col,
                        heritage_col=patient_heritage_col,
                    )
                    if np.isnan(prevalence_pct):
                        prevalence_pct = patient_prev
                    if np.isnan(median_days):
                        median_days = patient_median

                row[f"Cluster {cluster_label} Prevalence (%)"] = prevalence_pct
                row[f"Cluster {cluster_label} Median occurrence time (days)"] = median_days

            export_rows.append(row)

        if not export_rows:
            return no_update

        export_df = pd.DataFrame(export_rows)
        time_origin = read_time_origin(parquet_data)
        if time_origin or parquet_data.get("_time_origin_recorded", has_time_origin(parquet_data)):
            export_df["Time origin (days from original index)"] = time_origin
        fixed_precision = {
            "Median occurrence time (days)": 1,
            "Target Prevalence (%)": 2,
            "Enrichment Ratio (Target vs Control)": 3,
            "Mean Age (Years)": 2,
            "Age 95% CI Lower (Years)": 2,
            "Age 95% CI Upper (Years)": 2,
            "Male Proportion (%)": 2,
            "Male Proportion 95% CI Lower (%)": 2,
            "Male Proportion 95% CI Upper (%)": 2,
        }
        for column_name, decimals in fixed_precision.items():
            if column_name in export_df.columns:
                export_df[column_name] = pd.to_numeric(export_df[column_name], errors="coerce").round(decimals)
        for column_name in export_df.columns:
            if column_name.startswith("Cluster ") and column_name.endswith("Prevalence (%)"):
                export_df[column_name] = pd.to_numeric(export_df[column_name], errors="coerce").round(2)
            if column_name.startswith("Cluster ") and column_name.endswith("Occurrence (Days)"):
                export_df[column_name] = pd.to_numeric(export_df[column_name], errors="coerce").round(1)

        export_study = str(selected_study)
        if parquet_data.get("_draft_alias"):
            _base, separator, suffix = export_study.partition("/")
            export_study = str(parquet_data.get("_base_study") or "study") + (separator + suffix)
        safe_study = "".join(
            ch if (ch.isalnum() or ch in {"-", "_"}) else "_" for ch in export_study
        )
        timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")
        filename = f"{safe_study}_active_concepts_{timestamp}.tsv"

        tsv_content = export_df.to_csv(sep="\t", index=False, na_rep="")
        return {
            "content": tsv_content,
            "filename": filename,
            "type": "text/tab-separated-values; charset=utf-8",
        }
