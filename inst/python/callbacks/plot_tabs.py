"""Overlap and trajectory tab callback registration."""

from pathlib import Path
from typing import Dict, List, Optional

import pandas as pd
from dash import Input, Output, State, dash_table, dcc, html, callback_context, no_update

from callbacks.common import (
    extract_active_concepts_and_heritage_groups,
    load_study_parquet_data,
    clustering_for_study,
)
from data.cache import get_or_load_clustering_file, update_cache
from data.loader import load_clustering_file
from plots.clustering_plots import (
    create_overlap_plot,
    create_overlap_plot_from_summary,
    highlight_overlap_concept,
    overlap_click_selection,
    create_trajectory_plot,
    create_trajectory_plot_from_summary,
)
from utils.helpers import is_exports_enabled


def register_plot_tab_callbacks(
    app,
    *,
    data_dir: Path,
    cache_store,
    loaded_parquet_data_store: Dict[str, Dict[str, pd.DataFrame]],
    normalize_concept_id_fn,
) -> None:
    """Register callbacks for overlap and trajectory tab content."""
    DATA_DIR = data_dir
    cache = cache_store
    loaded_parquet_data = loaded_parquet_data_store
    _normalize_concept_id = normalize_concept_id_fn
    exports_enabled = is_exports_enabled()
    plotly_graph_config = {"displayModeBar": True, "scrollZoom": False}
    if not exports_enabled:
        plotly_graph_config["modeBarButtonsToRemove"] = ["toImage"]

    # Overlap tab callbacks
    def overlap_notice(message):
        # Keep a graph mounted so an empty/filtered view also clears selection.
        figure = {"data": [], "layout": {"height": 200, "meta": {"overlap_concept_ids": []},
            "annotations": [{"text": message, "xref": "paper", "yref": "paper", "x": .5, "y": .5,
                             "showarrow": False}], "xaxis": {"visible": False}, "yaxis": {"visible": False}}}
        return dcc.Graph(id="overlap-heatmap", figure=figure, config=plotly_graph_config)

    @app.callback(
        Output("overlap-group-selector", "options"),
        Input("clustering-results-store", "data"),
        prevent_initial_call=False
    )
    def update_overlap_group_options(clustering_results: Optional[Dict]):
        """Update the group selector options based on clustering results."""
        options = [{"label": "Overall", "value": "overall"}]
        cluster_counts = {}  # Initialize to avoid UnboundLocalError
        optimal_k = 0  # Initialize to avoid UnboundLocalError
        
        if clustering_results:
            optimal_k = clustering_results.get('optimal_k', 0)
            # Also try 'n_clusters' and 'optimal_cluster_count' keys
            if optimal_k == 0:
                optimal_k = clustering_results.get('n_clusters', 0)
            if optimal_k == 0:
                optimal_k = clustering_results.get('optimal_cluster_count', 0)
            
            # First try to get cluster_counts directly (works for both patient and summary mode)
            cluster_counts = clustering_results.get('cluster_counts', {})
        
        if cluster_counts:
            # Use pre-computed cluster counts (summary mode or patient mode with counts)
            # Sort clusters by name (C1, C2, etc.)
            sorted_clusters = sorted(cluster_counts.keys(), key=lambda x: int(x[1:]) if x.startswith('C') and x[1:].isdigit() else 999)
            for cluster_label in sorted_clusters:
                count = cluster_counts.get(cluster_label, 0)
                cluster_num = cluster_label[1:] if cluster_label.startswith('C') else cluster_label
                options.append({
                    "label": f"Cluster {cluster_num} (n={count})",
                    "value": f"cluster_{cluster_num}"
                })
        elif clustering_results:
            # Fallback: try to get from patient_assignments (patient mode only)
            patient_assignments_data = clustering_results.get('patient_assignments', [])
            
            if isinstance(patient_assignments_data, list):
                patient_assignments = pd.DataFrame(patient_assignments_data) if patient_assignments_data else pd.DataFrame()
            else:
                patient_assignments = patient_assignments_data
            
            # If optimal_k is still 0, try to infer from patient_assignments
            if optimal_k == 0 and not patient_assignments.empty and 'cluster' in patient_assignments.columns:
                unique_clusters = patient_assignments['cluster'].unique()
                optimal_k = len(unique_clusters)
            
            if not patient_assignments.empty and optimal_k > 0:
                # Count patients per cluster
                cluster_counts = patient_assignments['cluster'].value_counts().to_dict()
                
                for i in range(optimal_k):
                    cluster_label = f"C{i+1}"
                    count = cluster_counts.get(cluster_label, 0)
                    options.append({
                        "label": f"Cluster {i+1} (n={count})",
                        "value": f"cluster_{i+1}"
                    })
        
        return options
    
    
    @app.callback(
        Output("overlap-plot-container", "children"),
        [Input("clustering-results-store", "data"),
         Input("plots-update-trigger-store", "data"),
         Input("dashboard-table", "rowData"),
         Input("overlap-group-selector", "value"),
         Input("overlap-metric-selector", "value"),
         Input("overlap-selection-store", "data"),
         Input("main-tabs", "value")],
        [State("selected-study-store", "data"),
         State("data-mode-store", "data")],
        prevent_initial_call=True
    )
    def update_overlap_plot(
        clustering_results: Optional[Dict],
        _plots_trigger: Optional[float],
        row_data: Optional[List[Dict]],
        selected_group: str,
        metric: str,
        selection: Optional[Dict],
        *context,
    ):
        """Update the overlap plot when parameters change.
        
        In summary mode, uses pre-computed pairwise overlap data.
        In patient mode, computes overlap from patient-level data.
        """
        if len(context) == 2:
            main_tab = None
            selected_study, _data_mode = context
        else:
            main_tab, selected_study, _data_mode = context
        if main_tab is not None and main_tab != "overlap":
            return no_update
        clustering_results = clustering_for_study(clustering_results, selected_study)
        selected_concept = (selection.get("concept") if isinstance(selection, dict)
                            and selection.get("study") == selected_study else None)
        if not clustering_results or not selected_study:
            return overlap_notice("Waiting for clustering results...")
        
        # Get data using centralized cache (works across background callbacks)
        parquet_data = load_study_parquet_data(
            selected_study,
            DATA_DIR,
            cache,
            loaded_parquet_data,
        )
        if parquet_data is None:
            return overlap_notice("Study data not loaded.")
        actual_data_mode = parquet_data.get("_mode", "patient")
        active_concepts, heritage_groups_order = extract_active_concepts_and_heritage_groups(
            row_data,
            _normalize_concept_id,
        )
        
        if not active_concepts:
            return overlap_notice("No active concepts selected.")
        
        try:
            # Summary mode: use pre-computed pairwise overlap data
            if actual_data_mode == "summary":
                # Get the k value from clustering results
                optimal_k = clustering_results.get("optimal_k") or clustering_results.get("optimal_cluster_count", 4)
                
                # Load the pairwise overlap data for this k
                pairwise_overlap_key = f"clustering_k{optimal_k}_pairwise_overlap"
                pairwise_overlap_df = parquet_data.get(pairwise_overlap_key)
                
                if pairwise_overlap_df is None or pairwise_overlap_df.empty:
                    # Try to load clustering file on demand using cache
                    pairwise_overlap_df = get_or_load_clustering_file(selected_study, DATA_DIR, optimal_k, "pairwise_overlap", cache)
                    if pairwise_overlap_df is not None:
                        # Cache it in parquet_data for future use
                        parquet_data[pairwise_overlap_key] = pairwise_overlap_df
                        update_cache(selected_study, parquet_data, cache, data_dir=DATA_DIR)
                    else:
                        return overlap_notice(f"No pre-computed overlap data available for k={optimal_k}. Please re-run precomputation.")
                
                # Map selected_group format: "overall" or "cluster_1" -> "overall" or "C1"
                if selected_group and selected_group.startswith("cluster_"):
                    cluster_num = selected_group.split("_")[1]
                    group_filter = f"C{cluster_num}"
                else:
                    group_filter = "overall"
                
                result = create_overlap_plot_from_summary(
                    clustering_results=clustering_results,
                    pairwise_overlap_df=pairwise_overlap_df,
                    heritage_groups_order=heritage_groups_order,
                    active_concept_ids=active_concepts,
                    selected_group=group_filter, summary_metadata=parquet_data.get("_metadata", {}),
                    selected_concept=selected_concept
                )
            else:
                # Patient mode: compute from patient data
                data_patients = parquet_data.get("data_patients", pd.DataFrame())
                
                if data_patients.empty:
                    return overlap_notice("No patient data available.")
                
                result = create_overlap_plot(
                    clustering_results=clustering_results,
                    data_patients=data_patients,
                    heritage_groups_order=heritage_groups_order,
                    active_concept_ids=active_concepts,
                    selected_group=selected_group or "overall",
                    metric=metric or "overlap",
                    selected_concept=selected_concept
                )
            
            # Handle both old (just fig) and new (fig, pairwise_data) return formats
            if isinstance(result, tuple):
                fig, pairwise_data = result
            else:
                fig = result
                pairwise_data = []
            
            # Create table from pairwise data - use simple dash_table instead of AgGrid
            if pairwise_data and len(pairwise_data) > 0:
                table_component = dash_table.DataTable(
                    id="overlap-table",
                    columns=[
                        {"name": "Concept 1", "id": "Concept 1"},
                        {"name": "Concept 2", "id": "Concept 2"},
                        {"name": "Correlation", "id": "Correlation", "type": "numeric", "format": {"specifier": ".3f", "nully": "NA"}},
                        {"name": "Overlap coefficient", "id": "Overlap coefficient", "type": "numeric", "format": {"specifier": ".2f", "nully": "NA"}},
                        {"name": "Co-occur (n)", "id": "Co-occur", "type": "numeric", "format": {"specifier": ",d", "nully": "NA"}},
                        {"name": "Smaller concept (n)", "id": "Smaller concept", "type": "numeric", "format": {"specifier": ",d", "nully": "NA"}},
                        {"name": "Overlap availability", "id": "Availability"},
                    ],
                    data=pairwise_data,
                    sort_action="native",
                    filter_action="native",
                    page_action="native",
                    page_size=15,
                    style_table={"overflowX": "auto"},
                    style_cell={"textAlign": "left", "padding": "8px", "fontSize": "12px"},
                    style_header={"fontWeight": "bold", "backgroundColor": "#f8f9fa"},
                    style_data_conditional=[]
                )
            else:
                table_component = html.P("No pairwise data available")

            details = fig.layout.meta or {}
            coverage = details.get("overlap_coverage", {})
            notice = []
            if (coverage.get("selection") == "explicit"
                    and coverage.get("excluded_by_selection", 0) > 0):
                requested = coverage.get("requested_occurrences") or []
                selected_rows = ("main rows and occurrences " + ", ".join(map(str, requested))
                                 if requested else "main rows only")
                notice.append(html.P(
                    f"Saved overlap pairs cover {selected_rows} "
                    f"({coverage.get('pairwise_concept_rows')} of {coverage.get('concept_rows')} rows). "
                    "Other occurrence rows were not requested. All diagonal prevalences are included. "
                    "Change overlapOccurrences and re-export from patient data to include other pairs.",
                    style={"color": "#666", "fontSize": "12px"}))
            elif coverage.get("complete") is False:
                notice.append(html.P(
                    f"Saved pairwise coverage is limited to {coverage.get('pairwise_concept_rows')} of "
                    f"{coverage.get('concept_rows')} concept rows. All diagonal prevalences are included; "
                    "pairs outside this limit were not computed. "
                    "Increase overlapConceptLimit and re-export from patient data to include more pairs.",
                    style={"color": "#666", "fontSize": "12px"}))
            elif details.get("overlap_not_computed_concepts") or details.get("overlap_not_computed_pairs"):
                notice.append(html.P(
                    "Some selected concepts or pairs were not computed in this saved summary. "
                    "Re-export from patient data to refresh Overlap coverage. "
                    "These missing records are distinct from withheld counts.",
                    style={"color": "#666", "fontSize": "12px"}))
            
            return html.Div([
                dcc.Graph(
                    id="overlap-heatmap",
                    figure=fig,
                    config=plotly_graph_config,
                    style={"width": "100%"}
                ),
                *notice,
                html.Hr(style={"margin": "20px 0"}),
                html.H5("Pairwise Concept Relationships", style={"marginBottom": "10px", "color": "#2c3e50"}),
                html.P("Sorted by absolute correlation (strongest first)", style={"color": "#666", "fontSize": "12px", "marginBottom": "10px"}),
                table_component
            ])
        except Exception as e:
            import traceback
            traceback.print_exc()
            return overlap_notice(f"Error generating overlap plot: {str(e)}")

    @app.callback(
        Output("overlap-selection-store", "data"),
        [Input("overlap-heatmap", "clickData"), Input("overlap-heatmap", "figure"),
         Input("selected-study-store", "data")],
        State("overlap-selection-store", "data"), prevent_initial_call=True,
    )
    def select_overlap_concept(click_data, figure, selected_study, current):
        """Keep the clicked row's clinical key through reordering and filtering."""
        triggered = callback_context.triggered[0]["prop_id"] if callback_context.triggered else ""
        # Replacing a Graph during filtering resets clickData to None; that
        # reset is not a new user selection and must not erase the stable key.
        if triggered == "overlap-heatmap.clickData" and (click_data or {}).get("points"):
            selection = overlap_click_selection(click_data, figure, selected_study)
        else:
            selection = current
        identities = (figure or {}).get("layout", {}).get("meta", {}).get("overlap_concept_ids", [])
        if not isinstance(selection, dict) or selection.get("study") != selected_study or selection.get("concept") not in identities:
            selection = None
        return no_update if selection == current else selection
    
    
    @app.callback(
        Output("trajectories-plot-container", "children"),
        [Input("clustering-results-store", "data"),
         Input("plots-update-trigger-store", "data"),
         Input("dashboard-table", "rowData"),
         Input("trajectory-order-mode", "value"),
         Input("cluster-view-store", "data"),
         Input("main-tabs", "value")],
        [State("selected-study-store", "data"),
         State("data-mode-store", "data"),
         State("cluster-prevalence-slider", "value")],
        prevent_initial_call=True
    )
    def update_trajectory_plot(
        clustering_results: Optional[Dict],
        _plots_trigger: Optional[float],
        row_data: Optional[List[Dict]],
        ordering_mode: Optional[str],
        selected_cluster: Optional[str],
        *context,
    ):
        """
        Update the trajectory plot when clustering results change or concepts are updated.
        cluster_prevalence_threshold: Minimum cluster prevalence percentage to show concept (0-100)
            Only applies when a specific cluster is selected (not "all") and Apply Filters is pressed.
        
        In summary mode, uses pre-computed clustering summary matrix.
        In patient mode, uses patient-level data.
        """
        if len(context) == 3:
            main_tab = None
            selected_study, _data_mode, cluster_prevalence_threshold = context
        else:
            main_tab, selected_study, _data_mode, cluster_prevalence_threshold = context
        if main_tab is not None and main_tab != "trajectories":
            return no_update
        clustering_results = clustering_for_study(clustering_results, selected_study)
        if not clustering_results or not selected_study:
            return html.P("Waiting for clustering results...", 
                          style={"color": "#999", "textAlign": "center", "padding": "50px"})
        
        # Get data using centralized cache (works across background callbacks)
        parquet_data = load_study_parquet_data(
            selected_study,
            DATA_DIR,
            cache,
            loaded_parquet_data,
        )
        if parquet_data is None:
            return html.P("Study data not loaded.", 
                          style={"color": "#999", "textAlign": "center", "padding": "50px"})
        actual_data_mode = parquet_data.get("_mode", "patient")
        active_concepts, heritage_groups_order = extract_active_concepts_and_heritage_groups(
            row_data,
            _normalize_concept_id,
        )
        
        if not active_concepts:
            return html.P("No active concepts selected.", 
                          style={"color": "#999", "textAlign": "center", "padding": "50px"})
        
        try:
            # Determine the effective min_prevalence_pct
            # Only apply cluster prevalence filter when a specific cluster is selected (not "all")
            if selected_cluster and selected_cluster != "all":
                min_prevalence_pct = cluster_prevalence_threshold or 0
            else:
                min_prevalence_pct = 0  # No filtering when viewing all clusters
            
            # SUMMARY MODE: Use pre-computed clustering summary
            if actual_data_mode == "summary":
                # Get the clustering summary matrix for the current k
                k_value = clustering_results.get('optimal_cluster_count', 3)
                summary_key = f"clustering_k{k_value}_summary"
                clustering_summary_matrix = parquet_data.get(summary_key)
                
                if clustering_summary_matrix is None or clustering_summary_matrix.empty:
                    # Try to load clustering file on demand
                    disease_folder = parquet_data.get("_disease_folder") or (DATA_DIR / selected_study)
                    clustering_summary_matrix = load_clustering_file(disease_folder, k_value, "summary")
                    if clustering_summary_matrix is not None:
                        # Cache it in parquet_data for future use
                        parquet_data[summary_key] = clustering_summary_matrix
                    else:
                        return html.P("No pre-computed clustering data available.", 
                                      style={"color": "#999", "textAlign": "center", "padding": "50px"})
                
                fig = create_trajectory_plot_from_summary(
                    clustering_results=clustering_results,
                    clustering_summary_matrix=clustering_summary_matrix,
                    heritage_groups_order=heritage_groups_order,
                    active_concept_ids=active_concepts,
                    min_prevalence_pct=min_prevalence_pct,
                    ordering_mode=ordering_mode or "order",
                    selected_cluster=selected_cluster,
                    occurrence_mode=parquet_data.get("_occurrence_mode", "all"),
                )
            else:
                # PATIENT MODE: Use patient-level data
                data_patients = parquet_data.get("data_patients", pd.DataFrame())
                
                if data_patients.empty:
                    return html.P("No patient data available.", 
                                  style={"color": "#999", "textAlign": "center", "padding": "50px"})
                
                fig = create_trajectory_plot(
                    clustering_results=clustering_results,
                    data_patients=data_patients,
                    heritage_groups_order=heritage_groups_order,
                    active_concept_ids=active_concepts,
                    min_prevalence_pct=min_prevalence_pct,
                    ordering_mode=ordering_mode or "order",
                    selected_cluster=selected_cluster,
                    occurrence_mode=parquet_data.get("_occurrence_mode", "all"),
                )
            
            return dcc.Graph(
                figure=fig,
                config=plotly_graph_config,
                style={"width": "100%"}
            )
        except Exception as e:
            import traceback
            traceback.print_exc()
            return html.P(f"Error generating trajectory plot: {str(e)}", 
                          style={"color": "#d62728", "textAlign": "center", "padding": "50px"})
    
    
