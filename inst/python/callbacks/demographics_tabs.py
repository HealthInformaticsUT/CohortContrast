"""Demographics tab callback registration and helpers."""

from pathlib import Path
from typing import Dict, Optional
import hashlib
import json

import pandas as pd
from dash import ALL, Input, Output, State, callback_context, dash_table, dcc, html, no_update

from callbacks.common import load_study_parquet_data, clustering_for_study
from callbacks.demographics_progression import prepare_ordinal_progression_context
from data.occurrences import normalize_occurrence
from callbacks.demographics_helpers import (
    _build_cluster_demographics_rows,
    _build_demographic_kpi_cards,
    _build_demographics_concept_rows,
    _build_ordinal_dropdown_options,
    _create_demographics_message_figure,
    _create_ordinal_demographics_figures,
    _create_summary_age_histogram_figure,
    _demographics_threshold_state,
    _get_concept_source_dataframe,
    _prepare_demographics_context,
)
from utils.helpers import is_exports_enabled


_CURRENT_STATE_ID = {"type": "demographics-current-state", "index": "controls"}
_RENDER_SCOPE_ID = {"type": "demographics-render-scope", "index": "view"}


def _demographics_render_scope(study, clustering, mode):
    try:
        model = json.dumps(clustering, sort_keys=True, default=str, separators=(",", ":"))
    except (TypeError, ValueError):
        return [study, mode, None]
    return [study, mode, hashlib.sha256(model.encode()).hexdigest()]


def register_demographics_callbacks(
    app,
    *,
    data_dir: Path,
    cache_store,
    loaded_parquet_data_store: Dict[str, Dict[str, pd.DataFrame]],
) -> None:
    """Register demographics tab callbacks and related helper functions."""
    DATA_DIR = data_dir
    cache = cache_store
    loaded_parquet_data = loaded_parquet_data_store
    exports_enabled = is_exports_enabled()
    graph_config = {"displayModeBar": True, "scrollZoom": False}
    if not exports_enabled:
        graph_config["modeBarButtonsToRemove"] = ["toImage"]

    app.clientside_callback(
        """function(states, study, session) {
            const unchanged = window.dash_clientside.no_update;
            if (!states || states.length !== 1 || !study || !session) return unchanged;
            const state = states[0];
            if (!state || state.session_id !== session || !state.rendered ||
                !state.rendered.scope || state.rendered.scope[0] !== study) return unchanged;
            return state;
        }""",
        Output("demographics-preferences-store", "data"),
        Input({"type": "demographics-current-state", "index": ALL}, "data"),
        [State("selected-study-store", "data"), State("session-id-store", "data")],
    )

    def progression_context(selected_study, parquet_data):
        all_data = None
        if (normalize_occurrence(parquet_data.get("_occurrence_mode", "all")) != "all"
                and parquet_data.get("_mode") == "summary"):
            base = str(selected_study).split("/")[0]
            all_key = f"{base}/occurrences/all"
            comparison = parquet_data.get("_comparison")
            if comparison is not None:
                all_key += f"/comparisons/{comparison}"
            all_data = load_study_parquet_data(all_key, DATA_DIR, cache, loaded_parquet_data)
        return prepare_ordinal_progression_context(parquet_data, all_data=all_data)

    @app.callback(
        Output("demographics-plot-container", "children"),
        inputs={"selected_study": Input("selected-study-store", "data"),
                "clustering_results": Input("clustering-results-store", "data"),
                "_data_mode": Input("data-mode-store", "data"),
                "preferences": State("demographics-preferences-store", "data"),
                "session_id": State("session-id-store", "data"),
                "active_tab": Input("main-tabs", "value"),
                "render_scopes": State({"type": "demographics-render-scope", "index": ALL}, "data")},
        prevent_initial_call=True
    )
    def update_demographics_plot(
        selected_study: Optional[str],
        clustering_results: Optional[Dict],
        _data_mode: Optional[str],
        preferences=None,
        session_id=None,
        active_tab=None,
        render_scopes=None,
    ):
        """Build the demographics tab for summary and patient data modes."""
        if active_tab is not None and active_tab != "demographics":
            return no_update
        render_scope = _demographics_render_scope(selected_study, clustering_results, _data_mode)
        if render_scope[2] is not None and render_scopes and render_scope in render_scopes:
            # Keep the existing subtree and its controls when returning to the
            # same view. A changed study, occurrence or model rebuilds it.
            return no_update
        if not selected_study:
            return html.P(
                "Select a study to view demographics.",
                style={"color": "#999", "textAlign": "center", "padding": "50px"}
            )
        
        parquet_data = load_study_parquet_data(
            selected_study,
            DATA_DIR,
            cache,
            loaded_parquet_data,
        )
        if parquet_data is None:
            return html.P(
                "Study data not loaded.",
                style={"color": "#999", "textAlign": "center", "padding": "50px"}
            )
        
        try:
            summary_context = _prepare_demographics_context(parquet_data, clustering_for_study(clustering_results, selected_study))
            
            controls = _demographics_threshold_state(
                summary_context, selected_study, preferences,
                base_study=parquet_data.get("_base_study"), session_id=session_id)
            cluster_view_options = controls["options"]
            ordinal_context = progression_context(selected_study, parquet_data)
            ordinal_options, ordinal_default = _build_ordinal_dropdown_options(ordinal_context)
            age_rows, sex_rows = _build_demographics_concept_rows(
                summary_context,
                controls["value"],
                cluster_view=controls["cluster_view"]
            )
            ordinal_age_fig, ordinal_sex_fig = _create_ordinal_demographics_figures(ordinal_context, ordinal_default)
            
            summary_section = html.Div(
                [
                    dcc.Store(id=_RENDER_SCOPE_ID, data=render_scope),
                    dcc.Store(id=_CURRENT_STATE_ID, data=controls["state"]),
                    html.Div(
                        _build_demographic_kpi_cards(summary_context),
                        id="demographics-kpi-row",
                        style={"display": "flex", "flexWrap": "wrap", "gap": "10px", "marginBottom": "16px"}
                    ),
                    html.Div(
                        [
                            dcc.Graph(
                                id="demographics-age-hist-fig",
                                figure=_create_summary_age_histogram_figure(summary_context),
                                config=graph_config,
                                style={"width": "100%"}
                            ),
                        ],
                        style={"display": "block", "marginBottom": "16px"}
                    ),
                    html.Div(
                        [
                            html.H4("Cluster Demographics", style={"fontSize": "16px", "marginBottom": "10px", "color": "#2c3e50"}),
                            dash_table.DataTable(
                                id="demographics-cluster-table",
                                columns=[
                                    {"name": "Cluster", "id": "cluster"},
                                    {"name": "Patients", "id": "patient_count"},
                                    {"name": "Age mean", "id": "age_mean"},
                                    {"name": "Age median", "id": "age_median"},
                                    {"name": "Age IQR", "id": "age_iqr"},
                                    {"name": "Male %", "id": "male_pct"},
                                    {"name": "Age delta vs overall", "id": "age_delta_vs_overall"},
                                ],
                                data=_build_cluster_demographics_rows(summary_context),
                                style_table={"overflowX": "auto"},
                                style_cell={"textAlign": "left", "padding": "8px", "fontSize": "12px"},
                                style_header={"backgroundColor": "#f1f3f5", "fontWeight": "600"},
                                page_size=10
                            ),
                        ],
                        style={"marginBottom": "18px"}
                    ),
                    html.Div(
                        [
                            html.H4("Demographics by Concept", style={"fontSize": "16px", "marginBottom": "10px", "color": "#2c3e50"}),
                            html.Div(
                                [
                                    html.Div(
                                        [
                                            html.Label("Minimum patients (0 = no extra minimum)", style={"fontSize": "12px", "color": "#555"}),
                                            dcc.Slider(
                                                id="demographics-min-patient-slider",
                                                min=0,
                                                max=controls["max"],
                                                step=1,
                                                value=controls["value"],
                                                marks=controls["marks"],
                                                disabled=controls["disabled"],
                                                tooltip={"placement": "bottom", "always_visible": False}
                                            ),
                                        ],
                                        style={"flex": "1 1 380px", "paddingRight": "15px"}
                                    ),
                                    html.Div(
                                        [
                                            html.Label("Data source", style={"fontSize": "12px", "color": "#555"}),
                                            dcc.RadioItems(
                                                id="demographics-concept-cluster-view",
                                                options=cluster_view_options,
                                                value=controls["cluster_view"],
                                                inline=True,
                                                inputStyle={"marginRight": "5px"},
                                                labelStyle={"marginRight": "10px"}
                                            ),
                                        ],
                                        style={"flex": "1 1 260px"}
                                    ),
                                ],
                                style={
                                    "display": "flex",
                                    "flexWrap": "wrap",
                                    "gap": "10px",
                                    "backgroundColor": "#f8f9fa",
                                    "border": "1px solid #e9ecef",
                                    "borderRadius": "8px",
                                    "padding": "12px",
                                    "marginBottom": "10px"
                                }
                            ),
                            html.P(
                                "Ranking computed from current demographics data source.",
                                id="demographics-concept-source-note",
                                style={"fontSize": "12px", "color": "#666", "marginBottom": "8px"}
                            ),
                            html.Div(
                                [
                                    dash_table.DataTable(
                                        id="demographics-age-delta-table",
                                        columns=[
                                            {"name": "Segment", "id": "segment"},
                                            {"name": "Concept", "id": "concept_name"},
                                            {"name": "Patients", "id": "patient_count"},
                                            {"name": "Mean age", "id": "age_mean"},
                                            {"name": "Delta years", "id": "delta_years"},
                                        ],
                                        data=age_rows,
                                        style_table={"overflowX": "auto"},
                                        style_cell={"textAlign": "left", "padding": "8px", "fontSize": "12px"},
                                        style_header={"backgroundColor": "#f1f3f5", "fontWeight": "600"},
                                        page_size=10
                                    ),
                                    dash_table.DataTable(
                                        id="demographics-sex-skew-table",
                                        columns=[
                                            {"name": "Concept", "id": "concept_name"},
                                            {"name": "Patients", "id": "patient_count"},
                                            {"name": "Male %", "id": "male_pct"},
                                            {"name": "Female %", "id": "female_pct"},
                                            {"name": "Delta male %", "id": "delta_male_pct"},
                                        ],
                                        data=sex_rows,
                                        style_table={"overflowX": "auto"},
                                        style_cell={"textAlign": "left", "padding": "8px", "fontSize": "12px"},
                                        style_header={"backgroundColor": "#f1f3f5", "fontWeight": "600"},
                                        page_size=10
                                    ),
                                ],
                                style={"display": "grid", "gridTemplateColumns": "1fr", "gap": "12px"}
                            ),
                        ],
                        style={"marginBottom": "18px"}
                    ),
                    html.Div(
                        [
                            html.H4("Ordinal Progression", style={"fontSize": "16px", "marginBottom": "10px", "color": "#2c3e50"}),
                            html.P(ordinal_context["progression_note"],
                                   style={"fontSize": "12px", "color": "#666", "marginBottom": "8px"}),
                            dcc.Dropdown(
                                id="demographics-ordinal-concept-dropdown",
                                options=ordinal_options,
                                value=ordinal_default,
                                placeholder="Select a concept with ordinal summaries",
                                style={"marginBottom": "10px"}
                            ),
                            html.Div(
                                [
                                    dcc.Graph(
                                        id="demographics-ordinal-age-fig",
                                        figure=ordinal_age_fig,
                                        config=graph_config,
                                        style={"flex": "1 1 480px"}
                                    ),
                                    dcc.Graph(
                                        id="demographics-ordinal-sex-fig",
                                        figure=ordinal_sex_fig,
                                        config=graph_config,
                                        style={"flex": "1 1 480px"}
                                    ),
                                ],
                                style={"display": "flex", "flexWrap": "wrap", "gap": "12px"}
                            ),
                        ]
                    ),
                ],
                id="demographics-summary-section",
                style={"display": "block"}
            )
            
            if not summary_context.get("demo"):
                return html.Div(
                    [
                        html.P(
                            "Demographics data not available for this study.",
                            style={"color": "#999", "textAlign": "center", "padding": "30px"}
                        ),
                        summary_section
                    ]
                )
            
            return html.Div(
                [summary_section],
                style={"display": "block"}
            )
        
        except Exception as e:
            import traceback
            traceback.print_exc()
            return html.P(
                f"Error generating demographics plots: {str(e)}",
                style={"color": "#d62728", "textAlign": "center", "padding": "50px"}
            )
    
    
    @app.callback(
        [Output("demographics-age-delta-table", "data"),
         Output("demographics-sex-skew-table", "data"),
         Output("demographics-concept-source-note", "children"),
         Output("demographics-min-patient-slider", "max"),
         Output("demographics-min-patient-slider", "value"),
         Output("demographics-min-patient-slider", "marks"),
         Output("demographics-min-patient-slider", "disabled"),
         Output("demographics-concept-cluster-view", "options"),
         Output("demographics-concept-cluster-view", "value"),
         Output(_CURRENT_STATE_ID, "data")],
        [Input("selected-study-store", "data"),
         Input("clustering-results-store", "data"),
         Input("data-mode-store", "data"),
         Input("demographics-min-patient-slider", "value"),
         Input("demographics-concept-cluster-view", "value")],
        [State("demographics-preferences-store", "data"),
         State("session-id-store", "data"),
         State(_CURRENT_STATE_ID, "data"),
         State("main-tabs", "value")],
        prevent_initial_call=True
    )
    def update_demographics_concept_tables(
        selected_study: Optional[str],
        clustering_results: Optional[Dict],
        _data_mode: Optional[str],
        min_patients: Optional[int],
        cluster_view: Optional[str],
        preferences=None,
        session_id=None,
        current_state=None,
        active_tab=None,
    ):
        """Update concept-level demographic rankings."""
        if active_tab is not None and active_tab != "demographics":
            return (no_update,) * 10
        # Read the mounted view's just-written state before its clientside copy
        # reaches session storage. Never trust a previous view/session snapshot.
        inner = current_state if isinstance(current_state, dict) else {}
        rendered = inner.get("rendered", {})
        scope = rendered.get("scope") if isinstance(rendered, dict) else None
        if (inner.get("session_id") == session_id and isinstance(scope, list)
                and scope and scope[0] == selected_study):
            outer = preferences if isinstance(preferences, dict) and preferences.get("session_id") == session_id else {}
            outer_studies = outer.get("studies", {}) if isinstance(outer.get("studies"), dict) else {}
            inner_studies = inner.get("studies", {}) if isinstance(inner.get("studies"), dict) else {}
            studies = {**inner_studies, **outer_studies}
            current_study = rendered.get("study")
            if current_study in inner_studies:
                studies[current_study] = inner_studies[current_study]
            preferences = dict(inner, studies=studies)
        if not selected_study:
            controls = _demographics_threshold_state({}, None, preferences, session_id=session_id)
            return ([], [], "Select a study.", 0, 0, controls["marks"], True,
                    controls["options"], "overall", preferences if isinstance(preferences, dict) else controls["state"])
        
        parquet_data = load_study_parquet_data(
            selected_study,
            DATA_DIR,
            cache,
            loaded_parquet_data,
        )
        if parquet_data is None:
            controls = _demographics_threshold_state({}, selected_study, preferences, session_id=session_id)
            return ([], [], "Study data not loaded.", 0, 0, controls["marks"], True,
                    controls["options"], "overall", preferences if isinstance(preferences, dict) else controls["state"])
        
        context = _prepare_demographics_context(parquet_data, clustering_for_study(clustering_results, selected_study))
        actual_data_mode = parquet_data.get("_mode", "patient")
        try:
            triggered = {item["prop_id"].split(".")[0] for item in callback_context.triggered}
        except Exception:
            triggered = set()
        controls = _demographics_threshold_state(
            context, selected_study, preferences, base_study=parquet_data.get("_base_study"),
            session_id=session_id, value=min_patients, cluster_view=cluster_view, triggered=triggered)
        selected_view = controls["cluster_view"]
        age_rows, sex_rows = _build_demographics_concept_rows(context, controls["value"], selected_view)
        
        source_label = "Overall target cohort" if selected_view == "overall" else f"Cluster {selected_view}"
        population = controls["population"]
        note = (f"{source_label}: {population:,} patients. Minimum: {controls['value']:,}."
                if population is not None else f"{source_label}: population unavailable.")
        if controls["population"] is None:
            note += " Minimum-patient control is disabled."
        if actual_data_mode == "summary":
            note += " Summary counts follow disclosure rules."
        if selected_view != "overall" and _get_concept_source_dataframe(context, selected_view).empty:
            note = f"Concept demographics are unavailable for {selected_view}."
        elif not age_rows and not sex_rows:
            note += f" No concepts with available demographics met the minimum patient threshold ({controls['value']})."
        
        return (age_rows, sex_rows, note, controls["max"], controls["value"], controls["marks"],
                controls["disabled"], controls["options"], selected_view, controls["state"])
    
    
    @app.callback(
        [Output("demographics-ordinal-age-fig", "figure"),
         Output("demographics-ordinal-sex-fig", "figure")],
        [Input("selected-study-store", "data"),
         Input("data-mode-store", "data"),
         Input("demographics-ordinal-concept-dropdown", "value")],
        [State("main-tabs", "value")],
        prevent_initial_call=True
    )
    def update_demographics_ordinal_figures(
        selected_study: Optional[str],
        _data_mode: Optional[str],
        selected_original_concept_id: Optional[str],
        active_tab=None,
    ):
        """Update ordinal progression figures for selected concept."""
        if active_tab is not None and active_tab != "demographics":
            return no_update, no_update
        if not selected_study:
            msg = "Select a study to view ordinal progression."
            return _create_demographics_message_figure(msg), _create_demographics_message_figure(msg)
        
        parquet_data = load_study_parquet_data(
            selected_study,
            DATA_DIR,
            cache,
            loaded_parquet_data,
        )
        if parquet_data is None:
            msg = "Study data not loaded."
            return _create_demographics_message_figure(msg), _create_demographics_message_figure(msg)
        
        context = progression_context(selected_study, parquet_data)
        options, default_value = _build_ordinal_dropdown_options(context)
        available = {option["value"] for option in options}
        selected_value = selected_original_concept_id if selected_original_concept_id in available else default_value
        
        if not options:
            msg = "No ordinal concepts available for this study."
            return _create_demographics_message_figure(msg), _create_demographics_message_figure(msg)
        
        return _create_ordinal_demographics_figures(context, selected_value)
    
    
