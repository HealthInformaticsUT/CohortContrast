"""Study selection and mode-related callback registration."""

from typing import Dict, List, Optional, Tuple
from pathlib import Path

import pandas as pd
from dash import Input, Output, State, dash_table, html, no_update
from data.comparisons import load_comparison_manifest, resolve_study_path, available_occurrences, study_root_path
from data.study_drafts import current_draft, logical_study
from data.occurrences import OCCURRENCE_MODES, normalize_occurrence, occurrence_label


def _available_study_occurrences(folder, draft):
    if not draft or not draft.get("memory"):
        return available_occurrences(folder)
    values = draft.get("occurrence_modes")
    if not isinstance(values, (list, tuple, dict)):
        raise ValueError("The working draft occurrence views are unavailable. Reload the study.")
    present = {normalize_occurrence(value) for value in values}
    available = [mode for mode in OCCURRENCE_MODES if mode in present]
    saved = normalize_occurrence(draft.get("occurrence_mode", "all"))
    if not available or saved not in available:
        raise ValueError("The working draft occurrence views are inconsistent. Reload the study.")
    return available, saved


def comparison_selection(data_dir, base_study, selected_comparison, preferences, current_study):
    """Resolve session-local selection without consulting another client's state."""
    if not base_study or "/" in base_study or "\\" in base_study:
        raise ValueError("Select a valid base study.")
    resolve_study_path(data_dir, base_study)
    folder, _draft = study_root_path(data_dir, base_study)
    manifest = load_comparison_manifest(folder)
    preferences = dict(preferences) if isinstance(preferences, dict) else {}
    if manifest is None:
        return ([{"label": "Default", "value": "default"}], "default", base_study,
                preferences, base_study, False)
    names = [entry["name"] for entry in manifest["comparisons"]]
    current_base = current_study.split("/")[0] if isinstance(current_study, str) else None
    chosen = selected_comparison if current_base == base_study else preferences.get(base_study)
    if chosen not in names:
        chosen = preferences.get(base_study, manifest["active_comparison"])
    if chosen not in names:
        chosen = manifest["active_comparison"]
    preferences[base_study] = chosen
    return ([{"label": name, "value": name} for name in names], chosen,
            f"{base_study}/comparisons/{chosen}", preferences, f"{base_study} / {chosen}", True)


def register_study_callbacks(app, study_summaries_df: pd.DataFrame, default_study: Optional[str], data_dir=None) -> None:
    """Register callbacks for study selection and mode state UI."""

    @app.callback(
        Output("study-table-container", "children"),
        [Input("study-search", "value"), Input("mapping-operation-result-store", "data")]
    )
    def update_study_table(search_value: Optional[str], mapping_result=None) -> html.Div:
        """Update the study table based on search query."""
        nonlocal study_summaries_df
        summaries = study_summaries_df
        if isinstance(mapping_result, dict) and mapping_result.get("kind") == "save" and mapping_result.get("status") == "success":
            from data.loader import load_study_summaries
            summaries = load_study_summaries(Path(data_dir or Path.cwd()))
            study_summaries_df = summaries
        if summaries.empty:
            return html.P("No studies found.", style={"color": "#666", "padding": "10px"})

        filtered_df = summaries.copy()
        if search_value:
            search_lower = search_value.lower()
            filtered_df = filtered_df[
                filtered_df["study"].str.lower().str.contains(search_lower, na=False)
            ]

        if filtered_df.empty:
            return html.P("No studies match your search.", style={"color": "#666", "padding": "10px"})

        def _coerce_count(value):
            """Normalize table counts to integers when possible, else None."""
            if value is None:
                return None
            if isinstance(value, str) and value.strip().upper() == "NA":
                return None
            try:
                if pd.isna(value):
                    return None
            except Exception:
                pass
            try:
                return int(float(value))
            except (TypeError, ValueError):
                return None

        display_df = filtered_df.copy()

        mode_map = {
            "summary": "Summary",
            "Summary": "Summary",
            "patient": "Patient-level",
            "Patient": "Patient-level",
            "Patient-level": "Patient-level",
        }
        if "mode" in display_df.columns:
            display_df["mode"] = display_df["mode"].apply(
                lambda m: mode_map.get(m, str(m) if m is not None else "Unknown")
            )
        else:
            display_df["mode"] = "Unknown"

        display_df["patients"] = display_df.get("target_patients")

        concept_candidates = [col for col in ["chi2y_count", "z_count", "significant_concepts", "concept_count"] if col in display_df.columns]
        if concept_candidates:
            display_df["concepts"] = display_df[concept_candidates].bfill(axis=1).iloc[:, 0]
        else:
            display_df["concepts"] = None

        display_df["patients"] = display_df["patients"].apply(_coerce_count)
        display_df["concepts"] = display_df["concepts"].apply(_coerce_count)

        columns = [
            {"name": "Study", "id": "study"},
            {"name": "Mode", "id": "mode"},
            {"name": "Patients", "id": "patients", "type": "numeric"},
            {"name": "Concepts", "id": "concepts", "type": "numeric"},
        ]

        required_cols = ["study", "mode", "patients", "concepts"]
        data = display_df[required_cols].copy().to_dict("records")

        return dash_table.DataTable(
            id="study-table",
            columns=columns,
            data=data,
            row_selectable="single",
            selected_rows=[],
            page_action="native",
            page_size=10,
            style_table={"overflowX": "auto", "fontSize": "12px"},
            style_cell={
                "textAlign": "left",
                "padding": "8px",
                "fontFamily": "Arial, sans-serif",
                "fontSize": "12px"
            },
            style_cell_conditional=[
                {"if": {"column_id": "study"}, "minWidth": "320px", "width": "55%", "maxWidth": "680px"},
                {"if": {"column_id": "mode"}, "minWidth": "140px", "width": "140px", "maxWidth": "180px"},
                {"if": {"column_id": "patients"}, "minWidth": "110px", "width": "110px", "maxWidth": "140px", "textAlign": "right"},
                {"if": {"column_id": "concepts"}, "minWidth": "110px", "width": "110px", "maxWidth": "140px", "textAlign": "right"},
            ],
            style_header={
                "backgroundColor": "rgb(70, 130, 180)",
                "color": "white",
                "fontWeight": "bold",
                "textAlign": "center"
            },
            style_data={"whiteSpace": "normal", "height": "auto"},
            style_data_conditional=[
                {"if": {"row_index": "odd"}, "backgroundColor": "rgb(248, 248, 248)"},
                {"if": {"state": "selected"}, "backgroundColor": "rgb(220, 220, 255)"}
            ]
        )

    @app.callback(
        Output("base-selected-study-store", "data"),
        Input("study-table", "selected_rows"),
        [State("study-table", "data"),
         State("base-selected-study-store", "data")]
    )
    def update_selected_study(
        selected_rows: List[int],
        table_data: List[Dict],
        current_selected_study: Optional[str],
    ) -> Optional[str]:
        """Update the selected study store when a study row is clicked."""
        if not selected_rows or not table_data:
            return no_update

        selected_row_idx = selected_rows[0]
        if selected_row_idx < len(table_data):
            selected_study = table_data[selected_row_idx].get("study")
            if selected_study == current_selected_study:
                return no_update
            return selected_study

        return no_update

    @app.callback(
        [Output("comparison-selector", "options"), Output("comparison-selector", "value"),
         Output("comparison-selector", "disabled"), Output("comparison-selector-container", "style"),
         Output("comparison-selection-error", "children"), Output("selected-study-store", "data"),
         Output("comparison-selections-store", "data"),
         Output("dashboard-data-store", "data", allow_duplicate=True),
         Output("clustering-results-store", "data", allow_duplicate=True),
         Output("clustering-concepts-store", "data", allow_duplicate=True),
         Output("cluster-view-store", "data", allow_duplicate=True),
         Output("table-container", "children", allow_duplicate=True),
         Output("data-mode-store", "data", allow_duplicate=True),
         Output("occurrence-selector", "options"), Output("occurrence-selector", "value"),
         Output("plots-update-trigger-store", "data", allow_duplicate=True)],
        [Input("base-selected-study-store", "data"), Input("comparison-selector", "value"), Input("occurrence-selector", "value"),
         Input("study-drafts-store", "data"), Input("session-id-store", "data")],
        [State("comparison-selections-store", "data"), State("selected-study-store", "data")],
        prevent_initial_call="initial_duplicate",
    )
    def select_comparison(base_study, comparison, *selection_args):
        session_id = None
        if len(selection_args) == 2:  # Older programmatic callback clients.
            occurrence, preferences, current_study = None, *selection_args
        elif len(selection_args) == 5:
            occurrence, _draft_notifications, session_id, preferences, current_study = selection_args
        else:
            occurrence, preferences, current_study = selection_args
        if not base_study:
            return ([], None, True, {"display": "none"}, "", None, preferences or {},
                    None, None, None, "all", html.Div(), None, [], None, None)
        try:
            original_base = base_study
            alias = current_draft(data_dir or Path.cwd(), session_id, original_base)
            if alias:
                base_study = alias
            selection_current = current_study
            if isinstance(current_study, str):
                previous_base = current_study.split("/")[0]
                if logical_study(data_dir or Path.cwd(), previous_base) == original_base:
                    selection_current = base_study + current_study[len(previous_base):]
            options, chosen, effective, remembered, _label, named = comparison_selection(
                data_dir or Path.cwd(), base_study, comparison, preferences, selection_current
            )
            folder, _draft = study_root_path(data_dir or Path.cwd(), base_study)
            available, saved = _available_study_occurrences(folder, _draft)
            modes = dict(remembered.get("_occurrence_modes", {}))
            same_study = isinstance(selection_current, str) and selection_current.split("/")[0] == base_study
            selected_mode = (occurrence if same_study and occurrence else modes.get(base_study, saved))
            selected_mode = normalize_occurrence(selected_mode)
            notice = ""
            if selected_mode not in available:
                notice = "This summary needs re-exporting to provide the requested global occurrence view."
                selected_mode = saved
            modes[base_study] = selected_mode
            remembered["_occurrence_modes"] = modes
            occurrence_options = [{"label": occurrence_label(mode), "value": mode, "disabled": mode not in available}
                                  for mode in OCCURRENCE_MODES]
            effective = (f"{base_study}/occurrences/{selected_mode}/comparisons/{chosen}" if named else
                         f"{base_study}/occurrences/{selected_mode}")
            resolve_study_path(data_dir or Path.cwd(), effective)
        except (ValueError, OSError) as exc:
            message = str(exc)
            return ([], None, True, {"display": "none"}, message, None, preferences or {},
                    None, None, None, "all", html.Div(message, role="alert"), None, [], None, None)
        reset = effective != current_study
        return (options, chosen, not named,
                {"padding": "10px", "display": "block" if named else "none"}, notice,
                effective if reset else no_update, remembered,
                None if reset else no_update, None if reset else no_update, None if reset else no_update,
                "all" if reset else no_update,
                html.Div("Loading study…") if reset else no_update, None if reset else no_update,
                occurrence_options, selected_mode, None if reset else no_update)

    @app.callback(Output("show-ordinal-checkbox", "options"),
                  Input("occurrence-selector", "value"))
    def ordinal_options_for_occurrence(occurrence):
        return [{"label": "Enable showing ordinal rows for active main concepts", "value": "show_ordinals",
                 "disabled": normalize_occurrence(occurrence) != "all"}]

    @app.callback(
        Output("study-drafts-store", "data"),
        [Input("mapping-operation-result-store", "data"), Input("session-id-store", "data")],
        State("study-drafts-store", "data"),
        prevent_initial_call=True,
    )
    def commit_mapping_draft(result, session_id, notifications):
        if not isinstance(result, dict) or result.get("session_id") != session_id:
            return no_update
        source = result.get("source_study")
        if not isinstance(source, str) or not source or "/" in source or "\\" in source:
            return no_update
        try:
            source = logical_study(data_dir or Path.cwd(), source)
        except ValueError:
            return no_update
        # The store is a notification, never a client-supplied path grant.
        # Also recover a success if a concurrent stale/error response arrives.
        alias = current_draft(data_dir or Path.cwd(), session_id, source)
        values = dict(notifications) if isinstance(notifications, dict) else {}
        if alias is None or values.get(source) == alias:
            return no_update
        values[source] = alias
        return values

    @app.callback(
        [Output("data-mode-badge", "children"), Output("data-mode-badge", "style")],
        Input("data-mode-store", "data"),
        prevent_initial_call=False
    )
    def update_data_mode_badge(data_mode: str) -> Tuple[str, Dict]:
        """Update the data mode badge based on the active study mode."""
        if data_mode == "summary":
            return (
                "Summary Mode",
                {
                    "display": "inline-block",
                    "marginLeft": "15px",
                    "padding": "5px 12px",
                    "borderRadius": "15px",
                    "fontSize": "12px",
                    "fontWeight": "bold",
                    "verticalAlign": "middle",
                    "backgroundColor": "#27ae60",
                    "color": "white"
                }
            )
        if data_mode == "patient":
            return (
                "Patient Level Data",
                {
                    "display": "inline-block",
                    "marginLeft": "15px",
                    "padding": "5px 12px",
                    "borderRadius": "15px",
                    "fontSize": "12px",
                    "fontWeight": "bold",
                    "verticalAlign": "middle",
                    "backgroundColor": "#3498db",
                    "color": "white"
                }
            )
        return ("", {"display": "none"})

    @app.callback(
        Output("clustering-scope-container", "style"),
        Input("data-mode-store", "data"),
        prevent_initial_call=False
    )
    def update_clustering_scope_visibility(data_mode: str) -> Dict:
        """Gray out clustering scope options in summary mode."""
        base_style = {"marginBottom": "15px", "padding": "0 10px"}

        if data_mode == "summary":
            return {
                **base_style,
                "opacity": "0.5",
                "pointerEvents": "none",
                "position": "relative"
            }
        return base_style

    @app.callback(
        [Output("recluster-btn", "style"), Output("recluster-btn", "disabled")],
        Input("data-mode-store", "data"),
        prevent_initial_call=False
    )
    def update_recluster_button_state(data_mode: str) -> Tuple[Dict, bool]:
        """Disable recluster in summary mode."""
        base_style = {
            "width": "calc(100% - 20px)",
            "padding": "10px",
            "margin": "10px",
            "backgroundColor": "#8b7fa8",
            "color": "white",
            "border": "none",
            "borderRadius": "6px",
            "fontSize": "14px",
            "fontWeight": "500",
            "cursor": "pointer",
            "boxShadow": "0 2px 4px rgba(0,0,0,0.1)",
            "transition": "all 0.2s ease"
        }

        if data_mode == "summary":
            return (
                {
                    **base_style,
                    "backgroundColor": "#c8c8c8",
                    "color": "#6b6b6b",
                    "cursor": "not-allowed",
                    "boxShadow": "none",
                    "opacity": "0.85"
                },
                True,
            )

        return base_style, False
