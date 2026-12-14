"""Dashboard table callback registration."""

from typing import Dict, List, Optional, Tuple

import pandas as pd
from dash import Input, Output, State, callback_context, no_update

from callbacks.common import scoped_study_key as build_scoped_study_key
from callbacks.common import records_match_study
from callbacks.session_state import touch_session
from data.occurrences import concept_row_key


_BULK_FILTERED_ROWS_JS = """
async function(selectClicks, deselectClicks) {
    const ctx = window.dash_clientside.callback_context;
    const id = ctx.triggered_id || (ctx.triggered && ctx.triggered.length ? ctx.triggered[0].prop_id.split('.')[0] : null);
    if (!id || !window.dash_ag_grid) return window.dash_clientside.no_update;
    const show = id === 'select-filtered-rows-btn';
    const api = await window.dash_ag_grid.getApiAsync('dashboard-table');
    const matched = new Set();
    // Capture every filtered match before changing any Show values. This also
    // handles a filter on Show itself and matches outside the current page.
    api.forEachNodeAfterFilter(node => { if (node.data) matched.add(node.id); });
    const rows = [];
    api.forEachNode(node => {
        if (!node.data) return;
        const row = {...node.data};
        if (matched.has(node.id)) {
            row._show = show;
            if ('_top_n_base_show' in row) {
                row._top_n_base_show = show;
                row._top_n_show = show;
            }
        }
        rows.push(row);
    });
    return rows;
}
"""


_SNAPSHOT_TABLE_ROWS_JS = """
async function(rowData, cellChanges) {
    const ctx = window.dash_clientside.callback_context;
    const triggered = ctx.triggered && ctx.triggered.length ? ctx.triggered[0].prop_id : '';
    if (triggered === 'dashboard-table.cellValueChanged' && window.dash_ag_grid) {
        const api = await window.dash_ag_grid.getApiAsync('dashboard-table');
        const rows = [];
        api.forEachNode(node => { if (node.data) rows.push({...node.data}); });
        return rows;
    }
    // On a server rowData replacement the prop is authoritative: the grid API
    // may still be finishing its React update. Edits use the current API above.
    return Array.isArray(rowData) ? rowData.map(row => ({...row})) : null;
}
"""


def _selection_trigger(action, study, rows):
    import time
    return {"revision": time.time(), "action": action, "study": study,
            "rows": [row.copy() for row in rows]}


def _clear_rank_markers(rows):
    result = []
    for source in rows:
        row = source.copy()
        row.pop("_top_n_base_show", None)
        row.pop("_top_n_show", None)
        result.append(row)
    return result


def register_dashboard_table_callbacks(
    app,
    *,
    dashboard_show_state_store: Dict[str, Dict[int, bool]],
    normalize_concept_id_fn,
    apply_filters_to_data_fn,
    filter_ordinal_concepts_for_filtered_mains_fn,
    show_ordinals_for_active_mains_fn,
    hide_ordinals_for_active_mains_fn,
) -> None:
    """Register dashboard table callbacks for filter and table-selection actions."""
    dashboard_show_state = dashboard_show_state_store
    _normalize_concept_id = normalize_concept_id_fn
    _apply_filters_to_data = apply_filters_to_data_fn
    _filter_ordinal_concepts_for_filtered_mains = filter_ordinal_concepts_for_filtered_mains_fn
    _show_ordinals_for_active_mains = show_ordinals_for_active_mains_fn
    _hide_ordinals_for_active_mains = hide_ordinals_for_active_mains_fn

    app.clientside_callback(
        _SNAPSHOT_TABLE_ROWS_JS,
        Output("dashboard-table-state", "data"),
        [Input("dashboard-table", "rowData"), Input("dashboard-table", "cellValueChanged")],
    )

    app.clientside_callback(
        _BULK_FILTERED_ROWS_JS,
        Output("dashboard-table", "rowData", allow_duplicate=True),
        [Input("select-filtered-rows-btn", "n_clicks"), Input("deselect-filtered-rows-btn", "n_clicks")],
        prevent_initial_call=True,
    )

    @app.callback(Output("plotted-concept-count", "children"), Input("composite-plot", "figure"))
    def update_plotted_concept_count(figure):
        if hasattr(figure, "to_plotly_json"):
            figure = figure.to_plotly_json()
        meta = (figure or {}).get("layout", {}).get("meta") or {}
        count = meta.get("plotted_concept_rows", 0) if isinstance(meta, dict) else 0
        return f"Plotted concept rows: {max(0, int(count or 0)):,}."

    @app.callback(
        [Output("dashboard-table", "rowData"),
         Output("plots-update-trigger-store", "data")],
        [Input("apply-filters-btn", "n_clicks"),
         Input("apply-table-selection-btn", "n_clicks"),
         Input("apply-filters-selection-btn", "n_clicks")],
        [State("dashboard-table-state", "data"),
         State("dashboard-data-store", "data"),
         State("target-prevalence-range", "value"),
         State("ratio-range", "value"),
         State("heritage-selection-store", "data"),
         State("selected-study-store", "data"),
         State("show-ordinal-checkbox", "value"),
         State("session-id-store", "data")],
        background=True,
        running=[
            (Output("loading-message-store", "data"), "Updating concept selection...", "")
        ],
        prevent_initial_call=True
    )
    def update_dashboard_table(
        apply_n_clicks: Optional[int],
        apply_table_n_clicks: Optional[int],
        apply_selection_n_clicks: Optional[int],
        row_data: Optional[List[Dict]],
        dashboard_data: Optional[List[Dict]],
        target_prevalence_range: List[float],
        ratio_range: List[float],
        selected_heritages: List[str],
        selected_study: Optional[str],
        show_ordinal_checkbox: Optional[List[str]],
        session_id: Optional[str],
    ) -> Tuple[object, object]:
        ctx = callback_context
        if not ctx.triggered:
            return row_data or [], no_update

        touch_session(session_id, dashboard_show_state)

        trigger_id = ctx.triggered[0]["prop_id"].split(".")[0]

        intersect = trigger_id == "apply-filters-selection-btn"
        if ((trigger_id == "apply-filters-btn" and apply_n_clicks is not None and apply_n_clicks > 0)
                or (intersect and apply_selection_n_clicks is not None and apply_selection_n_clicks > 0)):
            if not dashboard_data or not selected_study:
                return row_data or [], no_update
            scoped_study_key = build_scoped_study_key(selected_study, session_id)

            base_rows = row_data if intersect else dashboard_data
            if not base_rows:
                return row_data or [], no_update
            if not records_match_study(base_rows, selected_study):
                return no_update, no_update
            selected_keys = {concept_row_key(row) for row in base_rows if row.get("_show", False)}
            updated_data = _clear_rank_markers(base_rows)

            if not selected_heritages:
                all_heritages = set()
                for row in updated_data:
                    heritage = row.get("HERITAGE")
                    if heritage is not None and pd.notna(heritage) and str(heritage).strip():
                        all_heritages.add(str(heritage))
                selected_heritages = list(all_heritages)

            selected_heritages_set = set(selected_heritages)

            target_min = target_prevalence_range[0] if target_prevalence_range and len(target_prevalence_range) >= 1 else 0
            target_max = target_prevalence_range[1] if target_prevalence_range and len(target_prevalence_range) >= 2 else 100
            ratio_min = ratio_range[0] if ratio_range and len(ratio_range) >= 1 else 0
            ratio_max = ratio_range[1] if ratio_range and len(ratio_range) >= 2 else 100

            _apply_filters_to_data(
                updated_data, target_min, target_max, ratio_min, ratio_max,
                selected_heritages_set, scoped_study_key
            )

            _filter_ordinal_concepts_for_filtered_mains(updated_data, scoped_study_key)

            show_ordinals = show_ordinal_checkbox and "show_ordinals" in show_ordinal_checkbox
            if show_ordinals:
                _show_ordinals_for_active_mains(updated_data, scoped_study_key)
            else:
                _hide_ordinals_for_active_mains(updated_data, scoped_study_key)

            if intersect:
                for row in updated_data:
                    row["_show"] = bool(row.get("_show", False)) and concept_row_key(row) in selected_keys
                for row in updated_data:
                    row_id = row.get("_row_id", row.get("_concept_id"))
                    if row_id is not None:
                        dashboard_show_state.setdefault(scoped_study_key, {})[row_id] = bool(row["_show"])
            return updated_data, _selection_trigger("intersect" if intersect else "global", selected_study, updated_data)

        if trigger_id == "apply-table-selection-btn" and apply_table_n_clicks is not None and apply_table_n_clicks > 0:
            if not row_data or not selected_study:
                return row_data or [], no_update
            if not records_match_study(row_data, selected_study):
                return no_update, no_update
            scoped_study_key = build_scoped_study_key(selected_study, session_id)

            updated_row_data = _clear_rank_markers(row_data)

            if scoped_study_key not in dashboard_show_state:
                dashboard_show_state[scoped_study_key] = {}
            for row in updated_row_data:
                concept_id = row.get("_row_id", row.get("_concept_id"))
                if concept_id is not None:
                    dashboard_show_state[scoped_study_key][concept_id] = bool(row.get("_show", False))

            return updated_row_data, _selection_trigger("manual", selected_study, updated_row_data)

        return row_data or [], no_update
