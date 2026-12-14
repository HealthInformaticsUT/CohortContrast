"""Data loading callback registration for ContrastViewer."""

from pathlib import Path
from typing import Callable, Dict, List, Optional, Tuple

import numpy as np
import pandas as pd
from dash import Input, Output, State, dash_table, dcc, html, no_update
from dash_ag_grid import AgGrid

from callbacks.common import (
    load_study_parquet_data,
    scoped_study_key as build_scoped_study_key,
)
from callbacks.session_state import touch_session
from data.processing import patient_feature_rows, incremental_patient_feature_rows
from data.occurrences import occurrence_columns, row_identity
from layout.app_shell import build_welcome_content
from layout.dashboard_tab import build_dashboard_tab, build_dashboard_table
from utils.helpers import convert_list_columns_to_strings, format_column_name


def _merge_median_column(df: pd.DataFrame) -> pd.DataFrame:
    if "MEDIAN_FIRST_OCCURRENCE_median" in df.columns:
        df["MEDIAN_FIRST_OCCURRENCE"] = df["MEDIAN_FIRST_OCCURRENCE_median"].fillna(
            df.get("MEDIAN_FIRST_OCCURRENCE")
        )
        df = df.drop(columns=["MEDIAN_FIRST_OCCURRENCE_median"])
    return df


def _summary_first_occurrence_column(features, first_occurrences):
    """Attach patient-first timing only within an unambiguous clinical family."""
    result = features.drop(columns="MEDIAN_FIRST_OCCURRENCE", errors="ignore").copy()
    result["MEDIAN_FIRST_OCCURRENCE"] = np.nan
    required = {"CONCEPT_ID", "time_median"}
    if not isinstance(first_occurrences, pd.DataFrame) or not required.issubset(first_occurrences):
        return result
    keys = ["CONCEPT_ID"] + [column for column in ("HERITAGE", "ABSTRACTION_LEVEL")
                             if column in result and column in first_occurrences]
    family_columns = [column for column in ("CONCEPT_ID", "HERITAGE", "ABSTRACTION_LEVEL") if column in result]

    def scope(record, columns):
        values = []
        for column in columns:
            value = record.get(column)
            if value is None or pd.isna(value):
                values.append(None)
            elif column in {"CONCEPT_ID", "ABSTRACTION_LEVEL"}:
                value = str(value)
                values.append(value[:-2] if value.endswith(".0") else value)
            else:
                values.append(str(value))
        return tuple(values)

    families = {}
    feature_records = result.to_dict("records")
    for record in feature_records:
        families.setdefault(scope(record, keys), set()).add(scope(record, family_columns))
    timings = {}
    for record in first_occurrences.to_dict("records"):
        value = pd.to_numeric(record.get("time_median"), errors="coerce")
        timings.setdefault(scope(record, keys), []).append(value)
    resolved = {}
    for key, values in timings.items():
        # A legacy table without domain/level cannot supply a shared-ID family
        # unless that family is unique. Conflicts and disclosure nulls stay NA.
        if len(families.get(key, ())) == 1 and all(pd.notna(value) and np.isfinite(value) for value in values):
            if all(value == values[0] for value in values):
                resolved[key] = values[0]
    result["MEDIAN_FIRST_OCCURRENCE"] = [resolved.get(scope(record, keys), np.nan) for record in feature_records]
    return result


def _study_load_result(study, table, dashboard, trigger, mode):
    return {"study": study, "table": table, "dashboard": dashboard, "trigger": trigger, "mode": mode}


def _decision_log_tab(parquet_data):
    decision_log = parquet_data.get("concept_log", pd.DataFrame())
    content = (dash_table.DataTable(
        id="concept-decision-log", data=decision_log.astype(object).where(decision_log.notna(), None).to_dict("records"),
        columns=[{"name": format_column_name(column), "id": column} for column in decision_log],
        filter_action="native", sort_action="native", page_size=20,
        style_table={"overflowX": "auto"}, style_cell={"textAlign": "left", "whiteSpace": "normal", "height": "auto"},
    ) if not decision_log.empty else html.P("No concept decisions have been recorded."))
    return dcc.Tab(label="Decision log", value="decision-log", children=[
        html.Div([html.H3("Concept decisions"), html.P("Reasons and mapping history shared by this study's comparisons."), content],
                 style={"padding": "20px"})
    ])


def register_data_loading_callbacks(
    app,
    *,
    data_dir: Path,
    cache_store,
    loaded_parquet_data_store: Dict[str, Dict[str, pd.DataFrame]],
    dashboard_show_state_store: Dict[str, Dict[int, bool]],
    build_help_tab_content_fn: Callable[[], html.Div],
    logger_obj,
    calculate_median_first_occurrence_fn: Callable[[pd.DataFrame], pd.DataFrame],
    calculate_ordinal_medians_fn: Callable[[pd.DataFrame, pd.DataFrame], pd.DataFrame],
    apply_filters_to_data_fn: Callable,
    filter_ordinal_concepts_for_filtered_mains_fn: Callable,
    show_ordinals_for_active_mains_fn: Callable,
    hide_ordinals_for_active_mains_fn: Callable,
) -> None:
    """Register callbacks for loading study data and building tab content."""
    DATA_DIR = data_dir
    cache = cache_store
    dashboard_show_state = dashboard_show_state_store
    build_help_tab_content = build_help_tab_content_fn
    logger = logger_obj
    calculate_median_first_occurrence = calculate_median_first_occurrence_fn
    calculate_ordinal_medians = calculate_ordinal_medians_fn
    _apply_filters_to_data = apply_filters_to_data_fn
    _filter_ordinal_concepts_for_filtered_mains = filter_ordinal_concepts_for_filtered_mains_fn
    _show_ordinals_for_active_mains = show_ordinals_for_active_mains_fn
    _hide_ordinals_for_active_mains = hide_ordinals_for_active_mains_fn
    @app.callback(
        Output("study-load-result", "data"),
        Input("selected-study-store", "data"),
        [State("target-prevalence-range", "value"),
         State("ratio-range", "value"),
         State("heritage-selection-store", "data"),
         State("show-ordinal-checkbox", "value"),
         State("session-id-store", "data")],
        background=True,
        running=[
            (Output("loading-message-store", "data"), "Loading study data from parquet files...", "")
        ],
        prevent_initial_call=False
    )
    def load_study_data(
        selected_study: Optional[str],
        target_prevalence_range: Optional[List[float]],
        ratio_range: Optional[List[float]],
        selected_heritages: Optional[List[str]],
        show_ordinal_checkbox: Optional[List[str]],
        session_id: Optional[str],
    ) -> Tuple[html.Div, Optional[List[Dict]], Optional[float], Optional[str]]:
        """
        Load parquet files for the selected study and display them in tables.
        Only loads parquet files when a study is selected (clicked).
        
        Args:
            selected_study: Name of the selected study
            
        Returns:
            HTML Div containing tables for all parquet files
        """
        logger.info(f"load_study_data called with: {selected_study}")
        
        if selected_study is None:
            logger.info("No study selected, returning welcome message")
            return _study_load_result(None, html.Div([build_welcome_content()]), None, None, None)

        scoped_study_key = build_scoped_study_key(selected_study, session_id)
        touch_session(session_id, dashboard_show_state, logger_obj=logger)
        
        # Load parquet files using centralized cache (works across background callbacks)
        parquet_data = load_study_parquet_data(
            selected_study,
            DATA_DIR,
            cache,
            {},  # A spawned worker's mirror is private, not foreground data.
        )
        if parquet_data is None:
            logger.error(f"Study folder not found or error loading: {selected_study}")
            return _study_load_result(selected_study, html.Div("The selected study could not be loaded."), None, None, None)
        
        logger.info(f"Loaded keys: {list(parquet_data.keys())}")
        logger.info(f"Data mode: {parquet_data.get('_mode', 'unknown')}")
        
        if not parquet_data:
            return _study_load_result(selected_study, html.Div("No data files were found for the selected study."), None, None, None)
        
        # Detect data mode from loaded data
        data_mode = parquet_data.get("_mode", "patient")
        logger.info(f"Processing study in {data_mode} mode")
        retained = parquet_data.get("data_features" if data_mode == "patient" else "data_features_summary",
                                    parquet_data.get("concept_summaries"))
        zero_occurrence = (isinstance(retained, pd.DataFrame) and not retained.empty
                           and parquet_data.get("_occurrence_mode", "all") != "all"
                           and "TARGET_SUBJECT_COUNT" in retained
                           and pd.to_numeric(retained.TARGET_SUBJECT_COUNT, errors="coerce").eq(0).all())
        if isinstance(retained, pd.DataFrame) and (retained.empty or zero_occurrence):
            empty_view = html.Div([
                html.H3("No supported target occurrences" if zero_occurrence else "No retained concepts"),
                html.P("No target patients have this selected occurrence. Full cohort membership and feature testing families are retained."
                       if zero_occurrence else "All concepts have been removed from this comparison. Patient membership and decision history are retained."),
            ], style={"padding": "20px"})
            table = html.Div(dcc.Tabs(id="main-tabs", value="dashboard", children=[
                dcc.Tab(label="Dashboard", value="dashboard", children=[empty_view]), _decision_log_tab(parquet_data)
            ]))
            return _study_load_result(selected_study, table, [], None, data_mode)
        
        # Load study description if available
        study_folder = Path(parquet_data.get("_disease_folder") or parquet_data.get("_comparison_root") or (DATA_DIR / selected_study))
        desc_file = study_folder / "desc.txt"
        study_description = None
        if desc_file.exists():
            try:
                study_description = desc_file.read_text().strip()
            except Exception:
                pass
        
        # Create tabs for different views
        tabs_content = []
        
        # SUMMARY MODE: Use pre-computed concept_summaries directly
        if data_mode == "summary" and "concept_summaries" in parquet_data:
            logger.info("Using SUMMARY mode data processing")
            
            df_features = _summary_first_occurrence_column(
                parquet_data["concept_summaries"], parquet_data.get("_actual_first_occurrence_summaries")
            )
            
            df_features["MEDIAN_TIME_TO_EVENT"] = df_features.get("time_median", np.nan)

            # Ensure required columns exist
            if "TARGET_SUBJECT_PREVALENCE" not in df_features.columns:
                df_features["TARGET_SUBJECT_PREVALENCE"] = np.nan
            if "PREVALENCE_DIFFERENCE_RATIO" not in df_features.columns:
                df_features["PREVALENCE_DIFFERENCE_RATIO"] = np.nan
            if "IS_ORDINAL" not in df_features.columns:
                df_features["IS_ORDINAL"] = False
                
            # Add ordinal summaries if available
            if "ordinal_summaries" in parquet_data:
                ordinal_df = _summary_first_occurrence_column(
                    occurrence_columns(parquet_data["ordinal_summaries"]),
                    parquet_data.get("_actual_first_occurrence_summaries")
                )
                if "IS_ORDINAL" not in ordinal_df.columns:
                    ordinal_df["IS_ORDINAL"] = True
                ordinal_df["MEDIAN_TIME_TO_EVENT"] = ordinal_df.get("time_median", np.nan)
                df_features = pd.concat([df_features, ordinal_df], ignore_index=True)
            
            df_features = occurrence_columns(df_features)

            # Create df_dashboard directly from df_features for summary mode
            required_cols = ["CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE", "TARGET_SUBJECT_PREVALENCE", "CONTROL_SUBJECT_PREVALENCE", "COMPARATOR_SUBJECT_PREVALENCE", "PREVALENCE_DIFFERENCE_RATIO", "CONCEPT_ID", "CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE", "OCCURRENCE"]
            available_cols = [col for col in required_cols if col in df_features.columns]
            df_dashboard = df_features[available_cols].copy()
            
            # Preserve linking columns
            for col in ["ORIGINAL_CONCEPT_ID", "ORDINAL", "IS_ORDINAL", "MEDIAN_FIRST_OCCURRENCE", "MEDIAN_TIME_TO_EVENT"]:
                if col in df_features.columns:
                    df_dashboard[col] = df_features[col]
            
            # Common processing for summary mode - create the rest of dashboard
            # Get or initialize show state for this study
            if scoped_study_key not in dashboard_show_state:
                dashboard_show_state[scoped_study_key] = {}
            
            # Add a "show" column based on stored state
            concept_ids = df_dashboard.get("CONCEPT_ID", range(len(df_dashboard))).tolist()
            df_dashboard["_concept_id"] = concept_ids
            df_dashboard["_row_id"] = [row_identity(row, selected_study) for row in df_dashboard.to_dict("records")]
            state_ids = df_dashboard["_row_id"].tolist()
            df_dashboard["_show"] = [
                dashboard_show_state[scoped_study_key].get(cid, True) for cid in state_ids
            ]
            
            # Scale TARGET_SUBJECT_PREVALENCE to 0-100%
            if "TARGET_SUBJECT_PREVALENCE" in df_dashboard.columns:
                df_dashboard["TARGET_SUBJECT_PREVALENCE_PCT"] = df_dashboard["TARGET_SUBJECT_PREVALENCE"] * 100
            else:
                df_dashboard["TARGET_SUBJECT_PREVALENCE_PCT"] = np.nan
            
            # Handle PREVALENCE_DIFFERENCE_RATIO
            if "PREVALENCE_DIFFERENCE_RATIO" in df_dashboard.columns:
                df_dashboard["PREVALENCE_DIFFERENCE_RATIO_DISPLAY"] = df_dashboard["PREVALENCE_DIFFERENCE_RATIO"].clip(upper=100)
            else:
                df_dashboard["PREVALENCE_DIFFERENCE_RATIO_DISPLAY"] = np.nan
            
            # Convert list columns to strings
            df_dashboard = convert_list_columns_to_strings(df_dashboard)
            
            # Apply persisted filters (or defaults when none provided)
            available_heritages = set()
            if "HERITAGE" in df_dashboard.columns:
                for heritage in df_dashboard["HERITAGE"].dropna().unique():
                    if heritage is not None and str(heritage).strip():
                        available_heritages.add(str(heritage))

            selected_heritages_input = (
                selected_heritages
                if isinstance(selected_heritages, (list, tuple, set))
                else []
            )
            if not selected_heritages_input:
                # First load (or transient empty store): select all available domains.
                selected_heritages_list = sorted(list(available_heritages))
            else:
                # Persist explicit user-selected domains (intersect with available for current study).
                selected_heritages_list = [
                    h for h in selected_heritages_input if h in available_heritages
                ]

            selected_heritages_set = set(selected_heritages_list)
            if not available_heritages:
                selected_heritages_set = {""}
            target_min = target_prevalence_range[0] if target_prevalence_range and len(target_prevalence_range) >= 1 else 10
            target_max = target_prevalence_range[1] if target_prevalence_range and len(target_prevalence_range) >= 2 else 100
            ratio_min = ratio_range[0] if ratio_range and len(ratio_range) >= 1 else 5
            ratio_max = ratio_range[1] if ratio_range and len(ratio_range) >= 2 else 100
            
            # Vectorized filtering
            target_prev = df_dashboard["TARGET_SUBJECT_PREVALENCE_PCT"].fillna(0)
            ratio = df_dashboard["PREVALENCE_DIFFERENCE_RATIO_DISPLAY"].fillna(0)
            heritage_str = df_dashboard["HERITAGE"].fillna("").astype(str)
            
            matches_target = (target_prev >= target_min) & (target_prev <= target_max)
            matches_ratio = (ratio >= ratio_min) & (ratio <= ratio_max)
            matches_heritage = heritage_str.isin(selected_heritages_set) if selected_heritages_set else False
            
            df_dashboard["_show"] = matches_target & matches_ratio & matches_heritage
    
            # Apply the same ordinal activation rules as the Apply Filters flow.
            dashboard_data_list = df_dashboard.to_dict("records")
            _filter_ordinal_concepts_for_filtered_mains(dashboard_data_list, scoped_study_key)
    
            show_ordinals = show_ordinal_checkbox and "show_ordinals" in show_ordinal_checkbox
            if show_ordinals:
                _show_ordinals_for_active_mains(dashboard_data_list, scoped_study_key)
            else:
                _hide_ordinals_for_active_mains(dashboard_data_list, scoped_study_key)
    
            # Sync DataFrame _show values from filtered list.
            concept_id_to_show = {
                row.get("_row_id"): bool(row.get("_show", False))
                for row in dashboard_data_list
                if row.get("_row_id") is not None
            }
            for idx in df_dashboard.index:
                cid = df_dashboard.loc[idx, "_row_id"]
                if cid in concept_id_to_show:
                    df_dashboard.loc[idx, "_show"] = concept_id_to_show[cid]
    
            # Update stored state
            dashboard_show_state[scoped_study_key] = {
                row["_row_id"]: bool(row.get("_show", True))
                for row in dashboard_data_list
                if row.get("_row_id") is not None
            }
    
            dashboard_data = dashboard_data_list
            dashboard_table = build_dashboard_table(dashboard_data, summary_mode=True)
            tabs_content.append(
                build_dashboard_tab(
                    dashboard_table,
                    study_description=study_description,
                    concept_count=len(df_dashboard),
                    summary_mode=True,
                    occurrence_mode=parquet_data.get("_occurrence_mode", "all"),
                )
            )
            
        # PATIENT MODE: Process data_features with patient-level data
        elif "data_features" in parquet_data:
            df_features = parquet_data["data_features"].copy()
            
            # Retained abstraction levels are separate clinical families, just
            # as in summary mode; metrics below already use the full row key.

            # Filter out concepts that are never present in target patients
            # Check if TARGET_SUBJECT_COUNT or TARGET_SUBJECT_PREVALENCE is available
            if "TARGET_SUBJECT_COUNT" in df_features.columns:
                # Filter where TARGET_SUBJECT_COUNT > 0
                df_features = df_features[df_features["TARGET_SUBJECT_COUNT"] > 0].copy()
            elif "TARGET_SUBJECT_PREVALENCE" in df_features.columns:
                # Filter where TARGET_SUBJECT_PREVALENCE > 0
                df_features = df_features[df_features["TARGET_SUBJECT_PREVALENCE"] > 0].copy()
            elif "data_patients" in parquet_data:
                # Fallback: check data_patients directly
                df_patients = parquet_data["data_patients"]
                target_patients = df_patients[
                    (df_patients["COHORT_DEFINITION_ID"] == "target") & 
                    (df_patients["PREVALENCE"] > 0)
                ]
                presence_keys = [column for column in ("CONCEPT_ID", "HERITAGE", "ABSTRACTION_LEVEL")
                                 if column in target_patients and column in df_features]
                df_features = df_features.merge(
                    target_patients[presence_keys].drop_duplicates(),
                    on=presence_keys,
                    how="inner",
                    validate="many_to_one",
                )
            
            feature_options = dict(occurrence_features=parquet_data.get("_occurrence_features"),
                                   canonical_patients=parquet_data.get("_canonical_patients"))
            calculate_rows = patient_feature_rows
            if parquet_data.get("_memory_draft") and session_id:
                from data.study_drafts import patient_feature_rows_snapshot
                feature_options.update(previous=patient_feature_rows_snapshot(DATA_DIR, selected_study, session_id),
                                       affected_keys=parquet_data.get("_working_affected_keys"),
                                       source_signature=parquet_data.get("_original_source_signature"))
                calculate_rows = incremental_patient_feature_rows
            df_features = calculate_rows(parquet_data["data_patients"], parquet_data["data_initial"], df_features,
                parquet_data.get("_occurrence_mode", "all"), **feature_options)
            if session_id:
                from data.study_drafts import remember_patient_feature_rows
                df_features.attrs["_original_source_signature"] = parquet_data.get(
                    "_original_source_signature", parquet_data.get("_source_signature"))
                # The snapshot needs calculated scalars and rank membership, not
                # the potentially millions of timestamps already in the source.
                remember_patient_feature_rows(DATA_DIR, selected_study, session_id,
                                              df_features.drop(columns=["TIME_TO_EVENT"], errors="ignore"))
            required_cols = ["CONCEPT_NAME", "CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE",
                             "TARGET_SUBJECT_PREVALENCE", "CONTROL_SUBJECT_PREVALENCE",
                             "COMPARATOR_SUBJECT_PREVALENCE", "PREVALENCE_DIFFERENCE_RATIO",
                             "CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE", "OCCURRENCE",
                             "ORDINAL", "IS_ORDINAL", "ORIGINAL_CONCEPT_ID", "MEDIAN_FIRST_OCCURRENCE", "MEDIAN_TIME_TO_EVENT"]
            df_dashboard = df_features[[column for column in required_cols if column in df_features]].copy()

            # Get or initialize show state for this study
            if scoped_study_key not in dashboard_show_state:
                dashboard_show_state[scoped_study_key] = {}
            
            # Add a "show" column based on stored state
            concept_ids = df_dashboard.get("CONCEPT_ID", range(len(df_dashboard))).tolist()
            df_dashboard["_concept_id"] = concept_ids
            df_dashboard["_row_id"] = [row_identity(row, selected_study) for row in df_dashboard.to_dict("records")]
            state_ids = df_dashboard["_row_id"].tolist()
            df_dashboard["_show"] = [
                dashboard_show_state[scoped_study_key].get(cid, True) for cid in state_ids
            ]
            
            # Scale TARGET_SUBJECT_PREVALENCE to 0-100% (multiply by 100)
            if "TARGET_SUBJECT_PREVALENCE" in df_dashboard.columns:
                df_dashboard["TARGET_SUBJECT_PREVALENCE_PCT"] = df_dashboard["TARGET_SUBJECT_PREVALENCE"] * 100
            
            # Cap large ratios without replacing unavailable estimates.
            if "PREVALENCE_DIFFERENCE_RATIO" in df_dashboard.columns:
                df_dashboard["PREVALENCE_DIFFERENCE_RATIO_DISPLAY"] = df_dashboard["PREVALENCE_DIFFERENCE_RATIO"].clip(upper=100)
            
            # Convert list columns to strings
            df_dashboard = convert_list_columns_to_strings(df_dashboard)
            
            # Apply filters - use provided values or sensible defaults
            # Get available heritages from data
            available_heritages = set()
            if "HERITAGE" in df_dashboard.columns:
                for heritage in df_dashboard["HERITAGE"].dropna().unique():
                    if heritage is not None and str(heritage).strip():
                        available_heritages.add(str(heritage))

            # Preserve existing domain filters when present; empty selection defaults to all.
            selected_heritages_input = (
                selected_heritages
                if isinstance(selected_heritages, (list, tuple, set))
                else []
            )
            if not selected_heritages_input:
                selected_heritages_list = sorted(list(available_heritages))
            else:
                selected_heritages_list = [
                    h for h in selected_heritages_input if h in available_heritages
                ]
            
            selected_heritages_set = set(selected_heritages_list)
            if not available_heritages:
                selected_heritages_set = {""}
            
            # Use provided filter ranges or defaults
            target_min = target_prevalence_range[0] if target_prevalence_range and len(target_prevalence_range) >= 1 else 10
            target_max = target_prevalence_range[1] if target_prevalence_range and len(target_prevalence_range) >= 2 else 100
            ratio_min = ratio_range[0] if ratio_range and len(ratio_range) >= 1 else 5
            ratio_max = ratio_range[1] if ratio_range and len(ratio_range) >= 2 else 100
            
            # Convert to list format for helper functions
            dashboard_data_list = df_dashboard.to_dict("records")
            
            # Apply filters using the same logic as "Apply Filters"
            _apply_filters_to_data(
                dashboard_data_list, target_min, target_max, ratio_min, ratio_max,
                selected_heritages_set, scoped_study_key
            )
            
            _filter_ordinal_concepts_for_filtered_mains(dashboard_data_list, scoped_study_key)
            
            # Apply ordinal checkbox logic (same as "Apply Filters")
            show_ordinals = show_ordinal_checkbox and "show_ordinals" in show_ordinal_checkbox
            if show_ordinals:
                _show_ordinals_for_active_mains(dashboard_data_list, scoped_study_key)
            else:
                _hide_ordinals_for_active_mains(dashboard_data_list, scoped_study_key)
            
            # Update DataFrame with filtered results using _concept_id for matching
            concept_id_to_show = {}
            for row in dashboard_data_list:
                concept_id = row.get("_row_id")
                if concept_id is not None:
                    concept_id_to_show[concept_id] = row.get("_show", False)
            
            for idx in df_dashboard.index:
                concept_id = df_dashboard.loc[idx, "_row_id"]
                if concept_id in concept_id_to_show:
                    df_dashboard.loc[idx, "_show"] = concept_id_to_show[concept_id]
            
            # Update stored state using filtered list
            if scoped_study_key not in dashboard_show_state:
                dashboard_show_state[scoped_study_key] = {}
            dashboard_show_state[scoped_study_key] = {
                row["_row_id"]: bool(row.get("_show", False))
                for row in dashboard_data_list
                if row.get("_row_id") is not None
            }
            
            dashboard_data = dashboard_data_list
            dashboard_table = build_dashboard_table(dashboard_data, summary_mode=False)
            tabs_content.append(
                build_dashboard_tab(
                    dashboard_table,
                    study_description=study_description,
                    concept_count=len(df_dashboard),
                    summary_mode=False,
                    occurrence_mode=parquet_data.get("_occurrence_mode", "all"),
                )
            )
        
        # Add Mappings tab: patient-mode concept merge table + mapping history table
        mapping_df = pd.DataFrame()
        if parquet_data and "complementaryMappingTable" in parquet_data:
            mapping_df = parquet_data["complementaryMappingTable"].copy()

        mapping_df = convert_list_columns_to_strings(mapping_df)

        mapping_column_display_names = {
            "CONCEPT_ID": "Source Concept ID",
            "CONCEPT_NAME": "Source Concept Name",
            "NEW_CONCEPT_ID": "Mapped Concept ID",
            "NEW_CONCEPT_NAME": "Mapped Concept Name",
            "TYPE": "Mapping Type",
            "ABSTRACTION_LEVEL": "Level",
        }

        if mapping_df.empty:
            mapping_history_columns = [
                {"field": "CONCEPT_ID", "headerName": "Source Concept ID", "sortable": True, "filter": True, "resizable": True, "minWidth": 120},
                {"field": "CONCEPT_NAME", "headerName": "Source Concept Name", "sortable": True, "filter": True, "resizable": True, "minWidth": 250, "flex": 2},
                {"field": "NEW_CONCEPT_ID", "headerName": "Mapped Concept ID", "sortable": True, "filter": True, "resizable": True, "minWidth": 120},
                {"field": "NEW_CONCEPT_NAME", "headerName": "Mapped Concept Name", "sortable": True, "filter": True, "resizable": True, "minWidth": 250, "flex": 2},
                {"field": "TYPE", "headerName": "Mapping Type", "sortable": True, "filter": True, "resizable": True, "minWidth": 130},
            ]
        else:
            mapping_history_columns = []
            for col in mapping_df.columns:
                col_def = {
                    "field": col,
                    "headerName": mapping_column_display_names.get(col, format_column_name(col)),
                    "sortable": True,
                    "filter": True,
                    "resizable": True
                }
                if "NAME" in col:
                    col_def["minWidth"] = 250
                    col_def["flex"] = 2
                elif "ID" in col:
                    col_def["minWidth"] = 120
                else:
                    col_def["minWidth"] = 100
                mapping_history_columns.append(col_def)

        mapping_candidates = []
        if data_mode == "patient" and 'dashboard_data' in locals() and dashboard_data:
            for row in dashboard_data:
                candidate_row = row.copy()
                candidate_row["_map"] = False
                mapping_candidates.append(candidate_row)

        mapping_candidates_columns = [
            {
                "field": "_map",
                "headerName": "Map",
                "width": 90,
                "cellRenderer": "agCheckboxCellRenderer",
                "cellEditor": "agCheckboxCellEditor",
                "editable": True,
                "sortable": True,
                "cellDataType": False,
                "filter": "agTextColumnFilter",
                "filterValueGetter": {"function": "params.data && params.data._map ? 'true' : 'false'"},
                "filterParams": {"caseSensitive": False, "buttons": ["apply", "reset"]},
                "cellStyle": {"textAlign": "center"},
            },
            {"field": "CONCEPT_ID", "headerName": "Concept ID", "width": 130,
             "filter": "agTextColumnFilter", "sortable": True, "resizable": True},
            {"field": "ABSTRACTION_LEVEL", "headerName": "Level", "width": 100,
             "filter": "agNumberColumnFilter", "sortable": True, "resizable": True},
            {"field": "OCCURRENCE", "headerName": "Occurrence", "width": 120,
             "filter": "agTextColumnFilter", "sortable": True, "resizable": True,
             "valueFormatter": {"function": "params.value == null ? 'All' : String(params.value)"},
             "filterValueGetter": {"function": "params.data.OCCURRENCE == null ? 'All' : String(params.data.OCCURRENCE)"}},
            {
                "field": "CONCEPT_NAME",
                "headerName": "Concept Name",
                "flex": 3,
                "minWidth": 220,
                "filter": "agTextColumnFilter",
                "sortable": True,
                "resizable": True,
            },
            {
                "field": "HERITAGE",
                "headerName": "Heritage",
                "flex": 2,
                "minWidth": 170,
                "filter": "agTextColumnFilter",
                "sortable": True,
                "resizable": True,
            },
            {
                "field": "MEDIAN_TIME_TO_EVENT",
                "headerName": "Median occurrence time (days)",
                "flex": 2,
                "minWidth": 210,
                "filter": "agNumberColumnFilter",
                "sortable": True,
                "resizable": True,
                "valueFormatter": {"function": "params.value != null ? params.value.toFixed(1) + ' days' : ''"},
            },
            {
                "field": "TARGET_SUBJECT_PREVALENCE_PCT",
                "headerName": "Target Subject Prevalence (%)",
                "flex": 2,
                "minWidth": 200,
                "filter": "agNumberColumnFilter",
                "sortable": True,
                "resizable": True,
                "valueFormatter": {"function": "params.value != null ? params.value.toFixed(2) + '%' : ''"},
            },
            {
                "field": "PREVALENCE_DIFFERENCE_RATIO_DISPLAY",
                "headerName": "Prevalence Difference Ratio",
                "flex": 2,
                "minWidth": 200,
                "filter": "agNumberColumnFilter",
                "sortable": True,
                "resizable": True,
                "valueFormatter": {"function": "params.value != null ? params.value.toFixed(2) : ''"},
            },
        ]

        suggestion_column_defs = [
            {
                "field": "_map",
                "headerName": "Map",
                "width": 90,
                "cellRenderer": "agCheckboxCellRenderer",
                "cellEditor": "agCheckboxCellEditor",
                "editable": True,
                "sortable": True,
                "cellDataType": False,
                "filter": "agTextColumnFilter",
                "filterValueGetter": {"function": "params.data && params.data._map ? 'true' : 'false'"},
                "filterParams": {"caseSensitive": False, "buttons": ["apply", "reset"]},
                "cellStyle": {"textAlign": "center"},
            },
            {
                "field": "NEW_CONCEPT_NAME",
                "headerName": "Suggested Merged Concept",
                "flex": 2,
                "minWidth": 220,
                "filter": "agTextColumnFilter",
                "sortable": True,
                "editable": True,
                "resizable": True,
            },
            {
                "field": "NEW_CONCEPT_ID",
                "headerName": "Merged Concept ID",
                "minWidth": 140,
                "filter": "agTextColumnFilter",
                "cellDataType": False,
                "cellEditor": "agTextCellEditor",
                "sortable": True,
                "editable": True,
                "resizable": True,
            },
            {
                "field": "HERITAGE",
                "headerName": "Heritage",
                "minWidth": 180,
                "filter": "agTextColumnFilter",
                "sortable": True,
                "editable": False,
                "resizable": True,
            },
            {"field": "ABSTRACTION_LEVEL", "headerName": "Level", "minWidth": 100,
             "filter": "agNumberColumnFilter", "sortable": True, "resizable": True},
            {
                "field": "SOURCE_CONCEPT_NAMES",
                "headerName": "Source Concepts",
                "flex": 3,
                "minWidth": 360,
                "filter": "agTextColumnFilter",
                "sortable": True,
                "resizable": True,
            },
            {
                "field": "N_CONCEPTS",
                "headerName": "N",
                "minWidth": 80,
                "filter": "agNumberColumnFilter",
                "sortable": True,
                "resizable": True,
            },
            {
                "field": "SCORE",
                "headerName": "Score",
                "minWidth": 110,
                "filter": "agNumberColumnFilter",
                "sortable": True,
                "resizable": True,
            },
            {
                "field": "AUX_VALUE",
                "headerName": "Aux",
                "minWidth": 110,
                "filter": "agNumberColumnFilter",
                "sortable": True,
                "resizable": True,
            },
            {
                "field": "SOURCE_CONCEPT_IDS",
                "headerName": "Source IDs",
                "minWidth": 190,
                "filter": "agTextColumnFilter",
                "sortable": True,
                "resizable": True,
            },
        ]
        correlation_suggestion_column_defs = []
        for col_def in suggestion_column_defs:
            col_copy = dict(col_def)
            field = col_copy.get("field")
            if field == "SCORE":
                col_copy["headerName"] = "Correlation"
            elif field == "AUX_VALUE":
                col_copy["headerName"] = "Median gap"
            correlation_suggestion_column_defs.append(col_copy)
        hierarchy_suggestion_column_defs = []
        for col_def in suggestion_column_defs:
            col_copy = dict(col_def)
            field = col_copy.get("field")
            if field == "SCORE":
                col_copy["headerName"] = "Parent prevalence (%)"
            elif field == "AUX_VALUE":
                col_copy["headerName"] = "Max hierarchy depth"
            hierarchy_suggestion_column_defs.append(col_copy)

        mapping_table_content = html.Div([
            html.H3("Concept Mappings", style={"marginBottom": "10px", "color": "#2c3e50"}),
            html.Div(
                id="mappings-candidate-section",
                style={"display": "block" if data_mode == "patient" else "none"},
                children=[
                    dcc.Tabs(
                        id="mappings-mode-tabs",
                        value="manual",
                        children=[
                            dcc.Tab(
                                label="Candidates",
                                value="manual",
                                children=[
                                    html.Div(
                                        [
                                            html.H4("Mapping candidates", style={"marginBottom": "8px", "color": "#35506b", "fontSize": "18px"}),
                                            html.P(
                                                "Select at least two concepts from the same domain and level. R applies the merge to every comparison and occurrence in a private draft; the source study stays unchanged.",
                                                style={"color": "#666", "fontSize": "13px", "marginBottom": "10px"},
                                            ),
                                            AgGrid(
                                                id="mappings-candidate-table",
                                                rowData=mapping_candidates,
                                                columnDefs=mapping_candidates_columns,
                                                defaultColDef={
                                                    "sortable": True,
                                                    "filter": True,
                                                    "resizable": True,
                                                    "floatingFilter": True
                                                },
                                                dashGridOptions={
                                                    "pagination": True,
                                                    "paginationPageSize": 10,
                                                    "animateRows": True,
                                                    "rowSelection": "single"
                                                },
                                                style={"height": "460px", "width": "100%", "marginBottom": "10px"},
                                                className="ag-theme-alpine",
                                            ),
                                            html.Div(
                                                [
                                                    html.Button(
                                                        "Merge Selected Concepts",
                                                        id="open-merge-mapping-btn",
                                                        n_clicks=0,
                                                        style={
                                                            "padding": "9px 14px",
                                                            "backgroundColor": "#5a7d9a",
                                                            "color": "white",
                                                            "border": "none",
                                                            "borderRadius": "6px",
                                                            "fontSize": "13px",
                                                            "fontWeight": "600",
                                                            "cursor": "pointer",
                                                        },
                                                    ),
                                                ],
                                                style={"marginBottom": "10px"},
                                            ),
                                            html.Div(id="mappings-action-status", style={"fontSize": "13px", "marginBottom": "10px", "color": "#4a4a4a"}),
                                            html.Div(
                                                id="mappings-merge-form",
                                                style={
                                                    "display": "none",
                                                    "border": "1px solid #d9e2ec",
                                                    "borderRadius": "8px",
                                                    "padding": "12px",
                                                    "backgroundColor": "#f8fbff",
                                                    "marginBottom": "12px",
                                                },
                                                children=[
                                                    html.H5("Confirm Merged Concept", style={"marginBottom": "10px", "color": "#2c3e50", "fontSize": "15px"}),
                                                    html.Div(
                                                        [
                                                            html.Div(
                                                                [
                                                                    html.Label("New Concept ID", style={"fontSize": "12px", "fontWeight": "600", "marginBottom": "4px"}),
                                                                    dcc.Input(
                                                                        id="merge-new-concept-id",
                                                                        type="text",
                                                                        value="",
                                                                        style={"width": "100%", "padding": "7px", "borderRadius": "4px", "border": "1px solid #cbd5e0"},
                                                                    ),
                                                                ],
                                                                style={"flex": "1 1 180px"},
                                                            ),
                                                            html.Div(
                                                                [
                                                                    html.Label("New Concept Name", style={"fontSize": "12px", "fontWeight": "600", "marginBottom": "4px"}),
                                                                    dcc.Input(
                                                                        id="merge-new-concept-name",
                                                                        type="text",
                                                                        value="",
                                                                        style={"width": "100%", "padding": "7px", "borderRadius": "4px", "border": "1px solid #cbd5e0"},
                                                                    ),
                                                                ],
                                                                style={"flex": "2 1 320px"},
                                                            ),
                                                            html.Div(
                                                                [
                                                                    html.Label("Heritage", style={"fontSize": "12px", "fontWeight": "600", "marginBottom": "4px"}),
                                                                    dcc.Dropdown(
                                                                        id="merge-new-heritage",
                                                                        options=[],
                                                                        value=None,
                                                                        clearable=False,
                                                                        disabled=True,
                                                                    ),
                                                                ],
                                                                style={"flex": "1 1 220px"},
                                                            ),
                                                        ],
                                                        style={"display": "flex", "flexWrap": "wrap", "gap": "10px", "marginBottom": "10px"},
                                                    ),
                                                    html.Button(
                                                        "Apply Merge",
                                                        id="execute-merge-mapping-btn",
                                                        n_clicks=0,
                                                        style={
                                                            "padding": "8px 12px",
                                                            "backgroundColor": "#3f7f4f",
                                                            "color": "white",
                                                            "border": "none",
                                                            "borderRadius": "6px",
                                                            "fontSize": "13px",
                                                            "fontWeight": "600",
                                                            "cursor": "pointer",
                                                        },
                                                    ),
                                                ],
                                            ),
                                            html.Hr(style={"margin": "14px 0"}),
                                            html.H5("Save Study State", style={"marginBottom": "8px", "color": "#2c3e50", "fontSize": "15px"}),
                                            html.P(
                                                "Save the complete private study draft, including every comparison and occurrence view, to a new folder. The source is never overwritten.",
                                                style={"color": "#666", "fontSize": "13px", "marginBottom": "8px"},
                                            ),
                                            html.Div(
                                                [
                                                    dcc.Input(
                                                        id="save-study-path-input",
                                                        type="text",
                                                        value="",
                                                        placeholder="Output folder path (for example /tmp/LungCancer_1Y_mapped)",
                                                        style={
                                                            "flex": "1 1 340px",
                                                            "padding": "7px",
                                                            "borderRadius": "4px",
                                                            "border": "1px solid #cbd5e0",
                                                        },
                                                    ),
                                                    html.Button(
                                                        "Browse...",
                                                        id="browse-save-study-path-btn",
                                                        n_clicks=0,
                                                        disabled=True,
                                                        title="Enter a new folder path; native folder dialogs are disabled.",
                                                        style={
                                                            "padding": "8px 12px",
                                                            "backgroundColor": "#6c757d",
                                                            "color": "white",
                                                            "border": "none",
                                                            "borderRadius": "6px",
                                                            "fontSize": "13px",
                                                            "fontWeight": "600",
                                                            "cursor": "pointer",
                                                        },
                                                    ),
                                                    html.Button(
                                                        "Save Study State Copy",
                                                        id="save-study-state-btn",
                                                        n_clicks=0,
                                                        style={
                                                            "padding": "8px 12px",
                                                            "backgroundColor": "#3d6a9f",
                                                            "color": "white",
                                                            "border": "none",
                                                            "borderRadius": "6px",
                                                            "fontSize": "13px",
                                                            "fontWeight": "600",
                                                            "cursor": "pointer",
                                                        },
                                                    ),
                                                ],
                                                style={"display": "flex", "flexWrap": "wrap", "gap": "10px", "marginBottom": "8px"},
                                            ),
                                            html.Div(
                                                id="mappings-save-state-status",
                                                style={"fontSize": "13px", "marginBottom": "8px", "color": "#4a4a4a"},
                                            ),
                                        ],
                                        style={"paddingTop": "8px"},
                                    )
                                ],
                            ),
                            dcc.Tab(
                                label="Hierarchy Suggestions",
                                value="hierarchy",
                                children=[
                                    html.Div(
                                        [
                                            html.P(
                                                "Review hierarchy-based merge suggestions, tweak parameters, and merge selected suggestions.",
                                                style={"color": "#666", "fontSize": "13px", "marginBottom": "10px"},
                                            ),
                                            html.Div(
                                                [
                                                    html.Div(
                                                        [
                                                            html.Label("Minimum hierarchy depth", style={"fontSize": "12px", "fontWeight": "600"}),
                                                            dcc.Input(id="hierarchy-min-depth-input", type="number", min=1, step=1, value=1, style={"width": "120px"}),
                                                        ],
                                                        style={"display": "flex", "flexDirection": "column", "gap": "5px"},
                                                    ),
                                                    html.Div(
                                                        [
                                                            html.Label("Options", style={"fontSize": "12px", "fontWeight": "600"}),
                                                            dcc.Checklist(
                                                                id="hierarchy-only-minors-checkbox",
                                                                options=[{"label": "Allow only minors", "value": "only_minors"}],
                                                                value=["only_minors"],
                                                            ),
                                                        ],
                                                        style={"display": "flex", "flexDirection": "column", "gap": "5px"},
                                                    ),
                                                    html.Button(
                                                        "Update Hierarchy Suggestions",
                                                        id="refresh-hierarchy-suggestions-btn",
                                                        n_clicks=0,
                                                        style={
                                                            "padding": "8px 12px",
                                                            "backgroundColor": "#5a7d9a",
                                                            "color": "white",
                                                            "border": "none",
                                                            "borderRadius": "6px",
                                                            "fontSize": "13px",
                                                            "fontWeight": "600",
                                                            "cursor": "pointer",
                                                        },
                                                    ),
                                                ],
                                                style={"display": "flex", "gap": "30px", "alignItems": "flex-end", "marginBottom": "10px"},
                                            ),
                                            html.P(id="hierarchy-suggestion-note", style={"color": "#666", "fontSize": "13px", "marginBottom": "10px"}),
                                            AgGrid(
                                                id="hierarchy-suggestion-table",
                                                rowData=[],
                                                columnDefs=hierarchy_suggestion_column_defs,
                                                defaultColDef={
                                                    "sortable": True,
                                                    "filter": True,
                                                    "resizable": True,
                                                    "floatingFilter": True
                                                },
                                                dashGridOptions={
                                                    "pagination": True,
                                                    "paginationPageSize": 10,
                                                    "animateRows": True,
                                                    "rowSelection": "single"
                                                },
                                                style={"height": "460px", "width": "100%", "marginBottom": "10px"},
                                                className="ag-theme-alpine",
                                            ),
                                            html.Button(
                                                "Merge Selected Hierarchy Suggestions",
                                                id="execute-hierarchy-suggestions-btn",
                                                n_clicks=0,
                                                style={
                                                    "padding": "8px 12px",
                                                    "backgroundColor": "#3f7f4f",
                                                    "color": "white",
                                                    "border": "none",
                                                    "borderRadius": "6px",
                                                    "fontSize": "13px",
                                                    "fontWeight": "600",
                                                    "cursor": "pointer",
                                                },
                                            ),
                                            html.Div(id="hierarchy-suggestion-status", style={"fontSize": "13px", "marginTop": "10px", "color": "#4a4a4a"}),
                                        ],
                                        style={"paddingTop": "8px"},
                                    )
                                ],
                            ),
                            dcc.Tab(
                                label="Correlation Suggestions",
                                value="correlation",
                                children=[
                                    html.Div(
                                        [
                                            html.P(
                                                "Review correlation-based merge suggestions, tweak parameters, and merge selected suggestions.",
                                                style={"color": "#666", "fontSize": "13px", "marginBottom": "10px"},
                                            ),
                                            html.Div(
                                                [
                                                    html.Div(
                                                        [
                                                            html.Label("Minimum correlation", style={"fontSize": "12px", "fontWeight": "600"}),
                                                            dcc.Input(id="correlation-min-input", type="number", min=0, max=1, step=0.05, value=0.7, style={"width": "120px"}),
                                                        ],
                                                        style={"display": "flex", "flexDirection": "column", "gap": "5px"},
                                                    ),
                                                    html.Div(
                                                        [
                                                            html.Label("Max median days in between", style={"fontSize": "12px", "fontWeight": "600"}),
                                                            dcc.Input(id="correlation-max-days-input", type="number", min=0, step=1, value=1, style={"width": "140px"}),
                                                        ],
                                                        style={"display": "flex", "flexDirection": "column", "gap": "5px"},
                                                    ),
                                                    html.Div(
                                                        [
                                                            html.Label("Options", style={"fontSize": "12px", "fontWeight": "600"}),
                                                            dcc.Checklist(
                                                                id="correlation-heritage-drift-checkbox",
                                                                options=[{"label": "Allow heritage drift", "value": "allow_drift"}],
                                                                value=[],
                                                            ),
                                                        ],
                                                        style={"display": "flex", "flexDirection": "column", "gap": "5px"},
                                                    ),
                                                    html.Button(
                                                        "Update Correlation Suggestions",
                                                        id="refresh-correlation-suggestions-btn",
                                                        n_clicks=0,
                                                        style={
                                                            "padding": "8px 12px",
                                                            "backgroundColor": "#5a7d9a",
                                                            "color": "white",
                                                            "border": "none",
                                                            "borderRadius": "6px",
                                                            "fontSize": "13px",
                                                            "fontWeight": "600",
                                                            "cursor": "pointer",
                                                        },
                                                    ),
                                                ],
                                                style={"display": "flex", "gap": "30px", "alignItems": "flex-end", "marginBottom": "10px"},
                                            ),
                                            html.P(id="correlation-suggestion-note", style={"color": "#666", "fontSize": "13px", "marginBottom": "10px"}),
                                            AgGrid(
                                                id="correlation-suggestion-table",
                                                rowData=[],
                                                columnDefs=correlation_suggestion_column_defs,
                                                defaultColDef={
                                                    "sortable": True,
                                                    "filter": True,
                                                    "resizable": True,
                                                    "floatingFilter": True
                                                },
                                                dashGridOptions={
                                                    "pagination": True,
                                                    "paginationPageSize": 10,
                                                    "animateRows": True,
                                                    "rowSelection": "single"
                                                },
                                                style={"height": "460px", "width": "100%", "marginBottom": "10px"},
                                                className="ag-theme-alpine",
                                            ),
                                            html.Button(
                                                "Merge Selected Correlation Suggestions",
                                                id="execute-correlation-suggestions-btn",
                                                n_clicks=0,
                                                style={
                                                    "padding": "8px 12px",
                                                    "backgroundColor": "#3f7f4f",
                                                    "color": "white",
                                                    "border": "none",
                                                    "borderRadius": "6px",
                                                    "fontSize": "13px",
                                                    "fontWeight": "600",
                                                    "cursor": "pointer",
                                                },
                                            ),
                                            html.Div(id="correlation-suggestion-status", style={"fontSize": "13px", "marginTop": "10px", "color": "#4a4a4a"}),
                                        ],
                                        style={"paddingTop": "8px"},
                                    )
                                ],
                            ),
                        ],
                    ),
                ],
            ),
            html.Div(
                id="mappings-summary-note",
                style={"display": "block" if data_mode == "summary" else "none"},
                children=[
                    html.P(
                        "Concept merge actions are available only in patient-level mode. Mapping history is shown below.",
                        style={"color": "#666", "fontSize": "13px", "marginBottom": "10px"},
                    )
                ],
            ),
            html.H4("Mapping History", style={"marginBottom": "6px", "color": "#35506b", "fontSize": "18px"}),
            html.P(
                id="mappings-history-count",
                children=f"Showing {len(mapping_df)} mapping entries",
                style={"color": "#666", "fontSize": "14px", "marginBottom": "10px"},
            ),
            AgGrid(
                id="mappings-history-table",
                rowData=mapping_df.to_dict("records"),
                columnDefs=mapping_history_columns,
                defaultColDef={
                    "sortable": True,
                    "filter": True,
                    "resizable": True,
                    "floatingFilter": True
                },
                dashGridOptions={
                    "pagination": True,
                    "paginationPageSize": 10,
                    "animateRows": True,
                    "rowSelection": "single"
                },
                style={"height": "460px", "width": "100%"},
                className="ag-theme-alpine"
            ),
        ], style={"padding": "20px"})
        
        # Trajectories Tab - Show concept ordering by median time per cluster
        trajectories_content = html.Div([
            html.H3("Concept Trajectories", className="mb-3", style={"color": "#2c3e50", "fontWeight": "600"}),
            html.P("Compare concept rank shifts vs overall ordering. Cells show median day and prevalence.", 
                   style={"color": "#666", "marginBottom": "10px"}),
            
            # Info note about cluster prevalence filter
            html.Div([
                html.Span("Use the ", style={"color": "#666", "fontSize": "13px"}),
                html.Span("Cluster Prevalence", style={"color": "#5a7d9a", "fontWeight": "600", "fontSize": "13px"}),
                html.Span(" slider in the sidebar Filters section to filter concepts by minimum cluster prevalence.", 
                         style={"color": "#666", "fontSize": "13px"})
            ], style={
                "backgroundColor": "#f0f7ff", 
                "padding": "10px 15px", 
                "borderRadius": "6px", 
                "marginBottom": "15px",
                "border": "1px solid #d0e3ff"
            }),
    
            html.Div([
                html.Label("Row ordering:", style={"fontWeight": "600", "marginRight": "10px", "color": "#2c3e50"}),
                dcc.RadioItems(
                    id="trajectory-order-mode",
                    options=[
                        {"label": "Cluster trajectory", "value": "cluster"},
                        {"label": "Overall order", "value": "order"},
                        {"label": "Top movers", "value": "movers"},
                        {"label": "Most stable", "value": "stable"},
                    ],
                    value="cluster",
                    inline=True,
                    inputStyle={"marginRight": "5px", "marginLeft": "12px"},
                    style={"display": "inline-flex", "gap": "6px"}
                )
            ], style={
                "display": "flex",
                "alignItems": "center",
                "padding": "10px 12px",
                "backgroundColor": "#f8f9fa",
                "borderRadius": "6px",
                "marginBottom": "12px"
            }),
            
            dcc.Loading(
                id="trajectories-loading",
                type="circle",
                children=[
                    html.Div(id="trajectories-plot-container", children=[
                        html.P("Select a study and wait for clustering to complete.", 
                               style={"color": "#999", "textAlign": "center", "padding": "50px"})
                    ])
                ]
            )
        ], style={"padding": "20px"})
        
        tabs_content.append(
            dcc.Tab(label="Trajectories", value="trajectories", children=[trajectories_content])
        )
        
        # Overlap Tab - Show concept co-occurrence matrix
        overlap_content = html.Div([
            html.H3("Concept Overlap", className="mb-3", style={"color": "#2c3e50", "fontWeight": "600"}),
            html.P("Shows how often concepts co-occur in the same patients. Higher values indicate concepts appear together.", 
                   style={"color": "#666", "marginBottom": "15px"}),
            
            # Controls row
            html.Div([
                # Group selector
                html.Div([
                    html.Label("Group:", style={"marginRight": "10px", "fontWeight": "500"}),
                    dcc.RadioItems(
                        id="overlap-group-selector",
                        options=[{"label": "Overall", "value": "overall"}],
                        value="overall",
                        inline=True,
                        style={"display": "inline-flex", "gap": "15px"},
                        inputStyle={"marginRight": "5px"}
                    )
                ], style={"display": "flex", "alignItems": "center"}),
                # Hidden metric selector (kept for callback compatibility)
                dcc.RadioItems(
                    id="overlap-metric-selector",
                    options=[{"label": "Combined", "value": "combined"}],
                    value="combined",
                    style={"display": "none"}
                )
            ], style={"display": "flex", "flexWrap": "wrap", "marginBottom": "20px", "padding": "10px", 
                      "backgroundColor": "#f8f9fa", "borderRadius": "8px"}),
            
            dcc.Store(id="overlap-selection-store", data=None),
            # Plot container
            html.Div(id="overlap-plot-container", style={"marginTop": "10px"})
        ], style={"padding": "20px"})
        
        tabs_content.append(
            dcc.Tab(label="Overlap", value="overlap", children=[overlap_content])
        )
        
        # Demographics Tab
        demographics_content = html.Div([
            html.H3("Demographics", style={"marginBottom": "15px", "color": "#2c3e50", "fontWeight": "600"}),
            html.P("Age and sex distributions for the target cohort.", 
                   style={"color": "#666", "marginBottom": "20px", "fontSize": "14px"}),
            html.Div(id="demographics-plot-container", style={"marginTop": "10px"})
        ], style={"padding": "20px"})
        
        tabs_content.append(
            dcc.Tab(label="Demographics", value="demographics", children=[demographics_content])
        )
        
        tabs_content.append(
            dcc.Tab(label="Mappings", value="mappings", children=[mapping_table_content])
        )
    
        tabs_content.append(_decision_log_tab(parquet_data))
        tabs_content.append(dcc.Tab(label="Help", value="help", children=[build_help_tab_content()]))
        
        
        # Return (loading message is handled by running parameter)
        # Include a timestamp trigger to initiate clustering after data load
        import time
        if 'dashboard_data' in locals() and dashboard_data:
            for row in dashboard_data:
                row["_study_key"] = selected_study
        clustering_trigger = ({"study": selected_study, "timestamp": time.time()}
                              if 'dashboard_data' in locals() and dashboard_data else None)
        return _study_load_result(selected_study, html.Div([
            dcc.Tabs(id="main-tabs", value="dashboard", children=tabs_content)
        ]), dashboard_data if 'dashboard_data' in locals() else None, clustering_trigger, data_mode)

    @app.callback(
        [Output("table-container", "children"), Output("dashboard-data-store", "data"),
         Output("clustering-trigger-store", "data"), Output("data-mode-store", "data")],
        [Input("study-load-result", "data"), Input("selected-study-store", "data")],
    )
    def commit_study_data(result, selected_study):
        """Publish all branch data together, discarding out-of-order background responses."""
        if not selected_study:
            return html.Div([build_welcome_content()]), None, None, None
        if not isinstance(result, dict) or result.get("study") != selected_study:
            return no_update, no_update, no_update, no_update
        return result["table"], result["dashboard"], result["trigger"], result["mode"]
    
    
