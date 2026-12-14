"""Export the same composite layout from patient data or aggregate summaries."""

import json
import sys
from pathlib import Path
import re
from decimal import Decimal

import numpy as np
import pandas as pd
import plotly.io as pio

from callbacks.composite_helpers import (
    compute_male_prop_axis_range,
)
from callbacks.composite_stats_helpers import (
    build_summary_age_stats,
    build_summary_cluster_overlay_data,
    build_patient_cluster_age_stats,
    build_patient_cluster_male_prop_stats,
    build_patient_cluster_prevalence_data,
)
from data.occurrence_metrics import (
    calculate_median_first_occurrence,
    calculate_ordinal_medians,
)
from data.loader import load_parquet_files
from data.processing import patient_feature_rows
from data.occurrences import occurrence_columns, occurrence_number, occurrence_label, OCCURRENCE_MODES, row_identity, apply_occurrence_labels, normalize_occurrence
from data.time_origin import read_time_origin_files, apply_time_origin_labels
from data.comparisons import resolve_comparison, merge_summary_features, annotate_comparison, NAME_PATTERN
from plots.age import calculate_age_stats, create_age_plot
from plots.composite import create_composite_plot, create_composite_plot_from_summary
from plots.composite_layout import assemble_composite
from plots.male_proportion import calculate_male_prop_stats, create_male_prop_plot, summary_male_prop_stats
from plots.prevalence import create_prevalence_plot
from precompute.summarize import PARQUET_ENGINE, deserialize_json_columns
from utils.helpers import create_empty_figure


def _norm_id(value):
    if value is None or (isinstance(value, float) and pd.isna(value)):
        return ""
    text = str(value).strip().replace(".0", "")
    if text.upper().startswith("C") and text[1:].isdigit():
        return text[1:]
    return text


def _cluster_label(value):
    normalized = _norm_id(value)
    return f"C{int(normalized)}" if normalized.isdigit() else str(value)


def _sort_ids(values):
    normalized = [_norm_id(v) for v in values if _norm_id(v)]

    def key(value):
        return (0, int(value)) if str(value).isdigit() else (1, str(value))

    return sorted(set(normalized), key=key)


def _first_existing(df, columns):
    for column in columns:
        if column in df.columns:
            return column
    return None


def _is_true(value):
    if isinstance(value, str):
        return value.strip().lower() in {"true", "1", "yes", "y"}
    return bool(value)


def _normalise_patient_ids(values, source):
    """Use exact string join keys without routing integer IDs through floats."""
    def normalise(value):
        if pd.isna(value):
            return pd.NA
        if isinstance(value, (bool, np.bool_)):
            raise ValueError(f"{source} contains a boolean patient identifier.")
        if isinstance(value, (int, np.integer)):
            return str(value)
        if isinstance(value, (float, np.floating)):
            if not np.isfinite(value) or not value.is_integer() or abs(value) > 2**53:
                raise ValueError(
                    f"{source} contains a patient identifier that cannot be represented "
                    "as an exact integer. Store patient IDs as integers or decimal strings."
                )
            return str(int(value))
        text = str(value).strip()
        if not text:
            return pd.NA
        if re.fullmatch(r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?", text):
            number = Decimal(text)
            if number != number.to_integral_value():
                raise ValueError(f"{source} contains a non-integer patient identifier: {text}")
            return str(int(number))
        return text

    return values.map(normalise).astype("string")


def _normalise_core_data(data_patients, data_initial, data_features, data_person=None):
    patient_tables = [(data_patients, "PERSON_ID", "data_patients"),
                      (data_initial, "SUBJECT_ID", "data_initial")]
    if data_person is not None and "PERSON_ID" in data_person:
        patient_tables.append((data_person, "PERSON_ID", "data_person"))
    for frame, column, source in patient_tables:
        frame[column] = _normalise_patient_ids(frame[column], f"{source}.{column}")
        if frame[column].isna().any():
            raise ValueError(f"{source}.{column} contains missing patient identifiers.")

    for df in [data_patients, data_initial]:
        df["COHORT_DEFINITION_ID"] = (
            df["COHORT_DEFINITION_ID"]
            .astype(str)
            .replace({"2": "target", "1": "control"})
        )

    for df in [data_patients, data_features]:
        if "CONCEPT_ID" in df.columns:
            df["CONCEPT_ID"] = (
                df["CONCEPT_ID"].astype(str).str.replace(r"\.0$", "", regex=True)
            )


def _build_dashboard_data(data_patients, data_initial, data_features, include_ordinals, concept_ids,
                          occurrence="all", occurrence_features=None):
    df_features = data_features.copy()
    if "ABSTRACTION_LEVEL" in df_features:
        df_features = df_features.loc[df_features.ABSTRACTION_LEVEL == -1].copy()
    df_dashboard = patient_feature_rows(data_patients, data_initial, df_features, occurrence,
                                        include_ordinals, occurrence_features)
    df_dashboard = df_dashboard.loc[df_dashboard.TARGET_SUBJECT_COUNT > 0].copy()
    df_dashboard["_concept_id"] = df_dashboard["CONCEPT_ID"].astype(str)
    df_dashboard["_row_id"] = [row_identity(row) for row in df_dashboard.to_dict("records")]
    df_dashboard["_show"] = True

    if concept_ids:
        wanted = {_norm_id(concept_id) for concept_id in concept_ids}
        df_dashboard["_show"] = df_dashboard.apply(
            lambda row: (
                _norm_id(row.get("CONCEPT_ID")) in wanted
                or _norm_id(row.get("ORIGINAL_CONCEPT_ID")) in wanted
            ),
            axis=1,
        )

    dashboard_data = df_dashboard.to_dict("records")
    active_concepts = [row for row in dashboard_data if row.get("_show")]
    if not active_concepts:
        raise RuntimeError("No active concepts to plot after concept_ids filtering.")

    return dashboard_data, active_concepts


def _prepare_assignments(cluster_assignments_csv, cluster_ids, selected_cluster):
    if cluster_assignments_csv is None:
        if cluster_ids or str(selected_cluster).lower() != "all":
            raise ValueError("Cluster selection requires clusterAssignments or a stored summary solution.")
        return pd.DataFrame(columns=["patient_id", "cluster"]), [], {}, "all"
    # CSV inference can round large identifiers when a column also contains blanks.
    assignments = pd.read_csv(cluster_assignments_csv, dtype=str, keep_default_na=False)

    cluster_col = _first_existing(assignments, ["cluster_id", "cluster", "CLUSTER"])
    patient_col = _first_existing(
        assignments, ["subject_id", "patient_id", "PERSON_ID", "SUBJECT_ID"]
    )
    if cluster_col is None or patient_col is None:
        raise RuntimeError("clusterAssignments must contain cluster_id and subject_id columns.")

    assignments["original_cluster_id"] = assignments[cluster_col].apply(_norm_id)
    available_clusters = _sort_ids(assignments["original_cluster_id"].unique().tolist())
    selected_original_ids = _sort_ids(cluster_ids) if cluster_ids else available_clusters

    missing = [cluster for cluster in selected_original_ids if cluster not in available_clusters]
    if missing:
        raise RuntimeError(
            "Requested cluster IDs not found: "
            + ", ".join(missing)
            + ". Available: "
            + ", ".join(available_clusters)
        )

    internal_map = {
        original_id: f"C{i + 1}" for i, original_id in enumerate(selected_original_ids)
    }
    display_map = {
        f"C{i + 1}": _cluster_label(original_id)
        for i, original_id in enumerate(selected_original_ids)
    }

    assignments = assignments[
        assignments["original_cluster_id"].isin(selected_original_ids)
    ].copy()
    assignments["cluster"] = assignments["original_cluster_id"].map(internal_map)
    assignments["patient_id"] = _normalise_patient_ids(
        assignments[patient_col], "clusterAssignments.subject_id"
    )
    if assignments["patient_id"].isna().any():
        raise ValueError("clusterAssignments.subject_id contains missing patient identifiers.")

    patient_assignments = assignments[["patient_id", "cluster"]].copy()
    selected_cluster_internal = "all"

    if selected_cluster is not None and str(selected_cluster).lower() != "all":
        selected_original = _norm_id(selected_cluster)
        if selected_original not in internal_map:
            raise RuntimeError("selected_cluster must be one of cluster_ids.")
        selected_cluster_internal = internal_map[selected_original]

    return patient_assignments, selected_original_ids, display_map, selected_cluster_internal


def _build_cluster_summary_matrix(data_patients, active_concepts, patient_assignments):
    target = data_patients[data_patients["COHORT_DEFINITION_ID"] == "target"].copy()
    target["CONCEPT_ID_NORM"] = (
        target["CONCEPT_ID"].astype(str).str.replace(".0", "", regex=False)
    )
    target_with_cluster = target.merge(
        patient_assignments,
        left_on="PERSON_ID",
        right_on="patient_id",
        how="inner",
    )

    cluster_totals = patient_assignments.groupby("cluster")["patient_id"].nunique().to_dict()
    rows = []

    for concept in active_concepts:
        if _is_true(concept.get("IS_ORDINAL")):
            continue

        concept_id = _norm_id(concept.get("CONCEPT_ID") or concept.get("_concept_id"))
        concept_name = concept.get("CONCEPT_NAME", concept_id)
        concept_rows = target_with_cluster[
            target_with_cluster["CONCEPT_ID_NORM"] == concept_id
        ].copy()

        if "HERITAGE" in concept_rows.columns and concept.get("HERITAGE") is not None:
            concept_rows = concept_rows[
                concept_rows["HERITAGE"].astype(str) == str(concept.get("HERITAGE"))
            ].copy()

        for cluster in sorted(cluster_totals.keys()):
            cluster_rows = concept_rows[concept_rows["cluster"] == cluster].copy()
            total = cluster_totals.get(cluster, 0)
            patients_with_concept = (
                cluster_rows["PERSON_ID"].nunique() if not cluster_rows.empty else 0
            )
            prevalence = patients_with_concept / total if total > 0 else 0.0

            median_days = np.nan
            count_category = "1"
            if not cluster_rows.empty:
                patient_times = []
                patient_counts = []
                for _, row in cluster_rows.iterrows():
                    times = row.get("TIME_TO_EVENT")
                    if isinstance(times, np.ndarray):
                        values = [float(x) for x in times.tolist() if pd.notna(x)]
                    elif isinstance(times, (list, tuple)):
                        values = [float(x) for x in times if pd.notna(x)]
                    elif pd.notna(times):
                        values = [float(times)]
                    else:
                        values = []

                    if values:
                        patient_times.append(min(values))
                        patient_counts.append(len(set(values)))

                if patient_times:
                    median_days = float(np.median(patient_times))
                if patient_counts:
                    median_count = float(np.median(patient_counts))
                    if median_count <= 1:
                        count_category = "1"
                    elif median_count <= 2:
                        count_category = "2"
                    else:
                        count_category = "3+"

            rows.append(
                {
                    "concept_id": concept_id,
                    "CONCEPT_ID": concept_id,
                    "concept_name": concept_name,
                    "CONCEPT_NAME": concept_name,
                    "cluster": cluster,
                    "prevalence": prevalence,
                    "count_category": count_category,
                    "median_days": median_days,
                    "total_cluster_patients": total,
                }
            )

    return pd.DataFrame(rows), cluster_totals


def _overall_age_and_male(data_initial, data_person):
    target_initial = data_initial[data_initial["COHORT_DEFINITION_ID"] == "target"].copy()
    initial_map = target_initial.set_index("SUBJECT_ID")["COHORT_START_DATE"].to_dict()
    person_birth = (
        data_person.set_index("PERSON_ID")["YEAR_OF_BIRTH"].to_dict()
        if "PERSON_ID" in data_person.columns and "YEAR_OF_BIRTH" in data_person.columns
        else {}
    )
    person_gender = (
        data_person.set_index("PERSON_ID")["GENDER_CONCEPT_ID"].to_dict()
        if "PERSON_ID" in data_person.columns and "GENDER_CONCEPT_ID" in data_person.columns
        else {}
    )

    ages = []
    male_values = []
    for person_id in target_initial["SUBJECT_ID"].unique():
        birth_year = person_birth.get(person_id)
        cohort_start = initial_map.get(person_id)
        if birth_year is not None and not pd.isna(birth_year) and cohort_start is not None:
            try:
                age = pd.to_datetime(cohort_start).year - int(birth_year)
                if 0 <= age <= 150:
                    ages.append(age)
            except (TypeError, ValueError):
                pass

        gender = person_gender.get(person_id)
        if gender is not None and not pd.isna(gender):
            male_values.append(1 if gender == 8507 else 0)

    mean_age = float(np.mean(ages)) if ages else None
    mean_male = float(np.mean(male_values)) if male_values else None
    return mean_age, mean_male


def _read_summary_table(study_path, name):
    path = study_path / f"{name}.parquet"
    if not path.exists():
        return pd.DataFrame()
    return deserialize_json_columns(
        pd.read_parquet(path, engine=PARQUET_ENGINE), ["time_kde_x", "time_kde_y"]
    )


def _summary_inputs(study_path, config):
    payload = load_parquet_files(study_path, occurrence=config["_comparison_identity"].get("occurrence_mode", "all"))
    concepts = payload["concept_summaries"]
    concepts.attrs["occurrence_mode"] = config["_comparison_identity"].get("occurrence_mode", "all")
    ordinals = (payload.get("ordinal_summaries", pd.DataFrame())
                if config.get("include_ordinals", False) and config.get("timing", "all") == "all"
                else pd.DataFrame())
    dashboard = occurrence_columns(concepts, config["_comparison_identity"].get("occurrence_mode", "all"))
    if not ordinals.empty:
        dashboard = pd.concat([dashboard, ordinals], ignore_index=True)
    dashboard["_concept_id"] = dashboard["CONCEPT_ID"].astype(str)
    dashboard_data = dashboard.to_dict("records")
    requested_ids = config.get("concept_ids")
    wanted = {_norm_id(x) for x in requested_ids} if requested_ids else None
    active = [row for row in dashboard_data if wanted is None or
              _norm_id(row["CONCEPT_ID"]) in wanted or
              _norm_id(row.get("ORIGINAL_CONCEPT_ID")) in wanted]
    if not active:
        raise ValueError("No active concepts to plot after concept_ids filtering.")
    metadata_path = study_path / "metadata.json"
    metadata = json.loads(metadata_path.read_text()) if metadata_path.exists() else {}
    if not isinstance(metadata, dict):
        raise ValueError("metadata.json must contain a JSON object.")
    available = sorted(int(m.group(1)) for path in study_path.glob("clustering_k*_summary.parquet")
                       if (m := re.fullmatch(r"clustering_k(\d+)_summary\.parquet", path.name)))
    chosen_k = config.get("cluster_k")
    need_clusters = (config.get("show_cluster_breakdown", True) or
                     str(config.get("selected_cluster", "all")).lower() != "all" or
                     bool(config.get("cluster_ids")))
    if chosen_k is not None and int(chosen_k) not in available:
        raise ValueError(f"clusterK={chosen_k} is unavailable. Available solutions: {available}.")
    if chosen_k is None and available and need_clusters:
        # Use the available solution with the best finite silhouette score.
        # Legacy summaries without scores use the smallest stored k.
        def score(k):
            info = metadata.get("clustering", {}).get(str(k), {})
            value = info.get("silhouette_score")
            return float(value) if value is not None and np.isfinite(float(value)) else -np.inf
        chosen_k = max(available, key=score)
    matrix = (payload.get(f"clustering_k{int(chosen_k)}_summary", pd.DataFrame())
              if chosen_k is not None else pd.DataFrame())
    selected_ids, display_map, selected_cluster = [], {}, "all"
    totals = {}
    if not matrix.empty:
        matrix = matrix.copy()
        matrix["original_cluster_id"] = matrix["cluster"].map(_norm_id)
        available_ids = _sort_ids(matrix["original_cluster_id"])
        selected_ids = _sort_ids(config.get("cluster_ids") or available_ids)
        if set(selected_ids) - set(available_ids):
            raise ValueError(f"Requested cluster IDs are unavailable. Available: {available_ids}.")
        internal_map = {value: f"C{i + 1}" for i, value in enumerate(selected_ids)}
        display_map = {value: _cluster_label(key) for key, value in internal_map.items()}
        matrix = matrix[matrix["original_cluster_id"].isin(selected_ids)].copy()
        matrix["cluster"] = matrix["original_cluster_id"].map(internal_map)
        if "total_cluster_patients" in matrix:
            totals = matrix.groupby("cluster")["total_cluster_patients"].first().to_dict()
        requested = config.get("selected_cluster", "all")
        if str(requested).lower() != "all":
            if _norm_id(requested) not in internal_map:
                raise ValueError("selectedCluster must be one of clusterIds.")
            selected_cluster = internal_map[_norm_id(requested)]
    elif str(config.get("selected_cluster", "all")).lower() != "all" or config.get("cluster_ids"):
        raise ValueError("This summary has no stored clustering solution.")
    return (concepts, ordinals, dashboard_data, active, metadata, matrix, totals,
            selected_ids, display_map, selected_cluster, chosen_k)


def _summary_male_stats(concepts, ordinals):
    return summary_male_prop_stats(concepts, ordinals)


def _flat_comparison_identity(study_path, config, identity):
    """Recover labels after R stages an already selected branch in a plain folder."""
    if identity.get("comparison") is not None:
        return identity
    metadata = {}
    metadata_path = study_path / "metadata.json"
    if metadata_path.exists():
        try:
            value = json.loads(metadata_path.read_text())
            metadata = value if isinstance(value, dict) else {}
        except (OSError, ValueError):
            pass
    name = config.get("comparison_name") or metadata.get("comparison_name")
    if name is None:
        return identity
    if not isinstance(name, str) or not NAME_PATTERN.fullmatch(name):
        raise ValueError("Invalid comparison_name in selected study metadata.")
    revision = config.get("comparison_revision")
    if revision is None:
        revision = metadata.get("comparison_revision")
    if revision is not None and (isinstance(revision, bool) or not isinstance(revision, (str, int))):
        raise ValueError("Invalid comparison_revision in selected study metadata.")
    study = config.get("study_name") or metadata.get("study_name") or identity["study"]
    if not isinstance(study, str) or not study.strip():
        raise ValueError("Invalid study_name in selected study metadata.")
    return {**identity, "comparison": name, "revision": revision, "study": study}


def export_viewer_composite(config):
    config = dict(config)
    study_path, identity = resolve_comparison(config["study_path"], config.get("comparison"), config.get("occurrence"))
    identity = _flat_comparison_identity(study_path, config, identity)
    config["study_path"] = str(study_path)
    config["_comparison_identity"] = identity
    config["_time_origin_days"], config["_time_origin_recorded"] = read_time_origin_files(study_path, config)
    if identity.get("occurrence_mode", "all") != "all":
        config["timing"] = "first" if identity.get("occurrence_mode") == "first" else "all"
        config["include_ordinals"] = False
    timing = config.get("timing", "all")
    if timing not in {"all", "first"}:
        raise ValueError("timing must be 'all' or 'first'.")
    feature_file = study_path / ("data_features_summary.parquet"
                                 if (study_path / "concept_summaries.parquet").exists() else "data_features.parquet")
    if not feature_file.exists() and (study_path / "concept_summaries.parquet").exists():
        feature_file = study_path / "concept_summaries.parquet"
    features_for_empty = pd.read_parquet(feature_file) if feature_file.exists() else pd.DataFrame()
    no_retained = features_for_empty.empty
    zero_occurrence = ((study_path / "concept_summaries.parquet").exists() and identity.get("occurrence_mode", "all") != "all" and not no_retained
                       and "TARGET_SUBJECT_COUNT" in features_for_empty
                       and pd.to_numeric(features_for_empty.TARGET_SUBJECT_COUNT, errors="coerce").eq(0).all())
    if no_retained or zero_occurrence:
        message = "No supported target occurrences for this selection." if zero_occurrence else "No retained concepts in this comparison."
        if Path(config["output_path"]).suffix.lower() == ".png":
            raise ValueError(message)
        figure = create_empty_figure(message)
        figure.update_layout(height=400, meta={"columns": [], "timing": timing})
        return _write_composite(figure, config, [], [], "all", False, {})
    if (study_path / "concept_summaries.parquet").exists():
        return _export_summary_composite(study_path, config)
    if config.get("cluster_k") is not None:
        raise ValueError("clusterK selects a stored summary solution. Use clusterAssignments with patient data.")

    payload = load_parquet_files(study_path, occurrence=identity["occurrence_mode"])
    data_patients, data_initial, data_features = (payload[key] for key in ("data_patients", "data_initial", "data_features"))
    if identity.get("occurrence_mode", "all") != "all" and not data_features.empty and data_features.TARGET_SUBJECT_COUNT.eq(0).all():
        message = "No supported target occurrences for this selection."
        if Path(config["output_path"]).suffix.lower() == ".png":
            raise ValueError(message)
        return _write_composite(create_empty_figure(message), config, [], [], "all", False, {})
    data_person = payload.get("data_person", pd.DataFrame())
    mapping_data = payload.get("complementaryMappingTable", pd.DataFrame())

    data_patients = deserialize_json_columns(data_patients, ["TIME_TO_EVENT"])
    _normalise_core_data(data_patients, data_initial, data_features, data_person)

    dashboard_data, active_concepts = _build_dashboard_data(
        data_patients,
        data_initial,
        data_features,
        bool(config.get("include_ordinals", False)) and timing == "all",
        config.get("concept_ids"),
        identity["occurrence_mode"], payload.get("_occurrence_features"),
    )

    (
        patient_assignments,
        selected_original_ids,
        display_map,
        selected_cluster_internal,
    ) = _prepare_assignments(
        config.get("cluster_assignments_csv"),
        config.get("cluster_ids"),
        config.get("selected_cluster", "all"),
    )

    if patient_assignments.empty:
        summary_matrix, cluster_totals = pd.DataFrame(), {}
    else:
        summary_matrix, cluster_totals = _build_cluster_summary_matrix(
            data_patients, active_concepts, patient_assignments
        )
    clustering_results = {
        "summary_matrix": summary_matrix.to_dict("records"),
        "patient_assignments": patient_assignments.to_dict("records"),
        "cluster_counts": cluster_totals,
        "optimal_cluster_count": len(selected_original_ids),
    }

    cluster_patient_ids = None
    show_cluster_overlay = False
    if selected_cluster_internal != "all":
        raw_ids = patient_assignments.loc[
            patient_assignments["cluster"] == selected_cluster_internal, "patient_id"
        ].tolist()
        cluster_patient_ids = set(raw_ids)
        show_cluster_overlay = bool(
            config.get("show_cluster_overlay", True) and len(cluster_patient_ids) > 0
        )

    fig_composite, y_labels_order, heritage_groups_order = create_composite_plot(
        active_concepts,
        data_patients,
        dashboard_data,
        cluster_patient_ids=cluster_patient_ids,
        show_all_background=show_cluster_overlay,
        mapping_data=mapping_data,
        timing=timing,
    )
    if len(fig_composite.data) == 0:
        raise RuntimeError("Viewer composite plot produced no traces.")

    show_age = bool(config.get("show_age", False))
    show_male = bool(config.get("show_male", False))
    show_cluster_breakdown = bool(config.get("show_cluster_breakdown", True))

    cluster_prevalence_data = None
    if show_cluster_overlay:
        cluster_prevalence_data = build_patient_cluster_prevalence_data(
            clustering_results=clustering_results,
            data_patients=data_patients,
            dashboard_data=dashboard_data,
            active_concepts=active_concepts,
            selected_cluster=selected_cluster_internal,
        )

    fig_prevalence = create_prevalence_plot(
        active_concepts,
        dashboard_data,
        y_labels_order,
        heritage_groups_order,
        cluster_prevalence_data=cluster_prevalence_data,
        show_all_background=show_cluster_overlay,
    )

    overall_avg_age, overall_avg_male_prop = _overall_age_and_male(
        data_initial, data_person
    )

    fig_age = None
    age_x_min, age_x_max = None, None
    if show_age:
        age_stats = calculate_age_stats(
            active_concepts,
            data_patients,
            data_initial,
            data_person,
            heritage_groups_order,
        )
        cluster_age_stats = {}
        if show_cluster_overlay and cluster_patient_ids:
            cluster_age_stats = build_patient_cluster_age_stats(
                heritage_groups_order=heritage_groups_order,
                data_patients=data_patients,
                data_initial=data_initial,
                data_person=data_person,
                cluster_patient_ids=cluster_patient_ids,
            )

        fig_age = create_age_plot(
            heritage_groups_order,
            age_stats,
            overall_avg_age,
            cluster_age_stats=cluster_age_stats if cluster_age_stats else None,
            show_cluster_overlay=show_cluster_overlay,
            show_error_bars=True,
        )
        age_x_min, age_x_max = fig_age.layout.xaxis.range or (None, None)

    fig_male_prop = None
    male_prop_x_min, male_prop_x_max = 0.0, 1.0
    if show_male:
        male_prop_stats = calculate_male_prop_stats(
            active_concepts,
            data_patients,
            data_initial,
            data_person,
            heritage_groups_order,
        )
        if male_prop_stats:
            male_prop_x_min, male_prop_x_max = compute_male_prop_axis_range(
                [x["mean_male_prop"] for x in male_prop_stats.values()],
                [x["ci_low"] for x in male_prop_stats.values()],
                [x["ci_high"] for x in male_prop_stats.values()],
            )

        cluster_male_prop_stats = {}
        if show_cluster_overlay and cluster_patient_ids:
            cluster_male_prop_stats = build_patient_cluster_male_prop_stats(
                heritage_groups_order=heritage_groups_order,
                data_patients=data_patients,
                data_person=data_person,
                cluster_patient_ids=cluster_patient_ids,
            )

        fig_male_prop, male_prop_x_min, male_prop_x_max, _ = create_male_prop_plot(
            heritage_groups_order,
            male_prop_stats,
            overall_avg_male_prop,
            cluster_male_prop_stats=cluster_male_prop_stats
            if cluster_male_prop_stats
            else None,
            show_cluster_overlay=show_cluster_overlay,
            show_error_bars=True,
        )

    time_range = fig_composite.layout.xaxis.range

    fig_combined = assemble_composite(
        fig_composite, fig_prevalence, heritage_groups_order,
        dashboard_data=dashboard_data, data_patients=data_patients,
        clustering_results=clustering_results, show_clusters=show_cluster_breakdown,
        display_map=display_map, age=fig_age, male=fig_male_prop,
        time_range=time_range, age_range=[age_x_min, age_x_max],
        male_range=[male_prop_x_min, male_prop_x_max],
        overall_age=overall_avg_age, overall_male=overall_avg_male_prop,
        show_cluster_overlay=show_cluster_overlay, timing=timing,
    )
    return _write_composite(fig_combined, config, active_concepts,
                            selected_original_ids, selected_cluster_internal,
                            bool(show_cluster_breakdown and selected_original_ids and not summary_matrix.empty), display_map)


def _export_summary_composite(study_path, config):
    if config.get("cluster_assignments_csv") is not None:
        raise ValueError("Summary plots use stored cluster summaries, not clusterAssignments.")
    (concepts, ordinals, dashboard, active, metadata, matrix, totals,
     cluster_ids, display_map, selected, chosen_k) = _summary_inputs(study_path, config)
    timing = config.get("timing", "all")
    timing_table = concepts
    if timing == "first":
        timing_table = occurrence_columns(_read_summary_table(study_path, "first_occurrence_summaries"),
                                          config["_comparison_identity"].get("occurrence_mode", "all"))
        if config["_comparison_identity"].get("occurrence_mode") == "first":
            timing_table.attrs["occurrence_mode"] = "first"
        if timing_table.empty:
            raise ValueError("First-occurrence timing is unavailable. Re-export the study to obtain first_occurrence_summaries.parquet.")
    overlay = selected != "all" and config.get("show_cluster_overlay", True)
    fig_timing, labels, groups = create_composite_plot_from_summary(
        active, timing_table, dashboard, ordinal_summaries=ordinals,
        mapping_data=_read_summary_table(study_path, "complementaryMappingTable"),
        selected_cluster=selected if overlay else None,
        clustering_summary_matrix=matrix, timing=timing,
    )
    if not groups:
        raise ValueError("No supported timing summaries for the selected concepts.")
    cluster_prev, cluster_age, cluster_male = build_summary_cluster_overlay_data(
        clustering_summary_matrix=matrix, selected_cluster=selected if overlay else None,
        concept_summaries=concepts, ordinal_summaries=ordinals,
    )
    prevalence = create_prevalence_plot(
        active, dashboard, labels, groups, cluster_prevalence_data=cluster_prev,
        show_all_background=overlay,
    )
    demographics = metadata.get("demographics", {})
    overall_age = demographics.get("age_mean")
    overall_male = demographics.get("male_proportion")
    age, male, age_range, male_range = None, None, None, None
    if config.get("show_age", False):
        age = create_age_plot(
            groups, build_summary_age_stats(active, concepts, ordinals), overall_age,
            cluster_age_stats=cluster_age, show_cluster_overlay=overlay,
            show_error_bars=False,
        )
        age_range = age.layout.xaxis.range
    if config.get("show_male", False):
        male, low, high, _ = create_male_prop_plot(
            groups, _summary_male_stats(concepts, ordinals), overall_male,
            cluster_male_prop_stats=cluster_male, show_cluster_overlay=overlay,
            show_error_bars=True,
        )
        male_range = [low, high]
    clustering = {"summary_matrix": matrix.to_dict("records"), "cluster_counts": totals,
                  "optimal_cluster_count": len(cluster_ids)}
    show_clusters = config.get("show_cluster_breakdown", True)
    figure = assemble_composite(
        fig_timing, prevalence, groups, dashboard_data=dashboard,
        data_patients=pd.DataFrame(), clustering_results=clustering,
        show_clusters=show_clusters, display_map=display_map, age=age, male=male,
        time_range=fig_timing.layout.xaxis.range,
        age_range=age_range, male_range=male_range,
        overall_age=overall_age, overall_male=overall_male,
        show_cluster_overlay=overlay, timing=timing,
    )
    result = _write_composite(figure, config, active, cluster_ids, selected,
                              bool(show_clusters and cluster_ids and not matrix.empty), display_map)
    result["cluster_k"] = chosen_k
    return result


def _write_composite(figure, config, active_concepts, cluster_ids, selected_cluster, show_clusters, display_map):
    identity = config.get("_comparison_identity", {})
    if not figure.layout.height:
        figure.update_layout(height=400)
    apply_occurrence_labels(figure, identity.get("occurrence_mode", "all"))
    apply_time_origin_labels(figure, config.get("_time_origin_days", 0),
                             recorded=config.get("_time_origin_recorded", False))
    annotate_comparison(figure, identity)
    for trace in figure.data:
        if trace.name and trace.name.startswith("Cluster "):
            internal = trace.name[len("Cluster "):]
            if internal in display_map:
                trace.name = f"Cluster {display_map[internal]}"
    selected_cluster = display_map.get(selected_cluster, selected_cluster)
    output_path = Path(config["output_path"])
    if output_path.suffix.lower() not in {".png", ".html"}:
        raise ValueError("outputPath must end in .png or .html.")
    if output_path.suffix.lower() == ".html":
        pio.write_html(figure, file=str(output_path), include_plotlyjs=True,
                       full_html=True, auto_open=False)
    else:
        try:
            pio.write_image(
                figure, str(output_path),
                width=max(int(config.get("width", 1800)), int(figure.layout.width or 0)),
                height=int(figure.layout.height), scale=float(config.get("scale", 2)),
            )
        except Exception as exc:
            raise RuntimeError(
                "PNG export failed. Install compatible Python packages with "
                "installPythonDeps() (Plotly >= 6.1.1 and Kaleido >= 1.0.0), "
                "and ensure Chrome or Chromium is installed. Set BROWSER_PATH "
                "to its executable if it is not detected, or use an .html output. "
                f"Original error: {exc}"
            ) from exc
    return {
        "output_path": str(output_path), "active_concepts": len(active_concepts),
        "clusters": [_cluster_label(cluster) for cluster in cluster_ids],
        "selected_cluster": selected_cluster, "timing": (identity["occurrence_mode"] if occurrence_number(identity.get("occurrence_mode")) not in (None, 1) else config.get("timing", "all")),
        "shown_columns": figure.layout.meta.get("columns", []),
        "show_cluster_breakdown": show_clusters, "height": int(figure.layout.height),
        "study": identity.get("study"), "comparison": identity.get("comparison"),
        "comparison_revision": identity.get("revision"),
        "occurrence": identity.get("occurrence_mode", "all"),
        "OCCURRENCE": occurrence_number(identity.get("occurrence_mode")),
        "time_origin_days": config.get("_time_origin_days", 0),
    }


def main():
    import argparse
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("config")
    parser.add_argument("--occurrence", type=normalize_occurrence, choices=OCCURRENCE_MODES)
    args = parser.parse_args()
    with open(args.config, "r") as config_file:
        config = json.load(config_file)
    if args.occurrence is not None:
        config["occurrence"] = args.occurrence
    result = export_viewer_composite(config)
    print("__RESULT_START__")
    print(json.dumps(result, default=str))
    print("__RESULT_END__")


if __name__ == "__main__":
    main()
