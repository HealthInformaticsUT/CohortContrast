"""
Clustering visualization plots.
"""

from typing import Dict, List, Optional, Tuple, Set
import textwrap
import numpy as np
import pandas as pd
import plotly.graph_objects as go
from plotly.subplots import make_subplots
import plotly.express as px
from dash import html, dcc

from config.constants import (
    HERITAGE_ORDER,
    HERITAGE_COLORS,
    CLUSTER_COLORS,
    PIXELS_PER_CONCEPT,
    MIN_PLOT_AREA,
    TOP_MARGIN,
    BOTTOM_MARGIN,
    SMALL_GAP,
)
from utils.helpers import (
    normalize_concept_id as _normalize_concept_id,
    get_unique_occurrences,
    normalize_concept_name,
)


def _deduplicate_axis_labels(
    labels: List[str],
    concept_ids: List[str],
    concept_info: Dict[str, Dict],
) -> List[str]:
    """
    Keep labels readable while ensuring they are unique for Plotly heatmap axes.
    """
    counts: Dict[str, int] = {}
    for label in labels:
        counts[label] = counts.get(label, 0) + 1

    deduplicated: List[str] = []
    used: Set[str] = set()
    for label, cid in zip(labels, concept_ids):
        candidate = label
        if counts.get(label, 0) > 1 or candidate in used:
            heritage = concept_info.get(cid, {}).get("heritage")
            candidate = f"{label} [{heritage}]" if heritage else f"{label} [{cid}]"
            if candidate in used:
                candidate = f"{label} [{cid}]"
            if candidate in used:
                suffix = 2
                next_candidate = f"{candidate} #{suffix}"
                while next_candidate in used:
                    suffix += 1
                    next_candidate = f"{candidate} #{suffix}"
                candidate = next_candidate

        used.add(candidate)
        deduplicated.append(candidate)

    return deduplicated


def create_clustering_heatmap(
    clustering_results: Dict,
    heritage_groups_order: Dict[str, List[Dict]],
    y_labels_order: List[str]
) -> go.Figure:
    """
    Create a heatmap visualization of clustering results, structured like other plots.
    
    Args:
        clustering_results: Dictionary with summary_matrix, patient_assignments, etc.
        heritage_groups_order: Dictionary mapping heritage to list of items in display order
        y_labels_order: List of concept names in master plot order
        
    Returns:
        Plotly figure with heatmap structured by heritage groups
    """
    # Convert from store format (list of dicts) back to DataFrame if needed
    summary_matrix_data = clustering_results.get('summary_matrix', [])
    patient_assignments_data = clustering_results.get('patient_assignments', [])
    
    if isinstance(summary_matrix_data, list):
        summary_matrix = pd.DataFrame(summary_matrix_data) if summary_matrix_data else pd.DataFrame()
    else:
        summary_matrix = summary_matrix_data if isinstance(summary_matrix_data, pd.DataFrame) else pd.DataFrame()
    
    if isinstance(patient_assignments_data, list):
        patient_assignments = pd.DataFrame(patient_assignments_data) if patient_assignments_data else pd.DataFrame()
    else:
        patient_assignments = patient_assignments_data if isinstance(patient_assignments_data, pd.DataFrame) else pd.DataFrame()
    
    if summary_matrix.empty:
        # Return empty figure with same structure as other plots
        heritages_with_data = [h for h in HERITAGE_ORDER if h in heritage_groups_order]
        num_rows = len(heritages_with_data)
        row_heights = [len(heritage_groups_order[h]) * 30 for h in heritages_with_data]
        
        fig = make_subplots(
            rows=num_rows,
            cols=1,
            row_heights=row_heights,
            shared_xaxes=True,
            shared_yaxes=False,
            vertical_spacing=0.002,
            subplot_titles=([None] * num_rows)
        )
        fig.update_layout(
            height=max(200, sum(row_heights) + 50),
            showlegend=False,
            plot_bgcolor="white",
            paper_bgcolor="white",
            margin=dict(l=50, r=50, t=25, b=25)
        )
        return fig
    
    # Get cluster counts - first try pre-computed (for summary mode), then from patient_assignments
    cluster_counts = clustering_results.get('cluster_counts', {})
    if not cluster_counts and not patient_assignments.empty and 'cluster' in patient_assignments.columns:
        cluster_counts = patient_assignments['cluster'].value_counts().to_dict()
    all_clusters = sorted(summary_matrix['cluster'].unique())
    
    # Get heritages in order
    heritages_with_data = [h for h in HERITAGE_ORDER if h in heritage_groups_order]
    
    # Calculate plot height
    total_concepts = sum(len(items) for items in heritage_groups_order.values())
    PIXELS_PER_CONCEPT = 30
    MIN_PLOT_AREA = 200
    TOP_MARGIN = 25
    BOTTOM_MARGIN = 25
    SMALL_GAP = 60
    
    num_heritages = len(heritages_with_data)
    heritage_gaps = SMALL_GAP * 3 * max(0, num_heritages - 1)
    
    total_plot_area = max(MIN_PLOT_AREA, total_concepts * PIXELS_PER_CONCEPT) + heritage_gaps
    plot_height = TOP_MARGIN + total_plot_area + BOTTOM_MARGIN
    
    # Create subplots for each heritage
    num_rows = len(heritages_with_data)
    row_heights = [len(heritage_groups_order[h]) * 30 for h in heritages_with_data]
    
    fig = make_subplots(
        rows=num_rows,
        cols=1,
        row_heights=row_heights,
        shared_xaxes=True,
        shared_yaxes=False,
        vertical_spacing=0.002,
        subplot_titles=([None] * num_rows)
    )
    
    # Create mapping from concept name to cluster data
    # Use normalized names for matching
    concept_cluster_map = {}
    for _, row in summary_matrix.iterrows():
        concept_name = normalize_concept_name(row['concept_name'])
        cluster = row['cluster']
        key = (concept_name, cluster)
        concept_cluster_map[key] = {
            'prevalence': row['prevalence'],
            'count_category': row['count_category'],
            'median_days': row['median_days']
        }
    
    # Plot data for each heritage
    for row_idx, heritage in enumerate(heritages_with_data, start=1):
        items = heritage_groups_order[heritage]
        
        for y_idx, item in enumerate(items):
            concept_name_raw = item.get("concept_name", "Unknown")
            concept_name = normalize_concept_name(concept_name_raw)
            is_ordinal = item.get("is_ordinal", False)
            
            # For each cluster, add a rectangle
            for cluster_idx, cluster in enumerate(all_clusters):
                key = (concept_name, cluster)
                cluster_data = concept_cluster_map.get(key, {})
                
                # Try alternative matching if not found (for ordinals with different naming)
                if not cluster_data and is_ordinal:
                    # Try matching without ordinal suffix
                    base_name = concept_name_raw.split('(')[0].strip() if '(' in concept_name_raw else concept_name
                    for cluster_key, data in concept_cluster_map.items():
                        if cluster_key[1] == cluster:
                            cluster_concept_name = cluster_key[0]
                            # Check if base names match
                            if normalize_concept_name(base_name) == normalize_concept_name(cluster_concept_name.split('(')[0].strip() if '(' in cluster_concept_name else cluster_concept_name):
                                cluster_data = data
                                break
                
                prevalence = cluster_data.get('prevalence', 0.0)
                count_category = cluster_data.get('count_category', '1')
                median_days = cluster_data.get('median_days', np.nan)
                
                # Color based on prevalence (light gray to dark blue)
                # Use Viridis-like color scale: light gray (low) to dark blue (high)
                if prevalence == 0:
                    color = 'rgb(240, 240, 240)'  # Light gray
                else:
                    # Interpolate from light gray to dark blue
                    # Use a blue gradient: rgb(30, 136, 171) at 100%
                    intensity = prevalence
                    color_r = int(240 - (240 - 30) * intensity)
                    color_g = int(240 - (240 - 136) * intensity)
                    color_b = int(240 - (240 - 171) * intensity)
                    color = f'rgb({color_r}, {color_g}, {color_b})'
                
                # Add heatmap cell as large square marker (background)
                fig.add_trace(go.Scatter(
                    x=[cluster_idx],
                    y=[y_idx],
                    mode='markers',
                    marker=dict(
                        size=60,  # Large square for heatmap cell
                        color=color,
                        symbol='square',
                        line=dict(width=1, color='white')
                    ),
                    showlegend=False,
                    hovertext=f"Concept: {concept_name}<br>Cluster: {cluster}<br>Prevalence: {prevalence:.2%}<br>Count: {count_category}<br>Median days: {median_days:.0f}" if not pd.isna(median_days) else f"Concept: {concept_name}<br>Cluster: {cluster}<br>Prevalence: {prevalence:.2%}<br>Count: {count_category}",
                    hoverinfo='text',
                    row=row_idx,
                    col=1
                ))
                
                # Add count category marker in center (on top of background)
                if count_category == "1":
                    marker_color = "green"
                    marker_symbol = "circle"
                elif count_category == "2":
                    marker_color = "yellow"
                    marker_symbol = "circle"
                else:  # "3+"
                    marker_color = "red"
                    marker_symbol = "circle"
                
                if is_ordinal:
                    marker_symbol = "triangle-up"
                
                fig.add_trace(go.Scatter(
                    x=[cluster_idx],
                    y=[y_idx],
                    mode='markers',
                    marker=dict(
                        size=8,
                        color=marker_color,
                        symbol=marker_symbol,
                        line=dict(width=1, color='black')
                    ),
                    showlegend=False,
                    hovertext=f"Concept: {concept_name}<br>Cluster: {cluster}<br>Prevalence: {prevalence:.2%}<br>Count: {count_category}<br>Median days: {median_days:.0f}" if not pd.isna(median_days) else f"Concept: {concept_name}<br>Cluster: {cluster}<br>Prevalence: {prevalence:.2%}<br>Count: {count_category}",
                    hoverinfo='text',
                    row=row_idx,
                    col=1
                ))
                
                # Add prevalence text on left
                fig.add_annotation(
                    x=cluster_idx - 0.35,
                    y=y_idx,
                    text=f"<b>{prevalence:.0%}</b>",
                    showarrow=False,
                    font=dict(size=9, color='black'),
                    xanchor='left',
                    yanchor='middle',
                    row=row_idx,
                    col=1
                )
                
                # Add median days on right if available
                if not pd.isna(median_days):
                    fig.add_annotation(
                        x=cluster_idx + 0.35,
                        y=y_idx,
                        text=f"{median_days:.0f}d",
                        showarrow=False,
                        font=dict(size=8, color='gray'),
                        xanchor='right',
                        yanchor='middle',
                        row=row_idx,
                        col=1
                    )
    
    # Update layout
    fig.update_layout(
        title="",
        height=plot_height,
        showlegend=False,
        plot_bgcolor="white",
        paper_bgcolor="white",
        margin=dict(l=50, r=50, t=25, b=25),
        dragmode=False,
        hovermode=False
    )
    
    # Update x-axes (shared, show clusters)
    cluster_labels = [f"{c}<br>(n={cluster_counts.get(c, 0)})" for c in all_clusters]
    for row_idx in range(1, num_rows + 1):
        fig.update_xaxes(
            tickmode='array',
            tickvals=list(range(len(all_clusters))),
            ticktext=cluster_labels if row_idx == num_rows else [""] * len(all_clusters),
            title_text="Cluster" if row_idx == num_rows else "",
            fixedrange=True,
            row=row_idx,
            col=1
        )
    
    # Update y-axes (no labels, same range as composite plot)
    for row_idx, heritage in enumerate(heritages_with_data, start=1):
        num_concepts = len(heritage_groups_order[heritage])
        fig.update_yaxes(
            tickmode='array',
            tickvals=list(range(num_concepts)),
            ticktext=[""] * num_concepts,  # No labels to match other columns
            range=[num_concepts - 0.5, -0.5],  # Reversed to match composite plot
            showticklabels=False,
            showgrid=False,
            fixedrange=True,
            row=row_idx,
            col=1
        )
    
    return fig


def create_cluster_prevalence_plots(
    clustering_results: Dict,
    dashboard_data: List[Dict],
    data_patients: pd.DataFrame,
    heritage_groups_order: Dict[str, List[Dict]],
    y_labels_order: List[str]
) -> go.Figure:
    """
    Create prevalence/enrichment plots for each cluster, similar to the composite plot.
    
    Args:
        clustering_results: Dictionary with summary_matrix, patient_assignments, optimal_cluster_count
        dashboard_data: Full dashboard data to get concept info
        data_patients: Patient data to calculate control prevalence
        heritage_groups_order: Dictionary mapping heritage to list of items in display order
        y_labels_order: List of concept names in master plot order
        
    Returns:
        Plotly figure with subplots (one per cluster) showing prevalence/enrichment
    """
    if not clustering_results:
        fig = go.Figure()
        fig.add_annotation(
            text="No clustering results available. Run clustering first.",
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
    
    # Convert from store format (list of dicts) back to DataFrame if needed
    summary_matrix_data = clustering_results.get('summary_matrix', [])
    patient_assignments_data = clustering_results.get('patient_assignments', [])
    optimal_k = clustering_results.get('optimal_cluster_count', 2)
    is_summary_mode = clustering_results.get('_mode') == 'summary'
    
    if isinstance(summary_matrix_data, list):
        summary_matrix = pd.DataFrame(summary_matrix_data) if summary_matrix_data else pd.DataFrame()
    else:
        summary_matrix = summary_matrix_data if isinstance(summary_matrix_data, pd.DataFrame) else pd.DataFrame()
    
    # Get cluster counts - first try pre-computed (for summary mode), then from patient_assignments
    cluster_counts = clustering_results.get('cluster_counts', {})
    
    if isinstance(patient_assignments_data, list):
        patient_assignments_df = pd.DataFrame(patient_assignments_data) if patient_assignments_data else pd.DataFrame()
    else:
        patient_assignments_df = patient_assignments_data if isinstance(patient_assignments_data, pd.DataFrame) else pd.DataFrame()
    
    # If cluster_counts not pre-computed, calculate from patient_assignments
    if not cluster_counts and not patient_assignments_df.empty and 'cluster' in patient_assignments_df.columns:
        cluster_counts = patient_assignments_df['cluster'].value_counts().to_dict()
    
    if summary_matrix.empty:
        fig = go.Figure()
        fig.add_annotation(
            text="No clustering data available.",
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
    
    # Build concept map
    concept_map = {}
    for row in dashboard_data:
        concept_id = row.get("_concept_id") or row.get("CONCEPT_ID")
        if concept_id is not None:
            concept_id_normalized = _normalize_concept_id(concept_id)
            concept_map[concept_id_normalized] = row
            concept_map[str(concept_id)] = row
    
    # Extend summary matrix with ordinals from active concepts
    # Skip this for summary mode - ordinals are pre-computed in the summary_matrix
    ordinal_rows_to_add = []
    
    # In summary mode, ordinal data is already in summary_matrix from precompute
    # Only compute on-the-fly in patient mode where we have patient assignments
    if not is_summary_mode and not patient_assignments_df.empty:
        df_target = data_patients[data_patients["COHORT_DEFINITION_ID"] == "target"].copy()
        
        # Get existing concept_ids in summary matrix to avoid duplicates
        existing_concept_ids = set(summary_matrix['concept_id'].astype(str).unique()) if 'concept_id' in summary_matrix.columns else set()
    
        # Process ordinals from heritage_groups_order
        
        ordinal_count = 0
        for heritage, items in heritage_groups_order.items():
            for item in items:
                if not item.get("is_ordinal", False):
                    continue
                
                ordinal_count += 1
                # Try different field names that might be in the item
                concept_id = item.get("concept_id") or item.get("_concept_id") or item.get("CONCEPT_ID")
                concept_name = item.get("concept_name", "Unknown")
                original_concept_id = item.get("original_concept_id") or item.get("ORIGINAL_CONCEPT_ID")
                ordinal = item.get("ordinal") or item.get("ORDINAL", 0)
                
                # If concept_id is None but we have original_concept_id and ordinal, look it up from dashboard_data
                if concept_id is None:
                    if original_concept_id and ordinal > 0:
                        # Look up the ordinal concept_id from dashboard_data using original_concept_id and ordinal
                        for dash_row in dashboard_data:
                            dash_original = dash_row.get("ORIGINAL_CONCEPT_ID")
                            dash_ordinal = dash_row.get("ORDINAL", 0)
                            dash_heritage = dash_row.get("HERITAGE")
                            if (dash_original and str(dash_original) == str(original_concept_id) and 
                                dash_heritage == heritage and dash_ordinal == ordinal):
                                concept_id = dash_row.get("_concept_id") or dash_row.get("CONCEPT_ID")
                                break
                    elif ordinal > 0:
                        # Try to find by ordinal name (1st, 2nd, etc.) and find the main concept it belongs to
                        # Look backwards in items to find the main concept
                        item_idx = items.index(item) if item in items else -1
                        if item_idx > 0:
                            for i in range(item_idx - 1, -1, -1):
                                prev_item = items[i]
                                if not prev_item.get("is_ordinal", False):
                                    # This is a main concept
                                    main_concept_id = prev_item.get("concept_id") or prev_item.get("_concept_id") or prev_item.get("CONCEPT_ID")
                                    if main_concept_id:
                                        # Look up ordinal for this main concept
                                        for dash_row in dashboard_data:
                                            dash_original = dash_row.get("ORIGINAL_CONCEPT_ID")
                                            dash_ordinal = dash_row.get("ORDINAL", 0)
                                            dash_heritage = dash_row.get("HERITAGE")
                                            ordinal_suffix = {1: "1st", 2: "2nd", 3: "3rd"}.get(dash_ordinal, f"{dash_ordinal}th")
                                            if (dash_original and str(dash_original) == str(main_concept_id) and 
                                                dash_heritage == heritage and ordinal_suffix == concept_name):
                                                concept_id = dash_row.get("_concept_id") or dash_row.get("CONCEPT_ID")
                                                original_concept_id = dash_row.get("ORIGINAL_CONCEPT_ID", main_concept_id)
                                                ordinal = dash_ordinal
                                                break
                                        if concept_id:
                                            break
                                    if concept_id:
                                        break
                
                # If still missing, try to find by matching ordinal name with main concept
                if concept_id is None:
                    # Find the main concept in the same heritage group that this ordinal belongs to
                    # Look for the main concept that comes before this ordinal in the items list
                    main_concept_for_ordinal = None
                    item_idx = items.index(item) if item in items else -1
                    if item_idx > 0:
                        # Look backwards for the main concept
                        for i in range(item_idx - 1, -1, -1):
                            prev_item = items[i]
                            if not prev_item.get("is_ordinal", False):
                                # This is a main concept
                                main_concept_id = prev_item.get("concept_id") or prev_item.get("_concept_id") or prev_item.get("CONCEPT_ID")
                                if main_concept_id:
                                    # Look up in dashboard_data to find ordinal concepts for this main concept
                                    for dash_row in dashboard_data:
                                        dash_original = dash_row.get("ORIGINAL_CONCEPT_ID")
                                        dash_ordinal = dash_row.get("ORDINAL", 0)
                                        dash_heritage = dash_row.get("HERITAGE")
                                        if (dash_original and str(dash_original) == str(main_concept_id) and 
                                            dash_heritage == heritage and dash_ordinal > 0):
                                            # Check if this matches our ordinal name
                                            ordinal_suffix = {1: "1st", 2: "2nd", 3: "3rd"}.get(dash_ordinal, f"{dash_ordinal}th")
                                            if ordinal_suffix == concept_name or (ordinal > 0 and dash_ordinal == ordinal):
                                                concept_id = dash_row.get("_concept_id") or dash_row.get("CONCEPT_ID")
                                                if not original_concept_id:
                                                    original_concept_id = dash_row.get("ORIGINAL_CONCEPT_ID", main_concept_id)
                                                if ordinal == 0:
                                                    ordinal = dash_ordinal
                                                main_concept_for_ordinal = main_concept_id
                                                break
                                        if main_concept_for_ordinal:
                                            break
                                if main_concept_for_ordinal:
                                    break
                
                if concept_id is None:
                    continue
                
                # Skip if already in summary matrix
                if str(concept_id) in existing_concept_ids:
                    continue
                
                # Get concept_info if we don't have original_concept_id or ordinal yet
                if not original_concept_id or ordinal == 0:
                    concept_info = concept_map.get(str(concept_id)) or concept_map.get(_normalize_concept_id(concept_id))
                    if concept_info:
                        if not original_concept_id:
                            original_concept_id = concept_info.get("ORIGINAL_CONCEPT_ID", concept_id)
                        if ordinal == 0:
                            ordinal = concept_info.get("ORDINAL", 0)
                
                if ordinal == 0:
                    continue
                
                if not original_concept_id:
                    original_concept_id = concept_id
                
                # Filter data for this original concept (same as composite plot)
                if "HERITAGE" in df_target.columns and heritage is not None:
                    concept_data = df_target[
                        (df_target["CONCEPT_ID"] == original_concept_id) &
                        (df_target["HERITAGE"] == heritage)
                    ].copy()
                else:
                    concept_data = df_target[df_target["CONCEPT_ID"] == original_concept_id].copy()
                
                if concept_data.empty:
                    continue
                
                # Get unique occurrences for each person (same as composite plot)
                concept_data["OCCURRENCES"] = concept_data["TIME_TO_EVENT"].apply(get_unique_occurrences)
                # Filter to people who have at least that many occurrences
                concept_data = concept_data[concept_data["OCCURRENCES"].apply(len) >= ordinal].copy()
                
                if concept_data.empty:
                    continue
                
                # Get the specific occurrence (ordinal-1 because 1st is index 0)
                concept_data["TIME_VALUE"] = concept_data["OCCURRENCES"].apply(
                    lambda occs: occs[ordinal - 1] if len(occs) >= ordinal else None
                )
                concept_data = concept_data[concept_data["TIME_VALUE"].notna()].copy()
                
                if concept_data.empty:
                    continue
                
                # Group by person to get one value per person
                person_occurrences = concept_data.groupby("PERSON_ID")["TIME_VALUE"].first()
                patients_with_ordinal = set(person_occurrences.index.tolist())
                
                # Calculate prevalence and median days for each cluster
                for cluster_label in [f'C{i+1}' for i in range(optimal_k)]:
                    cluster_patients = set(patient_assignments_df[patient_assignments_df['cluster'] == cluster_label]['patient_id'].tolist())
                    total_cluster_patients = len(cluster_patients)
                    
                    if total_cluster_patients == 0:
                        prevalence = 0.0
                        median_days = np.nan
                    else:
                        patients_with_ordinal_in_cluster = len(patients_with_ordinal & cluster_patients)
                        prevalence = patients_with_ordinal_in_cluster / total_cluster_patients
                        
                        # Calculate median days for this cluster
                        cluster_patient_ids = list(patients_with_ordinal & cluster_patients)
                        if cluster_patient_ids:
                            cluster_times = person_occurrences[person_occurrences.index.isin(cluster_patient_ids)]
                            median_days = cluster_times.median()
                            if pd.isna(median_days):
                                median_days = np.nan
                        else:
                            median_days = np.nan
                    
                    # Get concept name
                    concept_name = item.get("concept_name", f"Concept {concept_id}")
                    
                    ordinal_rows_to_add.append({
                        'concept_id': str(concept_id),
                        'concept_name': concept_name,
                        'cluster': cluster_label,
                        'prevalence': prevalence,
                        'count_category': "1",  # Default for ordinals
                        'median_days': median_days
                    })
        
        # Add ordinal rows to summary matrix
        if ordinal_rows_to_add:
            ordinal_df = pd.DataFrame(ordinal_rows_to_add)
            summary_matrix = pd.concat([summary_matrix, ordinal_df], ignore_index=True)
    
    # Get control cohort (target cohort) for enrichment calculation
    df_target = data_patients[data_patients["COHORT_DEFINITION_ID"] == "target"].copy()
    control_total_patients = df_target['PERSON_ID'].nunique()
    
    # Calculate control prevalence for each concept
    # Use the same logic as in create_prevalence_plot
    control_prevalence_map = {}
    
    # Build concept map from dashboard data
    concept_map = {}
    for row in dashboard_data:
        concept_id = row.get("_concept_id") or row.get("CONCEPT_ID")
        if concept_id is not None:
            concept_id_normalized = _normalize_concept_id(concept_id)
            concept_map[concept_id_normalized] = row
            concept_map[str(concept_id)] = row
    
    # Calculate control prevalence for each unique concept in summary matrix
    processed_concepts = set()
    for _, row in summary_matrix.iterrows():
        concept_id = row['concept_id']
        concept_name = normalize_concept_name(row['concept_name'])
        
        # Skip if already processed
        if (concept_name, concept_id) in processed_concepts:
            continue
        processed_concepts.add((concept_name, concept_id))
        
        # Get concept info from dashboard
        concept_info = concept_map.get(str(concept_id)) or concept_map.get(_normalize_concept_id(concept_id))
        if not concept_info:
            continue
        
        original_concept_id = concept_info.get('ORIGINAL_CONCEPT_ID', concept_id)
        heritage = concept_info.get('HERITAGE')
        is_ordinal = concept_info.get('IS_ORDINAL', False)
        ordinal = concept_info.get('ORDINAL', 0)
        
        # Calculate control prevalence (same logic as in create_prevalence_plot)
        if heritage and "HERITAGE" in df_target.columns:
            concept_data = df_target[
                (df_target["CONCEPT_ID"] == original_concept_id) &
                (df_target["HERITAGE"] == heritage)
            ].copy()
        else:
            concept_data = df_target[df_target["CONCEPT_ID"] == original_concept_id].copy()
        
        if is_ordinal and ordinal > 0:
            # For ordinals: count patients with at least N occurrences
            person_counts = concept_data.groupby('PERSON_ID').size()
            patients_with_concept = (person_counts >= ordinal).sum()
        else:
            # For main concepts: count patients with any occurrence
            patients_with_concept = concept_data['PERSON_ID'].nunique()
        
        control_prevalence = patients_with_concept / control_total_patients if control_total_patients > 0 else 0.0
        control_prevalence_map[(concept_name, concept_id)] = control_prevalence
    
    # Get heritages in order
    heritages_with_data = [h for h in HERITAGE_ORDER if h in heritage_groups_order]
    num_rows = len(heritages_with_data)
    
    # Calculate plot height
    total_concepts = sum(len(items) for items in heritage_groups_order.values())
    PIXELS_PER_CONCEPT = 30
    MIN_PLOT_AREA = 200
    TOP_MARGIN = 60
    BOTTOM_MARGIN = 25
    SMALL_GAP = 60
    
    heritage_gaps = SMALL_GAP * 3 * max(0, num_rows - 1)
    total_plot_area = max(MIN_PLOT_AREA, total_concepts * PIXELS_PER_CONCEPT) + heritage_gaps
    plot_height = TOP_MARGIN + total_plot_area + BOTTOM_MARGIN
    
    # Create subplots: one column per cluster, rows for heritages
    row_heights = [len(heritage_groups_order[h]) * 30 for h in heritages_with_data]
    
    # Create figure with optimal_k columns (one per cluster)
    from plotly.subplots import make_subplots
    
    # Create column titles with cluster counts
    column_titles = []
    for i in range(optimal_k):
        cluster_label = f'C{i+1}'
        count = cluster_counts.get(cluster_label, 0)
        column_titles.append(f"Cluster {i+1} (n={count})")
    
    fig = make_subplots(
        rows=num_rows,
        cols=optimal_k,
        row_heights=row_heights,
        column_titles=column_titles,
        shared_xaxes=True,
        shared_yaxes=False,
        vertical_spacing=0.05,  # Increased for visible gaps between heritage groups
        horizontal_spacing=0.05,
        subplot_titles=([None] * (num_rows * optimal_k))
    )
    
    # Constants for prevalence color scale (white to blue gradient)
    MAX_PREVALENCE = 1.0  # 100%
    
    # Create mapping from concept name to cluster data (for main concepts)
    # Also create mapping by (heritage, original_concept_id, ordinal) for ordinals (same as composite plot)
    concept_cluster_map = {}
    ordinal_cluster_map = {}  # Map (heritage, original_concept_id, ordinal, cluster) -> data
    concept_id_cluster_map = {}  # Map (concept_id, cluster) -> data (for direct matching)
    
    # Build concept map from dashboard_data for ordinal lookup
    dashboard_concept_map = {}
    for row in dashboard_data:
        concept_id = row.get("_concept_id") or row.get("CONCEPT_ID")
        if concept_id is not None:
            concept_id_normalized = _normalize_concept_id(concept_id)
            dashboard_concept_map[concept_id_normalized] = row
            dashboard_concept_map[str(concept_id)] = row
    
    count_category_map = {}
    
    is_ordinal_col = 'IS_ORDINAL' in summary_matrix.columns or 'is_ordinal' in summary_matrix.columns
    original_id_col = 'ORIGINAL_CONCEPT_ID' if 'ORIGINAL_CONCEPT_ID' in summary_matrix.columns else ('original_concept_id' if 'original_concept_id' in summary_matrix.columns else None)
    ordinal_col = 'ORDINAL' if 'ORDINAL' in summary_matrix.columns else ('ordinal' if 'ordinal' in summary_matrix.columns else None)
    patient_count_col = 'patient_count' if 'patient_count' in summary_matrix.columns else ('PATIENT_COUNT' if 'PATIENT_COUNT' in summary_matrix.columns else None)
    
    if not summary_matrix.empty and original_id_col and ordinal_col and patient_count_col:
        if is_ordinal_col:
            is_ordinal_col_name = 'IS_ORDINAL' if 'IS_ORDINAL' in summary_matrix.columns else 'is_ordinal'
            ordinal_rows = summary_matrix[summary_matrix[is_ordinal_col_name] == True].copy()
        else:
            concept_id_col = 'CONCEPT_ID' if 'CONCEPT_ID' in summary_matrix.columns else ('concept_id' if 'concept_id' in summary_matrix.columns else None)
            if concept_id_col and ordinal_col:
                ordinal_mask = summary_matrix[ordinal_col] > 0
                ordinal_mask = ordinal_mask | summary_matrix[concept_id_col].astype(str).str.contains('_', na=False)
                ordinal_rows = summary_matrix[ordinal_mask].copy()
            else:
                ordinal_rows = pd.DataFrame()
        
        if not ordinal_rows.empty:
            for (orig_concept_id, cluster), group in ordinal_rows.groupby([original_id_col, 'cluster']):
                group_sorted = group.sort_values(ordinal_col)
                max_valid_ordinal = 0
                prev_count = None
                
                for _, row in group_sorted.iterrows():
                    ordinal = row[ordinal_col]
                    patient_count = row[patient_count_col]
                    
                    if ordinal == 1:
                        if patient_count > 0:
                            max_valid_ordinal = 1
                            prev_count = patient_count
                        else:
                            break
                    else:
                        if prev_count is not None and prev_count > 0:
                            if patient_count >= prev_count * 0.5:
                                max_valid_ordinal = ordinal
                                prev_count = patient_count
                            else:
                                break
                        else:
                            break
                
                if max_valid_ordinal <= 1:
                    count_cat = "1"
                elif max_valid_ordinal == 2:
                    count_cat = "2"
                else:
                    count_cat = "3+"
                
                orig_concept_id_str = str(orig_concept_id).replace('.0', '')
                cluster_str = str(cluster)
                count_category_map[(orig_concept_id_str, cluster_str)] = count_cat
    
    for _, row in summary_matrix.iterrows():
        concept_name = normalize_concept_name(row['concept_name'])
        cluster = row['cluster']
        concept_id = row.get('concept_id', None)
        
        is_ordinal_row = False
        if 'IS_ORDINAL' in row.index:
            is_ordinal_row = row['IS_ORDINAL'] == True
        elif 'is_ordinal' in row.index:
            is_ordinal_row = row['is_ordinal'] == True
        
        if is_ordinal_row:
            count_category = "1"
        else:
            concept_id_normalized = None
            if concept_id is not None:
                concept_id_normalized = str(concept_id).replace('.0', '')
            elif 'CONCEPT_ID' in row.index:
                concept_id_normalized = str(row['CONCEPT_ID']).replace('.0', '')
            elif 'concept_id' in row.index:
                concept_id_normalized = str(row['concept_id']).replace('.0', '')
            elif 'ORIGINAL_CONCEPT_ID' in row.index:
                concept_id_normalized = str(row['ORIGINAL_CONCEPT_ID']).replace('.0', '')
            elif 'original_concept_id' in row.index:
                concept_id_normalized = str(row['original_concept_id']).replace('.0', '')
            
            if concept_id_normalized:
                cluster_str = str(cluster)
                count_category = count_category_map.get((concept_id_normalized, cluster_str), "1")
            else:
                count_category = row.get('count_category', "1")
        
        # Map by name (for main concepts)
        key = (concept_name, cluster)
        concept_cluster_map[key] = {
            'prevalence': row['prevalence'],
            'count_category': count_category,
            'median_days': row['median_days']
        }
        
        # Also map by concept_id for direct matching
        if concept_id is not None:
            concept_id_str = str(concept_id)
            key_id = (concept_id_str, cluster)
            concept_id_cluster_map[key_id] = {
                'prevalence': row['prevalence'],
                'count_category': count_category,
                'median_days': row['median_days']
            }
        
        # Also create ordinal map if this is an ordinal concept
        if concept_id is not None:
            concept_info = dashboard_concept_map.get(str(concept_id)) or dashboard_concept_map.get(_normalize_concept_id(concept_id))
            if concept_info and concept_info.get("IS_ORDINAL", False):
                original_id = concept_info.get("ORIGINAL_CONCEPT_ID")
                ordinal = concept_info.get("ORDINAL", 0)
                heritage = concept_info.get("HERITAGE")
                if original_id is not None and heritage is not None:
                    ordinal_key = (str(heritage), _normalize_concept_id(original_id), ordinal, cluster)
                    # For ordinals, count_category is always "1"
                    ordinal_count_category = "1"
                    ordinal_cluster_map[ordinal_key] = {
                        'prevalence': row['prevalence'],
                        'count_category': ordinal_count_category,
                        'median_days': row['median_days']
                    }
    
    
    # Build heatmap matrices for each heritage group
    for row_idx, heritage in enumerate(heritages_with_data, start=1):
        items = heritage_groups_order[heritage]
        num_concepts = len(items)
        
        # Build matrices: prevalence values and text labels
        z_matrix = []  # Prevalence values for heatmap (rows = concepts, cols = clusters)
        text_matrix = []  # Text labels for each cell
        y_labels = []  # Concept names for y-axis
        
        for y_idx, item in enumerate(items):
            concept_name_raw = item.get("concept_name", "Unknown")
            concept_name = normalize_concept_name(concept_name_raw)
            is_ordinal = item.get("is_ordinal", False)
            # Try different field names that might be in the item
            concept_id = item.get("concept_id") or item.get("_concept_id") or item.get("CONCEPT_ID")
            y_labels.append(concept_name)
            
            row_prevalence = []
            row_text = []
            
            for col_idx in range(1, optimal_k + 1):
                cluster_label = f'C{col_idx}'
                cluster_data = {}
                
                # For ordinals, use the same logic as composite plot: match by (heritage, original_concept_id, ordinal)
                if is_ordinal:
                    original_concept_id = item.get("original_concept_id") or item.get("ORIGINAL_CONCEPT_ID")
                    ordinal = item.get("ordinal") or item.get("ORDINAL", 0)
                    item_heritage = item.get("heritage") or item.get("HERITAGE") or heritage
                    
                    # If missing, try to get from dashboard_data
                    if (not original_concept_id or ordinal == 0) and concept_id:
                        concept_info = concept_map.get(str(concept_id)) or concept_map.get(_normalize_concept_id(concept_id))
                        if concept_info:
                            if not original_concept_id:
                                original_concept_id = concept_info.get("ORIGINAL_CONCEPT_ID", concept_id)
                            if ordinal == 0:
                                ordinal = concept_info.get("ORDINAL", 0)
                    
                    
                    # Try matching by concept_id first (most direct)
                    if concept_id is not None:
                        key_id = (str(concept_id), cluster_label)
                        cluster_data = concept_id_cluster_map.get(key_id, {})
                    
                    # If not found, try ordinal map
                    if not cluster_data and original_concept_id is not None and item_heritage is not None:
                        ordinal_key = (str(item_heritage), _normalize_concept_id(original_concept_id), ordinal, cluster_label)
                        cluster_data = ordinal_cluster_map.get(ordinal_key, {})
                
                # For main concepts, try concept_id first (more reliable), then name as fallback
                if not cluster_data and not is_ordinal:
                    # Try matching by concept_id first (more reliable)
                    if concept_id is not None:
                        key_id = (str(concept_id), cluster_label)
                        cluster_data = concept_id_cluster_map.get(key_id, {})
                    
                    # If not found by concept_id, try by name
                    if not cluster_data:
                        key = (concept_name, cluster_label)
                        cluster_data = concept_cluster_map.get(key, {})
                
                prevalence = cluster_data.get('prevalence', 0.0)
                median_days = cluster_data.get('median_days', np.nan)
                
                row_prevalence.append(prevalence)
                
                # Get count_category for circle color (1=green, 2=yellow, 3+=red)
                count_category = cluster_data.get('count_category', '1')
                
                # Store text data for annotations (we'll add annotations separately, not in heatmap text)
                # Store as tuple: (prevalence_text, median_days_text, count_category)
                if not pd.isna(median_days):
                    row_text.append((f"{prevalence:.2%}", f"{median_days:.0f}d", count_category))
                else:
                    row_text.append((f"{prevalence:.2%}", None, count_category))
            
            z_matrix.append(row_prevalence)
            text_matrix.append(row_text)
        
        # Create one heatmap per cluster column for this heritage group
        for col_idx in range(1, optimal_k + 1):
            # Extract single column for this cluster (transpose to make it vertical)
            z_col = [[row[col_idx - 1]] for row in z_matrix]
            
            # Don't use text in heatmap - we'll add annotations separately for left/right alignment
            fig.add_trace(
                go.Heatmap(
                    z=z_col,
                    text=None,  # No text in heatmap
                    texttemplate=None,
                    colorscale=[[0, 'white'], [1, '#2E86AB']],  # White to blue gradient
                    zmin=0,
                    zmax=MAX_PREVALENCE,
                    showscale=False,  # No colorbar
                    hoverongaps=False,
                    hovertemplate=f"<b>%{{customdata}}</b><br>Cluster: {col_idx}<br>Prevalence: %{{z:.2%}}<extra></extra>",
                    customdata=[[label] for label in y_labels],
                    xgap=2,  # Small gap between cells
                    ygap=2,  # Small gap between cells
                ),
                row=row_idx,
                col=col_idx
            )
            
            # Add text annotations for each cell: prevalence on left, median days on right, circle in center
            # Heatmap cells are at x=0 (center of the single column), y=0, 1, 2, ... (row indices)
            
            # Collect circle data for this column
            circle_x = []
            circle_y = []
            circle_colors = []
            circle_hover = []
            
            for y_idx, text_data in enumerate(text_matrix):
                # text_data is a list of tuples: [(prevalence_text, median_days_text, count_category), ...]
                prevalence_text, median_days_text, count_category = text_data[col_idx - 1]
                
                # Add prevalence text on the left (x=-0.35 from center)
                fig.add_annotation(
                    x=-0.35,  # Left side of cell
                    y=y_idx,
                    text=f"<b>{prevalence_text}</b>",
                    showarrow=False,
                    font=dict(size=10, color='black'),
                    xanchor='left',
                    yanchor='middle',
                    row=row_idx,
                    col=col_idx
                )
                
                # Add median days text on the right if available (x=0.35 from center)
                if median_days_text:
                    fig.add_annotation(
                        x=0.35,  # Right side of cell
                        y=y_idx,
                        text=f"{median_days_text}",
                        showarrow=False,
                        font=dict(size=9, color='black'),
                        xanchor='right',
                        yanchor='middle',
                        row=row_idx,
                        col=col_idx
                    )
                
                # Collect circle data: color based on count_category
                # 1 = green, 2 = yellow, 3+ = red, 0 prevalence = white with black border
                circle_x.append(0)  # Center of cell
                circle_y.append(y_idx)
                
                # Get prevalence value to check if it's 0
                prevalence_val = z_matrix[y_idx][col_idx - 1]
                
                if prevalence_val == 0 or prevalence_val == 0.0:
                    circle_colors.append("white")  # Empty circle for 0 prevalence
                    hover_count = "N/A"
                elif count_category == "1":
                    circle_colors.append("#2ECC71")  # Green
                    hover_count = "1"
                elif count_category == "2":
                    circle_colors.append("#F1C40F")  # Yellow
                    hover_count = "2"
                else:  # "3+" or higher
                    circle_colors.append("#E74C3C")  # Red
                    hover_count = "3+"
                circle_hover.append(f"Median occurrences: {hover_count}")
            
            # Add scatter trace for circles (one trace per column to batch all circles)
            # Line color: black for white circles (0 prevalence), white for colored circles
            line_colors = ['black' if c == 'white' else 'white' for c in circle_colors]
            
            fig.add_trace(
                go.Scatter(
                    x=circle_x,
                    y=circle_y,
                    mode='markers',
                    marker=dict(
                        size=12,
                        color=circle_colors,
                        line=dict(width=1.5, color=line_colors)
                    ),
                    hovertext=circle_hover,
                    hoverinfo='text',
                    showlegend=False
                ),
                row=row_idx,
                col=col_idx
            )
    
    # Update layout
    fig.update_layout(
        title="Cluster Prevalence",
        height=plot_height,
        showlegend=False,
        plot_bgcolor="white",
        paper_bgcolor="white",
        margin=dict(l=200, r=50, t=TOP_MARGIN, b=BOTTOM_MARGIN),
        dragmode=False,
        hovermode=False
    )
    
    # Update x-axes (show cluster labels on bottom row only)
    for row_idx in range(1, num_rows + 1):
        for col_idx in range(1, optimal_k + 1):
            show_labels = (row_idx == num_rows)
            cluster_label = f"C{col_idx}"
            count = cluster_counts.get(cluster_label, 0)
            fig.update_xaxes(
                title_text="",
                tickmode='array',
                tickvals=[0],
                ticktext=[f"Cluster {col_idx}<br>(n={count})"] if show_labels else [""],
                showticklabels=show_labels,
                showgrid=False,
                fixedrange=True,
                row=row_idx,
                col=col_idx
            )
    
    # Update y-axes (show concept names on first column, same range as composite plot)
    for row_idx, heritage in enumerate(heritages_with_data, start=1):
        items = heritage_groups_order[heritage]
        num_concepts = len(items)
        # Build y-axis labels from items (same as composite plot)
        y_labels = [item.get("concept_name", "Unknown") for item in items]
        
        for col_idx in range(1, optimal_k + 1):
            # Show labels only on first column (leftmost)
            show_labels = (col_idx == 1)
            fig.update_yaxes(
                tickmode='array',
                tickvals=list(range(num_concepts)),
                ticktext=y_labels if show_labels else [""] * num_concepts,
                range=[num_concepts - 0.5, -0.5],  # Reversed range: [max, min] so first item at top
                showticklabels=show_labels,
                showgrid=False,
                fixedrange=True,
                row=row_idx,
                col=col_idx
            )
    
    return fig


def _sort_trajectory_items(
    stats: Dict,
    concept_info: Dict[str, Dict],
    min_prevalence_pct: int = 0
) -> List[Tuple[str, float, float]]:
    """
    Return [(concept_id, median_time, prevalence)] sorted by a deterministic key.
    Primary sort: median time (ascending).
    Tie-breakers: concept name, then concept id.
    """
    items = [
        (cid, s["median"], s["prevalence"])
        for cid, s in stats.items()
        if cid in concept_info and s.get("prevalence", 0) >= min_prevalence_pct
    ]
    items.sort(key=lambda x: (
        float(x[1]),
        str(concept_info.get(x[0], {}).get("name", x[0])).lower(),
        str(x[0])
    ))
    return items


def _create_trajectory_rank_matrix(
    concept_info: Dict[str, Dict],
    overall_order: List[Tuple[str, float, float]],
    cluster_orders: Dict[str, List[Tuple[str, float, float]]],
    cluster_labels: List[str],
    cluster_counts: Dict[str, int],
    min_prevalence_pct: int = 0,
    ordering_mode: str = "order",
    preferred_cluster: Optional[str] = None,
) -> go.Figure:
    """
    Create trajectory ordering matrix.

    Default modes align concepts by row and emphasize rank movement.
    Cluster mode renders each column as an independent ordering list.
    """
    def _empty(message: str) -> go.Figure:
        fig = go.Figure()
        fig.update_layout(
            height=220,
            showlegend=False,
            plot_bgcolor="white",
            paper_bgcolor="white",
            annotations=[dict(
                text=message,
                x=0.5, y=0.5,
                xref="paper", yref="paper",
                showarrow=False,
                font=dict(size=14, color="#666")
            )]
        )
        return fig
    
    if not overall_order and not any(cluster_orders.get(label) for label in cluster_labels):
        return _empty(f"No cells with ≥{min_prevalence_pct}% prevalence")
    
    overall_rank = {cid: i + 1 for i, (cid, _, _) in enumerate(overall_order)}
    overall_metrics = {cid: (median, prevalence) for cid, median, prevalence in overall_order}
    
    cluster_rank = {}
    cluster_metrics = {}
    for label in cluster_labels:
        order = cluster_orders.get(label, [])
        cluster_rank[label] = {cid: i + 1 for i, (cid, _, _) in enumerate(order)}
        cluster_metrics[label] = {cid: (median, prevalence) for cid, median, prevalence in order}

    def tagged(figure, rows_by_column):
        columns = {}
        for label, identities in rows_by_column.items():
            ranks = overall_rank if label == 'Overall' else cluster_rank[label]
            metrics = overall_metrics if label == 'Overall' else cluster_metrics[label]
            columns[label] = [dict(CONCEPT_ID=cid[0], ABSTRACTION_LEVEL=cid[1], HERITAGE=cid[2],
                OCCURRENCE=cid[3], label=concept_info[cid].get('label',concept_info[cid].get('name')),
                rank=ranks.get(cid),median=metrics.get(cid,(None,None))[0],prevalence=metrics.get(cid,(None,None))[1])
                for cid in identities] if all(isinstance(cid,tuple) and len(cid)==4 for cid in identities) else []
        figure.update_layout(meta=dict(trajectory_ordering=ordering_mode,trajectory_columns=columns))
        return figure

    def _wrap_text(text: str, max_chars: int = 42) -> str:
        if len(text) <= max_chars:
            return text
        bp = text.rfind(" ", 0, max_chars)
        if bp == -1:
            bp = max_chars
        return text[:bp] + "<br>" + text[bp:].strip()

    if ordering_mode == "cluster":
        col_labels = ["Overall"] + cluster_labels
        orders_by_col: Dict[str, List[Tuple[str, float, float]]] = {"Overall": overall_order}
        for lbl in cluster_labels:
            orders_by_col[lbl] = cluster_orders.get(lbl, [])

        max_rows = max((len(order) for order in orders_by_col.values()), default=0)
        if max_rows == 0:
            return _empty(f"No cells with ≥{min_prevalence_pct}% prevalence")

        cell_height = 62
        overall_cell_width = 420
        cluster_cell_width = 300
        col_gap = 20
        col_widths = [overall_cell_width] + [cluster_cell_width] * len(cluster_labels)
        col_starts = []
        x_cursor = 0
        for width in col_widths:
            col_starts.append(x_cursor)
            x_cursor += width + col_gap
        total_plot_width = x_cursor - col_gap

        plot_height = max(420, max_rows * cell_height + 130)
        total_width = total_plot_width + 50

        fig = go.Figure()
        shapes = []
        annotations = []

        for col_idx in range(1, len(col_labels)):
            x_line = col_starts[col_idx] - col_gap / 2
            shapes.append(dict(
                type="line",
                x0=x_line, x1=x_line,
                y0=-8, y1=max_rows * cell_height + 38,
                line=dict(color="#aab0b6", width=1, dash="dash"),
                layer="below"
            ))

        col_headers = ["Overall"] + [f"{label}\n(n={cluster_counts.get(label, '?')})" for label in cluster_labels]
        for col_idx, header in enumerate(col_headers):
            x_center = col_starts[col_idx] + col_widths[col_idx] / 2
            annotations.append(dict(
                x=x_center, y=max_rows * cell_height + 30,
                text=f"<b>{header}</b>",
                showarrow=False,
                font=dict(size=12, color="#2c3e50"),
                xref="x", yref="y",
                xanchor="center"
            ))

        annotations.append(dict(
            x=0, y=max_rows * cell_height + 56,
            text="<b>Cluster trajectory (independent ordering per column)</b>",
            showarrow=False,
            font=dict(size=11, color="#4d4d4d"),
            xref="x", yref="y",
            xanchor="left"
        ))

        def _format_concept_label_for_cell(concept_name: str, max_chars_per_line: int = 26) -> Tuple[str, int]:
            """
            Format concept name to fit inside a cell:
            - max 2 wrapped lines
            - reduce font size for long names
            """
            normalized = str(concept_name or "").strip()
            wrapped = textwrap.wrap(
                normalized,
                width=max_chars_per_line,
                break_long_words=True,
                break_on_hyphens=False,
            )

            if not wrapped:
                return "", 10

            if len(wrapped) <= 2:
                max_line_len = max(len(line) for line in wrapped)
                font_size = 10 if max_line_len <= int(max_chars_per_line * 0.85) else 9
                return "<br>".join(wrapped), font_size

            # Keep exactly two lines; truncate second line with ellipsis.
            first_line = wrapped[0]
            second_line = wrapped[1]
            if len(second_line) >= max_chars_per_line:
                second_line = second_line[: max_chars_per_line - 1].rstrip() + "…"
            else:
                second_line = second_line.rstrip() + "…"

            # For very long names, use smaller font.
            font_size = 8 if len(normalized) > (max_chars_per_line * 2 + 10) else 9
            return f"{first_line}<br>{second_line}", font_size

        for row_idx in range(max_rows):
            y_top = max_rows * cell_height - row_idx * cell_height
            y_bottom = y_top - cell_height + 4

            for col_idx, col_label in enumerate(col_labels):
                x0 = col_starts[col_idx]
                x1 = x0 + col_widths[col_idx]
                ordered_items = orders_by_col.get(col_label, [])

                if row_idx < len(ordered_items):
                    cid, median_day, prevalence_pct = ordered_items[row_idx]
                    info = concept_info.get(cid, {})
                    concept_name = str(info.get("label", info.get("name", cid)))
                    heritage = info.get("heritage", "unknown")
                    fill_color = HERITAGE_COLORS.get(heritage, "#dddddd")
                    rank = row_idx + 1

                    label_html, label_font = _format_concept_label_for_cell(concept_name)
                    if info.get('scope'):
                        label_html, label_font = _format_concept_label_for_cell(info['name'])
                        label_html += "<br><span style='font-size:8px'>" + info['scope'] + '</span>'
                    if col_label == "Overall":
                        rank_delta_html = "<span style='color:#666'>=0</span>"
                    else:
                        overall_pos = overall_rank.get(cid)
                        if overall_pos is None:
                            rank_delta_html = "<span style='color:#999'>NA</span>"
                        else:
                            delta = int(rank - overall_pos)
                            if delta > 0:
                                rank_delta_html = f"<span style='color:#d62728'>▼{delta}</span>"
                            elif delta < 0:
                                rank_delta_html = f"<span style='color:#1a7a1a'>▲{abs(delta)}</span>"
                            else:
                                rank_delta_html = "<span style='color:#666'>=0</span>"

                    cell_text = (
                        f"<span style='font-size:{label_font}px'><b>{label_html}</b></span><br>"
                        f"<span style='font-size:10px'>#{rank} {rank_delta_html} | {median_day:.0f}d | {prevalence_pct:.0f}%</span>"
                    )
                else:
                    fill_color = "#f5f5f5"
                    cell_text = "<span style='color:#999'>NA</span>"

                shapes.append(dict(
                    type="rect",
                    x0=x0, x1=x1, y0=y_bottom, y1=y_top,
                    fillcolor=fill_color,
                    line=dict(color="white", width=2),
                    layer="below"
                ))
                annotations.append(dict(
                    x=(x0 + x1) / 2,
                    y=(y_top + y_bottom) / 2,
                    text=cell_text,
                    showarrow=False,
                    font=dict(size=10, color="black"),
                    xref="x", yref="y",
                    xanchor="center", yanchor="middle", align="center"
                ))

        x_max = total_plot_width
        y_max = max_rows * cell_height + 74
        fig.update_layout(
            height=plot_height,
            width=total_width,
            showlegend=False,
            plot_bgcolor="white",
            paper_bgcolor="white",
            margin=dict(l=20, r=20, t=30, b=20),
            shapes=shapes,
            annotations=annotations,
            xaxis=dict(
                showgrid=False,
                showticklabels=False,
                zeroline=False,
                range=[-10, x_max],
                fixedrange=True,
                scaleanchor="y",
                scaleratio=1
            ),
            yaxis=dict(
                showgrid=False,
                showticklabels=False,
                zeroline=False,
                range=[-20, y_max],
                fixedrange=True
            )
        )
        return tagged(fig,{label:[cid for cid,_,_ in orders_by_col[label]] for label in col_labels})
    
    all_cids = set(overall_rank.keys())
    for label in cluster_labels:
        all_cids.update(cluster_rank[label].keys())
    
    if not all_cids:
        return _empty(f"No cells with ≥{min_prevalence_pct}% prevalence")

    def _normalize_cluster_value(value: Optional[str]) -> Optional[str]:
        if value is None:
            return None
        label = str(value).strip()
        if not label or label.lower() == "all":
            return None
        if label in cluster_labels:
            return label
        if label.isdigit():
            candidate = f"C{label}"
            if candidate in cluster_labels:
                return candidate
        lower = label.lower()
        if lower.startswith("cluster_"):
            suffix = lower.split("_", 1)[1]
            if suffix.isdigit():
                candidate = f"C{suffix}"
                if candidate in cluster_labels:
                    return candidate
        return None

    cluster_focus_label = _normalize_cluster_value(preferred_cluster)
    
    def _rank_delta(cid: str, label: str) -> Optional[int]:
        r_o = overall_rank.get(cid)
        r_c = cluster_rank[label].get(cid)
        if r_o is None or r_c is None:
            return None
        return int(r_c - r_o)
    
    mover_score = {}
    stability_score = {}
    for cid in all_cids:
        deltas = [abs(_rank_delta(cid, lbl)) for lbl in cluster_labels if _rank_delta(cid, lbl) is not None]
        mover_score[cid] = max(deltas) if deltas else 0

        # Stability is based on raw rank variance across overall + clusters.
        ranks = []
        if cid in overall_rank:
            ranks.append(overall_rank[cid])
        for lbl in cluster_labels:
            if cid in cluster_rank[lbl]:
                ranks.append(cluster_rank[lbl][cid])
        stability_score[cid] = float(np.std(ranks)) if len(ranks) >= 2 else float("inf")
    
    def _row_sort_key(cid: str):
        default_name = str(concept_info.get(cid, {}).get("name", cid)).lower()
        default_rank = overall_rank.get(cid, 10**9)
        if ordering_mode == "cluster":
            if cluster_focus_label:
                focus_rank = cluster_rank.get(cluster_focus_label, {}).get(cid)
                return (
                    1 if focus_rank is None else 0,
                    focus_rank if focus_rank is not None else 10**9,
                    default_rank,
                    default_name,
                    str(cid),
                )
            best_rank = 10**9
            best_cluster_idx = 10**9
            for idx, lbl in enumerate(cluster_labels):
                c_rank = cluster_rank.get(lbl, {}).get(cid)
                if c_rank is None:
                    continue
                if c_rank < best_rank or (c_rank == best_rank and idx < best_cluster_idx):
                    best_rank = c_rank
                    best_cluster_idx = idx
            return (best_rank, best_cluster_idx, default_rank, default_name, str(cid))
        if ordering_mode == "movers":
            return (-mover_score.get(cid, 0), default_rank, default_name, str(cid))
        if ordering_mode == "stable":
            return (stability_score.get(cid, float("inf")), default_rank, default_name, str(cid))
        return (default_rank, default_name, str(cid))
    
    row_cids = sorted(all_cids, key=_row_sort_key)
    max_rows = len(row_cids)
    
    if max_rows == 0:
        return _empty(f"No cells with ≥{min_prevalence_pct}% prevalence")
    
    def _delta_fill_color(d: Optional[int]) -> str:
        if d is None:
            return "#f5f5f5"
        if d > 0:
            return "#fbe3e3"
        if d < 0:
            return "#e3f5e8"
        return "#ffffff"
    
    cell_height = 62
    overall_cell_width = 420
    cluster_cell_width = 300
    col_gap = 20
    num_cols = 1 + len(cluster_labels)

    col_widths = [overall_cell_width] + [cluster_cell_width] * len(cluster_labels)
    col_starts = []
    x_cursor = 0
    for width in col_widths:
        col_starts.append(x_cursor)
        x_cursor += width + col_gap
    total_plot_width = x_cursor - col_gap

    plot_height = max(420, max_rows * cell_height + 130)
    total_width = total_plot_width + 50
    
    fig = go.Figure()
    shapes = []
    annotations = []
    
    # Vertical separators.
    for col_idx in range(1, num_cols):
        x_line = col_starts[col_idx] - col_gap / 2
        shapes.append(dict(
            type="line",
            x0=x_line, x1=x_line,
            y0=-8, y1=max_rows * cell_height + 38,
            line=dict(color="#aab0b6", width=1, dash="dash"),
            layer="below"
        ))
    
    col_headers = ["Overall"] + [f"{label}\n(n={cluster_counts.get(label, '?')})" for label in cluster_labels]
    for col_idx, header in enumerate(col_headers):
        x_center = col_starts[col_idx] + col_widths[col_idx] / 2
        annotations.append(dict(
            x=x_center, y=max_rows * cell_height + 30,
            text=f"<b>{header}</b>",
            showarrow=False,
            font=dict(size=12, color="#2c3e50"),
            xref="x", yref="y",
            xanchor="center"
        ))
    
    if ordering_mode == "cluster":
        if cluster_focus_label:
            subtitle = f"Cluster trajectory ({cluster_focus_label})"
        else:
            subtitle = "Cluster trajectory (best cluster rank)"
    else:
        subtitle = {
            "order": "Ordered by overall rank",
            "movers": "Top movers (largest rank shift)",
            "stable": "Most stable (smallest rank variance)"
        }.get(ordering_mode, "Ordered by overall rank")
    annotations.append(dict(
        x=0, y=max_rows * cell_height + 56,
        text=f"<b>{subtitle}</b>",
        showarrow=False,
        font=dict(size=11, color="#4d4d4d"),
        xref="x", yref="y",
        xanchor="left"
    ))
    
    for row_idx, cid in enumerate(row_cids):
        info = concept_info.get(cid, {})
        name = info.get("name", cid)
        heritage = info.get("heritage", "unknown")
        is_ordinal = info.get("is_ordinal", False)
        ordinal_num = info.get("ordinal_num")
        
        if info.get('label'):
            concept_label = info['label']
        elif ordering_mode == "cluster":
            concept_label = str(name)
        elif is_ordinal and ordinal_num:
            suffix = {1: "1st", 2: "2nd", 3: "3rd"}.get(ordinal_num, f"{ordinal_num}th")
            concept_label = f"{name} ({suffix})"
        else:
            concept_label = str(name)
        
        y_top = max_rows * cell_height - row_idx * cell_height
        y_bottom = y_top - cell_height + 4
        
        # Overall cell
        x0 = col_starts[0]
        x1 = x0 + col_widths[0]
        shapes.append(dict(
            type="rect",
            x0=x0, x1=x1, y0=y_bottom, y1=y_top,
            fillcolor=HERITAGE_COLORS.get(heritage, "#dddddd"),
            line=dict(color="white", width=2),
            layer="below"
        ))
        o_rank = overall_rank.get(cid)
        o_median, o_prev = overall_metrics.get(cid, (None, None))
        overall_text = (
            f"<b>{_wrap_text(concept_label, max_chars=64)}</b><br>"
            f"<span style='font-size:10px'>#{o_rank if o_rank is not None else 'NA'} | "
            f"{o_median:.0f}d | {o_prev:.0f}%</span>"
            if o_median is not None and o_prev is not None
            else f"<b>{_wrap_text(concept_label, max_chars=64)}</b><br><span style='font-size:10px'>#NA | NA | NA</span>"
        )
        annotations.append(dict(
            x=(x0 + x1) / 2,
            y=(y_top + y_bottom) / 2,
            text=overall_text,
            showarrow=False,
            font=dict(size=10, color="black"),
            xref="x", yref="y",
            xanchor="center", yanchor="middle", align="center"
        ))
        
        # Cluster cells
        for c_idx, lbl in enumerate(cluster_labels, start=1):
            xs = col_starts[c_idx]
            xe = xs + col_widths[c_idx]
            
            d = _rank_delta(cid, lbl)
            shapes.append(dict(
                type="rect",
                x0=xs, x1=xe, y0=y_bottom, y1=y_top,
                fillcolor=_delta_fill_color(d),
                line=dict(color="white", width=2),
                layer="below"
            ))
            
            c_rank = cluster_rank[lbl].get(cid)
            c_median, c_prev = cluster_metrics[lbl].get(cid, (None, None))
            
            if d is None:
                delta_text = "<span style='color:#999'>NA</span>"
            elif d > 0:
                delta_text = f"<span style='color:#d62728'>▼{d}</span>"
            elif d < 0:
                delta_text = f"<span style='color:#1a7a1a'>▲{abs(d)}</span>"
            else:
                delta_text = "<span style='color:#666'>=0</span>"
            
            if c_median is not None and c_prev is not None and c_rank is not None:
                cluster_text = (
                    f"<b>#{c_rank}</b> {delta_text}<br>"
                    f"<span style='font-size:10px'>{c_median:.0f}d | {c_prev:.0f}%</span>"
                )
            else:
                cluster_text = "<b>#NA</b> <span style='color:#999'>NA</span><br><span style='font-size:10px'>NA | NA</span>"
            
            annotations.append(dict(
                x=(xs + xe) / 2,
                y=(y_top + y_bottom) / 2,
                text=cluster_text,
                showarrow=False,
                font=dict(size=10, color="black"),
                xref="x", yref="y",
                xanchor="center", yanchor="middle", align="center"
            ))
    
    x_max = total_plot_width
    y_max = max_rows * cell_height + 74
    fig.update_layout(
        height=plot_height,
        width=total_width,
        showlegend=False,
        plot_bgcolor="white",
        paper_bgcolor="white",
        margin=dict(l=20, r=20, t=30, b=20),
        shapes=shapes,
        annotations=annotations,
        xaxis=dict(
            showgrid=False,
            showticklabels=False,
            zeroline=False,
            range=[-10, x_max],
            fixedrange=True,
            scaleanchor="y",
            scaleratio=1
        ),
        yaxis=dict(
            showgrid=False,
            showticklabels=False,
            zeroline=False,
            range=[-20, y_max],
            fixedrange=True
        )
    )
    return tagged(fig,{label:row_cids for label in ['Overall']+cluster_labels})


def _trajectory_concepts(heritage_groups_order, active_concept_ids):
    """Keep the clinical family and public occurrence independent of its label."""
    from callbacks.composite_cluster_columns import _canonical_row, _key
    from utils.helpers import format_heritage_label
    active = {_normalize_concept_id(value) for value in active_concept_ids}
    concepts = {}
    for heritage, rows in heritage_groups_order.items():
        for source in rows:
            row = _canonical_row(source, heritage)
            if row['CONCEPT_ID'] not in active and row['_raw_id'] not in active:
                continue
            if row['ABSTRACTION_LEVEL'] is None:
                row['ABSTRACTION_LEVEL'] = '-1'
            identity = _key(row)
            name = source.get('CONCEPT_NAME') or source.get('_display_name') or row['CONCEPT_ID']
            concepts.setdefault(identity, dict(name=str(name), heritage=row['HERITAGE'], row=row,
                is_ordinal=False, ordinal_num=row['OCCURRENCE']))
    names = {name:sum(info['name'] == name for info in concepts.values()) for name in {info['name'] for info in concepts.values()}}
    for identity, info in concepts.items():
        n = identity[3]
        if names[info['name']] > 1:
            scope = f"{format_heritage_label(info['heritage'])}; level {identity[1]}; occurrence {n or 'All'}"
            info['scope'] = scope
            info['label'] = f"{info['name']} [{scope}]"
        else:
            info['label'] = info['name'] + (f' (occurrence {n})' if n is not None else '')
    labels = [info['label'] for info in concepts.values()]
    for identity, info in concepts.items():
        if labels.count(info['label']) > 1:
            info['label'] += f' [concept {identity[0]}]'
            info['scope'] = info.get('scope','') + f'; concept {identity[0]}'
    return concepts


def _trajectory_cluster_stats(matrix, concepts, cluster_labels, occurrence_mode=None):
    """Read exact saved statistics; ambiguous legacy scope stays unavailable."""
    from callbacks.composite_cluster_columns import _canonical_row, _scoped_row, _key
    from data.occurrences import occurrence_number
    stats = {label:{} for label in cluster_labels}
    if matrix.empty or 'cluster' not in matrix or not {'CONCEPT_ID','concept_id'} & set(matrix):
        return stats, False
    references = [info['row'] for info in concepts.values()]
    buckets = {}
    for source in matrix.to_dict('records'):
        record = dict(source)
        if occurrence_mode is not None and occurrence_number(occurrence_mode) is not None and 'OCCURRENCE' not in record:
            record['OCCURRENCE'] = occurrence_number(occurrence_mode)
        row = _scoped_row(_canonical_row(record, references=references), references)
        if row is None or _key(row) not in concepts:
            continue
        label = str(source.get('cluster','')).strip()
        if label.isdigit():
            label = 'C' + label
        elif label.lower().startswith('cluster_'):
            label = 'C' + label.split('_',1)[1]
        if label not in stats:
            continue
        median = _overlap_number(source.get('time_median',source.get('median_days')))
        prevalence = _overlap_number(source.get('prevalence'))
        if prevalence is not None:
            prevalence = prevalence*100 if prevalence<=1 else prevalence
            if not 0<=prevalence<=100:
                prevalence = None
        buckets.setdefault((label,_key(row)),[]).append((median,prevalence))
    for (label,identity), values in buckets.items():
        median,prevalence = values[0]
        if median is not None and prevalence is not None and all(value==values[0] for value in values):
            stats[label][identity] = dict(median=median,prevalence=prevalence)
    return stats, True


def _trajectory_weighted_overall(concepts, cluster_stats, cluster_counts):
    """Retain the existing weighted-cluster definition of the Overall column."""
    result = {}
    for identity in concepts:
        values = [(stats[identity],cluster_counts[label]) for label,stats in cluster_stats.items()
                  if identity in stats and cluster_counts[label]>0]
        weight = sum(count for _,count in values)
        if weight:
            result[identity] = dict(median=sum(row['median']*count for row,count in values)/weight,
                prevalence=sum(row['prevalence']*count for row,count in values)/weight)
    return result


def _trajectory_plot(concepts, overall, clusters, labels, counts, minimum, ordering, selected):
    return _create_trajectory_rank_matrix(concept_info=concepts,
        overall_order=_sort_trajectory_items(overall,concepts,min_prevalence_pct=minimum),
        cluster_orders={label:_sort_trajectory_items(clusters[label],concepts,min_prevalence_pct=minimum) for label in labels},
        cluster_labels=labels,cluster_counts=counts,min_prevalence_pct=minimum,
        ordering_mode=ordering,preferred_cluster=selected)


def create_trajectory_plot(clustering_results, data_patients, heritage_groups_order, active_concept_ids,
                           min_prevalence_pct=0, ordering_mode='order', selected_cluster=None, occurrence_mode=None):
    """Render exact clinical/occurrence rows using saved cluster metrics first.

    Without a cluster summary, retain the patient fallback's median-first timing
    definition; source records are scoped and duplicate timestamps are distinct
    only once per person. Overall keeps its existing weighted-cluster method
    whenever saved cluster statistics are available.
    """
    from data.occurrences import patient_rows_for_concept, event_times
    assignments = clustering_results.get('patient_assignments',[])
    assignments = assignments.copy() if isinstance(assignments,pd.DataFrame) else pd.DataFrame(assignments)
    if assignments.empty:
        figure = go.Figure()
        figure.update_layout(height=200,annotations=[dict(text='No clustering data available',x=.5,y=.5,
            xref='paper',yref='paper',showarrow=False)])
        return figure
    concepts = _trajectory_concepts(heritage_groups_order,active_concept_ids)
    labels = [f'C{index+1}' for index in range(clustering_results.get('optimal_cluster_count',2))]
    person = 'patient_id' if 'patient_id' in assignments else 'PERSON_ID'
    members = {label:set(assignments.loc[assignments.cluster.astype(str).eq(label),person].astype(str)) for label in labels}
    counts = {label:len(people) for label,people in members.items()}
    matrix = clustering_results.get('summary_matrix',[])
    matrix = matrix if isinstance(matrix,pd.DataFrame) else pd.DataFrame(matrix)
    clusters, recorded = _trajectory_cluster_stats(matrix,concepts,labels,occurrence_mode)
    population = set(assignments[person].astype(str))
    if recorded:
        overall = _trajectory_weighted_overall(concepts,clusters,counts)
    else:
        target = data_patients.loc[data_patients.COHORT_DEFINITION_ID.astype(str).isin(['target','2'])].copy()
        target['PERSON_ID'] = target.PERSON_ID.astype(str)
        if 'PREVALENCE' in target:
            target = target.loc[pd.to_numeric(target.PREVALENCE,errors='coerce').gt(0)]
        per_concept = {}
        for identity, info in concepts.items():
            selected = patient_rows_for_concept(target,info['row'])
            times = {}
            for row in selected.to_dict('records'):
                times.setdefault(row['PERSON_ID'],set()).update(event_times(row['TIME_TO_EVENT']))
            per_concept[identity] = {person:min(values) for person,values in times.items() if values}
        def patient_stats(people):
            result = {}
            for identity,times in per_concept.items():
                observed = [time for person,time in times.items() if person in people]
                if observed:
                    result[identity] = dict(median=float(np.median(observed)),prevalence=len(observed)/len(people)*100)
            return result
        clusters = {label:patient_stats(people) for label,people in members.items()}
        overall = patient_stats(population)
    return _trajectory_plot(concepts,overall,clusters,labels,counts,min_prevalence_pct,ordering_mode,selected_cluster)


def _overlap_rows(heritage_groups_order, active_concept_ids):
    """Keep every displayed clinical/occurrence key independent of its label."""
    from callbacks.composite_cluster_columns import _canonical_row
    import json
    rows = []
    seen = set()
    active = {_normalize_concept_id(value) for value in active_concept_ids}
    for heritage, concepts in heritage_groups_order.items():
        for source in concepts:
            row = _canonical_row(source, heritage)
            if row['CONCEPT_ID'] not in active and row['_raw_id'] not in active:
                continue
            if row['ABSTRACTION_LEVEL'] is None:
                row['ABSTRACTION_LEVEL'] = '-1'
            key = (row['CONCEPT_ID'], row['ABSTRACTION_LEVEL'], row['HERITAGE'], row['OCCURRENCE'])
            identity = json.dumps(key, separators=(',', ':'))
            if identity in seen:
                continue
            seen.add(identity)
            name = source.get('CONCEPT_NAME') or source.get('concept_name') or row['CONCEPT_ID']
            flag = source.get('IS_ORDINAL', source.get('is_ordinal', False))
            derived = flag.strip().lower() in {'true','1','yes'} if isinstance(flag,str) else bool(flag) if pd.notna(flag) else False
            if derived and row['OCCURRENCE'] is not None:
                number = row['OCCURRENCE']
                suffix = {1:'st',2:'nd',3:'rd'}.get(number,'th')
                name = f'{name} ({number}{suffix})'
            row.update(identity=identity, name=name, heritage=row['HERITAGE'], key=key)
            rows.append(row)
    return rows


def _overlap_number(value):
    try:
        value = float(value)
        return value if np.isfinite(value) else None
    except (TypeError, ValueError, OverflowError):
        return None


def _overlap_count(value):
    value = _overlap_number(value)
    return int(value) if value is not None and value >= 0 and value.is_integer() else None


def _overlap_legacy_count(value, minimum):
    """A legacy count at the rounding floor cannot establish actual support."""
    count = _overlap_count(value)
    if count == 0:
        return 0
    if count is None or minimum is None or minimum > 1 and count <= minimum:
        return None
    return count


def highlight_overlap_concept(figure, identity=None):
    """Outline a stable concept's row AND column without hover-catching traces."""
    figure = go.Figure(figure)
    metadata = dict(figure.layout.meta or {})
    identities = metadata.get('overlap_concept_ids', [])
    shapes = []
    if identity in identities:
        common = dict(type='rect', xref='x', yref='y', fillcolor='rgba(0,0,0,0)',
                      line=dict(color='#20252A', width=2), layer='above', editable=False)
        shapes = [dict(common, name='overlap-selected-row', x0=identities[0], x1=identities[-1],
                       y0=identity, y1=identity, x0shift=-.5, x1shift=.5, y0shift=-.5, y1shift=.5),
                  dict(common, name='overlap-selected-column', x0=identity, x1=identity,
                       y0=identities[0], y1=identities[-1], x0shift=-.5, x1shift=.5, y0shift=-.5, y1shift=.5)]
    else:
        identity = None
    metadata['overlap_selected_concept'] = identity
    figure.update_layout(shapes=shapes, meta=metadata)
    return figure


def overlap_click_selection(click_data, figure, study=None):
    """Read the clicked ROW identity from data, never from a label or index."""
    metadata = (figure or {}).get('layout', {}).get('meta', {})
    identities = metadata.get('overlap_concept_ids', [])
    points = (click_data or {}).get('points', [])
    value = points[0].get('customdata') if points else None
    # Dash omits array-valued heatmap point fields in clickData. The actual
    # categorical y coordinate therefore IS the stable row identity, with only
    # the readable label supplied through ticktext. No row-index fallback.
    identity = value[0] if isinstance(value, (tuple,list)) and len(value) >= 2 else points[0].get('y') if points else None
    return {'study':study, 'concept':identity} if identity in identities else None


def _overlap_figure(rows, diagonals, pairs, selected_group, selected_concept=None, coverage=None):
    """Draw phi above and the overlap coefficient below the diagonal."""
    n = len(rows)
    if not n:
        figure = go.Figure()
        figure.add_annotation(text='No overlap data available', x=.5, y=.5, xref='paper', yref='paper', showarrow=False)
        figure.update_layout(height=200, meta={'overlap_concept_ids':[]})
        return highlight_overlap_concept(figure), []
    ids = [row['identity'] for row in rows]
    # Disambiguation labels use readable clinical scope, never private JSON IDs.
    tags = [row['CONCEPT_ID'] if sum(other['CONCEPT_ID']==row['CONCEPT_ID'] for other in rows)==1 else
            f"{row['CONCEPT_ID']}; {row['HERITAGE']}; L{row['ABSTRACTION_LEVEL']}; N{row['OCCURRENCE'] or 'all'}" for row in rows]
    info = {tag:row for tag,row in zip(tags,rows)}
    x_labels = _deduplicate_axis_labels([row['name'][:30] for row in rows], tags, info)
    y_labels = _deduplicate_axis_labels([row['name'][:60] for row in rows], tags, info)
    matrix = np.full((n,n), np.nan)
    diagonal = np.full((n,n), np.nan)
    hover, custom = [], []
    annotations, table = [], []
    missing_concepts, missing_pairs = set(), 0
    def number(value, digits=2):
        return 'NA' if value is None else f'{value:.{digits}f}'
    def count(value):
        return 'NA' if value is None else str(int(value))
    for i, first in enumerate(rows):
        hover_row, custom_row = [], []
        for j, second in enumerate(rows):
            custom_row.append([first['identity'], second['identity']])
            if i == j:
                values = diagonals.get(first['identity'], {})
                available = first['identity'] in diagonals
                if not available:
                    missing_concepts.add(first['identity'])
                prevalence = _overlap_number(values.get('prevalence'))
                permitted = _overlap_count(values.get('patient_count'))
                diagonal[i,i] = prevalence if prevalence is not None else np.nan
                matrix[i,i] = .5
                printed = 'NA' if prevalence is None else f'{prevalence:.0%}'
                text = f"<b>{first['name']}</b><br>Prevalence: {'NA' if prevalence is None else f'{prevalence:.2%}'}"
                if permitted is not None:
                    text += f'<br>Patients: {permitted}'
                elif available:
                    text += '<br>Patient count withheld or unavailable in saved summary'
                if not available:
                    text += '<br>Not computed in saved summary'
            else:
                key = tuple(sorted((first['identity'],second['identity'])))
                values = pairs.get(key, {})
                available = key in pairs
                phi = _overlap_number(values.get('phi_correlation'))
                coefficient = _overlap_number(values.get('overlap_coefficient'))
                numerator = _overlap_count(values.get('co_occurrence'))
                denominator = _overlap_count(values.get('smaller_concept_count'))
                status = ('Not computed in saved summary' if not available else
                          'Undefined: smaller concept has no patients' if denominator == 0 else
                          'Withheld or unavailable in saved summary' if coefficient is None else 'Available')
                printed = number(phi if i < j else coefficient)
                matrix[i,j] = ((phi+1)/2)*.49 if i < j and phi is not None else .51+coefficient*.49 if i > j and coefficient is not None else np.nan
                text = (f"<b>A:</b> {first['name']}<br><b>B:</b> {second['name']}<br><br>"
                        f"Correlation (Phi): {number(phi)}<br>Overlap coefficient: {number(coefficient)}<br>"
                        f"Co-occur (n): {count(numerator)}<br>Smaller concept (n): {count(denominator)}")
                if status != 'Available':
                    text += f'<br>{status}'
                if i < j:
                    missing_pairs += int(not available)
                    table.append({'Concept 1':first['name'], 'Concept 2':second['name'],
                        'Correlation':phi, 'Overlap coefficient':coefficient,
                        'Co-occur':numerator, 'Smaller concept':denominator,
                        'Jaccard':_overlap_number(values.get('jaccard')), 'Total':_overlap_count(values.get('union')),
                        'Availability':status})
            hover_row.append(text)
            annotations.append(dict(x=second['identity'], y=first['identity'], text=printed, showarrow=False, font=dict(size=9,color='black')))
        hover.append(hover_row)
        custom.append(custom_row)
    colors = [[0.,'rgb(178,24,43)'],[.1225,'rgb(239,138,98)'],[.245,'white'],[.3675,'rgb(103,169,207)'],
              [.49,'rgb(33,102,172)'],[.5,'white'],[.51,'white'],[.7,'rgb(217,240,211)'],[.85,'rgb(116,196,118)'],[1.,'rgb(35,139,69)']]
    figure = go.Figure(go.Heatmap(z=matrix, x=ids, y=ids, colorscale=colors,
        zmin=0,zmax=1,text=hover,customdata=custom,hoverinfo='text',showscale=False,hoverongaps=True,zsmooth=False))
    # The diagonal has its own sand fill and the same permitted-count hover.
    figure.add_trace(go.Heatmap(z=diagonal,x=ids,y=ids,
        colorscale=[[0.,'rgb(224,205,162)'],[1.,'rgb(224,205,162)']],zmin=0,zmax=1,
        text=hover, customdata=custom, hoverinfo='text',showscale=False,hoverongaps=False,zsmooth=False))
    pixels=max(260,n*46)
    left=min(520,max(180,int(max(map(len,y_labels))*5.5)))
    title='Concept Co-occurrence - '+('Overall' if selected_group=='overall' else 'Cluster '+str(selected_group).replace('cluster_','').lstrip('C'))
    figure.update_layout(title=dict(text=title+'<br><sup>Upper △: Correlation (Phi) | Lower △: Overlap coefficient | Diagonal: Prevalence</sup>',x=.5,font=dict(size=14)),
        width=left+pixels+50,height=60+pixels+150,margin=dict(l=left,r=50,t=60,b=150),annotations=annotations,
        xaxis=dict(type='category',categoryorder='array',categoryarray=ids,tickmode='array',tickvals=ids,ticktext=x_labels,tickangle=45,range=[-.5,n-.5],constrain='domain'),
        yaxis=dict(type='category',categoryorder='array',categoryarray=ids,tickmode='array',tickvals=ids,ticktext=y_labels,range=[n-.5,-.5],scaleanchor='x',scaleratio=1,constrain='domain'),
        meta={'overlap_concept_ids':ids,'overlap_metric':'overlap_coefficient',
              'overlap_not_computed_concepts':len(missing_concepts), 'overlap_not_computed_pairs':missing_pairs,
              'overlap_coverage':coverage or {}})
    table.sort(key=lambda row:(row['Correlation'] is None,-abs(row['Correlation']) if row['Correlation'] is not None else 0))
    return highlight_overlap_concept(figure,selected_concept),table


def create_overlap_plot(clustering_results, data_patients, heritage_groups_order, active_concept_ids,
                        selected_group='overall', metric='overlap', selected_concept=None):
    """Compute distinct-patient overlap in this comparison and occurrence view.

    ``metric`` is retained for old callers; triangles always show phi/overlap.
    The legacy population rule is retained: Overall uses target patients present
    in retained records; a cluster uses its assignment members, including members
    without a displayed concept. Original cohort membership is not substituted.
    """
    from data.occurrences import patient_rows_for_concept
    if data_patients is None or data_patients.empty:
        return _overlap_figure([], {}, {}, selected_group)
    rows = _overlap_rows(heritage_groups_order, active_concept_ids)
    target = data_patients.loc[data_patients.COHORT_DEFINITION_ID.astype(str).isin(['target','2'])].copy()
    target['COHORT_DEFINITION_ID']='target'
    assignments=clustering_results.get('patient_assignments',[]) if clustering_results else []
    assignments=pd.DataFrame(assignments) if isinstance(assignments,list) else assignments
    population=set(target.PERSON_ID.astype(str))
    if selected_group!='overall':
        label=str(selected_group).replace('cluster_','C')
        person='patient_id' if assignments is not None and 'patient_id' in assignments else 'PERSON_ID'
        population=(set(assignments.loc[assignments.cluster.astype(str).eq(label),person].astype(str))
                    if assignments is not None and not assignments.empty else set())
    target['PERSON_ID']=target.PERSON_ID.astype(str)
    people={row['identity']:set(patient_rows_for_concept(target,row).PERSON_ID.astype(str)) & population for row in rows}
    diagonal={key:{'patient_count':len(ids),'prevalence':len(ids)/len(population) if population else None} for key,ids in people.items()}
    pairs={}
    for i,first in enumerate(rows):
        for second in rows[i+1:]:
            a,b=people[first['identity']],people[second['identity']]
            shared,union=len(a&b),len(a|b)
            smaller=min(len(a),len(b))
            n10,n01=len(a-b),len(b-a)
            n00=len(population)-shared-n10-n01
            denominator=np.sqrt(float((shared+n10)*(shared+n01)*(n00+n10)*(n00+n01)))
            pairs[tuple(sorted((first['identity'],second['identity'])))]=dict(
                overlap_coefficient=shared/smaller if smaller else None,co_occurrence=shared,
                smaller_concept_count=smaller,jaccard=shared/union if union else 0.,union=union,
                phi_correlation=(shared*n00-n10*n01)/denominator if denominator else 0.)
    return _overlap_figure(rows,diagonal,pairs,selected_group,selected_concept)


def create_trajectory_plot_from_summary(clustering_results, clustering_summary_matrix, heritage_groups_order,
                                        active_concept_ids, min_prevalence_pct=0, ordering_mode='order',
                                        selected_cluster=None, occurrence_mode=None):
    """Render each clinical/occurrence key from its own recorded cluster rows."""
    concepts = _trajectory_concepts(heritage_groups_order,active_concept_ids)
    labels = [f'C{index+1}' for index in range(clustering_results.get('optimal_cluster_count',2))]
    source_counts = clustering_results.get('cluster_counts',{})
    counts = {}
    for label in labels:
        try:counts[label] = int(source_counts.get(label,1))
        except (ValueError,TypeError):counts[label] = 1
    clusters,_ = _trajectory_cluster_stats(clustering_summary_matrix,concepts,labels,occurrence_mode)
    overall = _trajectory_weighted_overall(concepts,clusters,counts)
    return _trajectory_plot(concepts,overall,clusters,labels,counts,min_prevalence_pct,ordering_mode,selected_cluster)


def create_overlap_plot_from_summary(clustering_results, pairwise_overlap_df, heritage_groups_order,
                                     active_concept_ids, selected_group='overall', summary_metadata=None,
                                     selected_concept=None):
    """Use recorded, permitted group counts; legacy Jaccard never substitutes."""
    from callbacks.composite_cluster_columns import _canonical_row, _scoped_row, _key
    from data.occurrences import occurrence_number
    rows=_overlap_rows(heritage_groups_order,active_concept_ids)
    if pairwise_overlap_df is None:
        pairwise_overlap_df=pd.DataFrame()
    metadata=summary_metadata or {}
    minimum=_overlap_count(metadata.get('min_cell_count',pairwise_overlap_df.attrs.get('min_cell_count')))
    mode=metadata.get('occurrence_mode',pairwise_overlap_df.attrs.get('occurrence_mode','all'))
    number=occurrence_number(mode)
    references=[_canonical_row(row) for row in rows]
    by_key={row['key']:row['identity'] for row in rows}
    group=str(selected_group).replace('cluster_','C')
    data=pairwise_overlap_df.loc[pairwise_overlap_df['group'].astype(str).eq(group)] if 'group' in pairwise_overlap_df else pd.DataFrame()
    diagonals={}; pair_sources={}; diagonal_sources={}
    def identity(record,side):
        source={'CONCEPT_ID':record.get(f'concept_id_{side}')}
        for field in ('ABSTRACTION_LEVEL','HERITAGE'):
            column=f'{field.lower()}_{side}'
            if column in record:
                source[field]=record[column]
        occurrence=f'occurrence_{side}'
        if occurrence in record:
            source['OCCURRENCE']=record[occurrence]
        elif number is not None:
            source['OCCURRENCE']=number
        result=_scoped_row(_canonical_row(source,references=references),references)
        return by_key.get(_key(result)) if result is not None else None
    for record in data.to_dict('records'):
        first,second=identity(record,1),identity(record,2)
        if first is None or second is None:
            continue
        if first==second:
            permitted=(_overlap_count(record['patient_count_permitted']) if 'patient_count_permitted' in record
                       else _overlap_legacy_count(record.get('patient_count'),minimum))
            diagonal_sources.setdefault(first,[]).append(dict(patient_count=permitted,prevalence=_overlap_number(record.get('prevalence'))))
        else:
            pair_sources.setdefault(tuple(sorted((first,second))),[]).append(record)
    def consistent(values):
        first=values[0]
        return first if all(value==first for value in values) else None
    for identity_,records in diagonal_sources.items():
        diagonals[identity_]={field:consistent([record[field] for record in records]) for field in ('patient_count','prevalence')}
    pairs={}
    for key,records in pair_sources.items():
        values=[]
        for record in records:
            numerator=(_overlap_count(record['co_occurrence_permitted']) if 'co_occurrence_permitted' in record
                       else _overlap_legacy_count(record.get('co_occurrence'),minimum))
            if 'smaller_concept_count' in record:
                denominator=_overlap_count(record['smaller_concept_count'])
            else:
                counts=[diagonals.get(identity_,{}).get('patient_count') for identity_ in key]
                denominator=min(counts) if all(value is not None for value in counts) else None
            coefficient=None
            if numerator is not None and denominator is not None and denominator>0 and numerator<=denominator:
                if 'overlap_coefficient' in record:
                    stored=_overlap_number(record['overlap_coefficient'])
                    if stored is not None and 0<=stored<=1 and np.isclose(stored,numerator/denominator):
                        coefficient=stored
                else:
                    coefficient=numerator/denominator
            values.append(dict(overlap_coefficient=coefficient,co_occurrence=numerator,smaller_concept_count=denominator,
                phi_correlation=_overlap_number(record.get('phi_correlation')),jaccard=_overlap_number(record.get('jaccard')),
                union=_overlap_legacy_count(record.get('union'),minimum)))
        pairs[key]={field:consistent([record[field] for record in values]) for field in values[0]}
    return _overlap_figure(rows,diagonals,pairs,selected_group,selected_concept,
                           coverage=pairwise_overlap_df.attrs.get('pairwise_coverage'))
