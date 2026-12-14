"""
Age statistics and plot visualization.
"""

from typing import Dict, List, Optional, Tuple, Set
import numpy as np
import pandas as pd
import plotly.graph_objects as go
from plotly.subplots import make_subplots
from scipy import stats

from data.occurrences import patient_rows_for_concept
from plots.prevalence import prevalence_key, prevalence_entry, prevalence_aliases
from utils.helpers import normalize_concept_id
from config.constants import HERITAGE_ORDER


def _finite_number(value):
    try:
        value = float(value)
    except (TypeError, ValueError):
        return None
    return value if np.isfinite(value) else None


def age_stat_aliases(values):
    """Keep old three-part lookups only when they identify one full family."""
    result = prevalence_aliases(values)
    for key, value in list(result.items()):
        if len(key) == 3 and key[1] is not None and str(key[1]).lstrip('-').isdigit():
            integer = int(key[1])
            if str(integer) == str(key[1]):
                result[(key[0], integer, key[2])] = value
    return result


def age_stat_entry(values, row, heritage=None, reference_rows=None):
    """Resolve exact clinical scope; ambiguous older aliases remain unavailable."""
    key = prevalence_key(row, heritage)
    if reference_rows is not None:
        for candidate in values:
            if (len(candidate) == 4 and candidate[0] == key[0] and candidate[3] == key[3]
                    and any(value is None for value in candidate[1:3])
                    and all(a is None or b is None or a == b for a,b in zip(candidate[1:3],key[1:3]))):
                families = {prevalence_key(source) for source in reference_rows
                            if prevalence_key(source)[0] == candidate[0] and prevalence_key(source)[3] == candidate[3]
                            and all(a is None or b is None or a == b
                                    for a,b in zip(candidate[1:3],prevalence_key(source)[1:3]))}
                if len(families) > 1:
                    return None
    if reference_rows is not None and not any(len(candidate) == 4 and candidate[0] == key[0]
                                              and candidate[3] == key[3] for candidate in values):
        families = {prevalence_key(source) for source in reference_rows
                    if prevalence_key(source)[0] == key[0] and prevalence_key(source)[2:] == key[2:]}
        if len(families) > 1:
            return None
    return prevalence_entry(values, row, heritage)


def calculate_age_stats(
    active_concepts: List[Dict], data_patients: pd.DataFrame, data_initial: pd.DataFrame,
    data_person: pd.DataFrame, heritage_groups_order: Dict[str, List[Dict]],
    filter_patient_ids: Optional[Set] = None, *, _clamp_ci: bool = True,
) -> Dict[Tuple, Dict]:
    """Calculate ages at target index for each complete clinical occurrence key.

    The global interval keeps its existing bounds; cluster callers retain their
    existing unbounded interval by passing the internal ``_clamp_ci=False``.
    """
    if data_patients.empty or data_initial.empty or data_person.empty:
        return {}
    target = data_patients.loc[data_patients.COHORT_DEFINITION_ID.astype(str) == 'target'].copy()
    if 'CONCEPT_ID' not in target:
        return {}
    if filter_patient_ids is not None:
        members = {normalize_concept_id(value) for value in filter_patient_ids if pd.notna(value)}
        target = target.loc[target.PERSON_ID.map(normalize_concept_id).isin(members)]
    initial = data_initial.loc[data_initial.COHORT_DEFINITION_ID.astype(str) == 'target']
    initial_map = {normalize_concept_id(person): date for person,date in
                   zip(initial.SUBJECT_ID, initial.COHORT_START_DATE) if pd.notna(person)}
    birth_map = {normalize_concept_id(person): year for person,year in
                 zip(data_person.PERSON_ID, data_person.YEAR_OF_BIRTH) if pd.notna(person)}
    result = {}
    for heritage, items in heritage_groups_order.items():
        for item in items:
            key = prevalence_key(item, heritage)
            row = {**item, 'CONCEPT_ID': key[0], 'ABSTRACTION_LEVEL': key[1], 'HERITAGE': key[2],
                   'OCCURRENCE': int(key[3]) if key[3] is not None else None}
            selected = patient_rows_for_concept(target, row)
            ages = []
            for person in {normalize_concept_id(value) for value in selected.PERSON_ID if pd.notna(value)}:
                year, date = birth_map.get(person), initial_map.get(person)
                if year is None or pd.isna(year) or date is None or pd.isna(date):
                    continue
                try:
                    age = pd.to_datetime(date).year - int(year)
                    if 0 <= age <= 150:
                        ages.append(age)
                except (ValueError, TypeError, AttributeError):
                    continue
            if not ages:
                continue
            mean = float(np.mean(ages))
            deviation = float(np.std(ages, ddof=1)) if len(ages) > 1 else 0.
            if len(ages) > 1:
                margin = stats.t.ppf(.975, len(ages)-1) * deviation / np.sqrt(len(ages))
                low, high = mean-margin, mean+margin
                if _clamp_ci:
                    low, high = max(0.,low), min(120.,high)
            else:
                low = high = mean
            result[key] = dict(mean_age=mean,ci_low=low,ci_high=high,n=len(ages),std=deviation)
    return age_stat_aliases(result)


def create_age_plot(
    heritage_groups_order: Dict[str, List[Dict]],
    age_stats: Dict[Tuple, Dict],
    overall_avg_age: Optional[float] = None,
    cluster_age_stats: Optional[Dict[Tuple, Dict]] = None,
    show_cluster_overlay: bool = False,
    show_error_bars: bool = True
) -> go.Figure:
    """
    Create an age plot showing average age for each concept.
    
    Args:
        heritage_groups_order: Dictionary mapping heritage to list of items in display order
        age_stats: Dictionary mapping (heritage, concept_id, ordinal) -> age statistics
        overall_avg_age: Overall average age for the study (used to determine significance)
        cluster_age_stats: Optional cluster-specific age statistics (same format as age_stats)
        show_cluster_overlay: Whether to show cluster overlay points
        show_error_bars: Whether to show error bars (False for summary mode)
        
    Returns:
        Plotly figure with age plot
    """
    if not age_stats:
        fig = go.Figure()
        fig.add_annotation(
            text="No age data available.",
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
    
    # Helper function to normalize concept ID
    def _normalize_concept_id(concept_id):
        if concept_id is None:
            return None
        concept_id_str = str(concept_id).strip().replace(".0", "")
        if not concept_id_str or concept_id_str.lower() == "nan":
            return None
        try:
            return int(concept_id_str)
        except (ValueError, TypeError):
            return concept_id_str
    
    reference_rows = [{**item, "HERITAGE": heritage} for heritage,items in heritage_groups_order.items() for item in items]

    # Get heritages in order (only those that have data)
    heritages_with_data = [h for h in HERITAGE_ORDER if h in heritage_groups_order]
    
    # First pass: Calculate overall average age and determine x-axis range
    all_ages = []
    reference_ages = []
    all_ci_lows = []
    all_ci_highs = []
    
    for heritage, items in heritage_groups_order.items():
        for item in items:
            is_ordinal_item = item.get("is_ordinal", False)
            heritage_key = heritage or "unknown"
            
            if is_ordinal_item:
                concept_id_key = _normalize_concept_id(item.get("original_concept_id"))
            else:
                concept_id_key = _normalize_concept_id(
                    item.get("concept_id") or item.get("_concept_id")
                )
            
            lookup_key_int = (heritage_key, concept_id_key, item.get("ordinal", 0))
            lookup_key_str = (heritage_key, str(concept_id_key), item.get("ordinal", 0))
            stats = age_stat_entry(age_stats, item, heritage, reference_rows)
            
            if stats:
                for value in [stats.get("mean_age")]:
                    if _finite_number(value) is not None:
                        all_ages.append(float(value))
                        reference_ages.append(float(value))
                for name, values in (("ci_low", all_ci_lows), ("ci_high", all_ci_highs)):
                    value = _finite_number(stats.get(name))
                    if value is not None:
                        values.append(value)
                if show_cluster_overlay and cluster_age_stats:
                    cluster = age_stat_entry(cluster_age_stats, item, heritage, reference_rows)
                    if cluster:
                        for name, values in (("mean_age", all_ages), ("ci_low", all_ci_lows), ("ci_high", all_ci_highs)):
                            value = _finite_number(cluster.get(name))
                            if value is not None:
                                values.append(value)
    
    if not all_ages:
        fig = go.Figure()
        fig.add_annotation(
            text="No age data available.",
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
    
    # Include a supplied reference line in the displayed range.
    overall_avg_age = _finite_number(overall_avg_age)
    if overall_avg_age is None:
        overall_avg_age = np.mean(reference_ages) if reference_ages else None
    if overall_avg_age is not None:
        all_ages.append(overall_avg_age)
    
    # Determine x-axis range (include all data points and CIs with some padding)
    min_age = min(min(all_ages), min(all_ci_lows)) if all_ci_lows else min(all_ages)
    max_age = max(max(all_ages), max(all_ci_highs)) if all_ci_highs else max(all_ages)
    age_range = max_age - min_age
    if age_range == 0:
        # If all ages are the same, add some padding
        x_min = min_age - 5
        x_max = max_age + 5
    else:
        x_min = min_age - age_range * 0.1  # 10% padding
        x_max = max_age + age_range * 0.1  # 10% padding
    
    # Calculate row heights: 30px per concept per heritage panel
    row_heights = [len(heritage_groups_order[h]) * 30 for h in heritages_with_data]
    
    # Create subplot figure
    fig = make_subplots(
        rows=len(heritages_with_data),
        cols=1,
        row_heights=row_heights,
        shared_xaxes=True,
        vertical_spacing=0.002,
        subplot_titles=([None] * len(heritages_with_data))
    )
    
    # Process each heritage
    for row_idx, heritage in enumerate(heritages_with_data, start=1):
        items_from_order = heritage_groups_order[heritage]
        
        for y_idx, item_from_order in enumerate(items_from_order):
            # Handle potential NaN values from concat
            is_ordinal_raw = item_from_order.get("is_ordinal")
            is_ordinal_item = bool(is_ordinal_raw) if is_ordinal_raw is not None and not pd.isna(is_ordinal_raw) else False
            
            heritage_key = heritage or "unknown"
            
            if is_ordinal_item:
                concept_id_key = _normalize_concept_id(item_from_order.get("original_concept_id"))
            else:
                concept_id_key = _normalize_concept_id(
                    item_from_order.get("concept_id") or item_from_order.get("_concept_id")
                )
            
            ordinal_raw = item_from_order.get("ordinal")
            ordinal_val = int(ordinal_raw) if ordinal_raw is not None and not pd.isna(ordinal_raw) else 0
            
            lookup_key_int = (heritage_key, concept_id_key, ordinal_val)
            lookup_key_str = (heritage_key, str(concept_id_key), ordinal_val)
            stats = age_stat_entry(age_stats, item_from_order, heritage, reference_rows)
            
            if not stats:
                continue
            
            mean_age = _finite_number(stats.get("mean_age"))
            if mean_age is None:
                continue
            ci_low = _finite_number(stats.get("ci_low"))
            ci_high = _finite_number(stats.get("ci_high"))
            has_ci = ci_low is not None and ci_high is not None and ci_low <= mean_age <= ci_high
            is_ordinal = is_ordinal_item  # Use the already-computed value
            
            # Determine if statistically significant (CI does not include overall average)
            # Gray if CI includes overall average (not significant), blue if it doesn't (significant)
            is_significant = False
            if has_ci and overall_avg_age is not None:
                # Check if overall average is within the CI
                # If ci_low <= overall_avg_age <= ci_high, then NOT significant (gray)
                # Otherwise, significant (blue)
                if ci_low <= overall_avg_age <= ci_high:
                    is_significant = False  # Gray - CI includes overall average
                else:
                    is_significant = True  # Blue - CI does NOT include overall average
            
            # Configure visual properties
            # Blue if significant (CI doesn't include overall average), gray if not significant
            # Different marker style for ordinals: hollow/outlined markers
            if is_ordinal:
                color = "#2E86AB" if is_significant else "#666666"  # Blue if significant, gray if not
                error_bar_width = 1.5  # Thinner for ordinals
                marker_symbol = "square"  # Square marker for ordinals
                # Hollow marker: white fill with colored border
                marker_line_width = 2
                marker_fill_color = "white"
            else:
                color = "#2E86AB" if is_significant else "#666666"  # Blue if significant, gray if not
                error_bar_width = 2  # Normal width for main concepts
                marker_symbol = "circle"  # Circle for main concepts
                # Filled marker
                marker_line_width = 1
                marker_fill_color = color
            
            # Determine y position - nudge "All" down if showing cluster overlay
            y_nudge = 0.15 if show_cluster_overlay else 0
            y_pos_all = y_idx + y_nudge  # "All" is nudged down
            
            # Set opacity based on overlay mode
            opacity_all = 0.4 if show_cluster_overlay else 1.0
            
            # Add point with optional error bars for "All" data
            scatter_kwargs = dict(
                x=[mean_age],
                y=[y_pos_all],
                mode='markers',
                marker=dict(
                    size=8,
                    color=marker_fill_color,
                    symbol=marker_symbol,
                    line=dict(width=marker_line_width, color=color),
                    opacity=opacity_all
                ),
                showlegend=False,
                hovertemplate=(f"All - Age: {mean_age:.1f} years"
                               + (f"<br>95% CI: [{ci_low:.1f}, {ci_high:.1f}]" if has_ci else "")
                               + "<extra></extra>"),
                opacity=opacity_all
            )
            
            # Only add error bars if requested
            if show_error_bars and has_ci:
                scatter_kwargs["error_x"] = dict(
                    type='data',
                    symmetric=False,
                    array=[ci_high - mean_age],
                    arrayminus=[mean_age - ci_low],
                    color=color,
                    width=error_bar_width
                )
            
            fig.add_trace(go.Scatter(**scatter_kwargs), row=row_idx, col=1)
            
            # Add cluster overlay point if available
            if show_cluster_overlay and cluster_age_stats:
                cluster_stats = age_stat_entry(cluster_age_stats, item_from_order, heritage, reference_rows)
                if cluster_stats and _finite_number(cluster_stats.get("mean_age")) is not None:
                    cluster_mean = _finite_number(cluster_stats.get("mean_age"))
                    cluster_ci_low = _finite_number(cluster_stats.get("ci_low"))
                    cluster_ci_high = _finite_number(cluster_stats.get("ci_high"))
                    cluster_has_ci = (cluster_ci_low is not None and cluster_ci_high is not None
                                      and cluster_ci_low <= cluster_mean <= cluster_ci_high)
                    
                    # Nudge cluster point up
                    y_pos_cluster = y_idx - y_nudge
                    
                    # Red color for cluster
                    cluster_color = "#E74C3C"
                    
                    cluster_scatter_kwargs = dict(
                        x=[cluster_mean],
                        y=[y_pos_cluster],
                        mode='markers',
                        marker=dict(
                            size=8,
                            color=cluster_color if not is_ordinal else "white",
                            symbol=marker_symbol,
                            line=dict(width=2, color=cluster_color)
                        ),
                        showlegend=False,
                        hovertemplate=(f"Cluster - Age: {cluster_mean:.1f} years"
                                       + (f"<br>95% CI: [{cluster_ci_low:.1f}, {cluster_ci_high:.1f}]" if cluster_has_ci else "")
                                       + "<extra></extra>")
                    )
                    
                    # Only add error bars if requested
                    if show_error_bars and cluster_has_ci:
                        cluster_scatter_kwargs["error_x"] = dict(
                            type='data',
                            symmetric=False,
                            array=[cluster_ci_high - cluster_mean],
                            arrayminus=[cluster_mean - cluster_ci_low],
                            color=cluster_color,
                            width=error_bar_width
                        )
                    
                    fig.add_trace(go.Scatter(**cluster_scatter_kwargs), row=row_idx, col=1)
            
    # Calculate total plot height
    plot_height = sum(row_heights) + (len(heritages_with_data) - 1) * 10 + 160
    
    # Update layout
    fig.update_layout(
        title="Average Age",
        height=plot_height,
        showlegend=False,
        plot_bgcolor="white",
        paper_bgcolor="white",
        margin=dict(l=50, r=50, t=80, b=25),
        dragmode=False,
        hovermode=False
    )
    
    # Update x-axes (shared, show age, with same range for all)
    # First, set the range for all x-axes to ensure they're shared
    for row_idx in range(1, len(heritages_with_data) + 1):
        fig.update_xaxes(
            title_text="Age (years)" if row_idx == len(heritages_with_data) else "",
            range=[x_min, x_max],  # Shared x-axis range
            fixedrange=True,
            row=row_idx,
            col=1
        )
    
    # Add vertical lines for overall average age after layout is set
    # Use shapes with row/col parameters for subplots
    for row_idx, heritage in enumerate(heritages_with_data, start=1):
        num_concepts = len(heritage_groups_order[heritage])
        
        # Add shape using row/col (Plotly should handle subplot references automatically)
        fig.add_shape(
            type="line",
            x0=overall_avg_age,
            x1=overall_avg_age,
            y0=-0.5,
            y1=num_concepts - 0.5,
            line=dict(color="gray", width=1, dash="dot"),
            layer="below",
            row=row_idx,
            col=1
        )
    
    # Update y-axes (no labels, same range as composite plot)
    for row_idx, heritage in enumerate(heritages_with_data, start=1):
        num_concepts = len(heritage_groups_order[heritage])
        fig.update_yaxes(
            tickmode='array',
            tickvals=list(range(num_concepts)),
            ticktext=[""] * num_concepts,
            range=[num_concepts - 0.5, -0.5],
            showticklabels=False,
            showgrid=False,
            title="",
            fixedrange=True,
            row=row_idx,
            col=1
        )
    
    return fig
