"""
Composite plot - Event occurrences visualization.
"""

from typing import Dict, List, Optional, Tuple
import logging
import json
import hashlib
from collections import OrderedDict
import numpy as np
import pandas as pd
import plotly.graph_objects as go
from plotly.subplots import make_subplots

from config.constants import (
    HERITAGE_ORDER,
    HERITAGE_COLORS,
    PIXELS_PER_CONCEPT,
    MIN_PLOT_AREA,
    TOP_MARGIN,
    BOTTOM_MARGIN,
    SMALL_GAP,
)
from utils.helpers import format_heritage_label, get_unique_occurrences
from data.timing import first_occurrence_events
from data.occurrences import occurrence_columns, row_occurrence, concept_row_key, patient_rows_for_concept, event_times

logger = logging.getLogger('ContrastViewer.composite')

# Cache for parsed KDE data to avoid repeated JSON parsing
# Key: hash of (concept_id, heritage, raw_json_string) or (concept_id, heritage)
# Value: tuple of (kde_x, kde_y) lists
_kde_data_cache: OrderedDict[str, Tuple[List, List]] = OrderedDict()
MAX_KDE_CACHE_SIZE = 1000  # Maximum number of cached KDE parsing results


def _active_concept_families(rows):
    """Only a visible parent in the same domain and level admits its children."""
    parents = {concept_row_key(row)[:3] for row in rows if not row.get("IS_ORDINAL", False)}
    return [row for row in rows
            if not row.get("IS_ORDINAL", False) or concept_row_key(row)[:3] in parents]


def _group_composite_rows(rows, median_field):
    """Order whole concept families, then place each parent's ranked children."""
    parents = {}
    for index, row in enumerate(rows):
        if not row.get("is_ordinal", False):
            parents.setdefault(concept_row_key(row)[:3], (index, row))

    families = {}
    for index, row in enumerate(rows):
        key = concept_row_key(row)[:3]
        parent_index, parent = parents.get(key, (index, row))
        median = parent.get(median_field)
        row["main_time_median"] = median
        heritage = row["heritage"]
        group = families.setdefault(heritage, {}).setdefault(key, {
            "median": median, "parent_index": parent_index, "rows": []})
        group["rows"].append(row)

    def family_order(group):
        try:
            median = float(group["median"])
        except (TypeError, ValueError):
            median = np.inf
        if not np.isfinite(median):
            median = np.inf
        # Preserve the parent's input order when medians tie, including zero.
        return median, group["parent_index"]

    result = {}
    for heritage, groups in families.items():
        ordered = []
        for group in sorted(groups.values(), key=family_order):
            ordered.extend(sorted(group["rows"], key=lambda row: (
                bool(row.get("is_ordinal", False)),
                row_occurrence(row) or 0)))
        result[heritage] = ordered
    return result


def _mapping_key(value):
    if value is None or pd.isna(value):
        return None
    text = str(value)
    return text[:-2] if text.endswith(".0") else text


def _mapping_lookup(mapping_data):
    """Keep scoped mapping provenance separate by domain and abstraction."""
    lookup = {}
    if mapping_data is not None:
        for row in mapping_data.to_dict("records"):
            concept = _mapping_key(row.get("NEW_CONCEPT_ID"))
            name = row.get("CONCEPT_NAME")
            source = _mapping_key(row.get("CONCEPT_ID"))
            if concept is None:
                continue
            if name is None or pd.isna(name) or not str(name):
                name = source
            if name is None:
                continue
            key = (concept, _mapping_key(row.get("ABSTRACTION_LEVEL", -1)),
                   _mapping_key(row.get("HERITAGE")))
            sources = lookup.setdefault(key, [])
            record = (source, str(name))
            if record not in sources:
                sources.append(record)
    return lookup


def _mapping_sources(lookup, concept, heritage, level=-1):
    concept, heritage, level = _mapping_key(concept), _mapping_key(heritage), _mapping_key(level)
    records = [record for key in ((concept, level, None), (concept, level, heritage))
               for record in lookup.get(key, [])]
    identities = {}
    for source, name in records:
        if source is not None:
            identities.setdefault(name, set()).add(source)
    result = []
    for source, name in records:
        label = f"{name} (concept {source})" if source is not None and len(identities.get(name, [])) > 1 else name
        if label not in result:
            result.append(label)
    return result


def _mapping_is_merge(lookup, concept, heritage, level=-1):
    concept, heritage, level = _mapping_key(concept), _mapping_key(heritage), _mapping_key(level)
    sources = {source for key in ((concept, level, None), (concept, level, heritage))
               for source, _ in lookup.get(key, []) if source is not None}
    return len(sources) > 1


def _parse_kde_with_cache(
    concept_id: str,
    heritage: Optional[str],
    time_kde_x: Optional[str],
    time_kde_y: Optional[str]
) -> Tuple[List, List]:
    """
    Parse KDE data with caching to avoid repeated JSON parsing.
    
    Args:
        concept_id: Concept ID (normalized string)
        heritage: Heritage string or None
        time_kde_x: JSON string or already-parsed list for KDE x-coordinates
        time_kde_y: JSON string or already-parsed list for KDE y-coordinates
    
    Returns:
        Tuple of (kde_x, kde_y) lists
    """
    global _kde_data_cache
    
    # Create cache key from concept_id, heritage, and raw JSON strings
    # Use hash of the JSON strings to handle large data efficiently
    heritage_str = str(heritage) if heritage and pd.notna(heritage) else "None"
    kde_x_str = str(time_kde_x) if time_kde_x is not None else ""
    kde_y_str = str(time_kde_y) if time_kde_y is not None else ""
    
    # Create deterministic cache key
    cache_key_parts = [concept_id, heritage_str, kde_x_str, kde_y_str]
    cache_key = hashlib.md5("|".join(cache_key_parts).encode()).hexdigest()
    
    # Check cache first
    if cache_key in _kde_data_cache:
        # Move to end (most recently used) for LRU behavior
        _kde_data_cache.move_to_end(cache_key)
        return _kde_data_cache[cache_key]
    
    # Parse JSON if needed
    kde_x = []
    kde_y = []
    try:
        # Check if time_kde_x exists and is not empty (handles both strings and numpy arrays)
        if time_kde_x is not None:
            if isinstance(time_kde_x, str):
                if len(time_kde_x) > 0:
                    kde_x = json.loads(time_kde_x)
            else:
                # Already parsed (numpy array or list) - check length safely
                try:
                    if len(time_kde_x) > 0:
                        kde_x = time_kde_x
                except (TypeError, ValueError):
                    pass
        # Check if time_kde_y exists and is not empty (handles both strings and numpy arrays)
        if time_kde_y is not None:
            if isinstance(time_kde_y, str):
                if len(time_kde_y) > 0:
                    kde_y = json.loads(time_kde_y)
            else:
                # Already parsed (numpy array or list) - check length safely
                try:
                    if len(time_kde_y) > 0:
                        kde_y = time_kde_y
                except (TypeError, ValueError):
                    pass
    except (json.JSONDecodeError, TypeError, ValueError) as e:
        logger.debug(f"Error parsing KDE data for concept {concept_id}: {e}")
        pass
    
    # Store in cache (LRU eviction)
    if len(_kde_data_cache) >= MAX_KDE_CACHE_SIZE:
        _kde_data_cache.popitem(last=False)  # Remove oldest (first) item
    
    _kde_data_cache[cache_key] = (kde_x, kde_y)
    _kde_data_cache.move_to_end(cache_key)
    
    return kde_x, kde_y


def wrap_text(text: str, max_chars: int = 45) -> str:
    """Wrap text with <br> for plotly display after max_chars characters."""
    if not text or len(text) <= max_chars:
        return text
    
    words = text.split(' ')
    lines = []
    current_line = []
    current_length = 0
    
    for word in words:
        if current_length + len(word) + 1 <= max_chars or not current_line:
            current_line.append(word)
            current_length += len(word) + 1
        else:
            lines.append(' '.join(current_line))
            current_line = [word]
            current_length = len(word)
    
    if current_line:
        lines.append(' '.join(current_line))
    
    return '<br>'.join(lines)


def create_composite_plot(
    active_concepts: List[Dict],
    data_patients: pd.DataFrame,
    dashboard_data: List[Dict],
    cluster_patient_ids: Optional[set] = None,
    show_all_background: bool = False,
    mapping_data: Optional[pd.DataFrame] = None,
    timing: str = "all"
) -> go.Figure:
    """
    Create the composite plot showing time_to_event distributions for active concepts.
    
    Args:
        active_concepts: List of active concept dictionaries from dashboard table (with _show=True)
        data_patients: DataFrame with patient data including TIME_TO_EVENT
        dashboard_data: Full dashboard data to get concept names and ordinals
        cluster_patient_ids: Optional set of patient IDs to filter for cluster view (foreground)
        show_all_background: If True and cluster_patient_ids provided, show background
                            as faded with cluster data overlaid
        mapping_data: Optional DataFrame with complementaryMappingTable data for hover tooltips
        timing: "all" for every retained occurrence, or "first" for each patient's
                first retained occurrence per concept and heritage. First timing
                excludes ordinal rows.
        
    Returns:
        Plotly figure with violin and box plots
    """
    active_concepts = occurrence_columns(pd.DataFrame(active_concepts)).to_dict("records")
    dashboard_data = occurrence_columns(pd.DataFrame(dashboard_data)).to_dict("records")
    if timing not in {"all", "first"}:
        raise ValueError("timing must be 'all' or 'first'.")
    if timing == "first":
        active_concepts = [row for row in active_concepts
                           if not row.get("IS_ORDINAL", False)]

    concept_mappings = _mapping_lookup(mapping_data)
    if not active_concepts or data_patients.empty:
        # Return empty figure
        fig = go.Figure()
        fig.add_annotation(
            text="No active concepts selected. Check concepts in the table to display them.",
            xref="paper", yref="paper",
            x=0.5, y=0.5, showarrow=False,
            font=dict(size=16, color="#666")
        )
        fig.update_layout(
            xaxis=dict(visible=False),
            yaxis=dict(visible=False),
            plot_bgcolor="white"
        )
        return fig, [], {}
    
    active_concepts = _active_concept_families(active_concepts)

    # Prepare data for plotting
    plot_data = []
    
    # Track seen concept keys to avoid duplicates
    seen_concept_keys = set()
    
    for concept_row in active_concepts:
        concept_id = concept_row.get("_concept_id") or concept_row.get("CONCEPT_ID")
        if concept_id is None:
            continue
        
        concept_id_str = str(concept_id)
        concept_info = concept_row
        
        concept_name = concept_info.get("CONCEPT_NAME", f"Concept {concept_id}")
        heritage = concept_info.get("HERITAGE")
        is_ordinal = concept_info.get("IS_ORDINAL", False)
        ordinal = row_occurrence(concept_info) or 0
        original_concept_id = concept_info.get("ORIGINAL_CONCEPT_ID", concept_id)
        
        event_row = {**concept_row, "OCCURRENCE": 1} if timing == "first" else concept_row
        concept_data = patient_rows_for_concept(data_patients, event_row)
        patient_time_map = {}
        for patient, records in concept_data.groupby("PERSON_ID", dropna=False, sort=False):
            values = [time for recorded in records.TIME_TO_EVENT for time in event_times(recorded)]
            if values:
                patient_time_map[patient] = values
        time_values = [time for values in patient_time_map.values() for time in values]
        patient_ids = set(patient_time_map)
        if is_ordinal:
            suffix = {1: "st", 2: "nd", 3: "rd"}.get(ordinal, "th")
            display_name = f"{ordinal}{suffix}"
            full_concept_name = concept_name
        else:
            display_name = full_concept_name = concept_name

        is_merged = _mapping_is_merge(concept_mappings,
            original_concept_id if is_ordinal else concept_id, heritage,
            concept_info.get("ABSTRACTION_LEVEL", -1))
        if is_merged:
            display_name += " [merged]"

        if not time_values:
            continue
        
        # Create unique key to prevent duplicates (concept_id, heritage, ordinal)
        concept_key = concept_row_key(concept_row)
        if concept_key in seen_concept_keys:
            # Skip duplicate entry
            continue
        seen_concept_keys.add(concept_key)
        
        # Wrap concept name after 50 chars
        if len(display_name) > 50:
            # Try to wrap at word boundaries
            words = display_name.split()
            wrapped_lines = []
            current_line = ""
            for word in words:
                if len(current_line + word) <= 50:
                    current_line += (word + " " if current_line else word)
                else:
                    if current_line:
                        wrapped_lines.append(current_line.strip())
                    current_line = word + " "
            if current_line:
                wrapped_lines.append(current_line.strip())
            display_name = "<br>".join(wrapped_lines)
        
        # Calculate median for this concept
        median_time = np.median(time_values) if time_values else np.nan
        
        plot_data.append({
            "concept_name": display_name,
            "full_concept_name": full_concept_name,
            "heritage": heritage or "unknown",
            "time_values": time_values,
            "is_ordinal": is_ordinal,
            "is_merged": is_merged,
            "ordinal": ordinal,
            "original_concept_id": original_concept_id,
            "OCCURRENCE": row_occurrence(concept_row),
            "ABSTRACTION_LEVEL": concept_row.get("ABSTRACTION_LEVEL", -1),
            "concept_id": concept_id,
            "median_time": median_time,
            "patient_ids": patient_ids,
            "patient_time_map": patient_time_map
        })
    
    heritage_groups = _group_composite_rows(plot_data, "median_time")

    all_ci_lows = []
    all_ci_highs = []
    for items in heritage_groups.values():
        for item in items:
            time_groups = [item["time_values"]]
            if show_all_background and cluster_patient_ids is not None:
                cluster_times = []
                for pid in item.get("patient_ids", set()) & cluster_patient_ids:
                    values = item.get("patient_time_map", {}).get(pid, [])
                    if isinstance(values, (list, np.ndarray)):
                        cluster_times.extend(values)
                    elif values is not None and pd.notna(values):
                        cluster_times.append(values)
                time_groups.append(cluster_times)
            for values in time_groups:
                values = np.asarray(values, dtype=float)
                values = values[np.isfinite(values)]
                if len(values):
                    q1, q3 = np.quantile(values, [0.25, 0.75])
                    all_ci_lows.append(q1)
                    all_ci_highs.append(q3)
    
    if all_ci_lows and all_ci_highs:
        x_range = [min(all_ci_lows), max(all_ci_highs)]
        if x_range[0] == x_range[1]:
            x_range = [x_range[0] - 0.5, x_range[1] + 0.5]
    else:
        x_range = None
    
    # Get heritages in order (only those that have data)
    heritages_with_data = [h for h in HERITAGE_ORDER if h in heritage_groups]
    
    if not heritages_with_data:
        fig = go.Figure()
        fig.add_annotation(
            text="No data available for active concepts.",
            xref="paper", yref="paper",
            x=0.5, y=0.5, showarrow=False,
            font=dict(size=16, color="#666")
        )
        fig.update_layout(
            xaxis=dict(visible=False),
            yaxis=dict(visible=False),
            plot_bgcolor="white"
        )
        return fig, [], {}
    
    concepts_per_heritage = {h: len(heritage_groups[h]) for h in heritages_with_data}
    total_concepts = sum(concepts_per_heritage.values())

    # Calculate row heights: 30px per concept per heritage panel (proportional)
    row_heights = [concepts_per_heritage[h] * 30 for h in heritages_with_data]
    
    # Create subplots - one row per heritage with proportional heights
    # Use very small vertical spacing for gaps between heritage groups
    # The spacing is a fraction of the subplot height, so it stays small
    fig = make_subplots(
        rows=len(heritages_with_data),
        cols=1,
        shared_xaxes=True,
        vertical_spacing=0.002,  # Very small gap between heritage groups (0.2% of subplot height)
        row_heights=row_heights,  # Set proportional heights based on concept count
        subplot_titles=[format_heritage_label(h) for h in heritages_with_data]
    )
    
    # Store ordering information for prevalence plot
    all_y_labels_order = []
    heritage_groups_order = {}
    
    # Add traces for each heritage
    for row_idx, heritage in enumerate(heritages_with_data, start=1):
        items = heritage_groups[heritage]
        heritage_color = HERITAGE_COLORS.get(heritage, "#CCCCCC")
        heritage_groups_order[heritage] = items
        all_y_labels_order.extend(item["concept_name"] for item in items)

        # Display labels repeat across families; numeric positions retain identity.
        for y_idx, item in enumerate(items):
            y_label = item["concept_name"]
            time_values = item["time_values"]
            is_ordinal = item["is_ordinal"]
            
            # Build hover text with concept name and mapped source concepts
            concept_id = item.get("concept_id") or item.get("_concept_id")
            original_concept_id = item.get("original_concept_id")
            full_concept_name = item.get("full_concept_name", y_label)
            
            # For ordinals, use the original concept ID to look up mappings
            lookup_id = original_concept_id if is_ordinal and original_concept_id else concept_id
            lookup_id_str = _mapping_key(lookup_id)
            
            # Get mapped source concepts
            mapped_sources = []
            if lookup_id_str and concept_mappings:
                mapped_sources = _mapping_sources(concept_mappings, lookup_id_str,
                                                  item.get("heritage"), item.get("ABSTRACTION_LEVEL", -1))
            
            # Build hover text - use full concept name (e.g., "Pneumonia 1st" for ordinals)
            hover_lines = [f"<b>{full_concept_name}</b>"]
            if item.get("is_merged"):
                hover_lines.append("<br><b>[merged]: multiple mapped source concepts</b>")
            if mapped_sources:
                hover_lines.append("<br><b>Mapped from:</b>")
                for source_name in mapped_sources[:10]:  # Limit to 10 to prevent huge tooltips
                    hover_lines.append(f"<br>• {source_name}")
                if len(mapped_sources) > 10:
                    hover_lines.append(f"<br>... and {len(mapped_sources) - 10} more")
            hover_text = "".join(hover_lines) + "<extra></extra>"
            
            # Get cluster-specific time values if filtering
            cluster_time_values = []
            patient_ids_with_concept = item.get("patient_ids", set())
            patient_time_map = item.get("patient_time_map", {})
            
            if cluster_patient_ids is not None and show_all_background:
                if patient_ids_with_concept and patient_time_map:
                    # Filter to primary cluster patients (red overlay)
                    cluster_patients_with_concept = patient_ids_with_concept & cluster_patient_ids
                    if cluster_patients_with_concept:
                        for pid in cluster_patients_with_concept:
                            times = patient_time_map.get(pid, [])
                            if isinstance(times, (list, np.ndarray)):
                                cluster_time_values.extend(times if isinstance(times, list) else times.tolist())
                            elif times is not None and not pd.isna(times):
                                cluster_time_values.append(times)
            
            # Background is always "All" (time_values)
            if not time_values:
                continue
            
            # Determine opacity and whether to add overlay
            if show_all_background and cluster_patient_ids is not None:
                # Background layer (all patients) - slightly reduced opacity for visibility
                bg_alpha = 0.35
                fg_alpha = 0.75
            else:
                bg_alpha = 0.5
                fg_alpha = None  # No foreground layer needed
            
            # Add violin plot (background - always "All" patients)
            fig.add_trace(
                go.Violin(
                    x=time_values,
                    y=[y_idx] * len(time_values),  # Use numeric position
                    name=y_label,
                    orientation='h',
                    side='both',
                    width=0.8,
                    points=False,
                    box_visible=False,  # We'll add boxplot separately
                    meanline_visible=False,
                    fillcolor=heritage_color,
                    line_color="rgba(0,0,0,0)",  # No border (color=NA in R)
                    opacity=bg_alpha,
                    showlegend=False,
                    hoverinfo='skip'  # Skip violin hover, use box for hover
                ),
                row=row_idx,
                col=1
            )
            
            # Add boxplot with different line style for ordinals (background - always "All")
            # "gray40" in R is approximately #666666 (40% gray)
            box_color = "#666666" if is_ordinal else "black"
            box_opacity = bg_alpha if show_all_background and cluster_patient_ids else 1.0
            
            q1, q3 = np.quantile(time_values, [0.25, 0.75])
            fig.add_trace(
                go.Scatter(x=[q1, q3], y=[y_idx, y_idx], mode='lines',
                           line=dict(color=box_color, width=3), opacity=box_opacity,
                           showlegend=False, hoverinfo='skip'),
                row=row_idx, col=1,
            )

            # Add invisible scatter trace for clean hover (just concept name)
            median_x = np.median(time_values) if time_values else 0
            fig.add_trace(
                go.Scatter(
                    x=[median_x],
                    y=[y_idx],
                    mode='markers',
                    marker=dict(size=7, color="white", line=dict(color="#20252A", width=1.3)),
                    showlegend=False,
                    hovertemplate=hover_text,
                    hoverlabel=dict(
                        bgcolor='white',
                        bordercolor='#ccc',
                        font=dict(color='black', size=12),
                        align='left'
                    )
                ),
                row=row_idx,
                col=1
            )
    
            # Add cluster overlay if we have cluster data and show_all_background
            if show_all_background and cluster_patient_ids is not None and cluster_time_values:
                # Foreground layer (cluster patients only) - smaller size for better comparison
                fig.add_trace(
                    go.Violin(
                        x=cluster_time_values,
                        y=[y_idx] * len(cluster_time_values),
                        name=f"{y_label} (Cluster)",
                        orientation='h',
                        side='both',
                        width=0.5,  # Half the size of background violin
                        points=False,
                        box_visible=False,
                        meanline_visible=False,
                        fillcolor=heritage_color,
                        line_color="rgba(0,0,0,0.3)",
                        opacity=fg_alpha,
                        showlegend=False,
                        hoverinfo='skip'  # Skip violin hover
                    ),
                    row=row_idx,
                    col=1
                )
                
                # Add boxplot for cluster data - smaller for better comparison
                fig.add_trace(
                    go.Box(
                        x=cluster_time_values,
                        y=[y_idx] * len(cluster_time_values),
                        name=f"{y_label} (Cluster)",
                        orientation='h',
                        fillcolor="rgba(0,0,0,0)",
                        line=dict(color="#E74C3C", width=1.5),  # Red for primary cluster
                        boxmean=False,
                        showlegend=False,
                        marker=dict(opacity=0),
                        boxpoints=False,
                        notched=False,
                        width=0.12,  # Half the size of background box
                        hoverinfo='skip'  # Skip hover on cluster box
                    ),
                    row=row_idx,
                    col=1
                )
            
    # Calculate total figure height: 200 + 30 * num_concepts
    # Formula: total = top_margin + plot_area + bottom_margin
    # Where plot_area = max(200, 30*num_concepts) + small gaps
    PIXELS_PER_CONCEPT = 30
    MIN_PLOT_AREA = 200  # Minimum plot area for concept rows
    TOP_MARGIN = 25  # Fixed top margin for titles
    BOTTOM_MARGIN = 25  # Fixed bottom margin
    SMALL_GAP = 60  # Fixed gap between heritage groups (in pixels) - should match combined figure
    
    # Plot area needed: max(200, 30*num_concepts) + gaps between heritages
    plot_area = max(MIN_PLOT_AREA, total_concepts * PIXELS_PER_CONCEPT)
    heritage_gaps = (len(heritages_with_data) - 1) * SMALL_GAP if len(heritages_with_data) > 1 else 0
    total_plot_area = plot_area + heritage_gaps
    
    # Total figure height = margins + plot area = 200 + 30*num_concepts (approximately)
    # This ensures: plot_area ≈ 200 + 30*num_concepts, total ≈ plot_area + margins
    plot_height = TOP_MARGIN + total_plot_area + BOTTOM_MARGIN
    
    # Update layout - disable interactivity
    fig.update_layout(
        title="",  # No title - column titles are added as annotations
        height=plot_height,
        showlegend=False,
        plot_bgcolor="white",
        paper_bgcolor="white",
        margin=dict(l=200, r=50, t=TOP_MARGIN, b=BOTTOM_MARGIN),  # Fixed margins
        dragmode=False,  # Disable pan
        hovermode="closest",  # Use closest point hover
        hoverlabel=dict(
            bgcolor='white',
            bordercolor='#ccc',
            font=dict(color='black', size=12),
            align='left'
        )
    )
    
    # Update x-axes (shared, so update all) and disable interactions
    for row_idx in range(1, len(heritages_with_data) + 1):
        fig.update_xaxes(
            range=x_range,
            title_text=("First recorded event (days)" if timing == "first"
                        else "Time to Event (days)") if row_idx == len(heritages_with_data) else "",
            fixedrange=True,  # Disable zoom/pan
            row=row_idx,
            col=1
        )
    
    # Update y-axes (free per heritage) - use numeric positions with tick labels
    # Rebuild y_labels in the same order as when adding traces
    for row_idx, heritage in enumerate(heritages_with_data, start=1):
        # Use the same family order for traces, labels and the other panels.
        items = heritage_groups[heritage]
        y_labels = []
        for item in items:
            # Wrap long concept names for display
            y_labels.append(wrap_text(item["concept_name"], max_chars=60))
        
        # Use numeric y-axis with custom tick labels
        # Set domain to use full range for uniform spacing (30px per concept)
        num_concepts = len(y_labels)
        # Reversed range: [max, min] so first item (y=0) appears at top
        fig.update_yaxes(
            tickmode='array',
            tickvals=list(range(num_concepts)),
            ticktext=y_labels,
            range=[num_concepts - 0.5, -0.5],  # Reversed range: [max, min] so first item at top
            title="",
            fixedrange=True,  # Disable zoom/pan
            row=row_idx,
            col=1
        )
    
    if timing == "first":
        fig.update_layout(meta={"timing": "first"})
    return fig, all_y_labels_order, heritage_groups_order


def create_composite_plot_from_summary(
    active_concepts: List[Dict],
    concept_summaries: pd.DataFrame,
    dashboard_data: List[Dict],
    ordinal_summaries: Optional[pd.DataFrame] = None,
    mapping_data: Optional[pd.DataFrame] = None,
    selected_cluster: Optional[str] = None,
    clustering_summary_matrix: Optional[pd.DataFrame] = None,
    timing: str = "all"
) -> Tuple[go.Figure, List[str], Dict]:
    """
    Create the composite plot from pre-computed summary data (summary mode).
    
    Uses KDE data stored in concept_summaries to create violin-like visualizations
    without needing patient-level data.
    
    Args:
        active_concepts: List of active concept dictionaries from dashboard table
        concept_summaries: DataFrame with pre-computed time distributions
        dashboard_data: Full dashboard data for concept names
        ordinal_summaries: DataFrame with ordinal concept summaries
        mapping_data: Optional mapping data for tooltips
        selected_cluster: Optional cluster ID (e.g., "C1") to show as overlay
        clustering_summary_matrix: Optional DataFrame with cluster-specific summary stats
        timing: "all" for occurrence summaries, or "first" for the dedicated
                first-occurrence table supplied as concept_summaries. The latter
                must carry timing_basis="first". Ordinal rows and all-occurrence
                cluster timing overlays are excluded from the first view.
        
    Returns:
        Tuple of (figure, y_labels, heritage_groups)
    """
    active_concepts = occurrence_columns(pd.DataFrame(active_concepts)).to_dict("records")
    dashboard_data = occurrence_columns(pd.DataFrame(dashboard_data)).to_dict("records")
    if timing not in {"all", "first"}:
        raise ValueError("timing must be 'all' or 'first'.")
    if timing == "first":
        projected_first = concept_summaries.attrs.get("occurrence_mode") == "first"
        if ("timing_basis" not in concept_summaries.columns
                or not concept_summaries["timing_basis"].eq("first").fillna(False).all()):
            raise ValueError(
                "First-occurrence timing requires first_occurrence_summaries with "
                "timing_basis='first'. Re-export the study to obtain these summaries."
            )
        active_concepts = [row for row in active_concepts
                           if not row.get("IS_ORDINAL", False)]
        ordinal_summaries = None
        # Existing cluster summaries describe all occurrences, not first dates.
        if not projected_first:
            selected_cluster = None
            clustering_summary_matrix = None
        if "HERITAGE" not in concept_summaries.columns:
            concept_summaries = concept_summaries.assign(HERITAGE=None)

    concept_mappings = _mapping_lookup(mapping_data)
    
    if not active_concepts or concept_summaries.empty:
        fig = go.Figure()
        fig.add_annotation(
            text="No active concepts selected.",
            xref="paper", yref="paper",
            x=0.5, y=0.5, showarrow=False,
            font=dict(size=16, color="#666")
        )
        fig.update_layout(
            xaxis=dict(visible=False),
            yaxis=dict(visible=False),
            plot_bgcolor="white"
        )
        return fig, [], {}
    
    active_concepts = _active_concept_families(active_concepts)

    if not active_concepts:
        fig = go.Figure()
        fig.add_annotation(
            text="No active concepts selected after filtering ordinals.",
            xref="paper", yref="paper",
            x=0.5, y=0.5, showarrow=False,
            font=dict(size=16, color="#666")
        )
        fig.update_layout(
            xaxis=dict(visible=False),
            yaxis=dict(visible=False),
            plot_bgcolor="white"
        )
        return fig, [], {}
    
    # Clinical IDs are shared across occurrence rows; use the complete row key.
    summary_rows = {}
    for table in (concept_summaries, ordinal_summaries):
        if isinstance(table, pd.DataFrame):
            for row in occurrence_columns(table).to_dict("records"):
                summary_rows[concept_row_key(row)] = row

    show_cluster_overlay = selected_cluster is not None and selected_cluster != "all" and clustering_summary_matrix is not None
    cluster_rows = {}
    if show_cluster_overlay and not clustering_summary_matrix.empty:
        selected_rows = clustering_summary_matrix.loc[clustering_summary_matrix.cluster == selected_cluster]
        for row in occurrence_columns(selected_rows).to_dict("records"):
            cluster_rows[concept_row_key(row)] = row

    # Group by heritage - use HERITAGE_ORDER for consistency with patient mode
    has_heritage = "HERITAGE" in concept_summaries.columns
    if has_heritage:
        # Get heritages in HERITAGE_ORDER (same as patient mode)
        available_heritages = set([h for h in concept_summaries["HERITAGE"].unique() if h and pd.notna(h)])
        heritages = [h for h in HERITAGE_ORDER if h in available_heritages]
        # Add any heritages not in HERITAGE_ORDER at the end (sorted)
        remaining = sorted([h for h in available_heritages if h not in HERITAGE_ORDER])
        heritages.extend(remaining)
        if not heritages:
            heritages = ["ALL"]
    else:
        heritages = ["ALL"]
    
    # Pre-compute common operations before loop to reduce per-iteration overhead.
    # Pre-compute ordinal suffix dictionary (used in loop).
    ordinal_suffix_map = {1: "1st", 2: "2nd", 3: "3rd"}
    
    # Pre-compute normalized concept data to avoid repeated operations in loop
    normalized_concepts = []
    for concept_row in active_concepts:
        concept_id = concept_row.get("_concept_id") or concept_row.get("CONCEPT_ID")
        if concept_id is None:
            continue
        
        # Pre-normalize concept ID (avoid repeated string operations)
        cid = str(concept_id).replace(".0", "")
        
        # Pre-extract and normalize heritage
        heritage = concept_row.get("HERITAGE")
        heritage_str = str(heritage) if heritage and pd.notna(heritage) else None
        
        # Pre-build lookup key
        key = concept_row_key(concept_row)
        
        # Pre-extract concept name
        concept_name = concept_row.get("CONCEPT_NAME", f"Concept {concept_id}")
        
        # Pre-compute ordinal flags (avoid repeated type conversions)
        is_ordinal_raw = concept_row.get("IS_ORDINAL")
        is_ordinal = bool(is_ordinal_raw) if is_ordinal_raw is not None and not pd.isna(is_ordinal_raw) else False
        
        ordinal_raw = concept_row.get("ORDINAL")
        ordinal = int(ordinal_raw) if ordinal_raw is not None and not pd.isna(ordinal_raw) else 0
        
        # Pre-compute original concept ID
        original_concept_id = concept_row.get("ORIGINAL_CONCEPT_ID") if is_ordinal else concept_id
        
        # Store pre-computed data
        normalized_concepts.append({
            'concept_id': concept_id,
            'cid': cid,
            'key': key,
            'heritage': heritage,
            'heritage_str': heritage_str,
            'concept_name': concept_name,
            'is_ordinal': is_ordinal,
            'ordinal': ordinal,
            'original_concept_id': original_concept_id,
            'row': concept_row,
        })
    
    # Prepare data for plotting
    plot_data = []
    
    # Cache has_heritage check (doesn't change in loop)
    heritage_default = "ALL"
    
    for norm_concept in normalized_concepts:
        concept_row = norm_concept['row']
        concept_id = norm_concept['concept_id']
        cid = norm_concept['cid']
        key = norm_concept['key']
        heritage = norm_concept['heritage']
        concept_name = norm_concept['concept_name']
        is_ordinal = norm_concept['is_ordinal']
        ordinal = norm_concept['ordinal']
        original_concept_id = norm_concept['original_concept_id']
        
        summary = summary_rows.get(key)
        if summary is None:
            continue

        if timing == "first" and pd.isna(summary.get("time_median")):
            # A suppressed first-occurrence statistic must not be replaced with
            # all-occurrence or ordinal timing.
            continue
        
        # Parse KDE data with caching to avoid repeated JSON parsing
        kde_x, kde_y = _parse_kde_with_cache(
            concept_id=cid,
            heritage=heritage,
            time_kde_x=summary.get("time_kde_x"),
            time_kde_y=summary.get("time_kde_y")
        )
        
        # For ordinals, use just the ordinal suffix (like patient mode).
        # Use pre-computed ordinal suffix map for efficiency.
        if is_ordinal and ordinal > 0:
            ordinal_suffix = ordinal_suffix_map.get(ordinal, f"{ordinal}th")
            display_name = ordinal_suffix  # Just show ordinal for axis label
            # concept_name already contains the full name with ordinal (e.g., "Pneumonia 1st")
            full_concept_name = concept_name
        else:
            display_name = concept_name
            full_concept_name = concept_name

        is_merged = _mapping_is_merge(concept_mappings,
            original_concept_id if is_ordinal else concept_id,
            heritage if has_heritage else heritage_default,
            concept_row.get("ABSTRACTION_LEVEL", -1))
        if is_merged:
            display_name += " [merged]"
        
        # Get cluster-specific stats if available
        # Always get cluster stats when clustering data exists (for display in tooltips/stats)
        # Only show overlay when a specific cluster is selected
        cluster_stats = cluster_rows.get(key)

        plot_data.append({
            "concept_id": concept_id,
            "_concept_id": concept_id,  # Alias used by some lookups
            "CONCEPT_ID": concept_id,   # Uppercase alias
            "concept_name": display_name,  # Use display_name (ordinal suffix for ordinals)
            "full_concept_name": full_concept_name,  # Full name for hover (e.g., "Pneumonia 1st")
            "heritage": heritage if has_heritage else heritage_default,
            "HERITAGE": heritage if has_heritage else heritage_default,  # Uppercase alias
            "kde_x": kde_x,
            "kde_y": kde_y,
            "median": summary.get("time_median"),
            "q1": summary.get("time_q1"),
            "q3": summary.get("time_q3"),
            "min": summary.get("time_min"),
            "max": summary.get("time_max"),
            "count": summary.get("time_count", summary.get("patient_count", 0)),
            "is_ordinal": is_ordinal,
            "is_merged": is_merged,
            "IS_ORDINAL": is_ordinal,  # Uppercase alias
            "ordinal": ordinal,
            "ORDINAL": row_occurrence(concept_row),  # Compatibility alias
            "OCCURRENCE": row_occurrence(concept_row),
            "ABSTRACTION_LEVEL": concept_row.get("ABSTRACTION_LEVEL", -1),
            "original_concept_id": original_concept_id,
            "ORIGINAL_CONCEPT_ID": original_concept_id,  # Uppercase alias
            # Cluster-specific stats
            "cluster_stats": cluster_stats
        })
    
    if not plot_data:
        fig = go.Figure()
        fig.add_annotation(
            text="No data available for selected concepts.",
            xref="paper", yref="paper",
            x=0.5, y=0.5, showarrow=False,
            font=dict(size=16, color="#666")
        )
        return fig, [], {}
    
    heritage_groups = _group_composite_rows(plot_data, "median")

    heritages_with_data = [h for h in heritages if h in heritage_groups]
    if not heritages_with_data:
        heritages_with_data = list(heritage_groups.keys())
    
    all_ci_lows = []
    all_ci_highs = []
    for items in heritage_groups.values():
        for item in items:
            ci_low = item.get("q1") if item.get("q1") is not None else item.get("min")
            ci_high = item.get("q3") if item.get("q3") is not None else item.get("max")
            if ci_low is not None:
                all_ci_lows.append(ci_low)
            if ci_high is not None:
                all_ci_highs.append(ci_high)
    
    if all_ci_lows and all_ci_highs:
        x_range = [min(all_ci_lows), max(all_ci_highs)]
    else:
        x_range = None
    
    # Calculate figure height
    total_concepts = sum(len(items) for items in heritage_groups.values())
    # Plotly applies spacing once per gap. Budget every gap in the height so
    # sparse multi-domain views retain positive row domains at any row count.
    heritage_gaps = max(0, len(heritages_with_data) - 1) * SMALL_GAP
    height = max(MIN_PLOT_AREA, TOP_MARGIN + BOTTOM_MARGIN + total_concepts * PIXELS_PER_CONCEPT) + heritage_gaps
    
    # Create subplot
    fig = make_subplots(
        rows=len(heritages_with_data),
        cols=1,
        shared_xaxes=True,
        vertical_spacing=SMALL_GAP / height if len(heritages_with_data) > 1 else 0,
        row_heights=[len(heritage_groups.get(h, [])) for h in heritages_with_data],
        subplot_titles=[format_heritage_label(h) if h != "ALL" else "" for h in heritages_with_data]
    )
    
    all_y_labels = []
    heritage_groups_order = {}
    
    for row_idx, heritage in enumerate(heritages_with_data, start=1):
        items = heritage_groups.get(heritage, [])
        heritage_groups_order[heritage] = items
        
        # Get heritage color for this group
        heritage_color = HERITAGE_COLORS.get(heritage, "#CCCCCC")
        
        # Batch trace collection to reduce Plotly trace count and improve rendering performance.
        # Collect coordinates for batched traces, separated by color (black for main concepts, gray for ordinals).
        violin_x_batch = []
        violin_y_batch = []
        box_x_batch_black = []
        box_y_batch_black = []
        box_x_batch_gray = []
        box_y_batch_gray = []
        whisker_min_x_batch_black = []
        whisker_min_y_batch_black = []
        whisker_min_x_batch_gray = []
        whisker_min_y_batch_gray = []
        whisker_max_x_batch_black = []
        whisker_max_y_batch_black = []
        whisker_max_x_batch_gray = []
        whisker_max_y_batch_gray = []
        median_x_batch_black = []
        median_y_batch_black = []
        median_x_batch_gray = []
        median_y_batch_gray = []
        cluster_box_x_batch = []
        cluster_box_y_batch = []
        cluster_whisker_min_x_batch = []
        cluster_whisker_min_y_batch = []
        cluster_whisker_max_x_batch = []
        cluster_whisker_max_y_batch = []
        # Collect hover trace data (must remain individual for per-concept hover)
        hover_traces = []
        # Cluster median traces (must remain individual for hover)
        cluster_median_traces = []
        
        for y_pos, item in enumerate(items):
            all_y_labels.append(item["concept_name"])
            
            # Build hover text with concept name and mapped source concepts (like patient mode)
            concept_id = item.get("concept_id") or item.get("_concept_id")
            original_concept_id = item.get("original_concept_id")
            is_ordinal = item.get("is_ordinal", False)
            full_name = item.get("full_concept_name", item["concept_name"])
            
            # For ordinals, use the original concept ID to look up mappings
            lookup_id = original_concept_id if is_ordinal and original_concept_id else concept_id
            lookup_id_str = _mapping_key(lookup_id)
            
            # Get mapped source concepts
            mapped_sources = []
            if lookup_id_str and concept_mappings:
                mapped_sources = _mapping_sources(concept_mappings, lookup_id_str,
                                                  item.get("heritage"), item.get("ABSTRACTION_LEVEL", -1))
            
            # Build hover text
            hover_lines = [f"<b>{full_name}</b>"]
            if item.get("is_merged"):
                hover_lines.append("<br><b>[merged]: multiple mapped source concepts</b>")
            if mapped_sources:
                hover_lines.append("<br><b>Mapped from:</b>")
                for source_name in mapped_sources[:10]:  # Limit to 10 to prevent huge tooltips
                    hover_lines.append(f"<br>• {source_name}")
                if len(mapped_sources) > 10:
                    hover_lines.append(f"<br>... and {len(mapped_sources) - 10} more")
            hover_text = "".join(hover_lines) + "<extra></extra>"
            
            # Collect violin data for batching
            kde_x = item.get("kde_x", [])
            kde_y = item.get("kde_y", [])
            
            # Check if kde_x and kde_y are not empty (handles both lists and numpy arrays)
            if kde_x is not None and kde_y is not None and len(kde_x) > 0 and len(kde_y) > 0:
                # Normalize KDE for violin width (we know kde_y is not empty from the check above)
                max_kde = max(kde_y)
                normalized_kde = [k / max_kde * 0.4 for k in kde_y]
                
                # Add violin coordinates to batch (with None separator for disconnected segments)
                if violin_x_batch:  # Add separator if not first
                    violin_x_batch.append(None)
                    violin_y_batch.append(None)
                
                violin_x_batch.extend(list(kde_x) + list(reversed(kde_x)))
                violin_y_batch.extend([y_pos + k for k in normalized_kde] + [y_pos - k for k in reversed(normalized_kde)])
            
            # Collect box plot data
            median = item.get("median")
            q1 = item.get("q1")
            q3 = item.get("q3")
            min_val = item.get("min")
            max_val = item.get("max")
            
            # Determine box color - gray for ordinals, black for main (like patient mode)
            box_color = "#666666" if is_ordinal else "black"
            
            if median is not None:
                # Box coordinates - separate by color
                if q1 is not None and q3 is not None:
                    if is_ordinal:
                        if box_x_batch_gray:  # Add separator if not first
                            box_x_batch_gray.append(None)
                            box_y_batch_gray.append(None)
                        box_x_batch_gray.extend([q1, q3, q3, q1, q1])
                        box_y_batch_gray.extend([y_pos - 0.15, y_pos - 0.15, y_pos + 0.15, y_pos + 0.15, y_pos - 0.15])
                    else:
                        if box_x_batch_black:  # Add separator if not first
                            box_x_batch_black.append(None)
                            box_y_batch_black.append(None)
                        box_x_batch_black.extend([q1, q3, q3, q1, q1])
                        box_y_batch_black.extend([y_pos - 0.15, y_pos - 0.15, y_pos + 0.15, y_pos + 0.15, y_pos - 0.15])
                    
                    # Whiskers - separate by color
                    if min_val is not None:
                        if is_ordinal:
                            if whisker_min_x_batch_gray:  # Add separator
                                whisker_min_x_batch_gray.append(None)
                                whisker_min_y_batch_gray.append(None)
                            whisker_min_x_batch_gray.extend([min_val, q1])
                            whisker_min_y_batch_gray.extend([y_pos, y_pos])
                        else:
                            if whisker_min_x_batch_black:  # Add separator
                                whisker_min_x_batch_black.append(None)
                                whisker_min_y_batch_black.append(None)
                            whisker_min_x_batch_black.extend([min_val, q1])
                            whisker_min_y_batch_black.extend([y_pos, y_pos])
                    
                    if max_val is not None:
                        if is_ordinal:
                            if whisker_max_x_batch_gray:  # Add separator
                                whisker_max_x_batch_gray.append(None)
                                whisker_max_y_batch_gray.append(None)
                            whisker_max_x_batch_gray.extend([q3, max_val])
                            whisker_max_y_batch_gray.extend([y_pos, y_pos])
                        else:
                            if whisker_max_x_batch_black:  # Add separator
                                whisker_max_x_batch_black.append(None)
                                whisker_max_y_batch_black.append(None)
                            whisker_max_x_batch_black.extend([q3, max_val])
                            whisker_max_y_batch_black.extend([y_pos, y_pos])
                
                # Median line - separate by color
                if is_ordinal:
                    if median_x_batch_gray:  # Add separator
                        median_x_batch_gray.append(None)
                        median_y_batch_gray.append(None)
                    median_x_batch_gray.extend([median, median])
                    median_y_batch_gray.extend([y_pos - 0.15, y_pos + 0.15])
                else:
                    if median_x_batch_black:  # Add separator
                        median_x_batch_black.append(None)
                        median_y_batch_black.append(None)
                    median_x_batch_black.extend([median, median])
                    median_y_batch_black.extend([y_pos - 0.15, y_pos + 0.15])
                
                # Hover trace (must remain individual for per-concept hover text)
                hover_traces.append({
                    'x': [median],
                    'y': [y_pos],
                    'hover_text': hover_text
                })
            
            # Collect cluster overlay data
            cluster_stats = item.get("cluster_stats")
            if cluster_stats and show_cluster_overlay:
                cluster_median = cluster_stats.get("time_median")
                cluster_q1 = cluster_stats.get("time_q1")
                cluster_q3 = cluster_stats.get("time_q3")
                cluster_min = cluster_stats.get("time_min")
                cluster_max = cluster_stats.get("time_max")
                cluster_count = cluster_stats.get("patient_count", 0)
                
                if cluster_median is not None and cluster_q1 is not None and cluster_q3 is not None:
                    # Cluster box
                    if cluster_box_x_batch:  # Add separator
                        cluster_box_x_batch.append(None)
                        cluster_box_y_batch.append(None)
                    cluster_box_x_batch.extend([cluster_q1, cluster_q3, cluster_q3, cluster_q1, cluster_q1])
                    cluster_box_y_batch.extend([y_pos - 0.08, y_pos - 0.08, y_pos + 0.08, y_pos + 0.08, y_pos - 0.08])
                    
                    # Cluster whiskers
                    if cluster_min is not None:
                        if cluster_whisker_min_x_batch:  # Add separator
                            cluster_whisker_min_x_batch.append(None)
                            cluster_whisker_min_y_batch.append(None)
                        cluster_whisker_min_x_batch.extend([cluster_min, cluster_q1])
                        cluster_whisker_min_y_batch.extend([y_pos, y_pos])
                    
                    if cluster_max is not None:
                        if cluster_whisker_max_x_batch:  # Add separator
                            cluster_whisker_max_x_batch.append(None)
                            cluster_whisker_max_y_batch.append(None)
                        cluster_whisker_max_x_batch.extend([cluster_q3, cluster_max])
                        cluster_whisker_max_y_batch.extend([y_pos, y_pos])
                    
                    # Cluster median (with hover - keep individual for hover support)
                    cluster_median_traces.append({
                        'x': [cluster_median, cluster_median],
                        'y': [y_pos - 0.08, y_pos + 0.08],
                        'hover_text': f"Cluster - Median: {cluster_median:.1f} days<br>N={cluster_count}<extra></extra>"
                    })
        
        # Add batched violin trace (if any violins)
        if violin_x_batch:
                fig.add_trace(
                    go.Scatter(
                    x=violin_x_batch,
                    y=violin_y_batch,
                        fill="toself",
                        fillcolor=heritage_color,
                        line=dict(color="rgba(0,0,0,0)", width=0),
                        mode="lines",
                        showlegend=False,
                        hoverinfo="skip",
                        opacity=0.6
                    ),
                    row=row_idx, col=1
                )
            
        # Use the stored quartiles directly. No timing values are inferred from the density.
        for y_pos, item in enumerate(items):
            q1, q3 = item.get('q1'), item.get('q3')
            if q1 is not None and q3 is not None:
                color = '#666666' if item.get('is_ordinal') else '#20252A'
                fig.add_trace(go.Scatter(
                    x=[q1, q3], y=[y_pos, y_pos], mode='lines',
                    line=dict(color=color, width=3), showlegend=False, hoverinfo='skip'),
                    row=row_idx, col=1)

        # Add individual hover traces (required for per-concept hover text)
        for hover_data in hover_traces:
                fig.add_trace(
                    go.Scatter(
                    x=hover_data['x'],
                    y=hover_data['y'],
                        mode='markers',
                        marker=dict(size=7, color="white", line=dict(color="#20252A", width=1.3)),
                        showlegend=False,
                    hovertemplate=hover_data['hover_text'],
                        hoverlabel=dict(
                            bgcolor='white',
                            bordercolor='#ccc',
                            font=dict(color='black', size=12),
                            align='left'
                        )
                    ),
                    row=row_idx, col=1
                )
            
        # Add batched cluster overlay traces
        if cluster_box_x_batch and show_cluster_overlay:
                    fig.add_trace(
                        go.Scatter(
                    x=cluster_box_x_batch,
                    y=cluster_box_y_batch,
                            fill="toself",
                            fillcolor="rgba(0,0,0,0)",  # Transparent fill
                            line=dict(color="#E74C3C", width=1.5),  # Red for cluster
                            mode="lines",
                            showlegend=False,
                            hoverinfo="skip"
                        ),
                        row=row_idx, col=1
                    )
                    
        if cluster_whisker_min_x_batch and show_cluster_overlay:
                        fig.add_trace(
                go.Scatter(
                    x=cluster_whisker_min_x_batch,
                    y=cluster_whisker_min_y_batch,
                    mode="lines",
                    line=dict(color="#E74C3C", width=1.5),
                    showlegend=False,
                    hoverinfo="skip"
                ),
                            row=row_idx, col=1
                        )
        
        if cluster_whisker_max_x_batch and show_cluster_overlay:
                        fig.add_trace(
                go.Scatter(
                    x=cluster_whisker_max_x_batch,
                    y=cluster_whisker_max_y_batch,
                    mode="lines",
                    line=dict(color="#E74C3C", width=1.5),
                    showlegend=False,
                    hoverinfo="skip"
                ),
                            row=row_idx, col=1
                        )
                    
        # Add individual cluster median traces (required for hover)
        if cluster_median_traces and show_cluster_overlay:
            for cluster_median_data in cluster_median_traces:
                    fig.add_trace(
                        go.Scatter(
                        x=cluster_median_data['x'],
                        y=cluster_median_data['y'],
                            mode="lines",
                            line=dict(color="#E74C3C", width=2),
                            showlegend=False,
                        hovertemplate=cluster_median_data['hover_text']
                        ),
                        row=row_idx, col=1
                    )
        
        # Update y-axis - wrap long concept names for display
        y_labels = [wrap_text(item["concept_name"], max_chars=60) for item in items]
        fig.update_yaxes(
            tickmode='array',
            tickvals=list(range(len(items))),
            ticktext=y_labels,
            range=[len(items) - 0.5, -0.5],
            title="",
            fixedrange=True,
            row=row_idx, col=1
        )
    
    # Add legend traces if cluster overlay is shown (like patient mode)
    if show_cluster_overlay:
        # Add dummy traces for legend
        fig.add_trace(
            go.Scatter(
                x=[None], y=[None],
                mode='lines',
                line=dict(color="black", width=2),
                name="All Patients",
                showlegend=True
            )
        )
        fig.add_trace(
            go.Scatter(
                x=[None], y=[None],
                mode='lines',
                line=dict(color="#E74C3C", width=2),
                name=f"Cluster {selected_cluster}" if selected_cluster else "Selected Cluster",
                showlegend=True
            )
        )
    
    # Update layout
    fig.update_layout(
        height=height,
        showlegend=show_cluster_overlay,  # Show legend when cluster is selected
        legend=dict(
            orientation="h",
            yanchor="bottom",
            y=1.02,
            xanchor="right",
            x=1
        ) if show_cluster_overlay else {},
        margin=dict(l=250, r=20, t=TOP_MARGIN + (30 if show_cluster_overlay else 0), b=BOTTOM_MARGIN),
        plot_bgcolor="white",
        hovermode="closest"
    )
    
    # Update x-axes (shared, so update all) and disable interactions - same as patient mode
    for row_idx in range(1, len(heritages_with_data) + 1):
        fig.update_xaxes(
            range=x_range,
            title_text=("First recorded event (days)" if timing == "first"
                        else "Time to Event (days)") if row_idx == len(heritages_with_data) else "",
            fixedrange=True,  # Disable zoom/pan
            row=row_idx,
            col=1
        )
    
    if timing == "first":
        fig.update_layout(meta={"timing": "first"})
    return fig, all_y_labels, heritage_groups_order

