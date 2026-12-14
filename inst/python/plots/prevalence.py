"""Target and comparison prevalence with a labelled enrichment ratio."""

from typing import Dict, List, Optional
import re
import numpy as np
import pandas as pd
import plotly.graph_objects as go
from plotly.subplots import make_subplots

from config.constants import HERITAGE_ORDER, MAX_ENRICHMENT_VALUE, MAX_ENRICHMENT_LOG
from data.occurrences import concept_row_key, row_occurrence
from utils.helpers import get_percentage_axis_config


def prevalence_key(row, heritage=None):
    """Keep public occurrence and complete clinical scope, including old ordinal IDs."""
    record = dict(row)
    cid = record.get('CONCEPT_ID', record.get('concept_id', record.get('_concept_id')))
    flag = record.get('IS_ORDINAL', record.get('is_ordinal', False))
    ordinal = flag.strip().lower() in {'true', '1', 'yes', 'y'} if isinstance(flag, str) else bool(flag) if pd.notna(flag) else False
    original = record.get('ORIGINAL_CONCEPT_ID', record.get('original_concept_id'))
    number = row_occurrence(record)
    if ordinal and original is not None and pd.notna(original):
        cid = original
    elif ordinal and cid is not None:
        match = re.fullmatch(r'(.+)_(10|[1-9])', str(cid))
        if match and (number is None or number == int(match.group(2))):
            cid, number = match.group(1), int(match.group(2))
    record.update(CONCEPT_ID=cid, OCCURRENCE=number,
                  ABSTRACTION_LEVEL=record.get('ABSTRACTION_LEVEL', record.get('abstraction_level')),
                  HERITAGE=heritage if heritage is not None else record.get('HERITAGE', record.get('heritage')))
    return concept_row_key(record)


def prevalence_entry(lookup, row, heritage=None):
    """An exact missing value is authoritative; legacy scope must be unique."""
    key = prevalence_key(row, heritage)
    if key in lookup:
        return lookup[key]
    candidates = [(candidate, value) for candidate, value in lookup.items() if len(candidate) == 4
                  and candidate[0] == key[0] and candidate[3] == key[3]
                  and all(a is None or b is None or a == b for a, b in zip(candidate[1:3], key[1:3]))]
    if len(candidates) == 1:
        return candidates[0][1]
    if candidates or any(len(candidate) == 4 and candidate[0] == key[0] and candidate[3] == key[3] for candidate in lookup):
        return None
    # Old callers may supply a three-part dictionary. It contains no level;
    # current producers add such aliases only for an unambiguous family.
    number = int(key[3]) if key[3] is not None else 0
    for cid in (key[0], int(key[0]) if key[0] and key[0].lstrip('-').isdigit() else key[0]):
        value = lookup.get((key[2], cid, number))
        if value is not None:
            return value
    return None


def prevalence_aliases(lookup):
    """Keep older consumers only where a reduced key denotes one full row."""
    aliases = {}
    for key, value in lookup.items():
        if len(key) == 4:
            cid, _, heritage, number = key
            aliases.setdefault((heritage, cid, int(number) if number is not None else 0), []).append(value)
    return {**lookup, **{alias: values[0] for alias, values in aliases.items() if len(values) == 1}}


def _prevalence_number(value):
    try:
        value = float(value)
    except (TypeError, ValueError):
        return None
    return value if np.isfinite(value) and 0 <= value <= 1 else None


def prevalence_ratio(numerator, denominator):
    numerator, denominator = _prevalence_number(numerator), _prevalence_number(denominator)
    if numerator is None or denominator is None:
        return None
    return numerator / denominator if denominator > 0 else np.inf if numerator > 0 else None


def filter_by_cluster_prevalence(concepts, values, threshold):
    """Apply a percentage threshold to the same scoped estimates as the plot."""
    result = []
    for row in concepts:
        entry = prevalence_entry(values, row)
        value = _prevalence_number(entry.get('prevalence')) if entry is not None else None
        if value is not None and value * 100 >= threshold:
            result.append(row)
    return result


def prevalence_values(record):
    """Prefer the recorded comparator, including an explicit zero or withheld NA."""
    target = _prevalence_number(record.get('TARGET_SUBJECT_PREVALENCE'))
    if 'CONTROL_SUBJECT_PREVALENCE' in record or 'COMPARATOR_SUBJECT_PREVALENCE' in record:
        comparison = _prevalence_number(record.get('CONTROL_SUBJECT_PREVALENCE', record.get('COMPARATOR_SUBJECT_PREVALENCE')))
        return target, comparison, prevalence_ratio(target, comparison)
    # Uncapped legacy ratios can locate the comparator. The old sentinel100
    # cannot distinguish a zero denominator from a capped finite enrichment.
    try:
        ratio = float(record.get('PREVALENCE_DIFFERENCE_RATIO'))
    except (TypeError, ValueError):
        ratio = np.nan
    comparison = target / ratio if target is not None and np.isfinite(ratio) and ratio > 0 and ratio != 100 else None
    if comparison is None or _prevalence_number(comparison) is None:
        return target, None, None
    return target, comparison, ratio


def create_prevalence_plot(
    active_concepts: List[Dict], dashboard_data: List[Dict], y_labels_order: List[str],
    heritage_groups_order: Dict[str, List[Dict]], cluster_prevalence_data: Optional[Dict] = None,
    show_all_background: bool = False,
) -> go.Figure:
    """Show measured prevalence as points; retain small, zero and unknown ratios."""
    records = {prevalence_key(record): record for record in dashboard_data}
    heritages = [h for h in HERITAGE_ORDER if heritage_groups_order.get(h)]
    heritages.extend(h for h in heritage_groups_order if h not in HERITAGE_ORDER and heritage_groups_order[h])
    if not active_concepts or not heritages:
        return go.Figure()
    fig = make_subplots(rows=len(heritages), cols=1, shared_xaxes=True,
                        row_heights=[len(heritage_groups_order[h]) for h in heritages])
    for row, heritage in enumerate(heritages, 1):
        items = heritage_groups_order[heritage]
        for y, item in enumerate(items):
            record = prevalence_entry(records, item, heritage) or {}
            target, comparison, ratio = prevalence_values(record)
            opacity = 0.35 if show_all_background and cluster_prevalence_data else 1.0
            if comparison is not None:
                if target is not None:
                    fig.add_trace(go.Scatter(x=[comparison, target], y=[y, y], mode='lines',
                        line=dict(color='#AEB9BE', width=1.3), opacity=opacity,
                        showlegend=False, hoverinfo='skip'), row=row, col=1)
                fig.add_trace(go.Scatter(x=[comparison], y=[y], mode='markers', cliponaxis=False,
                    marker=dict(symbol='circle-open', size=8, color='#747D82', line=dict(width=1.4)),
                    opacity=opacity, showlegend=False,
                    hovertemplate='Comparison prevalence: %{x:.2%}<extra></extra>'), row=row, col=1)
            if target is not None:
                fig.add_trace(go.Scatter(x=[target], y=[y], mode='markers', cliponaxis=False,
                    marker=dict(size=8, color='#2F7180'), opacity=opacity, showlegend=False,
                    hovertemplate='Target prevalence: %{x:.2%}<extra></extra>'), row=row, col=1)
                ratio_text = 'NA' if ratio is None else '∞×' if np.isinf(ratio) else f'{ratio:,.3g}×'
                fig.add_trace(go.Scatter(x=[target, target], y=[y - 0.26, y + 0.26], mode='text', cliponaxis=False,
                    text=[f'<b>{target:.0%}</b>', ratio_text],
                    textfont=dict(size=12, color='#2F7180'), showlegend=False, hoverinfo='skip'), row=row, col=1)
            if show_all_background and cluster_prevalence_data:
                cluster = prevalence_entry(cluster_prevalence_data, item, heritage)
                if cluster is not None and _prevalence_number(cluster.get('prevalence')) is not None:
                    enrichment = cluster.get('enrichment')
                    label = ('NA' if enrichment is None or pd.isna(enrichment) else
                             '∞×' if np.isinf(enrichment) else f'{enrichment:,.3g}×')
                    fig.add_trace(go.Scatter(x=[cluster['prevalence']], y=[y], mode='markers',
                        marker=dict(symbol='diamond', size=9, color='#D47B32'), showlegend=False,
                        customdata=[[enrichment]],
                        hovertemplate=('Selected cluster prevalence: %{x:.2%}'
                                       '<br>Enrichment vs comparison: ' + label + '<extra></extra>')), row=row, col=1)
        fig.update_xaxes(range=[0, 1], fixedrange=True, row=row, col=1, **get_percentage_axis_config(0, 1))
        fig.update_yaxes(range=[len(items)-0.5, -0.5], visible=False, row=row, col=1)
    fig.update_layout(showlegend=False, plot_bgcolor='white', paper_bgcolor='white')
    return fig


def create_enrichment_colorbar_figure() -> go.Figure:
    """
    Create a standalone figure showing only the enrichment colorbar legend.
    
    Returns:
        Plotly figure with colorbar showing enrichment scale
    """
    import plotly.colors as pc
    
    MAX_ENRICHMENT_VALUE = 1000.0
    MAX_ENRICHMENT_LOG = np.log10(MAX_ENRICHMENT_VALUE) if MAX_ENRICHMENT_VALUE > 0 else 0
    
    # Create a minimal figure
    fig = go.Figure()
    
    # Colorbar dimensions
    colorbar_width = 0.8  # 80% of figure width
    colorbar_height = 0.3  # 30% of figure height
    colorbar_x_center = 0.5
    colorbar_x_start = colorbar_x_center - colorbar_width / 2
    colorbar_y_center = 0.5
    
    # Get Viridis colors
    num_segments = 100
    viridis_colors = pc.sample_colorscale('Viridis', [i/num_segments for i in range(num_segments+1)])
    
    # Create gradient rectangles
    shapes = []
    for i in range(num_segments):
        x_start = colorbar_x_start + (i / num_segments) * colorbar_width
        x_end = colorbar_x_start + ((i + 1) / num_segments) * colorbar_width
        shapes.append(dict(
            type="rect",
            xref="paper",
            yref="paper",
            x0=x_start,
            y0=colorbar_y_center - colorbar_height / 2,
            x1=x_end,
            y1=colorbar_y_center + colorbar_height / 2,
            fillcolor=viridis_colors[i],
            line=dict(width=0),
            layer="above"
        ))
    
    # Add tick marks and labels
    break_values = [0, 5, 10, 50, 100]
    log_tick_positions = [0 if val == 0 else np.log10(val) for val in break_values]
    tick_texts = [str(val) for val in break_values]
    
    annotations = []
    for tick_val, tick_text in zip(log_tick_positions, tick_texts):
        # Calculate x position for this tick
        norm_tick = tick_val / MAX_ENRICHMENT_LOG if MAX_ENRICHMENT_LOG > 0 else 0
        tick_x = colorbar_x_start + norm_tick * colorbar_width
        
        # Add tick mark (small vertical line below colorbar)
        tick_height = 0.05
        shapes.append(dict(
            type="line",
            xref="paper",
            yref="paper",
            x0=tick_x,
            y0=colorbar_y_center - colorbar_height / 2,
            x1=tick_x,
            y1=colorbar_y_center - colorbar_height / 2 - tick_height,
            line=dict(color="black", width=1),
            layer="above"
        ))
        
        # Add tick label
        label_y = colorbar_y_center - colorbar_height / 2 - tick_height - 0.05
        annotations.append(dict(
            x=tick_x,
            y=label_y,
            xref="paper",
            yref="paper",
            text=tick_text,
            showarrow=False,
            font=dict(size=10, color="black"),
            xanchor="center",
            yanchor="top"
        ))
    
    # Add colorbar title
    title_y = colorbar_y_center + colorbar_height / 2 + 0.1
    annotations.append(dict(
        x=colorbar_x_center,
        y=title_y,
        xref="paper",
        yref="paper",
        text="Enrichment",
        showarrow=False,
        font=dict(size=12, color="black"),
        xanchor="center",
        yanchor="bottom"
    ))
    
    # Add significance legend (blue = significant, gray = not significant)
    # Blue circle (filled) for significant
    shapes.append(dict(
        type="circle",
        xref="paper",
        yref="paper",
        x0=0.05,
        y0=0.15,
        x1=0.12,
        y1=0.22,
        fillcolor="#2E86AB",
        line=dict(width=1, color="#2E86AB"),
        layer="above"
    ))
    annotations.append(dict(
        x=0.13,
        y=0.185,
        xref="paper",
        yref="paper",
        text="Significant",
        showarrow=False,
        font=dict(size=10, color="black"),
        xanchor="left",
        yanchor="middle"
    ))
    
    # Gray circle (filled) for not significant
    shapes.append(dict(
        type="circle",
        xref="paper",
        yref="paper",
        x0=0.25,
        y0=0.15,
        x1=0.32,
        y1=0.22,
        fillcolor="#666666",
        line=dict(width=1, color="#666666"),
        layer="above"
    ))
    annotations.append(dict(
        x=0.33,
        y=0.185,
        xref="paper",
        yref="paper",
        text="Not significant",
        showarrow=False,
        font=dict(size=10, color="black"),
        xanchor="left",
        yanchor="middle"
    ))
    
    # Hollow square for ordinals
    shapes.append(dict(
        type="rect",
        xref="paper",
        yref="paper",
        x0=0.50,
        y0=0.15,
        x1=0.57,
        y1=0.22,
        fillcolor="white",
        line=dict(width=2, color="#2E86AB"),
        layer="above"
    ))
    annotations.append(dict(
        x=0.58,
        y=0.185,
        xref="paper",
        yref="paper",
        text="Ordinal",
        showarrow=False,
        font=dict(size=10, color="black"),
        xanchor="left",
        yanchor="middle"
    ))
    
    # Update layout
    fig.update_layout(
        height=100,  # Increased height to accommodate significance legend
        showlegend=False,
        plot_bgcolor="white",
        paper_bgcolor="white",
        margin=dict(l=50, r=50, t=40, b=20),
        dragmode=False,
        hovermode=False,
        xaxis=dict(visible=False, range=[0, 1]),
        yaxis=dict(visible=False, range=[0, 1]),
        shapes=shapes,
        annotations=annotations
    )
    
    return fig

