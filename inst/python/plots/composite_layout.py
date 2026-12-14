"""Shared layout for the interactive composite and exported figures."""

import textwrap
import math

import pandas as pd
from plotly.subplots import make_subplots

from config.constants import HERITAGE_ORDER
from utils.helpers import get_percentage_axis_config

FONT_FAMILY = 'Times New Roman, Times, serif'
INK = '#20252A'
MUTED = '#59636A'
BLUE = '#377AA8'
ORANGE = '#D47B32'
TARGET = '#2F7180'
COMPARATOR = '#747D82'


class _ShapeBatch:
    """Keep public Plotly subplot rules and validate repeated row rules once."""

    def __init__(self, figure):
        self.figure = figure
        self.shapes = [shape.to_plotly_json() for shape in figure.layout.shapes]

    def _created(self, previous_count):
        created = [shape.to_plotly_json()
                   for shape in self.figure.layout.shapes[previous_count:]]
        self.shapes.extend(created)
        return created

    def add_vline(self, **options):
        previous_count = len(self.figure.layout.shapes)
        self.figure.add_vline(**options)
        self._created(previous_count)

    def add_hlines(self, values, **options):
        values = tuple(values)
        if not values:
            return
        previous_count = len(self.figure.layout.shapes)
        self.figure.add_hline(y=values[0], **options)
        templates = self._created(previous_count)
        # The public call determines axis references and skips empty subplots.
        for value in values[1:]:
            self.shapes.extend(dict(template, y0=value, y1=value)
                               for template in templates)

    def apply(self):
        if len(self.shapes) != len(self.figure.layout.shapes):
            self.figure.layout.shapes = self.shapes


def assemble_composite(
    timing_figure, prevalence, heritage_groups_order, *, dashboard_data, data_patients,
    clustering_results=None, show_clusters=True, display_map=None,
    age=None, male=None, time_range=None, prevalence_range=None,
    age_range=None, male_range=None, overall_age=None, overall_male=None,
    show_cluster_overlay=False, timing="all",
):
    """Place computed panels in one figure without changing their estimates."""
    from callbacks.composite_cluster_columns import (
        add_cluster_columns_to_figure, UNAVAILABLE_REFERENCE_COLOUR,
    )
    from callbacks.composite_helpers import get_trace_row

    if timing not in ("all", "first"):
        raise ValueError("timing must be 'all' or 'first'.")
    heritages = [h for h in HERITAGE_ORDER if heritage_groups_order.get(h)]
    heritages.extend(h for h in heritage_groups_order if h not in HERITAGE_ORDER and heritage_groups_order[h])
    rows = len(heritages)
    row_counts = [len(heritage_groups_order[h]) for h in heritages]
    cluster_results = clustering_results or {}
    summary = cluster_results.get('summary_matrix', [])
    summary = summary if isinstance(summary, pd.DataFrame) else pd.DataFrame(summary)
    cluster_count = int(cluster_results.get('optimal_cluster_count') or 0)
    if cluster_count == 0 and not summary.empty:
        cluster_col = 'cluster' if 'cluster' in summary else 'CLUSTER'
        if cluster_col in summary:
            cluster_count = int(summary[cluster_col].nunique())
    have_clusters = bool(show_clusters and cluster_count and not summary.empty)
    if not have_clusters:
        cluster_count = 0

    specs = [('events', 'Event timing', timing_figure, 0.47),
             ('prevalence', 'Prevalence / enrichment', prevalence, 0.23)]
    if age is not None:
        specs.append(('age', 'Age', age, 0.18))
    if male is not None:
        specs.append(('male', 'Male', male, 0.18))
    base_cols = len(specs)
    cols = base_cols + cluster_count
    widths = [spec[3] for spec in specs]
    if cluster_count:
        widths.extend([max(0.10, 0.30 / cluster_count)] * cluster_count)
    # Each row has room for a wrapped label and two prevalence labels.
    height = max(260, sum(row_counts) * 48) + max(0, rows - 1) * 18 + 150
    fig = make_subplots(
        rows=rows, cols=cols, column_widths=widths, row_heights=row_counts,
        shared_yaxes=True, horizontal_spacing=min(0.025, 0.20 / cols),
        vertical_spacing=min(18 / max(height - 150, 1), 0.5 / max(rows - 1, 1)),
    )
    for column, (_, _, panel, _) in enumerate(specs, start=1):
        for trace in panel.data:
            fig.add_trace(trace, row=get_trace_row(trace, 1), col=column)
    if have_clusters:
        add_cluster_columns_to_figure(
            fig, clustering_results=cluster_results, heritage_groups_order=heritage_groups_order,
            heritages_with_data=heritages, base_cols=base_cols, optimal_k=cluster_count,
            dashboard_data=dashboard_data, data_patients=data_patients,
        )

    optional_demographics = int(age is not None) + int(male is not None)
    minimum_width = 1400 + 220 * optional_demographics + 80 * max(0, cluster_count - 3)
    fixed_width = optional_demographics > 0 or cluster_count > 3
    fig.update_layout(
        title=None, height=height, width=minimum_width if fixed_width else None,
        autosize=not fixed_width, font=dict(family=FONT_FAMILY, size=13, color=INK),
        plot_bgcolor='white', paper_bgcolor='white',
        margin=dict(l=285, r=25, t=115, b=50),
        showlegend=show_cluster_overlay,
        legend=dict(orientation='h', x=0, y=1.24, font=dict(size=12)),
        dragmode=False, hovermode='closest',
        hoverlabel=dict(bgcolor='white', bordercolor='#CBD1D5', font=dict(size=13)),
        meta={'composite_style': 'thesis', 'columns': [s[0] for s in specs],
              'composite_dimensions': {'width': minimum_width if fixed_width else None,
                                       'height': height, 'autosize': not fixed_width},
              'plotted_concept_rows': sum(row_counts),
              'cluster_cells': 'prevalence', 'cluster_colours': 'difference_from_target',
              'timing': timing},
    )
    if time_range is None or all(bound is None for bound in time_range):
        time_range = timing_figure.layout.xaxis.range
    if time_range is not None and all(bound is not None and math.isfinite(bound) for bound in time_range):
        padding = max(time_range[1] - time_range[0], 1.) * 0.05
        time_range = [time_range[0] - padding, time_range[1] + padding]
    ranges = {'events': time_range, 'prevalence': prevalence_range or [0, 1],
              'age': age_range, 'male': male_range or [0, 1]}
    axis_titles = {'events': 'First recorded event (days)' if timing == 'first' else 'Event timing (days)', 'prevalence': 'Prevalence',
                   'age': 'Age (years)', 'male': 'Male (%)'}
    shapes = _ShapeBatch(fig)
    for row, heritage in enumerate(heritages, start=1):
        items = heritage_groups_order[heritage]
        labels = ['<br>'.join(textwrap.wrap(str(item['concept_name']), width=43)) for item in items]
        for column in range(1, cols + 1):
            fig.update_yaxes(
                tickmode='array', tickvals=list(range(len(items))),
                ticktext=labels if column == 1 else [''] * len(items),
                showticklabels=column == 1, range=[len(items) - 0.5, -0.5],
                showgrid=False, zeroline=False, showline=False, fixedrange=True,
                tickfont=dict(size=13), row=row, col=column,
            )
            if column > base_cols:
                fig.update_xaxes(range=[-0.5, 0.5], visible=False, fixedrange=True, row=row, col=column)
                continue
            key = specs[column - 1][0]
            settings = dict(
                range=ranges[key], title_text=axis_titles[key] if row == rows else '',
                showticklabels=row == rows, fixedrange=True, showgrid=True,
                gridcolor='#E8ECEF', gridwidth=0.5, zeroline=False,
                showline=row == rows, linecolor='#CBD1D5', tickfont=dict(size=12),
                title_font=dict(size=13), tickangle=0,
            )
            if key in ('prevalence', 'male'):
                settings.update(get_percentage_axis_config(*(ranges[key] or [0, 1])))
            fig.update_xaxes(row=row, col=column, **settings)
            if key == 'events':
                shapes.add_vline(x=0, line=dict(color='#899298', width=1, dash='dot'), row=row, col=column)
            reference = overall_age if key == 'age' else overall_male if key == 'male' else None
            if reference is not None:
                shapes.add_vline(x=reference, line=dict(color='#899298', width=1, dash='dot'), row=row, col=column)
            # Light row rules keep the label, timing and prevalence aligned.
            if key in ('events', 'prevalence'):
                shapes.add_hlines((boundary + 0.5 for boundary in range(len(items) - 1)),
                                  line=dict(color='#E8ECEF', width=0.5), row=row, col=column)
    shapes.apply()

    def domain(column):
        return getattr(fig.layout, 'xaxis' if column == 1 else f'xaxis{column}').domain

    def heading(text, x, y, size=13):
        fig.add_annotation(text=text, x=x, y=y, xref='paper', yref='paper',
                           showarrow=False, xanchor='center', yanchor='bottom',
                           font=dict(size=size, color=INK))

    for column, (_, title, _, _) in enumerate(specs, start=1):
        bounds = domain(column)
        heading(f'<b>{title}</b>', sum(bounds) / 2, 1.06)
    heading("First occurrence per patient" if timing == "first" else "All occurrences",
            sum(domain(1)) / 2, 1.015, 11)
    for column, (key, _, panel, _) in enumerate(specs, start=1):
        if key in ("age", "male"):
            label = "Mean" if key == "age" else "Proportion"
            has_intervals = any(
                trace.type == 'scatter' and trace.error_x.visible is not False
                and ((trace.error_x.array is not None and len(trace.error_x.array) > 0)
                     or trace.error_x.value is not None)
                for trace in panel.data
            )
            heading(label + (" (95% CI)" if has_intervals else ""),
                    sum(domain(column)) / 2, 1.015, 11)
    prevalence_bounds = domain(2)
    heading(f'<span style="color:{TARGET}">● Target</span>   <span style="color:{COMPARATOR}">○ Comparison</span>',
            sum(prevalence_bounds) / 2, 1.015, 11)
    if have_clusters:
        left, right = domain(base_cols + 1)[0], domain(cols)[1]
        # Paper coordinates shrink the header gaps on short plots. Reserve
        # pixels for the two-line cluster counts and the colour legend.
        plot_height = max(1, height - fig.layout.margin.t - fig.layout.margin.b)
        cluster_heading_y = 1.005
        legend_y = max(1.095, cluster_heading_y + 44 / plot_height)
        cluster_title_y = max(1.15, legend_y + 24 / plot_height)
        heading('<b>Patient clusters</b>', (left + right) / 2, cluster_title_y)
        heading(f'<span style="color:{BLUE}">■ Below</span>   <span style="color:{ORANGE}">■ Above</span> target prevalence'
                f'   <span style="color:{UNAVAILABLE_REFERENCE_COLOUR}">■</span> Unavailable',
                (left + right) / 2, legend_y, 11)
        counts = cluster_results.get('cluster_counts') or {}
        assignments = cluster_results.get('patient_assignments', [])
        assignments = assignments if isinstance(assignments, pd.DataFrame) else pd.DataFrame(assignments)
        if not counts and not assignments.empty and 'cluster' in assignments:
            counts = assignments['cluster'].value_counts().to_dict()
        for index in range(cluster_count):
            label = f'C{index + 1}'
            count = counts.get(label)
            display = (display_map or {}).get(label, label)
            text = f'<b>{display}</b>' + (f'<br>n={int(count):,}' if count is not None else '')
            heading(text, sum(domain(base_cols + index + 1)) / 2, cluster_heading_y, 12)
    return fig
