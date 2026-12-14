"""Cluster columns use the same clinical and occurrence keys as the plotted rows."""

import re
from typing import Dict, List, Optional

import numpy as np
import pandas as pd
import plotly.graph_objects as go

from data.occurrences import event_times, patient_rows_for_concept, row_occurrence
from utils.helpers import normalize_concept_id


UNAVAILABLE_REFERENCE_COLOUR = "#E3E7EA"


def _to_dataframe(data):
    if isinstance(data, pd.DataFrame):
        return data
    return pd.DataFrame(data) if isinstance(data, list) and data else pd.DataFrame()


def _value(row, *columns):
    """Read aliases without treating a recorded zero as missing."""
    for column in columns:
        value = row.get(column)
        if value is not None and pd.notna(value):
            return value
    return None


def _number(value):
    try:
        value = float(value)
        return value if np.isfinite(value) else None
    except (TypeError, ValueError):
        return None


def _detail(row, *columns):
    """An explicit missing estimate remains authoritative across aliases."""
    for column in columns:
        if column in row:
            return _number(row[column])
    return None


def _cell_text(prevalence, frequency, timing, width=None):
    label = f"{prevalence:.0%}" if prevalence is not None else "NA"
    details = []
    if frequency is not None:
        details.append(f"{frequency:g}×")
    if timing is not None:
        details.append(f"{timing:g} d")
    detail = " · ".join(details)
    # Responsive figures have no measured width yet. Keep those cells compact;
    # the complete details are available on hover at every width.
    if detail and width is not None and width >= 120 and len(detail) * 6 <= width - 8:
        return label + f"<br><span style='font-size:10px'>{detail}</span>"
    return label


def _cell_hover(cluster, prevalence, overall, frequency, timing):
    difference = (prevalence - overall) * 100 if prevalence is not None and overall is not None else None
    return (f"{cluster}<br>Cluster prevalence: {prevalence:.2%}" if prevalence is not None
            else f"{cluster}<br>Cluster prevalence: NA (unavailable or withheld)") + (
        f"<br>Overall target prevalence: {overall:.2%}" if overall is not None
        else "<br>Overall target prevalence: NA") + (
        f"<br>Difference: {difference:+g} percentage points" if difference is not None
        else "<br>Difference: NA") + (
        "<br>Colour unavailable: overall target prevalence unavailable or withheld."
        if prevalence is not None and overall is None else "") + (
        f"<br>Median occurrence count: {frequency:g}" if frequency is not None
        else "<br>Median occurrence count: NA") + (
        f"<br>Median timing: {timing:g} days" if timing is not None
        else "<br>Median timing: NA")


def _cell_width(figure, row, column):
    width = figure.layout.width
    if width is None:
        return None
    subplot = figure.get_subplot(row, column)
    domain = subplot.xaxis.domain
    margin = figure.layout.margin
    left = 80 if margin.l is None else margin.l
    right = 80 if margin.r is None else margin.r
    return max(0, width - left - right) * (domain[1] - domain[0])


def _flag(value):
    if isinstance(value, str):
        return value.strip().lower() in {"true", "1", "yes", "y"}
    return bool(value) if value is not None and pd.notna(value) else False


def _cluster_label(value):
    value = normalize_concept_id(value)
    return value if value.startswith("C") else "C" + value


def _canonical_row(row, heritage=None, references=()):
    """Read current rows and the raw synthetic IDs in older ordinal parquet."""
    result = dict(row)
    raw_id = _value(row, "CONCEPT_ID", "concept_id", "_concept_id")
    cid = normalize_concept_id(raw_id) if raw_id is not None else None
    original = _value(row, "ORIGINAL_CONCEPT_ID", "original_concept_id")
    ordinal = _flag(_value(row, "IS_ORDINAL", "is_ordinal"))
    number = row_occurrence(row)
    explicit_occurrence = "OCCURRENCE" in row or "occurrence" in row
    explicit_rank = explicit_occurrence or _value(row, "ORDINAL", "ordinal") is not None
    if ordinal and original is not None:
        cid = normalize_concept_id(original)
    elif ordinal and cid is not None:
        # Old summaries used '<clinical ID>_<rank>'. Only the explicit ordinal
        # flag authorizes interpreting that suffix as an encoded row identity.
        match = re.fullmatch(r"(.+)_(10|[1-9])", cid)
        if match and (not explicit_rank or number == int(match.group(2))):
            cid = match.group(1)
            if not explicit_rank:
                number = int(match.group(2))
    if ordinal and not explicit_rank and raw_id is not None:
        match = re.fullmatch(r"(.+)_(10|[1-9])", normalize_concept_id(raw_id))
        if match and (original is None or normalize_concept_id(original) == match.group(1)):
            cid, number = match.group(1), int(match.group(2))
    if not explicit_rank and raw_id is not None:
        # Numeric synthetic IDs cannot be decoded arithmetically. An exact,
        # unique old dashboard ID may supply its original ID and rank instead.
        matches = [reference for reference in references
                   if reference["_raw_id"] == normalize_concept_id(raw_id)
                   and reference["CONCEPT_ID"] != normalize_concept_id(raw_id)]
        identities = {(reference["CONCEPT_ID"], reference["OCCURRENCE"]) for reference in matches}
        if len(identities) == 1:
            cid, number = next(iter(identities))
    domain = _value(row, "HERITAGE", "heritage")
    domain = heritage if domain is None else domain
    level = _value(row, "ABSTRACTION_LEVEL", "abstraction_level")
    result.update(CONCEPT_ID=cid, HERITAGE=str(domain) if domain is not None else None,
                  ABSTRACTION_LEVEL=normalize_concept_id(level) if level is not None else None,
                  OCCURRENCE=number, _raw_id=normalize_concept_id(raw_id) if raw_id is not None else None)
    return result


def _key(row):
    return (row["CONCEPT_ID"], row["ABSTRACTION_LEVEL"], row["HERITAGE"], row["OCCURRENCE"])


def _compatible(left, right):
    return (left[0] == right[0] and left[3] == right[3]
            and all(a is None or b is None or a == b for a, b in zip(left[1:3], right[1:3])))


def _scoped_row(row, references):
    """Fill legacy missing scope only when its displayed family is unambiguous."""
    result = dict(row)
    if result["HERITAGE"] is not None and result["ABSTRACTION_LEVEL"] is not None:
        return result
    matches = [reference for reference in references if _compatible(_key(result), _key(reference))]
    for column in ("HERITAGE", "ABSTRACTION_LEVEL"):
        if result[column] is None:
            values = {reference[column] for reference in matches if reference[column] is not None}
            if len(values) > 1:
                return None
            if len(values) == 1:
                result[column] = next(iter(values))
                matches = [reference for reference in matches if _compatible(_key(result), _key(reference))]
    return result


def _add_entry(lookup, key, entry):
    # Duplicate aliases with identical estimates are harmless. Conflicting rows
    # are unavailable rather than dependent on their order in the file.
    if key not in lookup:
        lookup[key] = entry
    elif lookup[key] != entry:
        lookup[key] = None


def _lookup(lookup, key, cluster=None):
    exact = key + (cluster,) if cluster is not None else key
    if exact in lookup:
        return lookup[exact]
    candidates = [entry for candidate, entry in lookup.items()
                  if (cluster is None or candidate[-1] == cluster)
                  and _compatible(key, candidate[:4])]
    return candidates[0] if len(candidates) == 1 else None


def _patient_entry(patients, item, assignments, cluster, references):
    if patients.empty or assignments.empty:
        return None
    cluster_column = "cluster" if "cluster" in assignments else "CLUSTER"
    patient_column = "patient_id" if "patient_id" in assignments else "PERSON_ID"
    if cluster_column not in assignments or patient_column not in assignments:
        return None
    members = {normalize_concept_id(value) for value in assignments.loc[
        assignments[cluster_column].map(_cluster_label).eq(cluster), patient_column]}
    if not members:
        return None
    request = dict(item)
    family = patients.loc[patients.CONCEPT_ID.map(normalize_concept_id).eq(item["CONCEPT_ID"])]
    for column in ("HERITAGE", "ABSTRACTION_LEVEL"):
        if column in family and request[column] is not None:
            family = family.loc[family[column].map(normalize_concept_id).eq(request[column])]
    for column in ("HERITAGE", "ABSTRACTION_LEVEL"):
        if column not in family:
            possible = {row[column] for row in references
                        if row["CONCEPT_ID"] == item["CONCEPT_ID"] and row["OCCURRENCE"] == item["OCCURRENCE"]}
            if len(possible - {None}) > 1:
                return None
        elif request[column] is None:
            possible = {normalize_concept_id(value) for value in family[column].dropna()}
            if len(possible) > 1:
                return None
            if possible:
                request[column] = next(iter(possible))
    # Missing legacy abstraction must remain unspecified, not a literal None
    # predicate. The caller has already refused ambiguous summary scope.
    if request["ABSTRACTION_LEVEL"] is None:
        request.pop("ABSTRACTION_LEVEL")
    selected = patient_rows_for_concept(patients, request)
    selected = selected.loc[selected.PERSON_ID.map(normalize_concept_id).isin(members)]
    present = selected.PERSON_ID.map(normalize_concept_id).nunique()
    times = [time for values in selected.TIME_TO_EVENT for time in event_times(values)]
    counts = [len({time for values in records.TIME_TO_EVENT for time in event_times(values)})
              for _, records in selected.groupby("PERSON_ID", dropna=False)]
    known_counts = [count for count in counts if count > 0]
    return {"prevalence": present / len(members),
            "median_days": float(np.median(times)) if times else None,
            "median_count": float(np.median(known_counts)) if known_counts else None}


def add_cluster_columns_to_figure(
    fig_combined, *, clustering_results: Optional[Dict], heritage_groups_order: Dict,
    heritages_with_data: List[str], base_cols: int, optimal_k: int,
    dashboard_data: List[Dict], data_patients: pd.DataFrame,
) -> None:
    """Add measured prevalence cells, separating all and every numbered row."""
    results = clustering_results or {}
    raw_summary = results.get("summary_matrix", [])
    summary = _to_dataframe(raw_summary)
    assignments = _to_dataframe(results.get("patient_assignments", []))
    dashboard = [_canonical_row(row) for row in dashboard_data]
    plotted = {heritage: [_canonical_row(item, heritage, dashboard) for item in items]
               for heritage, items in heritage_groups_order.items()}
    references = dashboard + [row for rows in plotted.values() for row in rows]
    dashboard_lookup = {}
    for row in dashboard:
        scoped = _scoped_row(row, references)
        if scoped is not None:
            _add_entry(dashboard_lookup, _key(scoped),
                       {"prevalence": _number(_value(row, "TARGET_SUBJECT_PREVALENCE"))})
    cluster_lookup = {}
    # Keep absent legacy fields distinct from explicit nulls when the source is
    # already records; DataFrame construction would fill both with NaN.
    summary_rows = raw_summary if isinstance(raw_summary, list) else summary.to_dict("records")
    for source in summary_rows:
        row = _scoped_row(_canonical_row(source, references=references), references)
        cluster = _value(source, "cluster", "CLUSTER")
        if row is not None and cluster is not None:
            entry = {"prevalence": _number(_value(source, "prevalence", "PREVALENCE")),
                     "median_days": _detail(source, "time_median", "median_days", "MEDIAN_DAYS"),
                     "median_count": _detail(source, "median_count", "median_occurrence_count", "MEDIAN_COUNT")}
            _add_entry(cluster_lookup, _key(row) + (_cluster_label(cluster),), entry)

    unavailable_shapes = []
    for row_index, heritage in enumerate(heritages_with_data, start=1):
        items = plotted[heritage]
        for cluster_index in range(optimal_k):
            cluster = f"C{cluster_index + 1}"
            colours, cells = [], []
            for item in items:
                scoped = _scoped_row(item, references)
                key = _key(scoped or item)
                entry = _lookup(cluster_lookup, key, cluster) if scoped is not None else None
                if entry is None and scoped is not None:
                    entry = _patient_entry(data_patients, scoped, assignments, cluster, references)
                prevalence = (entry or {}).get("prevalence")
                overall = (_lookup(dashboard_lookup, key) or {}).get("prevalence")
                difference = prevalence - overall if prevalence is not None and overall is not None else None
                colours.append([difference])
                cells.append((prevalence, overall, (entry or {}).get("median_count"),
                              (entry or {}).get("median_days")))
            column = base_cols + cluster_index + 1
            width = _cell_width(fig_combined, row_index, column)
            missing_reference = [index for index, (value, overall, _, _) in enumerate(cells)
                                 if value is not None and overall is None]
            if missing_reference:
                subplot = fig_combined.get_subplot(row_index, column)
                xref = subplot.xaxis.plotly_name.replace("axis", "")
                yref = subplot.yaxis.plotly_name.replace("axis", "")
                unavailable_shapes.extend(dict(
                    type="rect", name="cluster-reference-unavailable",
                    xref=xref, yref=yref, x0=-.5, x1=.5,
                    y0=index-.5, y1=index+.5,
                    fillcolor=UNAVAILABLE_REFERENCE_COLOUR,
                    line=dict(color="white", width=3), layer="below",
                ) for index in missing_reference)
            fig_combined.add_trace(go.Heatmap(
                z=colours, x=[0], y=list(range(len(items))),
                colorscale=[[0, "#377AA8"], [0.5, "#F7F7F4"], [1, "#D47B32"]],
                zmin=-1, zmax=1, showscale=False, xgap=3, ygap=3,
                hoverinfo="skip", hoverongaps=False,
            ), row=row_index, col=column)
            fig_combined.add_trace(go.Scatter(
                x=[0] * len(items), y=list(range(len(items))), mode="text",
                text=[_cell_text(value, frequency, timing, width) for value, _, frequency, timing in cells],
                textfont=dict(size=13, color="#20252A"),
                customdata=[[value, overall] for value, overall, _, _ in cells],
                hovertext=[_cell_hover(cluster, value, overall, frequency, timing)
                           for value, overall, frequency, timing in cells],
                hovertemplate="%{hovertext}<extra></extra>", showlegend=False,
            ), row=row_index, col=column)
    if unavailable_shapes:
        # A separate background marks unavailability without inventing a zero
        # difference. Validate all rectangles together rather than once per row.
        fig_combined.layout.shapes = [*fig_combined.layout.shapes, *unavailable_shapes]
