"""First recorded timing per patient, independently of repeated-occurrence rules."""

import json

import numpy as np
import pandas as pd
from scipy import stats

from data.timing import first_occurrence_events


def compute_first_occurrence_summaries(preprocessed, min_cell_count=0):
    """Return aggregate timing from each patient's first record of a concept.

    Counts and timing are missing when fewer than the required number of
    patients contribute, with a minimum of five even when other suppression is disabled.
    No patient identifiers or individual dates are returned.
    """
    minimum_support = max(min_cell_count, 5)
    events = first_occurrence_events(preprocessed.df_exploded)
    group_columns = ["CONCEPT_ID"]
    if "HERITAGE" in events.columns and events["HERITAGE"].notna().any():
        group_columns.append("HERITAGE")
    rows = []
    for key, group in events.groupby(group_columns, dropna=False, sort=True):
        key = key if isinstance(key, tuple) else (key,)
        times = group["TIME_TO_EVENT"].to_numpy(dtype=float)
        count = len(times)
        supported = count >= minimum_support
        row = dict(zip(group_columns, key))
        row["CONCEPT_NAME"] = preprocessed.concept_name_lookup.get(str(key[0]), str(key[0]))
        row.update(patient_count=count if supported else pd.NA,
                   time_count=count if supported else pd.NA,
                   time_min=np.nan, time_max=np.nan, time_median=np.nan,
                   time_q1=np.nan, time_q3=np.nan,
                   time_kde_x="[]", time_kde_y="[]", timing_basis="first")
        if supported:
            q1, median, q3 = np.percentile(times, [25, 50, 75])
            row.update(time_min=float(times.min()), time_max=float(times.max()),
                       time_median=float(median), time_q1=float(q1), time_q3=float(q3))
            if count > 3 and np.std(times) > 0:
                try:
                    kde = stats.gaussian_kde(times)
                    x = np.linspace(times.min(), times.max(), 100)
                    row["time_kde_x"] = json.dumps(x.tolist())
                    row["time_kde_y"] = json.dumps(kde(x).tolist())
                except (ValueError, np.linalg.LinAlgError):
                    # Quartiles remain available when a density cannot be estimated.
                    pass
        rows.append(row)
    columns = group_columns + ["CONCEPT_NAME", "patient_count", "time_count",
                               "time_min", "time_max", "time_median", "time_q1", "time_q3",
                               "time_kde_x", "time_kde_y", "timing_basis"]
    result = pd.DataFrame(rows, columns=columns)
    return result.astype({**{column: "string" for column in group_columns + ["CONCEPT_NAME", "time_kde_x", "time_kde_y", "timing_basis"]},
                          "patient_count": "Int64", "time_count": "Int64",
                          **{column: "float64" for column in ["time_min", "time_max", "time_median", "time_q1", "time_q3"]}})
