"""Timing views shared by patient-level plots and aggregate exports."""

import numpy as np
import pandas as pd


def first_occurrence_events(df_exploded):
    """Keep the earliest finite event for each patient, concept and heritage.

    Input times must already be exploded into individual rows. The original
    relative event time is retained without rounding or converting to day bins.
    Missing heritage values form their own group. Other columns are retained
    from the selected event so the result can use the same summary pipeline.
    """
    events = df_exploded.copy().reset_index(drop=True)
    events["TIME_TO_EVENT"] = pd.to_numeric(events["TIME_TO_EVENT"], errors="coerce")
    events = events.loc[np.isfinite(events["TIME_TO_EVENT"])].dropna(
        subset=["PERSON_ID", "CONCEPT_ID"]
    )
    keys = ["PERSON_ID", "CONCEPT_ID"]
    if "HERITAGE" in events.columns:
        keys.append("HERITAGE")
    return (events.sort_values("TIME_TO_EVENT", kind="stable")
            .drop_duplicates(keys, keep="first")
            .sort_index().reset_index(drop=True))
