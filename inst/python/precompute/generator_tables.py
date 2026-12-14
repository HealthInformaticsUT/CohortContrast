"""Aggregate occurrence and patient-burden histograms for summary exports.

Patient-level intermediate values stay in memory. Only banded tables leave
these helpers, except for the explicitly internal burden-value calculation.
"""

import numpy as np
import pandas as pd


OCCURRENCE_BANDS = (
    [(n, n) for n in range(1, 11)]
    + [(11, 15), (16, 20), (21, 30), (31, 50), (51, 100), (101, -1)]
)
BURDEN_BANDS = (
    [(n, n) for n in range(21)]
    + [(21, 25), (26, 30), (31, 40), (41, 50), (51, 75),
       (76, 100), (101, 150), (151, 200), (201, 300), (301, 500), (501, -1)]
)
BURDEN_MEASURES = (
    "n_concepts", "n_days", "n_records", "n_weeks",
    "max_records_day", "max_records_week",
)


def _concept_group_columns(df_exploded):
    # Match the grouping used by compute_ordinal_summaries_vectorized.
    has_heritage = (
        "HERITAGE" in df_exploded.columns
        and df_exploded["HERITAGE"].notna().any()
    )
    return ["CONCEPT_ID", "HERITAGE"] if has_heritage else ["CONCEPT_ID"]


def _day_events(df_exploded, group_columns):
    columns = ["PERSON_ID"] + group_columns + ["TIME_TO_EVENT"]
    events = df_exploded[columns].copy()
    days = pd.to_numeric(events.pop("TIME_TO_EVENT"), errors="coerce")
    days = days.to_numpy(dtype=float, na_value=np.nan)
    valid = np.isfinite(days)
    events = events.loc[valid].copy()
    events["DAY"] = np.rint(days[valid]).astype(np.int64)
    events = events.dropna(subset=["PERSON_ID"] + group_columns)
    for column in ["PERSON_ID"] + group_columns:
        events[column] = events[column].astype("string")
    return events.drop_duplicates(["PERSON_ID"] + group_columns + ["DAY"])


def _merged_bands(values, bands, min_cell_count):
    """Count nonempty bands, merging sparse neighbours without changing totals."""
    values = np.asarray(values, dtype=np.int64)
    if not len(values) or (min_cell_count > 1 and len(values) < min_cell_count):
        return []
    starts = np.asarray([start for start, _ in bands], dtype=np.int64)
    band_ids = np.searchsorted(starts, values, side="right") - 1
    if (band_ids < 0).any():
        raise ValueError("Histogram values fall below the first band.")
    counts = np.bincount(band_ids, minlength=len(bands))
    sums = np.zeros(len(bands), dtype=np.int64)
    np.add.at(sums, band_ids, values)
    rows = [
        [int(start), int(end), int(counts[i]), int(sums[i])]
        for i, (start, end) in enumerate(bands) if counts[i] > 0
    ]
    if min_cell_count <= 1:
        return rows

    # Empty bands are absent. Neighbours may therefore span an empty range.
    for i in range(len(rows) - 1, 0, -1):
        if rows[i][2] < min_cell_count:
            rows[i - 1][1] = rows[i][1]
            rows[i - 1][2] += rows[i][2]
            rows[i - 1][3] += rows[i][3]
            del rows[i]
    if len(rows) > 1 and rows[0][2] < min_cell_count:
        rows[1][0] = rows[0][0]
        rows[1][2] += rows[0][2]
        rows[1][3] += rows[0][3]
        del rows[0]
    return rows


def compute_occurrence_counts(df_exploded, min_cell_count=5):
    """Count patients by their distinct rounded occurrence days per concept."""
    group_columns = _concept_group_columns(df_exploded)
    events = _day_events(df_exploded, group_columns)
    frequencies = (
        events.groupby(group_columns + ["PERSON_ID"], sort=True)
        .size().rename("occurrences").reset_index()
    )
    rows = []
    for key, group in frequencies.groupby(group_columns, sort=True):
        if not isinstance(key, tuple):
            key = (key,)
        for band in _merged_bands(group["occurrences"], OCCURRENCE_BANDS, min_cell_count):
            rows.append(list(key) + band)
    integer_columns = ["occurrences_from", "occurrences_to", "patient_count", "occurrence_sum"]
    result = pd.DataFrame(rows, columns=group_columns + integer_columns)
    return result.astype({**{column: "string" for column in group_columns},
                          **{column: "int64" for column in integer_columns}})


def compute_patient_burden_values(df_exploded, target_patient_ids):
    """Compute internal per-patient measures once, including zero-record patients.

    Do not write this frame to a summary folder. Pass it to
    compute_patient_burden() for overall or cluster-level aggregate histograms.
    Concepts are identified by CONCEPT_ID alone for these measures.
    """
    patient_ids = pd.Series(target_patient_ids, dtype="string").dropna().drop_duplicates()
    patient_ids = pd.Index(patient_ids.sort_values(), name="PERSON_ID")
    events = _day_events(df_exploded, ["CONCEPT_ID"])
    events = events[events["PERSON_ID"].isin(patient_ids)].copy()
    events["WEEK"] = events["DAY"] // 7
    by_patient = events.groupby("PERSON_ID", sort=True)
    values = pd.DataFrame({
        "n_concepts": by_patient["CONCEPT_ID"].nunique(),
        "n_days": by_patient["DAY"].nunique(),
        "n_records": by_patient.size(),
        "n_weeks": by_patient["WEEK"].nunique(),
        "max_records_day": events.groupby(["PERSON_ID", "DAY"]).size().groupby(level=0).max(),
        "max_records_week": events.groupby(["PERSON_ID", "WEEK"]).size().groupby(level=0).max(),
    })
    values = values.reindex(patient_ids, fill_value=0).fillna(0).astype("int64")
    return values.reset_index()


def compute_patient_burden(values, assignments=None, min_cell_count=5):
    """Aggregate internal burden values overall or by PERSON_ID/cluster assignments."""
    if values["PERSON_ID"].duplicated().any():
        raise ValueError("Patient burden values must contain one row per patient.")
    if assignments is None:
        grouped_values = values.assign(group="overall")
    else:
        groups = assignments[["PERSON_ID", "cluster"]].drop_duplicates().copy()
        if groups[["PERSON_ID", "cluster"]].isna().any().any():
            raise ValueError("Patient cluster assignments must not be missing.")
        groups["PERSON_ID"] = groups["PERSON_ID"].astype("string")
        groups["cluster"] = groups["cluster"].astype("string")
        if groups["PERSON_ID"].duplicated().any():
            raise ValueError("Each patient must belong to only one cluster.")
        grouped_values = values.merge(groups.rename(columns={"cluster": "group"}),
                                      on="PERSON_ID", how="inner", validate="one_to_one")
    rows = []
    for group, group_values in grouped_values.groupby("group", sort=True):
        for measure in BURDEN_MEASURES:
            for band in _merged_bands(group_values[measure], BURDEN_BANDS, min_cell_count):
                rows.append([measure, str(group)] + band)
    integer_columns = ["value_from", "value_to", "patient_count", "value_sum"]
    result = pd.DataFrame(rows, columns=["measure", "group"] + integer_columns)
    return result.astype({"measure": "string", "group": "string",
                          **{column: "int64" for column in integer_columns}})
