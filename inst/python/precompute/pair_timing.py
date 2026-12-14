"""Aggregate first-event timing and shared recording days for concept pairs."""

import numpy as np
import pandas as pd
from scipy import sparse


def _small_positive(values, minimum):
    return (values > 0) & (values < minimum)


def _shared_day_support(day_matrix, day_patients, days, n_both):
    """Count patients supporting shared days and each unshared remainder."""
    n, concept_count = days.shape
    shared_support = np.zeros((concept_count, concept_count), dtype=np.int64)
    unshared_1 = np.zeros_like(shared_support)
    unshared_2 = np.zeros_like(shared_support)
    by_concept = day_matrix.T.tocsr()
    for a in range(concept_count):
        rows = by_concept.indices[by_concept.indptr[a]:by_concept.indptr[a + 1]]
        patient_map = sparse.csr_matrix(
            (np.ones(len(rows), dtype=np.int64),
             (day_patients[rows], np.arange(len(rows)))),
            shape=(n, len(rows)),
        )
        # A positive entry is the number of shared days for one patient and pair.
        shared_by_patient = (patient_map @ day_matrix[rows]).tocoo()
        shared_support[a] = np.bincount(shared_by_patient.col,
                                       minlength=concept_count)
        all_days_a_shared = shared_by_patient.data == days[shared_by_patient.row, a]
        all_days_b_shared = shared_by_patient.data == days[
            shared_by_patient.row, shared_by_patient.col
        ]
        unshared_1[a] = n_both[a] - np.bincount(
            shared_by_patient.col[all_days_a_shared], minlength=concept_count
        )
        unshared_2[a] = n_both[a] - np.bincount(
            shared_by_patient.col[all_days_b_shared], minlength=concept_count
        )
    return shared_support, unshared_1, unshared_2


def compute_pairwise_timing(df_exploded, min_cell_count=5, min_pair_for_summary=20):
    """Summarise unordered concept pairs among patients with both concepts.

    Days follow the pair-timing reference definition: floor the relative event
    time, then count each concept once per patient and day. Medians and log-day
    correlations require ``min_pair_for_summary`` patients (20 by default),
    and never fewer than the count-support threshold.

    Pairs below ``max(min_cell_count, 5)`` actual patients are omitted. This
    minimum of five also applies when other exports disable suppression.
    Within retained pairs, counts
    supported by fewer patients are null, as are counts exposing a small subset
    by subtraction. Null means withheld, while zero means no qualifying events.
    Shared days are supported by distinct patients, rather than
    the number of days contributed by those patients. No patient-level records
    or identifiers are returned.
    """
    min_cell_count = max(min_cell_count, 5)
    min_pair_for_summary = max(min_pair_for_summary, min_cell_count)
    ev = df_exploded[["PERSON_ID", "CONCEPT_ID", "TIME_TO_EVENT"]].copy()
    ev["CONCEPT_ID"] = ev["CONCEPT_ID"].astype(str).str.replace(r"\.0$", "", regex=True)
    ev["DAY"] = np.floor(pd.to_numeric(ev["TIME_TO_EVENT"], errors="coerce"))
    ev = ev.loc[np.isfinite(ev["DAY"])].drop_duplicates(
        ["PERSON_ID", "CONCEPT_ID", "DAY"]
    )
    concepts = sorted(ev["CONCEPT_ID"].unique())
    ci = pd.Series(np.arange(len(concepts)), index=concepts)
    pi = pd.Series(np.arange(ev["PERSON_ID"].nunique()),
                   index=np.sort(ev["PERSON_ID"].unique()))
    n, concept_count = len(pi), len(concepts)
    i = pi.loc[ev["PERSON_ID"]].to_numpy(dtype=np.int64)
    j = ci.loc[ev["CONCEPT_ID"]].to_numpy(dtype=np.int64)

    grouped = pd.DataFrame({"i": i, "j": j, "d": ev["DAY"].to_numpy()})
    grouped = grouped.groupby(["i", "j"])["d"].agg(["min", "size"]).reset_index()
    first = np.full((n, concept_count), np.nan)
    first[grouped["i"], grouped["j"]] = grouped["min"]
    days = np.zeros((n, concept_count))
    days[grouped["i"], grouped["j"]] = grouped["size"]
    has = (days > 0).astype(float)
    log_days = np.where(days > 0, np.log(np.maximum(days, 1)), 0.0)
    n_both = has.T @ has

    # Tuple keys remain unique even for dates more than 100,000 days apart.
    if len(ev):
        patient_days = pd.MultiIndex.from_arrays([i, ev["DAY"].to_numpy()])
        day_rows, unique_days = pd.factorize(patient_days, sort=True)
        day_patients = unique_days.get_level_values(0).to_numpy(dtype=np.int64)
    else:
        day_rows = day_patients = np.array([], dtype=np.int64)
    day_matrix = sparse.csr_matrix(
        (np.ones(len(j), dtype=np.int64), (day_rows, j)),
        shape=(len(day_patients), concept_count),
    )
    shared = (day_matrix.T @ day_matrix).toarray()
    days_1 = days.T @ has

    sx = log_days.T @ has
    sxx = (log_days ** 2).T @ has
    sxy = log_days.T @ log_days
    with np.errstate(divide="ignore", invalid="ignore"):
        covariance = sxy / n_both - (sx / n_both) * (sx.T / n_both)
        variance_a = sxx / n_both - (sx / n_both) ** 2
        variance_b = sxx.T / n_both - (sx.T / n_both) ** 2
        correlation = covariance / np.sqrt(variance_a * variance_b)

    # Subtracting moments can produce tiny nonzero variances for constant
    # counts. Check those pairs against the actual counts before reporting a
    # correlation. A genuine, small variance remains eligible for reporting.
    tolerance_a = 32 * np.finfo(float).eps * np.abs(sxx / np.maximum(n_both, 1))
    tolerance_b = tolerance_a.T
    suspect = ((np.abs(variance_a) <= tolerance_a)
               | (np.abs(variance_b) <= tolerance_b))
    suspect &= n_both >= min_pair_for_summary
    suspect_a, suspect_b = np.nonzero(np.triu(suspect, k=1))
    for a, b in zip(suspect_a, suspect_b):
        both = (days[:, a] > 0) & (days[:, b] > 0)
        counts_a, counts_b = days[both, a], days[both, b]
        if np.ptp(counts_a) == 0 or np.ptp(counts_b) == 0:
            correlation[a, b] = correlation[b, a] = np.nan

    same_day = np.zeros((concept_count, concept_count))
    within_7 = np.zeros_like(same_day)
    before = np.zeros_like(same_day)
    medians = np.full_like(same_day, np.nan)
    with np.errstate(invalid="ignore"):
        for a in range(concept_count):
            difference = first - first[:, [a]]
            same_day[a] = np.nansum(difference == 0, axis=0)
            within_7[a] = np.nansum(np.abs(difference) <= 7, axis=0)
            before[a] = np.nansum(difference > 0, axis=0)
            supported = n_both[a] >= min_pair_for_summary
            if supported.any():
                medians[a, supported] = np.nanmedian(difference[:, supported], axis=0)

    a_idx, b_idx = np.triu_indices(concept_count, k=1)
    keep = n_both[a_idx, b_idx] >= min_cell_count
    a_idx, b_idx = a_idx[keep], b_idx[keep]
    summary_supported = n_both[a_idx, b_idx] >= min_pair_for_summary
    concept_ids = np.asarray(concepts, dtype=object)
    out = pd.DataFrame({
        "concept_id_1": concept_ids[a_idx],
        "concept_id_2": concept_ids[b_idx],
        "n_both": n_both[a_idx, b_idx].astype(np.int64),
        "n_first_same_day": same_day[a_idx, b_idx].astype(np.int64),
        "n_first_within_7_days": within_7[a_idx, b_idx].astype(np.int64),
        "n_first_1_before_2": before[a_idx, b_idx].astype(np.int64),
        "median_days_first_1_to_first_2": np.where(
            summary_supported, medians[a_idx, b_idx], np.nan
        ),
        "n_days_1": days_1[a_idx, b_idx].astype(np.int64),
        "n_days_2": days_1[b_idx, a_idx].astype(np.int64),
        "n_shared_days": shared[a_idx, b_idx].astype(np.int64),
        "log_days_correlation": np.where(
            summary_supported, np.round(correlation[a_idx, b_idx], 2), np.nan
        ),
    })
    out["concept_id_1"] = out["concept_id_1"].astype("string")
    out["concept_id_2"] = out["concept_id_2"].astype("string")
    total = out["n_both"].to_numpy()
    same = out["n_first_same_day"].to_numpy()
    near = out["n_first_within_7_days"].to_numpy()
    earlier = out["n_first_1_before_2"].to_numpy()
    small = lambda values: _small_positive(values, min_cell_count)
    masks = {
        "n_first_same_day": small(same) | small(total - same),
        "n_first_within_7_days": small(near) | small(total - near) | small(near - same),
        "n_first_1_before_2": (small(earlier) | small(total - earlier)
                               | small(total - same - earlier)),
    }
    shared_support, unshared_1, unshared_2 = _shared_day_support(
        day_matrix, day_patients, days, n_both
    )
    masks["n_shared_days"] = (
        small(shared_support[a_idx, b_idx])
        | small(unshared_1[a_idx, b_idx])
        | small(unshared_2[a_idx, b_idx])
    )
    for column, mask in masks.items():
        out[column] = out[column].astype("Int64").mask(mask)
    return out
