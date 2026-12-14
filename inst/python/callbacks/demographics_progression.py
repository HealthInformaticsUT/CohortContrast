"""Read retained occurrence progressions independently of the active projection."""

from pathlib import Path

import numpy as np
import pandas as pd
import pyarrow.parquet as pq

from callbacks.demographics_helpers import _build_patient_demographics_table
from data.comparisons import load_comparison_manifest, resolve_comparison
from data.occurrences import concept_row_key, event_times, normalize_occurrence, occurrence_columns, occurrence_number


_FAMILY = ["CONCEPT_ID", "ABSTRACTION_LEVEL", "HERITAGE"]
_POINT_COLUMNS = _FAMILY + ["CONCEPT_NAME", "ORIGINAL_CONCEPT_ID", "OCCURRENCE", "ORDINAL",
                            "IS_ORDINAL", "patient_count", "age_mean", "male_proportion",
                            "male_ci_low", "male_ci_high", "n_ages"]


def _families(table):
    if not isinstance(table, pd.DataFrame) or "CONCEPT_ID" not in table:
        return {}
    return {concept_row_key(row)[:3]: row.get("CONCEPT_NAME", str(row["CONCEPT_ID"]))
            for row in occurrence_columns(table).to_dict("records")}


def _retained_families(data):
    key = "data_features_summary" if data.get("_mode") == "summary" else "data_features"
    table = data.get(key)
    if not isinstance(table, pd.DataFrame):
        table = data.get("concept_summaries", pd.DataFrame())
    return _families(table)


def _point_table(table, families, mode=None):
    if not isinstance(table, pd.DataFrame) or table.empty or "CONCEPT_ID" not in table:
        return pd.DataFrame(columns=_POINT_COLUMNS)
    table = occurrence_columns(table, mode)
    rows = []
    for row in table.to_dict("records"):
        key = concept_row_key(row)
        number = occurrence_number(key[3])
        if key[:3] not in families or number is None:
            continue
        row.update(CONCEPT_ID=key[0], ORIGINAL_CONCEPT_ID=key[0],
                   ABSTRACTION_LEVEL=key[1], HERITAGE=key[2], CONCEPT_NAME=families[key[:3]],
                   OCCURRENCE=number, ORDINAL=number)
        rows.append({column: row.get(column) for column in _POINT_COLUMNS})
    result = pd.DataFrame(rows, columns=_POINT_COLUMNS)
    for column in ("patient_count", "age_mean", "male_proportion", "male_ci_low", "male_ci_high", "n_ages"):
        result[column] = pd.to_numeric(result[column], errors="coerce")
    return result


def _numbered_summary_tables(source):
    root = source.get("_comparison_root")
    if root is None:
        return []
    root = Path(root)
    manifest = load_comparison_manifest(root)
    if not manifest:
        return []
    tables = []
    for mode in manifest.get("occurrence_views", {}):
        if normalize_occurrence(mode) == "all":
            continue
        folder, _ = resolve_comparison(root, source.get("_comparison"), mode)
        path = folder / "concept_summaries.parquet"
        if path.is_symlink():
            raise ValueError("Progression summaries must not be symlinks.")
        if path.is_file():
            columns = [column for column in pq.read_schema(path).names if column in _POINT_COLUMNS]
            table = pd.read_parquet(path, columns=columns)
            tables.append((table, mode))
    return tables


def _summary_points(source, families):
    tables = [_point_table(source.get("ordinal_summaries"), families)]
    mode = normalize_occurrence(source.get("_occurrence_mode", "all"))
    if mode != "all":
        tables.append(_point_table(source.get("concept_summaries"), families, mode))
    # Dedicated numbered summaries retain more ranks than older all-view
    # ordinal tables. Their recorded demographic estimates are authoritative.
    for table, number in _numbered_summary_tables(source):
        tables.append(_point_table(table, families, number))
    tables = [table for table in tables if not table.empty]
    if not tables:
        return pd.DataFrame(columns=_POINT_COLUMNS)
    result = pd.concat(tables, ignore_index=True)
    return result.drop_duplicates(_FAMILY + ["OCCURRENCE"], keep="last")


def _patient_points(data, source, families):
    canonical = source.get("_canonical_patients")
    has_canonical = isinstance(canonical, pd.DataFrame)
    complete = has_canonical or normalize_occurrence(source.get("_occurrence_mode", "all")) == "all"
    raw = canonical if has_canonical else source.get("data_patients", pd.DataFrame())
    if not isinstance(raw, pd.DataFrame) or raw.empty:
        return pd.DataFrame(columns=_POINT_COLUMNS), complete, {}
    raw = raw.copy()
    raw["PERSON_ID"] = raw.PERSON_ID.astype(str)
    labels = raw.COHORT_DEFINITION_ID.astype(str).str.lower().replace({"2": "target", "1": "control"})
    raw = raw.loc[labels.eq("target")].copy()
    initial = data.get("data_initial", pd.DataFrame()).copy()
    members = set(raw.PERSON_ID)
    if "SUBJECT_ID" in initial:
        initial["SUBJECT_ID"] = initial.SUBJECT_ID.astype(str)
        labels = initial.COHORT_DEFINITION_ID.astype(str).str.lower()
        members = set(initial.loc[labels.isin(["target", "2"]), "SUBJECT_ID"])
        raw = raw.loc[raw.PERSON_ID.isin(members)].copy()
    raw["_family"] = [concept_row_key(row)[:3] for row in raw.to_dict("records")]
    raw = raw.loc[raw._family.isin(families)].copy()
    if "PREVALENCE" in raw:
        raw = raw.loc[pd.to_numeric(raw.PREVALENCE, errors="coerce").gt(0)].copy()
    people = data.get("data_person", pd.DataFrame()).copy()
    if "PERSON_ID" in people:
        people["PERSON_ID"] = people.PERSON_ID.astype(str)
    demographics = _build_patient_demographics_table(
        {"data_person": people, "data_initial": initial}, members)
    gender = (people.drop_duplicates("PERSON_ID", keep="last").set_index("PERSON_ID").get("GENDER_CONCEPT_ID")
              if "PERSON_ID" in people else None)
    age = demographics.set_index("PERSON_ID").get("AGE", pd.Series(dtype=float))
    memberships = {}
    selected_number = occurrence_number(source.get("_occurrence_mode", "all"))
    for (person, family), group in raw.groupby(["PERSON_ID", "_family"], sort=False):
        if complete:
            times = {time for values in group.TIME_TO_EVENT for time in event_times(values)}
            maximum = min(10, max(1, len(times)))
            numbers = range(1, maximum + 1)
        else:
            # A projected-only legacy folder contains one genuine numbered
            # point, not enough information to reconstruct earlier ranks.
            numbers = [selected_number] if selected_number else []
        for number in numbers:
            memberships.setdefault((family, number), set()).add(person)
    rows = []
    for (family, number), members in memberships.items():
        ages = age.reindex(list(members)).dropna()
        sexes = gender.reindex(list(members)).dropna() if gender is not None else pd.Series(dtype=float)
        rows.append(dict(zip(_FAMILY, family), CONCEPT_NAME=families[family],
                         ORIGINAL_CONCEPT_ID=family[0], OCCURRENCE=number, ORDINAL=number,
                         patient_count=len(members), age_mean=ages.mean() if len(ages) else np.nan,
                         male_proportion=sexes.eq(8507).mean() if len(sexes) else np.nan))
    baseline = age.dropna()
    demo = {"age_mean": float(baseline.mean())} if len(baseline) else {}
    return pd.DataFrame(rows, columns=_POINT_COLUMNS), complete, demo


def prepare_ordinal_progression_context(parquet_data, *, all_data=None):
    """Use all available ranks for the active comparison's retained families.

    Neither the active analysis tables nor cached demographic artifacts are
    replaced. An unavailable legacy progression stays explicitly incomplete.
    """
    source = all_data if isinstance(all_data, dict) else parquet_data
    if (source.get("_comparison") != parquet_data.get("_comparison") or
            source.get("_base_study") != parquet_data.get("_base_study") or
            source.get("_mode", "patient") != parquet_data.get("_mode", "patient")):
        raise ValueError("Progression data must belong to the selected study and comparison.")
    if source.get("_comparison_root") is not None and parquet_data.get("_comparison_root") is not None:
        if Path(source["_comparison_root"]).resolve() != Path(parquet_data["_comparison_root"]).resolve():
            raise ValueError("Progression data must belong to the selected study and comparison.")
    families = _retained_families(parquet_data)
    if parquet_data.get("_mode", "patient") == "summary":
        points = _summary_points(source, families)
        complete = normalize_occurrence(source.get("_occurrence_mode", "all")) == "all"
        patient_demo = {}
    else:
        points, complete, patient_demo = _patient_points(parquet_data, source, families)
    metadata = source.get("_metadata", source.get("metadata", {})) or {}
    note = "Progression across available occurrences for this comparison."
    if not complete:
        note = "Only saved occurrence data is available. Re-export the patient study to add the full progression."
    return {"demo": {**metadata.get("demographics", {}), **patient_demo}, "ordinal_summaries": points,
            "progression_note": note, "progression_complete": complete}
