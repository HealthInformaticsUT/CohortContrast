"""Exact reference tests for single-parse All cluster descriptions."""
import copy
from collections import defaultdict
import os
from pathlib import Path
import sys
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, os.environ.get("COHORTCONTRAST_PYTHON", str(Path(__file__).resolve().parents[2] / "inst/python")))
from callbacks import clustering_state as current
from data.occurrences import concept_row_key, event_times, project_occurrences, row_occurrence
from utils.helpers import normalize_concept_id, get_unique_occurrences

# Frozen before this optimization; no execution path invokes the fast helper.
LEGACY_SOURCE = r'''
def refresh_preserved_clustering(parquet_data, dashboard_data, snapshot, selected_study):
    """Keep exact membership/labels, and recount the current mapped clinical rows.

    A model belongs to one comparator and occurrence. Membership must be identical,
    including patients without an event in the selected occurrence view.
    """
    if not isinstance(snapshot, dict):
        raise ValueError("No previous patient assignments are available for this view.")
    previous_scope = clustering_scope(snapshot.get("_study_key"))
    if snapshot.get("_study_key") and previous_scope != clustering_scope(selected_study):
        raise ValueError("Previous patient assignments belong to a different comparison or occurrence.")
    assignments = pd.DataFrame(snapshot.get("patient_assignments", []))
    initial = parquet_data.get("data_initial", pd.DataFrame())
    if not {"patient_id", "cluster"}.issubset(assignments) or not {"SUBJECT_ID", "COHORT_DEFINITION_ID"}.issubset(initial):
        raise ValueError("Previous patient assignments cannot be validated against this population.")
    population = {normalize_concept_id(value) for value in initial.loc[
        initial.COHORT_DEFINITION_ID.astype(str).eq("target"), "SUBJECT_ID"].dropna()}
    keys = assignments.patient_id.map(normalize_concept_id)
    if assignments.patient_id.isna().any() or keys.duplicated().any() or set(keys) != population:
        raise ValueError("Previous patient assignments do not match the complete target population.")
    k = snapshot.get("optimal_cluster_count")
    if isinstance(k, bool) or not isinstance(k, (int, np.integer)) or k <= 0:
        raise ValueError("Previous patient assignments have no valid cluster count.")
    labels = [f"C{index + 1}" for index in range(int(k))]
    if assignments.cluster.isna().any() or not set(assignments.cluster).issubset(labels):
        raise ValueError("Previous patient assignments have invalid cluster labels.")
    membership = dict(zip(keys, assignments.cluster))
    totals = {label: int(assignments.cluster.eq(label).sum()) for label in labels}
    patients = parquet_data.get("data_patients", pd.DataFrame())
    required = {"CONCEPT_ID", "PERSON_ID", "COHORT_DEFINITION_ID"}
    if not required.issubset(patients):
        raise ValueError("Mapped patient records are unavailable for cluster summaries.")
    target = patients.loc[patients.COHORT_DEFINITION_ID.astype(str).eq("target")].copy()
    # Encode only clinical columns, using the existing exact, typed key helper.
    from clustering.clustering import _patient_clinical_keys
    family_keys = _patient_clinical_keys(target, lambda row: concept_row_key({**row, "OCCURRENCE": None})[:3])
    positions = defaultdict(list)
    for position, key in enumerate(family_keys):
        positions[key].append(position)
    catalog = {}
    for row in dashboard_data or []:
        catalog.setdefault(concept_row_key(row), row)
    rows = []
    for family, members in _families(catalog):
        frame = target.iloc[positions.get(family, [])]
        for key, source in members:
            number = row_occurrence(source)
            already_projected = (number is not None and "OCCURRENCE" in frame
                                 and not frame.empty and frame.OCCURRENCE.eq(number).fillna(False).all())
            current = frame if already_projected else project_occurrences(frame, number)
            derived_row = bool(source.get("IS_ORDINAL", False))
            if derived_row and "PREVALENCE" in current:
                current = current.loc[pd.to_numeric(current.PREVALENCE, errors="coerce").gt(0)]
            grouped = {label: {} for label in labels}
            event_counts = {label: {} for label in labels}
            for record in current.itertuples(index=False):
                person = normalize_concept_id(record.PERSON_ID)
                label = membership.get(person)
                if label is not None:
                    recorded = getattr(record, "TIME_TO_EVENT", None)
                    grouped[label].setdefault(person, []).extend(event_times(recorded))
                    count = sum(pd.notna(value) for value in get_unique_occurrences(recorded))
                    event_counts[label][person] = event_counts[label].get(person, 0) + count
            for label in labels:
                per_person = grouped[label]
                times = [value for values in per_person.values() for value in values]
                counts = [len(set(values)) for values in per_person.values() if values]
                # Main rows keep the original fit-independent aggregation: it
                # counts observed timed patients regardless of PREVALENCE, and
                # its legacy category precedes unique-count detail correction.
                present = (len(per_person) if derived_row else
                           sum(count > 0 for count in event_counts[label].values()))
                category_counts = counts if derived_row else [count for count in event_counts[label].values() if count]
                category_count = float(np.median(category_counts)) if category_counts else None
                median = float(np.median(times)) if times else None
                count = float(np.median(counts)) if counts else None
                rows.append({"CONCEPT_ID": source.get("CONCEPT_ID"), "concept_id": source.get("CONCEPT_ID"),
                    "CONCEPT_NAME": source.get("CONCEPT_NAME"), "concept_name": source.get("CONCEPT_NAME"),
                    "HERITAGE": source.get("HERITAGE"), "ABSTRACTION_LEVEL": source.get("ABSTRACTION_LEVEL", -1),
                    "OCCURRENCE": number, "ORDINAL": number, "IS_ORDINAL": bool(source.get("IS_ORDINAL", False)),
                    "cluster": label, "prevalence": present / totals[label] if totals[label] else None,
                    "patient_count": present, "total_cluster_patients": totals[label],
                    "median_days": median, "time_median": median, "median_count": count,
                    "count_category": "1" if category_count is None or category_count <= 1 else "2" if category_count <= 2 else "3+"})
    result = copy.deepcopy(snapshot)
    result.update(summary_matrix=rows, patient_assignments=copy.deepcopy(snapshot["patient_assignments"]),
        cluster_counts=totals, best_silhouette_score=None, _study_key=selected_study, _mode="patient",
        _clustering_status="assignments_preserved")
    result.setdefault("historical_fit_silhouette", snapshot.get("best_silhouette_score"))
    result.setdefault("_fit_study_key", snapshot.get("_study_key"))
    return result
'''
namespace = dict(copy=copy, defaultdict=defaultdict, np=np, pd=pd, concept_row_key=concept_row_key,
                 event_times=event_times, project_occurrences=project_occurrences, row_occurrence=row_occurrence,
                 normalize_concept_id=normalize_concept_id, get_unique_occurrences=get_unique_occurrences,
                 _families=current._families, clustering_scope=current.clustering_scope)
exec(compile(LEGACY_SOURCE, "frozen_preserved_cluster_reference", "exec"), namespace)
reference = namespace["refresh_preserved_clustering"]


def fixture(people=12, families=3):
    ids=["900719925474099"+str(index) for index in range(people)]
    data=[];dashboard=[]
    scopes=[(100,"condition_occurrence",-1),(100,"visit_detail",-1),(100,"condition_occurrence",1)]
    scopes += [(200+index,"condition_occurrence",-1) for index in range(max(0,families-3))]
    for family,(cid,heritage,level) in enumerate(scopes[:families]):
        for index,person in enumerate(ids):
            recorded=[float(value-family*2) for value in range(index%10+1)]
            if index%5==0:recorded=recorded+recorded[:2]+[np.nan,None,np.inf]
            if index%7==0:recorded=[np.nan,None,np.inf,-np.inf]
            data.append(dict(PERSON_ID=person,COHORT_DEFINITION_ID="target",CONCEPT_ID=cid,
                CONCEPT_NAME=f"Concept{cid}/{heritage}/{level}",HERITAGE=heritage,ABSTRACTION_LEVEL=level,
                PREVALENCE=0. if index%4==0 else 1.,TIME_TO_EVENT=recorded))
        for number in [None]+list(range(1,11)):
            dashboard.append(dict(CONCEPT_ID=cid,CONCEPT_NAME=f"Concept{cid}/{heritage}/{level}",HERITAGE=heritage,
                ABSTRACTION_LEVEL=level,OCCURRENCE=number,IS_ORDINAL=number is not None))
    # The control role shares exact IDs and must never enter target summaries.
    data.append(dict(data[0],COHORT_DEFINITION_ID="control",TIME_TO_EVENT=[99999]))
    study="_ccv_draft_b/occurrences/all/comparisons/self"
    snapshot=dict(_study_key="source/occurrences/all/comparisons/self",optimal_cluster_count=3,
        best_silhouette_score=.7,summary_matrix=[dict(stale=True)],algorithm="kept",
        patient_assignments=[dict(patient_id=person,cluster="C1" if index%2==0 else "C2") for index,person in enumerate(ids)])
    payload=dict(_occurrence_mode="all",data_patients=pd.DataFrame(data),
        data_initial=pd.DataFrame([dict(SUBJECT_ID=person,COHORT_DEFINITION_ID=role)
            for role in ("target","control") for person in ids]))
    return payload,dashboard,snapshot,study


class FastPreservedClusteringTests(unittest.TestCase):
    def compare(self,payload,rows,snapshot,study):
        before=copy.deepcopy(payload);previous=copy.deepcopy(snapshot)
        wanted=reference(payload,rows,snapshot,study)
        actual=current.refresh_preserved_clustering(payload,rows,snapshot,study)
        self.assertEqual(actual,wanted)
        pd.testing.assert_frame_equal(payload["data_patients"],before["data_patients"])
        self.assertEqual(snapshot,previous)
        return actual

    def test_all_ranks_full_scopes_large_ids_raw_duplicates_unknown_and_empty_clusters(self):
        payload,rows,snapshot,study=fixture()
        result=self.compare(payload,rows,snapshot,study)
        self.assertEqual(len(result["summary_matrix"]),3*11*3)
        self.assertTrue(all(row["prevalence"] is None for row in result["summary_matrix"] if row["cluster"]=="C3"))
        self.assertEqual(result["patient_assignments"],snapshot["patient_assignments"])

    def test_unknown_first_presence_and_zero_prevalence_finite_times_keep_old_distinction(self):
        payload,rows,snapshot,study=fixture(people=2,families=1)
        payload["data_patients"]=payload["data_patients"].iloc[:2].copy()
        payload["data_patients"].at[0,"TIME_TO_EVENT"]=[np.nan,None,np.inf]
        payload["data_patients"].at[0,"PREVALENCE"]=1.
        payload["data_patients"].at[1,"TIME_TO_EVENT"]=[1,1,1,9]
        payload["data_patients"].at[1,"PREVALENCE"]=0.
        result=self.compare(payload,rows,snapshot,study)
        entries={(row["OCCURRENCE"],row["cluster"]):row for row in result["summary_matrix"]}
        self.assertEqual(entries[(None,"C2")]["time_median"],1.)
        self.assertEqual(entries[(None,"C2")]["patient_count"],1)
        self.assertEqual(entries[(None,"C2")]["median_count"],2.)
        self.assertEqual(entries[(1,"C1")]["patient_count"],1)
        self.assertIsNone(entries[(1,"C1")]["time_median"])
        self.assertEqual(entries[(1,"C2")]["patient_count"],0)
        self.assertEqual(entries[(2,"C1")]["patient_count"],0)

    def test_common_path_parses_once_and_never_projects_each_rank(self):
        payload,rows,snapshot,study=fixture(people=64,families=4)
        target_count=payload["data_patients"].COHORT_DEFINITION_ID.eq("target").sum()
        with patch.object(current,"event_times",wraps=event_times) as parse, \
             patch.object(current,"project_occurrences",wraps=project_occurrences) as project:
            actual=current.refresh_preserved_clustering(payload,rows,snapshot,study)
        self.assertEqual(parse.call_count,target_count)
        project.assert_not_called()
        self.assertEqual(actual,reference(payload,rows,snapshot,study))

    def test_duplicate_records_and_normalized_id_collisions_use_exact_legacy_fallback(self):
        for normalized_collision in (False,True):
            payload,rows,snapshot,study=fixture(people=2,families=1)
            duplicate=payload["data_patients"].iloc[[0]].copy()
            duplicate.at[duplicate.index[0],"TIME_TO_EVENT"]=[1,2,2,3]
            if normalized_collision:
                payload["data_patients"].loc[payload["data_patients"].PERSON_ID.eq(snapshot["patient_assignments"][0]["patient_id"]),"PERSON_ID"]=1
                snapshot["patient_assignments"][0]["patient_id"]="1"
                payload["data_initial"].loc[payload["data_initial"].SUBJECT_ID.eq(duplicate.PERSON_ID.iloc[0]),"SUBJECT_ID"]="1"
                duplicate["PERSON_ID"]="1"
            payload["data_patients"]=pd.concat([payload["data_patients"],duplicate],ignore_index=True)
            with patch.object(current,"project_occurrences",wraps=project_occurrences) as project:
                self.compare(payload,rows,snapshot,study)
            if normalized_collision:self.assertGreater(project.call_count,0)
            else:project.assert_not_called()

    def test_repeated_raw_windows_preserve_sum_category_and_positive_union(self):
        payload,rows,snapshot,study=fixture(people=2,families=1)
        frame=payload["data_patients"].iloc[:1].copy()
        frame.at[0,"TIME_TO_EVENT"]=[1,1,2]
        frame.at[0,"PREVALENCE"]=0.
        duplicate=frame.copy();duplicate.at[0,"TIME_TO_EVENT"]=[1,2];duplicate.at[0,"PREVALENCE"]=1.
        payload["data_patients"]=pd.concat([frame,duplicate],ignore_index=True)
        with patch.object(current,"project_occurrences",wraps=project_occurrences) as project:
            result=self.compare(payload,rows,snapshot,study)
        project.assert_not_called()
        entry=next(row for row in result["summary_matrix"] if row["OCCURRENCE"] is None and row["cluster"]=="C1")
        self.assertEqual(entry["median_count"],2.)
        self.assertEqual(entry["count_category"],"3+")
        second=next(row for row in result["summary_matrix"] if row["OCCURRENCE"]==2 and row["cluster"]=="C1")
        self.assertEqual(second["patient_count"],1)
        self.assertEqual(second["time_median"],2.)

    def test_distinct_raw_clinical_aliases_must_not_be_unioned(self):
        payload,rows,snapshot,study=fixture(people=2,families=1)
        frame=payload["data_patients"].iloc[:1].copy()
        frame["CONCEPT_ID"]="100";frame.at[0,"TIME_TO_EVENT"]=[1]
        duplicate=frame.copy();duplicate["CONCEPT_ID"]="100.0";duplicate.at[0,"TIME_TO_EVENT"]=[2]
        payload["data_patients"]=pd.concat([frame,duplicate],ignore_index=True)
        with patch.object(current,"project_occurrences",wraps=project_occurrences) as project:
            self.compare(payload,rows,snapshot,study)
        self.assertGreater(project.call_count,0)

    def test_null_mixed_extension_or_exotic_inputs_retain_general_evaluator(self):
        for case in ("null_scope","mixed_prevalence","extension","json_time","series_time"):
            payload,rows,snapshot,study=fixture(people=3,families=1)
            if case=="null_scope":
                payload["data_patients"]["HERITAGE"]=None
                for row in rows:row["HERITAGE"]=None
            elif case=="mixed_prevalence":payload["data_patients"]["PREVALENCE"]="1"
            elif case=="extension":payload["data_patients"]["PREVALENCE"]=payload["data_patients"].PREVALENCE.astype("Float64")
            elif case=="json_time":payload["data_patients"].at[0,"TIME_TO_EVENT"]="[1,null,3]"
            else:payload["data_patients"].at[0,"TIME_TO_EVENT"]=pd.Series([1.,np.nan,3.])
            with patch.object(current,"project_occurrences",wraps=project_occurrences) as project:
                self.compare(payload,rows,snapshot,study)
            self.assertGreater(project.call_count,0,case)

    def test_global_projected_modes_and_mixed_markers_do_not_enter_all_fast_path(self):
        for mode in ("first","2","10"):
            payload,rows,snapshot,study=fixture(people=12,families=1)
            payload["data_patients"]=project_occurrences(payload["data_patients"],mode)
            number=1 if mode=="first" else int(mode)
            rows=[dict(rows[number],IS_ORDINAL=False)]
            study=study.replace('/all/',f'/{mode}/');snapshot["_study_key"]=snapshot["_study_key"].replace('/all/',f'/{mode}/')
            with patch.object(current,"_all_family_summaries",side_effect=AssertionError("All-only fast path")):
                self.compare(payload,rows,snapshot,study)
        payload,rows,snapshot,study=fixture(people=12,families=1)
        payload["data_patients"]["OCCURRENCE"]=2
        with patch.object(current,"project_occurrences",wraps=project_occurrences) as project:
            self.compare(payload,rows,snapshot,study)
        self.assertGreater(project.call_count,0)

    def test_missing_fields_and_invalid_populations_keep_same_errors(self):
        for case in ("membership","cluster","missing_time"):
            payload,rows,snapshot,study=fixture(people=3,families=1)
            if case=="membership":snapshot["patient_assignments"].pop()
            elif case=="cluster":snapshot["patient_assignments"][0]["cluster"]="invalid"
            else:payload["data_patients"]=payload["data_patients"].drop(columns="TIME_TO_EVENT")
            try:reference(payload,rows,snapshot,study)
            except Exception as expected:
                with self.assertRaises(type(expected)) as caught:current.refresh_preserved_clustering(payload,rows,snapshot,study)
                self.assertEqual(str(caught.exception),str(expected))
            else:self.compare(payload,rows,snapshot,study)

    def test_repeated_mapping_snapshots_and_caller_mutation_never_reuse_stale_values(self):
        payload,rows,snapshot,study=fixture(people=4,families=1)
        first=self.compare(payload,rows,snapshot,study)
        payload["data_patients"].at[0,"TIME_TO_EVENT"]=[-100,-100,4,8]
        payload["data_patients"].at[0,"PREVALENCE"]=1
        second=self.compare(payload,rows,first,study.replace('_b/','_c/'))
        self.assertNotEqual(second["summary_matrix"],first["summary_matrix"])
        second["patient_assignments"][0]["cluster"]="changed"
        self.assertNotEqual(second["patient_assignments"],first["patient_assignments"])


if __name__ == "__main__":
    unittest.main()
