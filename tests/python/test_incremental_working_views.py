"""Portable integration oracles for incremental RAM views, without an R process."""
import copy
from contextlib import contextmanager
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
from pandas.testing import assert_frame_equal

PYTHON_DIR = Path(__file__).resolve().parents[2] / "inst/python"
sys.path.insert(0, str(PYTHON_DIR))
from data.incremental_mapping import (MODES, apply_working_view, combine_state,
                                      prepare_request, rows, key)
from data.occurrences import project_occurrences
from data.study_drafts import StudyDraftRegistry


P1, P2 = "9007199254740993", "9007199254740995"
H = "condition_occurrence"


def patient(person, cid, times, role="target", heritage=H, level=-1):
    return dict(PERSON_ID=person, CONCEPT_ID=float(cid), CONCEPT_NAME=f"Concept {cid}/{heritage}/{level}",
                ABSTRACTION_LEVEL=float(level), HERITAGE=heritage, COHORT_DEFINITION_ID=role,
                PREVALENCE=float(len(times)), TIME_TO_EVENT=list(times))


def feature(cid, times, target=1, control=1, heritage=H, level=-1, new_tests=False):
    value = dict(CONCEPT_ID=float(cid), CONCEPT_NAME=f"Concept {cid}/{heritage}/{level}",
                 ABSTRACTION_LEVEL=float(level), HERITAGE=heritage,
                 TARGET_SUBJECT_COUNT=np.int32(target), CONTROL_SUBJECT_COUNT=np.int32(control),
                 TARGET_SUBJECT_PREVALENCE=target/2, CONTROL_SUBJECT_PREVALENCE=control/2,
                 PREVALENCE_DIFFERENCE_RATIO=target/control if control else (100. if target else 0.),
                 TIME_TO_EVENT=list(times))
    if new_tests:
        value.update(CHI2Y=True, CHI2Y_P_VALUE=1e-200, LOGITTEST=False, LOGITTEST_P_VALUE=None)
    return value


def fixture(mode="all"):
    canonical = pd.DataFrame([
        patient(P1, 1, [0, 2]), patient(P1, 2, [4, 6]),
        patient(P2, 1, [100, 200], heritage="visit_detail"),
        patient(P2, 1, [300, 400], level=1),
        patient(P1, 1, [50], "control"), patient(P2, 2, [60], "control"),
        patient(P1, 1, [500, 600], "control", heritage="visit_detail"),
        patient(P2, 1, [700, 800], "control", level=1)])
    initial = pd.DataFrame([dict(SUBJECT_ID=pid, COHORT_DEFINITION_ID=role)
                            for role in ("target", "control") for pid in (P1, P2)])
    all_features = pd.DataFrame([feature(1, [0, 2]), feature(2, [4, 6]),
        feature(1, [100, 200], heritage="visit_detail"), feature(1, [300, 400], level=1)])
    originals = {}
    for selection in MODES:
        value = all_features.copy(deep=True)
        n = None if selection == "all" else 1 if selection == "first" else int(selection)
        if n:
            value.TIME_TO_EVENT = value.TIME_TO_EVENT.map(lambda times: [times[n-1]] if len(times) >= n else [])
        originals[selection] = value
    target = [patient(P1, -10, [0, 2, 4, 6])]
    control = [patient(P1, -10, [50], "control"), patient(P2, -10, [60], "control")]
    updates, timing, schemas = {}, {}, {}
    for selection in MODES:
        n = None if selection == "all" else 1 if selection == "first" else int(selection)
        times = [0, 2, 4, 6] if n is None else [float((n-1)*2)] if n <= 4 else []
        table = pd.DataFrame([feature(1, [300, 400], level=1, new_tests=True),
            feature(-10, times, target=int(n is None or n <= 4), control=2 if n in (None, 1) else 0, new_tests=True),
            feature(1, [100, 200], heritage="visit_detail", new_tests=True)])
        updates[selection] = rows(table, omit=("TIME_TO_EVENT",))
        timing[selection] = rows(table.iloc[[1]][["CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE", "TIME_TO_EVENT"]])
        schemas[selection] = {column: "logical" if column in ("CHI2Y", "LOGITTEST") else
            "integer" if column.endswith("SUBJECT_COUNT") else "character" if column in ("CONCEPT_NAME", "HERITAGE") else "double"
            for column in table if column != "TIME_TO_EVENT"}
    state = dict(features={"self": updates}, timing_replacements={"self": timing},
                 feature_schema={"self": schemas}, canonical={"target": target, "self": control},
                 removed_keys=[["1", "-1", H], ["2", "-1", H]], canonical_scope_order=[H],
                 mapping_history=[], comparison_revisions={"self": 8}, study_revision=8,
                 target_revision=2, available_occurrences=["all", "first", "2", "3", "4"],
                 tested_concepts={"self": [{name: row[name] for name in ("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE")}
                                          for row in updates["all"]]})
    payload = dict(data_patients=project_occurrences(canonical, mode), _canonical_patients=canonical,
                   data_initial=initial, data_features=originals[mode], _occurrence_features=originals,
                   _occurrence_mode=mode, _source_signature="original")
    info = dict(alias="_ccv_draft_"+"a"*32, source_root="/tmp/source", signature="fixed")
    return payload, state, info


def write_bundle(root):
    payload, state, info = fixture()
    root.mkdir()
    target = payload["_canonical_patients"].query("COHORT_DEFINITION_ID == 'target'").copy()
    target.TIME_TO_EVENT = target.TIME_TO_EVENT.map(json.dumps)
    (root/"target").mkdir()
    target.to_parquet(root/"target/data_patients.parquet", index=False)
    payload["data_initial"].query("COHORT_DEFINITION_ID == 'target'").to_parquet(root/"target/data_initial.parquet", index=False)
    (root/"target/target_state.json").write_text(json.dumps(dict(revision=1)))
    branch = root/"comparisons/self"
    branch.mkdir(parents=True)
    raw = payload["_canonical_patients"].copy()
    raw.TIME_TO_EVENT = raw.TIME_TO_EVENT.map(json.dumps)
    raw.to_parquet(branch/"data_patients.parquet", index=False)
    raw.query("COHORT_DEFINITION_ID == 'control'").to_parquet(branch/"control_data_patients.parquet", index=False)
    payload["data_initial"].to_parquet(branch/"data_initial.parquet", index=False)
    pd.DataFrame(dict(PERSON_ID=[P1,P2])).to_parquet(branch/"data_person.parquet", index=False)
    initial_features = payload["_occurrence_features"]["all"].copy()
    initial_features.TIME_TO_EVENT = initial_features.TIME_TO_EVENT.map(json.dumps)
    initial_features.to_parquet(branch/"data_features.parquet", index=False)
    initial_features[list(KEY_COLUMNS)].to_parquet(branch/"tested_concepts.parquet", index=False)
    (branch/"config.json").write_text(json.dumps(dict(runChi2YTests=True, runLogitTests=True, occurrenceMode="all")))
    (branch/"comparison_state.json").write_text(json.dumps(dict(revision=1, targetRevision=1, targetIds=None)))
    for mode in MODES:
        folder = root/f"occurrences/{mode}/comparisons/self"
        folder.mkdir(parents=True)
        initial_features.to_parquet(folder/"data_features.parquet", index=False)
    (root/"comparison_manifest.json").write_text(json.dumps(dict(schema_version=2, mode="patient", revision=1,
        active_comparison="self", occurrence_mode="all", occurrence_view_type="features",
        occurrence_views={mode:f"occurrences/{mode}" for mode in ("all","first","2")},
        comparisons=[dict(name="self",path="comparisons/self",revision=1)])))
    return state


KEY_COLUMNS = ("CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE")


class WorkingViewTests(unittest.TestCase):
    def test_scoped_overlay_keeps_roles_large_ids_levels_order_and_input_immutable(self):
        for mode in ("all", "first", "2", "3", "10"):
            with self.subTest(mode=mode):
                payload, state, info = fixture(mode)
                original = copy.deepcopy(payload)
                result = apply_working_view(payload, state, info, "self", mode)
                expected = payload["_canonical_patients"].loc[
                    ~(payload["_canonical_patients"].HERITAGE.eq(H) & payload["_canonical_patients"].ABSTRACTION_LEVEL.eq(-1))].copy()
                expected = pd.concat([expected, pd.DataFrame(state["canonical"]["target"]),
                                      pd.DataFrame(state["canonical"]["self"])], ignore_index=True)
                expected = pd.concat([expected.loc[~expected.HERITAGE.eq(H)],expected.loc[expected.HERITAGE.eq(H)]],ignore_index=True)
                expected = pd.concat([expected.query("COHORT_DEFINITION_ID == 'target'"),
                                      expected.query("COHORT_DEFINITION_ID == 'control'")],ignore_index=True)
                self.assertEqual(rows(result["_canonical_patients"]), rows(expected))
                expected_projected = project_occurrences(expected, mode)
                # The established Python projector preserves canonical first-
                # seen group order. Verify that exact row-to-time association.
                assert_frame_equal(result["data_patients"].reset_index(drop=True),
                                   expected_projected.reset_index(drop=True), check_dtype=False)
                self.assertEqual(set(result["_canonical_patients"].PERSON_ID), {P1,P2})
                for name in ("data_patients","data_features","data_initial","_canonical_patients"):
                    assert_frame_equal(payload[name], original[name])
                result["_canonical_patients"].iloc[0, result["_canonical_patients"].columns.get_loc("CONCEPT_NAME")] = "changed"
                assert_frame_equal(payload["_canonical_patients"], original["_canonical_patients"])

    def test_updated_feature_fields_and_declared_count_types_are_not_lost(self):
        payload, state, info = fixture()
        result = apply_working_view(payload,state,info,"self","all")
        features = result["data_features"]
        self.assertIn("CHI2Y_P_VALUE",features)
        self.assertIn("CHI2Y",features)
        self.assertEqual(features.iloc[1].CHI2Y_P_VALUE,1e-200)
        self.assertEqual(features.TARGET_SUBJECT_COUNT.dtype,np.dtype("int32"))
        self.assertEqual(features.CONCEPT_ID.dtype,np.dtype("float64"))
        self.assertEqual(list(features.CONCEPT_ID),[1.,-10.,1.])

    def test_second_disjoint_merge_uses_current_modes_and_current_test_family(self):
        with tempfile.TemporaryDirectory() as directory:
            root=Path(directory).resolve()/"source"
            state=write_bundle(root)
            request=prepare_request(root,[dict(CONCEPT_ID="1",NEW_CONCEPT_ID="-20",NEW_CONCEPT_NAME="Visit rename",
                HERITAGE="visit_detail",ABSTRACTION_LEVEL="-1")],state,"self","all")
            self.assertEqual(request["available_occurrences"],state["available_occurrences"])
            self.assertEqual(request["comparisons"]["self"]["tested_concepts"],state["tested_concepts"]["self"])

    def test_second_merge_removes_superseded_delta_and_preserves_earlier_timings(self):
        payload, previous, info=fixture()
        earlier=patient(P2,-30,[77,88],heritage="visit_detail")
        previous["canonical"]["target"].append(earlier)
        earlier_timing=dict(CONCEPT_ID=-30,ABSTRACTION_LEVEL=-1,HERITAGE="visit_detail",TIME_TO_EVENT=[77,88])
        for mode in MODES:previous["timing_replacements"]["self"][mode].append(copy.deepcopy(earlier_timing))
        old=copy.deepcopy(previous)
        replacement=patient(P1,-20,[0,2,4,6,9])
        response=dict(canonical_affected=dict(target=[replacement],controls={"self":[]}),
            removed_keys=[dict(CONCEPT_ID=-10,ABSTRACTION_LEVEL=-1,HERITAGE=H)],canonical_scope_order=[H],
            mapping_history=[],target_revision=3,revision=12,available_occurrences=MODES,
            comparisons={"self":dict(features=previous["features"]["self"],revision=12,
                timing_replacements={mode:[dict(CONCEPT_ID=-20,ABSTRACTION_LEVEL=-1,HERITAGE=H,TIME_TO_EVENT=[9])]
                                     for mode in MODES},tested_concepts=[],feature_schema=previous["feature_schema"]["self"])})
        request=dict(mapping_rows=[dict(CONCEPT_ID="-10",NEW_CONCEPT_ID="-20")],active_comparison="self",occurrence="2")
        updated=combine_state(previous,response,request)
        self.assertFalse(any(key(row)==("-10","-1",H) for row in updated["canonical"]["target"]))
        self.assertEqual(updated["canonical"]["target"],[earlier,replacement])
        for mode in MODES:
            self.assertFalse(any(key(row)==("-10","-1",H) for row in updated["timing_replacements"]["self"][mode]))
            self.assertEqual(updated["timing_replacements"]["self"][mode][0],earlier_timing)
        self.assertEqual(previous,old)


class DictCache:
    def __init__(self):self.values={}
    def get(self,key,default=None):return copy.deepcopy(self.values.get(key,default))
    def set(self,key,value,expire=None):self.values[key]=copy.deepcopy(value);return True
    def delete(self,key):return self.values.pop(key,None) is not None
    @contextmanager
    def transact(self):yield


class SaveSourceIntegrityTests(unittest.TestCase):
    def test_explicit_save_refuses_a_source_changed_since_the_in_memory_merge(self):
        with tempfile.TemporaryDirectory() as directory:
            data=Path(directory).resolve();source=data/"source";source.mkdir()
            alias="_ccv_draft_"+"a"*32
            ctx=dict(namespace="test",session_id="session",source_study="source",selected_study=alias,
                root=source,source_root=source,draft_alias=alias,comparison="self",occurrence="2",
                draft=dict(memory=True))
            registry=StudyDraftRegistry.__new__(StudyDraftRegistry)
            registry.cache=DictCache();registry.private_root=data/"private";registry.namespaces=set()
            state=dict(source_fingerprint={"original":(1,1)},mapping_batches=[])
            def fake_save(_source,output,_batches,**kwargs):
                Path(output).mkdir()
                (Path(output)/"unexpected").write_text("should not publish")
                return dict(success=True)
            with patch.object(registry,"context",return_value=ctx),patch.object(registry,"capability",return_value=dict(available=True,can_save=True)),\
                 patch.object(registry,"current_from_context",return_value=alias),patch.object(registry,"working_state",return_value=state),\
                 patch("data.r_mapping._snapshot",return_value={"changed":(2,2)}),\
                 patch("data.r_mapping.save_working_study",side_effect=fake_save) as save:
                result=registry.operate("save",data,alias,"session",output_path=str(data/"saved"))
            self.assertEqual(result["status"],"error",result)
            self.assertIn("source",result["message"].lower())
            save.assert_not_called()
            self.assertFalse((data/"saved").exists())


class RegistryPublicationTests(unittest.TestCase):
    def run_merge(self, intervention=None):
        with tempfile.TemporaryDirectory() as directory:
            data=Path(directory).resolve();source=data/"source";source.mkdir()
            ctx=dict(namespace="test",session_id="session",source_study="source",selected_study="source",
                root=source,source_root=source,draft_alias=None,comparison="self",occurrence="2",draft=None)
            registry=StudyDraftRegistry.__new__(StudyDraftRegistry)
            registry.cache=DictCache();registry.private_root=data/"private";registry.namespaces=set()
            request=dict(mapping_rows=[dict(CONCEPT_ID="1",NEW_CONCEPT_ID="-10",NEW_CONCEPT_NAME="Merged",
                         HERITAGE=H,ABSTRACTION_LEVEL="-1")],active_comparison="self",occurrence="2")
            response=dict(success=True,canonical_affected=dict(target=[],controls={"self":[]}),
                removed_keys=[],canonical_scope_order=[H],mapping_history=[],target_revision=2,
                revision=5,available_occurrences=MODES,comparisons={"self":dict(features={},revision=5,
                    timing_replacements={},tested_concepts=[],feature_schema={},selections={})})
            def native(_request,**kwargs):
                if intervention:
                    busykey=registry.key("busy","test","session","source")
                    if intervention=="cancel":
                        busy=registry.cache.get(busykey);busy["cancel_requested"]=True;registry.cache.set(busykey,busy)
                    elif intervention=="stale":
                        registry.cache.set(registry.key("current","test","session","source"),"newer-view")
                return response
            with patch.object(registry,"context",return_value=ctx),patch.object(registry,"capability",return_value=dict(available=True,can_save=True)),\
                 patch("data.r_mapping._snapshot",return_value={"source":(1,1)}),\
                 patch("data.incremental_mapping.prepare_request",return_value=request),\
                 patch("data.r_mapping.run_incremental_mapping",side_effect=native),\
                 patch("data.r_mapping.run_mapping",side_effect=AssertionError("full study write during merge")),\
                 patch("data.r_mapping.save_study",side_effect=AssertionError("save during merge")):
                before=sorted(str(p.relative_to(data)) for p in data.rglob("*"))
                result=registry.operate("merge",data,"source","session",mapping_rows=request["mapping_rows"],request_id="request-1")
                after=sorted(str(p.relative_to(data)) for p in data.rglob("*"))
            self.assertEqual(before,after)
            aliases=[key for key in registry.cache.values if key[1]=="alias"]
            return result,aliases,registry.cache.values

    def test_merge_publishes_only_to_ram(self):
        result,aliases,values=self.run_merge()
        self.assertEqual(result["status"],"success",result)
        self.assertEqual(len(aliases),1)
        self.assertTrue(values[aliases[0]]["memory"])
        self.assertTrue(any(key[1]=="working" for key in values))

    def test_cancel_or_changed_generation_cannot_publish_native_success(self):
        for action,message in (("cancel","cancelled"),("stale","study changed")):
            with self.subTest(action=action):
                result,aliases,values=self.run_merge(action)
                self.assertEqual(result["status"],"error",result)
                self.assertIn(message,result["message"].lower())
                self.assertEqual(aliases,[])
                self.assertFalse(any(key[1]=="working" for key in values))


if __name__ == "__main__":
    unittest.main()
