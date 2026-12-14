"""Named demographic progression remains complete across sidebar occurrence views."""
import json
from pathlib import Path
import sys
import tempfile
import unittest

import diskcache
import numpy as np
import pandas as pd

sys.path.insert(0,str(Path(__file__).resolve().parents[2]/"inst"/"python"))
import test_comparison_views as fixtures
from callbacks.demographics_helpers import _build_ordinal_dropdown_options
from callbacks.demographics_progression import prepare_ordinal_progression_context
from callbacks.demographics_tabs import register_demographics_callbacks
from data.cache import get_or_load_parquet_data
from data.loader import load_parquet_files
from data.occurrences import occurrence_number, row_occurrence


class DemographicProgressionTests(unittest.TestCase):
    families = (("condition_occurrence",-1,10),("procedure_occurrence",-1,3),
                ("condition_occurrence",1,4))
    modes = ("all","first") + tuple(str(n) for n in range(2,11))

    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="cc-demographic-progression-")
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.cache = diskcache.Cache(str(self.root/"cache"))
        self.addCleanup(self.cache.close)
        self.patient = self.root/"patient"
        fixtures.write_bundle(self.patient,"patient")
        rows = []
        for i in range(20):
            for heritage,level,maximum in self.families:
                if heritage == "procedure_occurrence" and i >= 15 or level == 1 and i >= 10:
                    continue
                count = maximum
                if heritage == "condition_occurrence" and level == -1:
                    count = 10 if i < 10 else 2 if i < 15 else 1
                times = list(range(count)) + [0]  # Duplicate time cannot create another rank.
                rows.append(dict(PERSON_ID=f"target{i}",COHORT_DEFINITION_ID="target",CONCEPT_ID="1",
                    CONCEPT_NAME="Shared clinical concept",HERITAGE=heritage,ABSTRACTION_LEVEL=level,
                    PREVALENCE=len(times),TIME_TO_EVENT=json.dumps(times)))
            rows.append(dict(PERSON_ID=f"target{i}",COHORT_DEFINITION_ID="target",CONCEPT_ID="1",
                CONCEPT_NAME="Removed detail",HERITAGE="visit_detail",ABSTRACTION_LEVEL=-1,
                PREVALENCE=10,TIME_TO_EVENT=json.dumps(list(range(10)))))
        outsider = dict(rows[0],PERSON_ID="outside-membership")
        self.raw = pd.DataFrame(rows+[outsider])
        (self.patient/"target").mkdir()
        self.raw.to_parquet(self.patient/"target/data_patients.parquet",index=False)
        for name in ("self","matched"):
            branch = self.patient/"comparisons"/name
            data = pd.read_parquet(branch/"data_patients.parquet")
            control = data.loc[data.COHORT_DEFINITION_ID == "control"]
            control.to_parquet(branch/"control_data_patients.parquet",index=False)
            initial = pd.read_parquet(branch/"data_initial.parquet")
            allowed = self.members(name)
            initial = initial.loc[initial.COHORT_DEFINITION_ID.eq("control") | initial.SUBJECT_ID.isin(allowed)]
            initial.to_parquet(branch/"data_initial.parquet",index=False)
            people = pd.read_parquet(branch/"data_person.parquet")
            target = people.PERSON_ID.astype(str).str.startswith("target")
            index = people.loc[target,"PERSON_ID"].str.replace("target","",regex=False).astype(int)
            people.loc[target,"YEAR_OF_BIRTH"] = 1940 + index
            people.loc[target,"GENDER_CONCEPT_ID"] = np.where(index % 2 == 0,8507,8532)
            people.to_parquet(branch/"data_person.parquet",index=False)
            self.features(name,"first").to_parquet(branch/"data_features.parquet",index=False)
        manifest_path = self.patient/"comparison_manifest.json"
        manifest = json.loads(manifest_path.read_text())
        manifest["occurrence_mode"] = "first"
        manifest_path.write_text(json.dumps(manifest))
        self.summary = self.root/"summary"
        fixtures.write_bundle(self.summary,"summary")
        for mode in self.modes:
            view = self.summary/"occurrences"/mode
            fixtures.write_bundle(view,"summary")
            path = view/"comparison_manifest.json"
            saved = json.loads(path.read_text())
            saved["occurrence_mode"] = mode
            path.write_text(json.dumps(saved))
            for name in ("self","matched"):
                branch = view/"comparisons"/name
                features = self.features(name,mode)
                features.to_parquet(branch/"data_features_summary.parquet",index=False)
                points = self.points(name,mode)
                points.to_parquet(branch/"concept_summaries.parquet",index=False)
                points.assign(timing_basis="first").to_parquet(branch/"first_occurrence_summaries.parquet",index=False)
                metadata = json.loads((branch/"metadata.json").read_text())
                metadata["demographics"] = dict(target_patients=len(self.members(name)),control_patients=20,
                    age_mean=70.5 if name == "self" else 75.5,male_proportion=.5)
                (branch/"metadata.json").write_text(json.dumps(metadata))
                if mode == "all":
                    numbered = pd.concat([self.points(name,n) for n in self.modes if n != "all"],ignore_index=True)
                    # A stale saved key must not revive a currently excluded family.
                    stale = numbered.iloc[[0]].assign(HERITAGE="visit_detail",CONCEPT_NAME="Removed detail")
                    pd.concat([numbered,stale],ignore_index=True).to_parquet(branch/"ordinal_summaries.parquet",index=False)
        manifest_path = self.summary/"comparison_manifest.json"
        manifest = json.loads(manifest_path.read_text())
        manifest["occurrence_mode"] = "first"
        manifest["occurrence_views"] = {mode:f"occurrences/{mode}" for mode in self.modes}
        manifest_path.write_text(json.dumps(manifest))

    @staticmethod
    def members(name):
        return {f"target{i}" for i in range(20 if name == "self" else 10)}

    def eligible(self,name,heritage,level,number):
        frame = self.raw.loc[self.raw.PERSON_ID.isin(self.members(name)) & self.raw.HERITAGE.eq(heritage)
                             & self.raw.ABSTRACTION_LEVEL.eq(level)].copy()
        if number is not None:
            frame = frame.loc[frame.TIME_TO_EVENT.map(lambda value:len(set(json.loads(value))) >= number)]
        return frame

    def features(self,name,mode):
        number = occurrence_number(mode)
        rows = []
        for heritage,level,_ in self.families:
            count = self.eligible(name,heritage,level,number).PERSON_ID.nunique()
            rows.append(dict(CONCEPT_ID="1",CONCEPT_NAME="Shared clinical concept",ABSTRACTION_LEVEL=level,
                HERITAGE=heritage,OCCURRENCE=number,TARGET_SUBJECT_COUNT=count,CONTROL_SUBJECT_COUNT=0,
                TARGET_SUBJECT_PREVALENCE=count/len(self.members(name)),CONTROL_SUBJECT_PREVALENCE=0.,
                PREVALENCE_DIFFERENCE_RATIO=100. if count else 0.,CHI2Y=False,LOGITTEST=False,
                CHI2Y_P_VALUE=np.nan,LOGITTEST_P_VALUE=np.nan))
        return pd.DataFrame(rows)

    def points(self,name,mode):
        number = occurrence_number(mode)
        features = self.features(name,mode)
        rows = []
        for row in features.to_dict("records"):
            eligible = self.eligible(name,row["HERITAGE"],row["ABSTRACTION_LEVEL"],number)
            if eligible.empty:
                continue
            indices = eligible.PERSON_ID.str.replace("target","",regex=False).astype(int)
            rows.append(dict(row,patient_count=len(eligible),time_count=len(eligible),
                age_mean=float((80-indices).mean()),male_proportion=float(indices.mod(2).eq(0).mean()),
                time_min=0.,time_max=10.,time_q1=1.,time_median=float(number or 1),time_q3=5.,
                time_kde_x="[]",time_kde_y="[]",IS_ORDINAL=number is not None,ORDINAL=number,
                ORIGINAL_CONCEPT_ID="1"))
        return pd.DataFrame(rows,columns=list(features)+["patient_count","time_count","age_mean","male_proportion",
            "time_min","time_max","time_q1","time_median","time_q3","time_kde_x","time_kde_y",
            "IS_ORDINAL","ORDINAL","ORIGINAL_CONCEPT_ID"])

    def assert_progression(self,context,name):
        self.assertTrue(context["progression_complete"])
        table = context["ordinal_summaries"]
        self.assertNotIn("visit_detail",set(table.HERITAGE))
        for heritage,level,maximum in self.families:
            selected = table.loc[table.HERITAGE.eq(heritage) & pd.to_numeric(table.ABSTRACTION_LEVEL).eq(level)]
            self.assertEqual(set(selected.OCCURRENCE),set(range(1,maximum+1)))
        first = table.loc[table.HERITAGE.eq("condition_occurrence") & pd.to_numeric(table.ABSTRACTION_LEVEL).eq(-1)
                          & table.OCCURRENCE.eq(1)].iloc[0]
        self.assertEqual(first.patient_count,20 if name == "self" else 10)
        self.assertEqual(first.age_mean,70.5 if name == "self" else 75.5)
        options,default = _build_ordinal_dropdown_options(context)
        self.assertEqual(len(options),3)
        self.assertIn(default,{option["value"] for option in options})
        scopes = {(str(cid),int(level),heritage) for cid,level,heritage in
                  (json.loads(option["value"][7:]) for option in options)}
        self.assertEqual(scopes,{("1",level,heritage) for heritage,level,_ in self.families})
        return options

    def callbacks(self):
        app = fixtures.CallbackApp()
        register_demographics_callbacks(app,data_dir=self.root,cache_store=self.cache,loaded_parquet_data_store={})
        return app.callbacks

    @staticmethod
    def find(node,identifier):
        if getattr(node,"id",None) == identifier:
            return node
        children = getattr(node,"children",None)
        if children is None:
            return None
        for child in children if isinstance(children,(list,tuple)) else [children]:
            found = DemographicProgressionTests.find(child,identifier)
            if found is not None:
                return found
        return None

    def test_patient_first_second_tenth_use_canonical_subset_and_full_families(self):
        callbacks = self.callbacks()
        for name in ("self","matched"):
            for mode in ("all","first","2","10"):
                with self.subTest(comparison=name,mode=mode):
                    data = load_parquet_files(self.patient,comparison=name,occurrence=mode)
                    before = {key:value.to_json() for key,value in data.items() if isinstance(value,pd.DataFrame)}
                    context = prepare_ordinal_progression_context(data)
                    self.assert_progression(context,name)
                    self.assertEqual(data["_occurrence_mode"],mode)
                    self.assertEqual(before,{key:value.to_json() for key,value in data.items() if isinstance(value,pd.DataFrame)})
                    key = f"patient/occurrences/{mode}/comparisons/{name}"
                    tree = callbacks["update_demographics_plot"](key,None,"patient")
                    dropdown = self.find(tree,"demographics-ordinal-concept-dropdown")
                    self.assertIsNotNone(dropdown)
                    self.assertEqual(len(dropdown.options),3)
                    procedure = next(option["value"] for option in dropdown.options
                        if json.loads(option["value"][7:]) == ["1","-1","procedure_occurrence"])
                    age,sex = callbacks["update_demographics_ordinal_figures"](key,"patient",procedure)
                    self.assertEqual(tuple(age.data[0].x),(1,2,3))
                    self.assertEqual(tuple(sex.data[0].x),(1,2,3))

    def test_summary_callbacks_keep_search_and_all_progression_across_selected_views(self):
        callbacks = self.callbacks()
        for mode in ("all","first","2","10"):
            with self.subTest(mode=mode):
                name = "matched"
                key = f"summary/occurrences/{mode}/comparisons/{name}"
                data = get_or_load_parquet_data(key,self.root,self.cache)
                all_data = get_or_load_parquet_data("summary/occurrences/all/comparisons/matched",self.root,self.cache)
                context = prepare_ordinal_progression_context(data,all_data=all_data)
                options = self.assert_progression(context,name)
                tree = callbacks["update_demographics_plot"](key,None,"summary")
                dropdown = self.find(tree,"demographics-ordinal-concept-dropdown")
                self.assertIsNotNone(dropdown)
                self.assertEqual({option["value"] for option in dropdown.options},{option["value"] for option in options})
                selected = next(option["value"] for option in options
                    if json.loads(option["value"][7:]) == ["1","-1","condition_occurrence"])
                age,sex = callbacks["update_demographics_ordinal_figures"](key,"summary",selected)
                self.assertEqual(tuple(age.data[0].x),tuple(range(1,11)))
                self.assertEqual(tuple(age.data[0].y),(75.5,)*10)
                self.assertEqual(tuple(sex.data[0].x),tuple(range(1,11)))
                procedure = next(option["value"] for option in options
                    if json.loads(option["value"][7:]) == ["1","-1","procedure_occurrence"])
                procedure_age,_ = callbacks["update_demographics_ordinal_figures"](key,"summary",procedure)
                self.assertEqual(tuple(procedure_age.data[0].x),(1,2,3))
                stale_age,_ = callbacks["update_demographics_ordinal_figures"](key,"summary","family:[\"removed\",-1,\"visit_detail\"]")
                self.assertTrue(len(stale_age.data))
                self.assertEqual(data["_occurrence_mode"],mode)
        wrong = load_parquet_files(self.summary,comparison="self",occurrence="all")
        with self.assertRaisesRegex(ValueError,"selected study and comparison"):
            prepare_ordinal_progression_context(data,all_data=wrong)

    def test_cache_current_and_all_depend_on_numbered_summary_and_active_family_changes(self):
        first_key = "summary/occurrences/first/comparisons/matched"
        all_key = "summary/occurrences/all/comparisons/matched"
        first = get_or_load_parquet_data(first_key,self.root,self.cache)
        all_data = get_or_load_parquet_data(all_key,self.root,self.cache)
        path = self.summary/"occurrences/10/comparisons/matched/concept_summaries.parquet"
        changed = pd.read_parquet(path)
        changed["age_mean"] = 88.
        changed.to_parquet(path,index=False)
        new_first = get_or_load_parquet_data(first_key,self.root,self.cache)
        new_all = get_or_load_parquet_data(all_key,self.root,self.cache)
        self.assertNotEqual(first["_source_signature"],new_first["_source_signature"])
        self.assertNotEqual(all_data["_source_signature"],new_all["_source_signature"])
        context = prepare_ordinal_progression_context(new_first,all_data=new_all)
        tenth = context["ordinal_summaries"].loc[lambda table:table.OCCURRENCE.eq(10)]
        self.assertEqual(list(tenth.age_mean),[88.])
        path = self.summary/"occurrences/first/comparisons/matched/data_features_summary.parquet"
        family = pd.read_parquet(path)
        family.loc[family.ABSTRACTION_LEVEL.eq(-1)].to_parquet(path,index=False)
        narrowed = get_or_load_parquet_data(first_key,self.root,self.cache)
        context = prepare_ordinal_progression_context(narrowed,all_data=new_all)
        self.assertNotIn(1,set(pd.to_numeric(context["ordinal_summaries"].ABSTRACTION_LEVEL)))

    def test_projected_only_legacy_data_is_an_explicit_single_saved_point(self):
        data = load_parquet_files(self.patient,comparison="matched",occurrence="2")
        data.pop("_canonical_patients")
        context = prepare_ordinal_progression_context(data)
        self.assertFalse(context["progression_complete"])
        self.assertIn("Re-export",context["progression_note"])
        self.assertEqual(set(context["ordinal_summaries"].OCCURRENCE),{2})
        summary = load_parquet_files(self.summary,comparison="matched",occurrence="first")
        for field in ("_comparison_root","ordinal_summaries"):
            summary.pop(field,None)
        legacy = prepare_ordinal_progression_context(summary)
        self.assertFalse(legacy["progression_complete"])
        self.assertEqual(set(legacy["ordinal_summaries"].OCCURRENCE),{1})
        self.assertIn("Re-export",legacy["progression_note"])


if __name__ == "__main__":
    unittest.main()
