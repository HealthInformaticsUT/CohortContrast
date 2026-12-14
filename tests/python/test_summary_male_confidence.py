"""Male summary intervals use recorded gender support, never rounded counts."""
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
from scipy import stats

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from precompute import summarize
from plots.male_proportion import calculate_male_prop_stats


class SummaryMaleConfidenceTests(unittest.TestCase):
    def frames(self):
        people = pd.DataFrame(dict(PERSON_ID=[f"p{i:03d}" for i in range(80)],
            YEAR_OF_BIRTH=[np.nan if i % 4 == 0 else 1950 + i % 30 for i in range(80)],
            GENDER_CONCEPT_ID=[8507] * 16 + [8532] * 16 + [0] * 4 + [np.nan] * 4
                + [8507] * 20 + [8532] * 20))
        # Last-record semantics: p0 becomes female; p1's final missing gender
        # excludes that person rather than restoring an earlier male record.
        people = pd.concat([people, pd.DataFrame([
            dict(PERSON_ID="p000", YEAR_OF_BIRTH=np.nan, GENDER_CONCEPT_ID=8532),
            dict(PERSON_ID="p001", YEAR_OF_BIRTH=np.nan, GENDER_CONCEPT_ID=np.nan),
        ])], ignore_index=True)
        initial = pd.DataFrame(dict(SUBJECT_ID=[f"p{i:03d}" for i in range(80)],
            COHORT_DEFINITION_ID="target", COHORT_START_DATE=pd.Timestamp("2020-01-01")))
        initial = pd.concat([initial, initial.loc[initial.SUBJECT_ID == "p002"]], ignore_index=True)
        rows = []
        for i in range(80):
            for concept in ([100, 200] if i < 5 else [100]):
                rows.append(dict(PERSON_ID=f"p{i:03d}", COHORT_DEFINITION_ID="target",
                    CONCEPT_ID=str(concept), CONCEPT_NAME=f"Concept {concept}",
                    ABSTRACTION_LEVEL=-1, HERITAGE="condition_occurrence", PREVALENCE=4,
                    TIME_TO_EVENT=[float(i),float(i),float(i+10),float(i+20)]))
        patients = pd.DataFrame(rows)
        features = pd.DataFrame(dict(CONCEPT_ID=["100","200"], CONCEPT_NAME=["Concept 100","Concept 200"],
            ABSTRACTION_LEVEL=-1, HERITAGE="condition_occurrence", TARGET_SUBJECT_COUNT=[80,5],
            CONTROL_SUBJECT_COUNT=0, TARGET_SUBJECT_PREVALENCE=[1.,5/80]))
        return patients,features,people,initial

    def assert_ci(self, row, p, n):
        margin = stats.norm.ppf(.975) * np.sqrt(p * (1-p) / n)
        self.assertAlmostEqual(row.male_proportion,p)
        self.assertAlmostEqual(row.male_ci_low,max(0.,p-margin))
        self.assertAlmostEqual(row.male_ci_high,min(1.,p+margin))

    def test_support_uses_last_recorded_distinct_patients_and_five_patient_floor(self):
        for n,minimum,supported in ((1,0,False),(4,0,False),(5,5,True),(7,8,False),(8,8,True)):
            with self.subTest(n=n,minimum=minimum):
                people = pd.DataFrame(dict(PERSON_ID=[f"p{i}" for i in range(n)],
                    GENDER_CONCEPT_ID=[8507 if i % 2 else 0 for i in range(n)]))
                result = summarize.summary_male_statistics(people,minimum)
                self.assertEqual(result["male_proportion"],sum(i % 2 for i in range(n))/n)
                self.assertEqual(pd.notna(result["male_ci_low"]),supported)
                self.assertEqual(pd.notna(result["male_ci_high"]),supported)
        missing = pd.DataFrame(dict(PERSON_ID=["p1","p1"],GENDER_CONCEPT_ID=[8507,np.nan]))
        self.assertTrue(all(pd.isna(value) for value in summarize.summary_male_statistics(missing).values()))
        for gender,point in ((8507,1.),(0,0.)):
            people = pd.DataFrame(dict(PERSON_ID=range(5),GENDER_CONCEPT_ID=gender))
            result = summarize.summary_male_statistics(people)
            self.assertEqual((result["male_ci_low"],result["male_ci_high"]),(point,point))

    def test_concept_and_numbered_intervals_match_patient_method_despite_missing_age(self):
        patients,features,people,initial = self.frames()
        prepared = summarize.preprocess_data(patients,features,people,initial,preserve_target_population=True)
        main = summarize.compute_concept_summaries_vectorized(prepared,features,5)
        row = main.loc[main.CONCEPT_ID == "100"].iloc[0]
        self.assert_ci(row,34/75,75)
        item = dict(concept_id="100",CONCEPT_ID="100",ABSTRACTION_LEVEL=-1,
            heritage="condition_occurrence",is_ordinal=False,OCCURRENCE=None)
        actual = next(iter(calculate_male_prop_stats([],patients,initial,people,
            {"condition_occurrence":[item]}).values()))
        self.assertEqual(actual["n"],75)
        self.assertAlmostEqual(row.male_proportion,actual["mean_male_prop"])
        self.assertAlmostEqual(row.male_ci_low,actual["ci_low"])
        self.assertAlmostEqual(row.male_ci_high,actual["ci_high"])
        self.assertNotEqual(row.n_ages,75)
        ordinals = summarize.compute_ordinal_summaries_vectorized(prepared,features,patients,5)
        for _, row in ordinals.loc[ordinals.CONCEPT_ID == "100"].iterrows():
            self.assert_ci(row,34/75,75)
        rare = main.loc[main.CONCEPT_ID == "200"].iloc[0]
        self.assertEqual(rare.patient_count,5)  # Only four people have recorded gender.
        self.assertTrue(pd.isna(rare.male_ci_low))
        self.assertTrue(pd.isna(rare.male_ci_high))
        no_age = summarize.preprocess_data(patients,features,people.drop(columns="YEAR_OF_BIRTH"),initial,
            preserve_target_population=True)
        self.assert_ci(summarize.compute_concept_summaries_vectorized(no_age,features,5).iloc[0],34/75,75)

    def test_written_main_numbered_cluster_and_baseline_outputs_use_actual_gender(self):
        patients,features,people,initial = self.frames()
        with tempfile.TemporaryDirectory(prefix="cc-male-ci-") as temporary:
            root = Path(temporary)
            source = root / "raw"
            source.mkdir()
            patients = patients.copy()
            patients["TIME_TO_EVENT"] = patients.TIME_TO_EVENT.map(json.dumps)
            for name,table in (("data_patients",patients),("data_features",features),
                               ("data_person",people),("data_initial",initial)):
                table.to_parquet(source/f"{name}.parquet",index=False)
            with patch.object(summarize,"cluster_patient_features",lambda frame,**options:
                    dict(cluster_labels=np.arange(len(frame))//40,best_silhouette_score=.5)):
                result = summarize.precompute_study_summary(str(source),str(root/"summary"),cluster_k_values=[2],
                    min_cell_count=5,preserve_target_population=True)
            self.assertEqual(result["status"]["state"],"complete")
            for name in ("concept_summaries","ordinal_summaries"):
                table = pd.read_parquet(root/"summary"/f"{name}.parquet")
                for _,row in table.loc[table.CONCEPT_ID == "100"].iterrows():
                    self.assert_ci(row,34/75,75)
            table = pd.read_parquet(root/"summary"/"clustering_k2_summary.parquet")
            for _,row in table.loc[table.CONCEPT_ID == "100"].iterrows():
                self.assert_ci(row,.4 if row.cluster == "C1" else .5,35 if row.cluster == "C1" else 40)
            rare = table.loc[table.CONCEPT_ID == "200"]
            self.assertTrue(rare.male_ci_low.isna().all())
            self.assertTrue(rare.male_ci_high.isna().all())
            baseline = result["metadata"]["demographics"]
            self.assertAlmostEqual(baseline["male_proportion"],34/75)
            self.assertAlmostEqual(baseline["distributions"]["clusters"]["C1"]["male_proportion"],.4)
            self.assertAlmostEqual(baseline["distributions"]["clusters"]["C2"]["male_proportion"],.5)
            with patch.object(summarize,"cluster_patient_features",lambda frame,**options:
                    dict(cluster_labels=np.arange(len(frame))//40,best_silhouette_score=.5)):
                summarize.precompute_study_summary(str(source),str(root/"second"),cluster_k_values=[2],
                    min_cell_count=5,preserve_target_population=True,occurrence_mode="2")
            second = pd.read_parquet(root/"second"/"concept_summaries.parquet")
            self.assertTrue(second.OCCURRENCE.eq(2).all())
            self.assert_ci(second.loc[second.CONCEPT_ID == "100"].iloc[0],34/75,75)
            clustered = pd.read_parquet(root/"second"/"clustering_k2_summary.parquet")
            self.assertFalse(clustered.IS_ORDINAL.any())
            for _,row in clustered.loc[clustered.CONCEPT_ID == "100"].iterrows():
                self.assert_ci(row,.4 if row.cluster == "C1" else .5,35 if row.cluster == "C1" else 40)

    def test_all_missing_gender_has_null_intervals_and_no_nan_metadata_baseline(self):
        patients,features,people,initial = self.frames()
        people["GENDER_CONCEPT_ID"] = np.nan
        with tempfile.TemporaryDirectory(prefix="cc-male-ci-missing-") as temporary:
            root = Path(temporary)
            source = root/"raw"
            source.mkdir()
            patients = patients.copy()
            patients["TIME_TO_EVENT"] = patients.TIME_TO_EVENT.map(json.dumps)
            for name,table in (("data_patients",patients),("data_features",features),
                               ("data_person",people),("data_initial",initial)):
                table.to_parquet(source/f"{name}.parquet",index=False)
            with patch.object(summarize,"cluster_patient_features",lambda frame,**options:
                    dict(cluster_labels=np.arange(len(frame))//40,best_silhouette_score=.5)):
                result = summarize.precompute_study_summary(str(source),str(root/"summary"),cluster_k_values=[2],
                    min_cell_count=5,preserve_target_population=True)
            self.assertNotIn("male_proportion",result["metadata"]["demographics"])
            for cluster in result["metadata"]["demographics"]["distributions"]["clusters"].values():
                self.assertNotIn("male_proportion",cluster)
            text = (root/"summary"/"metadata.json").read_text()
            json.loads(text,parse_constant=lambda value: self.fail(f"Non-finite JSON constant {value}"))
            table = pd.read_parquet(root/"summary"/"concept_summaries.parquet")
            self.assertTrue(table.male_ci_low.isna().all())
            self.assertTrue(table.male_ci_high.isna().all())


if __name__ == "__main__":
    unittest.main()
