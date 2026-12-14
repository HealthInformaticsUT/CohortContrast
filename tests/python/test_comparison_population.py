"""Named comparisons retain target members after their last concept is removed."""
import json
from pathlib import Path
import sys
import tempfile
import unittest

import pandas as pd
from pandas.testing import assert_frame_equal

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from precompute.summarize import (
    compute_concept_summaries_vectorized,
    precompute_study_summary,
    preprocess_data,
)


class ComparisonPopulationTests(unittest.TestCase):
    def setUp(self):
        # t2 remains in the target after all of that patient's concepts were removed.
        self.patients = pd.DataFrame(dict(
            PERSON_ID=["t1"], COHORT_DEFINITION_ID=["target"],
            CONCEPT_ID=["101"], CONCEPT_NAME=["Retained concept"],
            HERITAGE=["condition_occurrence"], ABSTRACTION_LEVEL=[-1],
            PREVALENCE=[2], TIME_TO_EVENT=[[0, 2]],
        ))
        self.features = pd.DataFrame(dict(
            CONCEPT_ID=["101"], CONCEPT_NAME=["Retained concept"],
            HERITAGE=["condition_occurrence"], ABSTRACTION_LEVEL=[-1],
            TARGET_SUBJECT_COUNT=[1], CONTROL_SUBJECT_COUNT=[0],
        ))
        self.initial = pd.DataFrame(dict(
            SUBJECT_ID=["t1", "t2", "c1"],
            COHORT_DEFINITION_ID=["target", "target", "control"],
            COHORT_START_DATE=pd.to_datetime(["2020-01-01"] * 3),
        ))
        self.people = pd.DataFrame(dict(
            PERSON_ID=["t1", "t2", "c1"], YEAR_OF_BIRTH=[1990, 1950, 1960],
            GENDER_CONCEPT_ID=[8507, 8532, 8507],
        ))

    def preprocess(self, patients=None, **options):
        return preprocess_data(self.patients if patients is None else patients,
                               self.features, self.people, self.initial, **options)

    def test_population_mode_retains_featureless_members_without_changing_concept_support(self):
        initial_before = self.initial.copy(deep=True)
        preprocessed = self.preprocess(preserve_target_population=True)
        self.assertEqual(preprocessed.total_target_patients, 2)
        self.assertEqual(preprocessed.person_with_ages.PERSON_ID.tolist(), ["t1", "t2"])
        self.assertEqual(preprocessed.person_with_ages.AGE.mean(), 50)
        self.assertEqual((preprocessed.person_with_ages.GENDER_CONCEPT_ID == 8507).mean(), .5)
        summaries = compute_concept_summaries_vectorized(preprocessed, self.features, min_cell_count=0)
        self.assertEqual(summaries.patient_count.iloc[0], 1)
        self.assertEqual(summaries.age_mean.iloc[0], 30)
        self.assertEqual(summaries.male_proportion.iloc[0], 1)
        assert_frame_equal(self.initial, initial_before)

    def test_population_mode_keeps_demographics_when_every_event_is_removed(self):
        preprocessed = self.preprocess(self.patients.iloc[:0], preserve_target_population=True)
        self.assertTrue(preprocessed.df_exploded.empty)
        self.assertEqual(preprocessed.total_target_patients, 2)
        self.assertEqual(preprocessed.person_with_ages.AGE.mean(), 50)
        self.assertEqual((preprocessed.person_with_ages.GENDER_CONCEPT_ID == 8507).mean(), .5)

    def test_legacy_default_remains_event_based_and_missing_cohort_uses_event_fallback(self):
        implicit = self.preprocess()
        explicit = self.preprocess(preserve_target_population=False)
        assert_frame_equal(implicit.person_with_ages, explicit.person_with_ages)
        self.assertEqual(implicit.person_with_ages.PERSON_ID.tolist(), ["t1"])
        self.assertEqual(implicit.person_with_ages.AGE.mean(), 30)
        fallback = preprocess_data(self.patients, self.features, self.people, None,
                                   preserve_target_population=True)
        self.assertEqual(fallback.person_with_ages.PERSON_ID.tolist(), ["t1"])

    def test_written_named_metadata_uses_membership_even_for_empty_views(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            for empty in (False, True):
                with self.subTest(empty=empty):
                    source = root / ("empty" if empty else "retained")
                    source.mkdir()
                    tables = dict(data_patients=self.patients.iloc[:0] if empty else self.patients,
                                  data_features=self.features.iloc[:0] if empty else self.features,
                                  data_person=self.people, data_initial=self.initial)
                    for name, table in tables.items():
                        table.to_parquet(source / f"{name}.parquet", index=False)
                    result = precompute_study_summary(str(source), str(root / f"summary-{empty}"),
                        cluster_k_values=[], min_cell_count=0, generator_tables=False,
                        preserve_target_population=True)
                    metadata = json.loads((Path(result["output_path"]) / "metadata.json").read_text())
                    demographics = metadata["demographics"]
                    self.assertEqual(demographics["target_patients"], 2)
                    self.assertEqual(demographics["age_mean"], 50)
                    self.assertEqual(demographics["male_proportion"], .5)
                    self.assertEqual(demographics["distributions"]["overall"]["age_histogram"]["n"], 2)
                    self.assertEqual(demographics["distributions"]["overall"]["sex_distribution"],
                                     dict(male=1, female=1, total=2))


if __name__ == "__main__":
    unittest.main()
