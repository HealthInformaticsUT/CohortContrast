"""Preserve patient identity across R Parquet staging and assignment CSVs."""
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from export_viewer_composite import (
    _normalise_patient_ids,
    _prepare_assignments,
    export_viewer_composite,
)


class ExportPatientIdTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.folder = Path(temporary.name)

    def export(self, ids, patient_type, initial_type, person_type, **options):
        patients = pd.DataFrame(dict(
            PERSON_ID=pd.Series(ids[:3], dtype=patient_type),
            COHORT_DEFINITION_ID=["target", "target", "control"],
            CONCEPT_ID="101", CONCEPT_NAME="Synthetic concept",
            HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1,
            PREVALENCE=2, TIME_TO_EVENT=[[0, 2], [10, 12], [1, 3]],
        ))
        initial = pd.DataFrame(dict(
            SUBJECT_ID=pd.Series(ids, dtype=initial_type),
            COHORT_DEFINITION_ID=["target", "target", "control", "control"],
            COHORT_START_DATE=pd.to_datetime(["2020-01-01"] * 4),
        ))
        people = pd.DataFrame(dict(
            PERSON_ID=pd.Series(ids, dtype=person_type),
            YEAR_OF_BIRTH=[1950, 1980, 1960, 1970],
            GENDER_CONCEPT_ID=[8507, 8532, 8507, 8532],
        ))
        features = pd.DataFrame([dict(
            CONCEPT_ID="101", CONCEPT_NAME="Synthetic concept",
            HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1,
            TARGET_SUBJECT_COUNT=2, TARGET_SUBJECT_PREVALENCE=1,
            CONTROL_SUBJECT_PREVALENCE=.5, PREVALENCE_DIFFERENCE_RATIO=2,
        )])
        for name, frame in (("data_patients", patients), ("data_initial", initial),
                            ("data_person", people), ("data_features", features)):
            frame.to_parquet(self.folder / f"{name}.parquet")
        assignments = self.folder / "assignments.csv"
        pd.DataFrame(dict(cluster_id=[1, 2], subject_id=ids[:2])).to_csv(assignments, index=False)
        config = dict(study_path=str(self.folder), cluster_assignments_csv=str(assignments),
                      output_path=str(self.folder / "plot.html"), selected_cluster="1",
                      show_age=True, show_male=True)
        config.update(options)
        with patch("export_viewer_composite.pio.write_html") as write:
            result = export_viewer_composite(config)
        return result, write.call_args.args[0]

    def test_exact_large_and_string_ids_match_numeric_export_in_every_panel(self):
        _, expected = self.export([1, 2, 3, 4], "int64", "int64", "int64")
        cases = [
            ([9007199254740993 + i for i in range(4)], "int64", "string", "string"),
            ([str(9007199254740993 + i) for i in range(4)], "string", "int64", "string"),
            ([1, 2, 3, 4], "float64", "int64", "string"),
            (["patient-a", "patient-b", "patient-c", "patient-d"], "string", "string", "string"),
        ]
        for ids, patient_type, initial_type, person_type in cases:
            with self.subTest(ids=ids, patient_type=patient_type):
                result, figure = self.export(ids, patient_type, initial_type, person_type)
                self.assertEqual(result["shown_columns"], ["events", "prevalence", "age", "male"])
                self.assertEqual(result["selected_cluster"], "C1")
                self.assertEqual(figure.to_json(), expected.to_json())
                heatmaps = [trace for trace in figure.data if trace.type == "heatmap"]
                self.assertEqual(len(heatmaps), 2)
                for trace in heatmaps:
                    np.testing.assert_array_equal(trace.z, [[0.]])

    def test_assignment_csv_and_first_timing_keep_adjacent_large_ids_distinct(self):
        ids = [str(9007199254740993 + i) for i in range(4)]
        _, expected = self.export([1, 2, 3, 4], "int64", "int64", "int64", timing="first")
        _, actual = self.export(ids, "string", "string", "string", timing="first")
        self.assertEqual(actual.to_json(), expected.to_json())
        assignments, *_ = _prepare_assignments(str(self.folder / "assignments.csv"), None, "all")
        self.assertEqual(assignments.patient_id.tolist(), ids[:2])

    def test_id_normalisation_preserves_missing_and_rejects_lossy_numeric_values(self):
        ids = _normalise_patient_ids(pd.Series([None, np.nan, pd.NA, "", "NA", "001.0", "1e3"]), "test")
        self.assertTrue(ids.iloc[:4].isna().all())
        self.assertEqual(ids.iloc[4:].tolist(), ["NA", "1", "1000"])
        for value in (1.25, float(2**53 + 2), np.inf, True, "1.25"):
            with self.subTest(value=value), self.assertRaisesRegex(ValueError, "patient identifier"):
                _normalise_patient_ids(pd.Series([value]), "test")

    def test_blank_assignment_ids_are_rejected_without_rounding_other_rows(self):
        path = self.folder / "missing.csv"
        path.write_text("cluster_id,subject_id\n1,9007199254740993\n1,\n")
        with self.assertRaisesRegex(ValueError, "missing patient identifiers"):
            _prepare_assignments(str(path), None, "all")


if __name__ == "__main__":
    unittest.main()
