"""Overlap covers retained concepts independently of clustering model selection."""
import copy
import json
import logging
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, os.environ.get("COHORTCONTRAST_PYTHON", str(Path(__file__).resolve().parents[2] / "inst/python")))
from callbacks.plot_tabs import register_plot_tab_callbacks
from data.loader import load_parquet_files, load_clustering_file
from data.occurrences import occurrence_number, project_occurrences
from plots.clustering_plots import create_overlap_plot_from_summary
from precompute import summarize


class CallbackApp:
    def __init__(self):
        self.callbacks = {}

    def callback(self, *args, **kwargs):
        def register(function):
            self.callbacks[function.__name__] = function
            return function
        return register


def write_source(folder, size=100):
    """The two screenshot concepts have support20 but are outside model top2."""
    folder.mkdir(parents=True)
    definitions = [("1", "procedure_occurrence", -1, "Common A", range(50)),
                   ("2", "procedure_occurrence", -1, "Common B", range(50, 100)),
                   ("3", "procedure_occurrence", -1, "Individual psychotherapy", list(range(10)) + list(range(50, 60))),
                   ("4", "procedure_occurrence", -1, "Psychologic cognitive testing", list(range(10, 20)) + list(range(60, 70))),
                   ("3", "drug_exposure", -1, "Same ID other domain", range(15, 30)),
                   ("3", "procedure_occurrence", 0, "Same ID other level", range(30, 40))]
    patients, features, expected = [], [], {}
    for cid, heritage, level, name, people in definitions:
        members = set(people) & set(range(size))
        expected[(cid, str(level), heritage)] = {str(person) for person in members}
        patients.extend(dict(PERSON_ID=str(person), COHORT_DEFINITION_ID="target", CONCEPT_ID=cid,
                             CONCEPT_NAME=name, HERITAGE=heritage, ABSTRACTION_LEVEL=level,
                             PREVALENCE=2, TIME_TO_EVENT=json.dumps([20 + person % 2, 30 + person % 3]))
                        for person in members)
        features.append(dict(CONCEPT_ID=cid, CONCEPT_NAME=name, HERITAGE=heritage, ABSTRACTION_LEVEL=level,
                             TARGET_SUBJECT_COUNT=len(members), CONTROL_SUBJECT_COUNT=0,
                             TARGET_SUBJECT_PREVALENCE=len(members) / size, CONTROL_SUBJECT_PREVALENCE=0.))
    initial = pd.DataFrame([dict(SUBJECT_ID=str(person), COHORT_DEFINITION_ID="target",
                                 COHORT_START_DATE=pd.Timestamp("2020-01-01")) for person in range(size)])
    people = pd.DataFrame(dict(PERSON_ID=[str(person) for person in range(size)], YEAR_OF_BIRTH=1960,
                               GENDER_CONCEPT_ID=[8507 if person % 2 else 8532 for person in range(size)]))
    for name, table in (("data_patients", pd.DataFrame(patients)), ("data_features", pd.DataFrame(features)),
                        ("data_initial", initial), ("data_person", people)):
        table.to_parquet(folder / f"{name}.parquet", index=False)
    return expected


class OverlapCoverageTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.temp = tempfile.TemporaryDirectory(prefix="cc-overlap-coverage-")
        cls.root = Path(cls.temp.name)
        cls.expected, cls.results = {}, {}
        for comparison, size in (("full", 100), ("subset", 80)):
            source = cls.root / f"source_{comparison}"
            cls.expected[comparison] = write_source(source, size)
            for mode in ("all", "first", "2"):
                key = f"summary_{comparison}_{mode}"
                cls.results[key] = summarize.precompute_study_summary(
                    str(source), str(cls.root / key), cluster_k_values=[2, 3] if mode == "all" else [2],
                    concept_limit=2, min_cell_count=5, preserve_target_population=True,
                    generator_tables=False, occurrence_mode=mode)

    @classmethod
    def tearDownClass(cls):
        cls.temp.cleanup()

    def callback(self):
        app = CallbackApp()
        register_plot_tab_callbacks(app, data_dir=self.root, cache_store=None, loaded_parquet_data_store={},
                                    normalize_concept_id_fn=str)
        return app.callbacks["update_overlap_plot"]

    def render(self, key, rows=None, group="overall", k=2, callback=None):
        loaded = load_parquet_files(self.root / key)
        if rows is None:
            rows = [dict(row, _show=True) for row in loaded["concept_summaries"].to_dict("records")]
        ui = (callback or self.callback())(dict(optimal_cluster_count=k), 1, rows, group,
                                           "combined", None, key, "summary")
        return ui.children[0].figure, getattr(ui.children[-1], "data", []), ui

    def test_actual_export_loader_and_registered_ui_include_non_model_screenshot_concepts(self):
        key = "summary_full_all"
        loaded = load_parquet_files(self.root / key)
        table = load_clustering_file(self.root / key, 2, "pairwise_overlap")
        self.assertEqual(self.results[key]["status"]["state"], "complete")
        self.assertTrue(table.attrs["pairwise_coverage"]["complete"])
        figure, pairs, _ = self.render(key)
        labels = {row["Concept 1"] for row in pairs} | {row["Concept 2"] for row in pairs}
        self.assertIn("Individual psychotherapy", labels)
        self.assertIn("Psychologic cognitive testing", labels)
        n = len(loaded["concept_summaries"])
        expected = [len(self.expected["full"][tuple(json.loads(identity)[:3])])
                    for identity in figure.layout.meta["overlap_concept_ids"]]
        self.assertEqual([figure.layout.annotations[index * n + index].text for index in range(n)],
                         [f"{count}%" for count in expected])
        self.assertEqual(figure.layout.meta["overlap_not_computed_concepts"], 0)
        self.assertEqual(figure.layout.meta["overlap_not_computed_pairs"], 0)
        self.assertTrue(all(row["Availability"] == "Available" for row in pairs))
        names = {row.CONCEPT_NAME: self.expected["full"][(str(row.CONCEPT_ID), str(row.ABSTRACTION_LEVEL), row.HERITAGE)]
                 for row in loaded["concept_summaries"].itertuples()}
        for pair in pairs:
            a, b = names[pair["Concept 1"]], names[pair["Concept 2"]]
            self.assertEqual(pair["Co-occur"], len(a & b))
            self.assertEqual(pair["Smaller concept"], min(len(a), len(b)))
            self.assertEqual(pair["Overlap coefficient"], len(a & b) / min(len(a), len(b)))

    def test_sequential_domain_level_comparison_occurrence_and_k_filters_keep_exact_counts(self):
        callback = self.callback()
        for comparison in ("full", "subset"):
            for mode in ("all", "first", "2"):
                key = f"summary_{comparison}_{mode}"
                loaded = load_parquet_files(self.root / key)
                rows = [dict(row, _show=True) for row in loaded["concept_summaries"].to_dict("records")]
                for k in ([3, 2] if mode == "all" else [2]):
                    source = load_clustering_file(self.root / key, k, "pairwise_overlap")
                    for selected in ([row for row in rows if row["HERITAGE"] == "drug_exposure"],
                                     [row for row in rows if row["CONCEPT_ID"] == "3"], rows[::-1], rows):
                        for group in ("overall", "cluster_1", "cluster_2"):
                            figure, pairs, _ = self.render(key, selected, group, k, callback)
                            self.assertEqual(figure.layout.meta["overlap_not_computed_concepts"], 0)
                            self.assertEqual(figure.layout.meta["overlap_not_computed_pairs"], 0)
                            physical_group = group.replace("cluster_", "C")
                            for index, identity in enumerate(figure.layout.meta["overlap_concept_ids"]):
                                cid, level, heritage, occurrence = json.loads(identity)
                                diagonal = source.loc[source.group.eq(physical_group) &
                                    source.concept_id_1.eq(cid) & source.concept_id_2.eq(cid) &
                                    source.heritage_1.eq(heritage) & source.heritage_2.eq(heritage) &
                                    source.abstraction_level_1.eq(int(level)) & source.abstraction_level_2.eq(int(level))]
                                number = occurrence_number(mode)
                                diagonal = diagonal.loc[diagonal.occurrence_1.isna() & diagonal.occurrence_2.isna()
                                                        if number is None else
                                                        diagonal.occurrence_1.eq(number) & diagonal.occurrence_2.eq(number)]
                                self.assertEqual(len(diagonal), 1)
                                self.assertEqual(figure.layout.annotations[index * len(selected) + index].text,
                                                 f"{diagonal.prevalence.iloc[0]:.0%}")
                            # Same CID in another level/domain is not an alias;
                            # the exact key is present even after earlier filters.
                            self.assertEqual(len(figure.layout.meta["overlap_concept_ids"]), len(selected))

    def test_available_ordinal_rows_have_their_own_records_and_no_invented_ranks(self):
        folder = self.root / "summary_full_all"
        cluster = load_clustering_file(folder, 2, "summary")
        overlap = load_clustering_file(folder, 2, "pairwise_overlap")
        actual = set()
        for row in cluster.loc[cluster.IS_ORDINAL].itertuples():
            actual.add((str(row.CONCEPT_ID), str(row.ABSTRACTION_LEVEL), row.HERITAGE, int(row.OCCURRENCE)))
        self.assertTrue(actual)
        diagonal = overlap.loc[overlap.concept_id_1.eq(overlap.concept_id_2) &
                               overlap.abstraction_level_1.eq(overlap.abstraction_level_2) &
                               overlap.heritage_1.eq(overlap.heritage_2) & overlap.occurrence_1.notna() &
                               overlap.occurrence_1.eq(overlap.occurrence_2)]
        exported = {(str(row.concept_id_1), str(row.abstraction_level_1), row.heritage_1, int(row.occurrence_1))
                    for row in diagonal.itertuples()}
        self.assertEqual(exported, actual)
        self.assertTrue(all(1 <= row[-1] <= 10 for row in exported))
        ordinal = cluster.loc[cluster.IS_ORDINAL].drop_duplicates(["CONCEPT_ID", "HERITAGE", "ABSTRACTION_LEVEL", "OCCURRENCE"])
        rows = [dict(row, _show=True) for row in ordinal.to_dict("records")]
        figure, _, _ = self.render("summary_full_all", rows)
        self.assertEqual(figure.layout.meta["overlap_not_computed_concepts"], 0)
        self.assertEqual(figure.layout.meta["overlap_not_computed_pairs"], 0)
        for mode in ("first", "2"):
            table = load_clustering_file(self.root / f"summary_full_{mode}", 2, "pairwise_overlap")
            self.assertEqual(set(table.occurrence_1), {occurrence_number(mode)})
            self.assertEqual(set(table.occurrence_2), {occurrence_number(mode)})

    def test_sparse_cap_keeps_all_diagonals_prioritizes_main_and_reports_uncomputed_pairs(self):
        matrix = pd.DataFrame({"1": [1] * 100}, index=[str(i) for i in range(100)])
        presence = {(str(cid), None): set(matrix.index[:count]) for cid, count in ((1, 50), (2, 40), (3, 30), (4, 20))}
        presence.update({(str(cid), n): set(matrix.index) for cid in range(1, 5) for n in (1, 2, 10)})
        with patch.object(summarize, "DEFAULT_PAIRWISE_OVERLAP_MAX_CONCEPTS", 3):
            table = summarize.compute_pairwise_overlap_vectorized(matrix, ["1"], None, 5, presence)
        diagonal = table.loc[table.concept_id_1.eq(table.concept_id_2) &
                             (table.occurrence_1.eq(table.occurrence_2) | table.occurrence_1.isna() & table.occurrence_2.isna())]
        self.assertEqual(len(diagonal), 16)
        self.assertEqual(len(table) - len(diagonal), 3)
        off = table.drop(diagonal.index)
        self.assertTrue(off.occurrence_1.isna().all() and off.occurrence_2.isna().all())
        self.assertEqual(set(off.concept_id_1) | set(off.concept_id_2), {"1", "2", "3"})
        coverage=table.attrs["pairwise_coverage"]
        legacy=dict(version=1, concept_rows=16, pairwise_concept_rows=3,limit=3,complete=False)
        self.assertEqual({key:coverage[key] for key in legacy},legacy)
        self.assertEqual((coverage['selection'],coverage['truncated'],coverage['requested_complete']),('auto',True,False))
        self.assertEqual(coverage['excluded_by_selection'],0)
        self.assertEqual(coverage['uncomputed_pairs'],117)
        rows = [dict(CONCEPT_ID=str(cid), CONCEPT_NAME=f"Concept {cid}", HERITAGE="procedure_occurrence",
                     ABSTRACTION_LEVEL=-1, OCCURRENCE=None) for cid in range(1, 5)]
        figure, pairs = create_overlap_plot_from_summary({}, table, {"procedure_occurrence": rows}, {"1", "2", "3", "4"},
                                                          summary_metadata={"min_cell_count": 5})
        self.assertEqual(figure.layout.meta["overlap_not_computed_concepts"], 0)
        self.assertEqual(figure.layout.meta["overlap_not_computed_pairs"], 3)
        self.assertEqual(sum(row["Availability"] == "Not computed in saved summary" for row in pairs), 3)
        path = self.root / "bounded.parquet"
        table.to_parquet(path, index=False)
        self.assertEqual(pd.read_parquet(path).attrs["pairwise_coverage"], table.attrs["pairwise_coverage"])
        folder = self.root / "summary_bounded"
        folder.mkdir()
        table.to_parquet(folder / "clustering_k2_pairwise_overlap.parquet", index=False)
        pd.DataFrame([dict(row, patient_count=20, time_median=0.) for row in rows]).to_parquet(
            folder / "concept_summaries.parquet", index=False)
        (folder / "metadata.json").write_text(json.dumps(dict(mode="summary", min_cell_count=5)))
        _, _, ui = self.render("summary_bounded", [dict(row, _show=True) for row in rows])
        self.assertIn("limited to 3 of 16", str(ui))
        self.assertNotIn("Re-export from patient data", str(ui))

    def test_missing_legacy_record_is_distinct_from_privacy_and_known_zero(self):
        matrix = pd.DataFrame({"1": [int(i < 3) for i in range(100)],
                               "2": [int(i < 20) for i in range(100)], "3": 0},
                              index=[str(i) for i in range(100)])
        table = summarize.compute_pairwise_overlap_vectorized(matrix, list(matrix), None, 5)
        rows = [dict(CONCEPT_ID=str(cid), CONCEPT_NAME=f"Concept {cid}", HERITAGE="procedure_occurrence",
                     ABSTRACTION_LEVEL=-1, OCCURRENCE=None) for cid in range(1, 5)]
        figure, pairs = create_overlap_plot_from_summary({}, table, {"procedure_occurrence": rows}, set("1234"),
                                                          summary_metadata={"min_cell_count": 5})
        lookup = {(row["Concept 1"], row["Concept 2"]): row for row in pairs}
        self.assertEqual(lookup[("Concept 1", "Concept 2")]["Availability"], "Withheld or unavailable in saved summary")
        self.assertIsNone(lookup[("Concept 1", "Concept 2")]["Co-occur"])
        self.assertIn("no patients", lookup[("Concept 2", "Concept 3")]["Availability"])
        self.assertEqual(lookup[("Concept 2", "Concept 3")]["Co-occur"], 0)
        self.assertEqual(lookup[("Concept 2", "Concept 4")]["Availability"], "Not computed in saved summary")
        self.assertEqual(figure.layout.meta["overlap_not_computed_concepts"], 1)
        self.assertIn("Not computed", figure.data[0].text[3][3])
        self.assertIn("withheld or unavailable", figure.data[0].text[0][0])
        self.assertNotIn("Patients:", figure.data[0].text[0][0])

    def test_sparse_presence_deduplicates_times_keeps_missing_timing_presence_and_input_immutable(self):
        target = pd.DataFrame([dict(CONCEPT_ID="1", PERSON_ID="a", PREVALENCE=3),
                               dict(CONCEPT_ID="1", PERSON_ID="a", PREVALENCE=3),
                               dict(CONCEPT_ID="1", PERSON_ID="missing", PREVALENCE=1),
                               dict(CONCEPT_ID="2", PERSON_ID="outside", PREVALENCE=1)])
        events = pd.DataFrame(dict(CONCEPT_ID=["1"] * 5, PERSON_ID=["a"] * 5, TIME_TO_EVENT=[1, 1, 2, np.nan, np.inf]))
        prepared = type("Prepared", (), dict(df_target=target, df_exploded=events, occurrence_mode="all"))()
        features = pd.DataFrame(dict(CONCEPT_ID=["1", "2", "zero"]))
        # Only these ranks are actually saved; no manufactured ranks2/4..9.
        summary = pd.DataFrame([dict(CONCEPT_ID="1", ORIGINAL_CONCEPT_ID="1", ORDINAL=n, IS_ORDINAL=True) for n in (1, 3, 10)])
        before = copy.deepcopy((target, events, features, summary))
        presence = summarize.overlap_patient_presence(prepared, features, summary, ["a", "missing"])
        self.assertEqual(presence[("1", None)], {"a", "missing"})
        self.assertEqual(presence[("1", 1)], {"a"})
        self.assertEqual(presence[("1", 3)], set())
        self.assertEqual(presence[("1", 10)], set())
        self.assertEqual(presence[("zero", None)], set())
        self.assertNotIn(("1", 2), presence)
        for original, after in zip(before, (target, events, features, summary)):
            pd.testing.assert_frame_equal(original, after)

    def test_expanded_overlap_does_not_change_fitting_features_assignments_or_cluster_statistics(self):
        source = self.root / "source_full"
        patients = pd.read_parquet(source / "data_patients.parquet")
        patients.TIME_TO_EVENT = patients.TIME_TO_EVENT.map(json.loads)
        features = pd.read_parquet(source / "data_features.parquet")
        initial = pd.read_parquet(source / "data_initial.parquet")
        people = pd.read_parquet(source / "data_person.parquet")
        prepared = summarize.preprocess_data(patients, features, people, initial, preserve_target_population=True)
        prepared.occurrence_mode = "all"
        options = dict(k=2, concept_limit=2, min_cell_count=5, generator_tables=False)
        actual = summarize.compute_clustering_for_k(prepared, features, initial, people, **options)
        full_presence = summarize.overlap_patient_presence
        def model_only(*args, **kwargs):
            result = full_presence(*args, **kwargs)
            return {key: value for key, value in result.items() if key[0] in set(args[-1]) and key[1] is None}
        with patch.object(summarize, "overlap_patient_presence", side_effect=model_only):
            reference = summarize.compute_clustering_for_k(prepared, features, initial, people, **options)
        self.assertEqual(actual["concepts_used"], reference["concepts_used"])
        self.assertEqual(len(actual["concepts_used"]), 2)
        self.assertEqual(actual["cluster_sizes"], reference["cluster_sizes"])
        self.assertEqual(actual["silhouette_score"], reference["silhouette_score"])
        pd.testing.assert_frame_equal(actual["patient_assignments"], reference["patient_assignments"])
        pd.testing.assert_frame_equal(actual["summary_matrix"], reference["summary_matrix"])
        self.assertGreater(len(actual["pairwise_overlap"]), len(reference["pairwise_overlap"]))


if __name__ == "__main__":
    unittest.main()
