"""Exercise the public exporter against aggregate folders without patient files."""
import json
import shutil
import sys
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from export_viewer_composite import export_viewer_composite


class SummaryCompositeTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.folder = Path(self.tmp.name)
        concept = dict(CONCEPT_ID="1", CONCEPT_NAME="Synthetic condition",
                       HERITAGE="condition_occurrence", patient_count=30,
                       TARGET_SUBJECT_PREVALENCE=.3, CONTROL_SUBJECT_PREVALENCE=.1,
                       PREVALENCE_DIFFERENCE_RATIO=3, time_min=0, time_max=50,
                       time_median=20, time_q1=10, time_q3=30,
                       time_kde_x="[]", time_kde_y="[]", age_mean=60,
                       age_std=15, n_ages=30, male_proportion=.4)
        pd.DataFrame([concept]).to_parquet(self.folder / "concept_summaries.parquet")
        first = dict(concept, time_median=2, time_q1=1, time_q3=3,
                     time_min=0, time_max=5, timing_basis="first")
        pd.DataFrame([first]).to_parquet(self.folder / "first_occurrence_summaries.parquet")
        for k in (2, 3):
            pd.DataFrame([dict(concept, cluster=f"C{i+1}", prevalence=0 if i == 0 else .6,
                               total_cluster_patients=50, age_mean=80, male_proportion=.9,
                               ORDINAL=0, IS_ORDINAL=False, ORIGINAL_CONCEPT_ID="1")
                          for i in range(k)]).to_parquet(self.folder / f"clustering_k{k}_summary.parquet")
        (self.folder / "metadata.json").write_text(json.dumps({
            "demographics": {"age_mean": 55, "male_proportion": .5},
            "clustering": {"2": {"silhouette_score": .5}, "3": {"silhouette_score": .1}}
        }))

    def export(self, **options):
        config = dict(study_path=str(self.folder), output_path=str(self.folder / "plot.html"),
                      show_age=True, show_male=True)
        config.update(options)
        with patch("export_viewer_composite.pio.write_html") as write:
            result = export_viewer_composite(config)
        return result, write.call_args.args[0]

    def test_summary_views_keep_real_statistics_and_stored_clusters(self):
        for timing, median in (("all", 20), ("first", 2)):
            result, figure = self.export(timing=timing, concept_ids=["1"])
            self.assertEqual(result["cluster_k"], 2)
            self.assertEqual(result["timing"], timing)
            self.assertEqual(result["shown_columns"], ["events", "prevalence", "age", "male"])
            self.assertTrue(any(t.type == "scatter" and tuple(t.x) == (median,)
                                for t in figure.data))
            heatmaps = [t for t in figure.data if t.type == "heatmap"]
            self.assertAlmostEqual(heatmaps[0].z[0][0], -.3)
        result, figure = self.export(cluster_k=3, cluster_ids=["3"], selected_cluster="3")
        self.assertEqual(result["clusters"], ["C3"])
        self.assertEqual(result["selected_cluster"], "C3")
        self.assertIn("Cluster C3", [trace.name for trace in figure.data])
        self.assertNotIn("Cluster C1", [trace.name for trace in figure.data])

    def test_missing_first_view_is_not_substituted_and_clusters_are_optional(self):
        (self.folder / "first_occurrence_summaries.parquet").unlink()
        with self.assertRaisesRegex(ValueError, "First-occurrence timing is unavailable"):
            self.export(timing="first")
        for path in self.folder.glob("clustering_*.parquet"):
            path.unlink()
        result, _ = self.export()
        self.assertFalse(result["show_cluster_breakdown"])
        self.assertEqual(result["clusters"], [])
        with self.assertRaisesRegex(ValueError, "unavailable"):
            self.export(cluster_k=3)

    def test_raw_first_view_and_no_assignments(self):
        source = Path(__file__).resolve().parents[2] / "inst" / "example" / "st" / "lc500"
        raw = self.folder / "raw"
        raw.mkdir()
        for name in ("data_patients", "data_initial", "data_features"):
            shutil.copy2(source / f"{name}.parquet", raw)
        with patch("export_viewer_composite.pio.write_html") as write:
            result = export_viewer_composite(dict(study_path=str(raw), timing="first",
                include_ordinals=True, output_path=str(self.folder / "raw.html"),
                show_age=False, show_male=False))
        self.assertFalse(result["show_cluster_breakdown"])
        self.assertEqual(result["timing"], "first")
        self.assertTrue(write.called)


if __name__ == "__main__":
    unittest.main()
