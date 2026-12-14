"""Generated aggregate cluster counts must survive the composite/TSV export path.

COHORTCONTRAST_PYTHON can select an installed Python tree for regression proof.
Only clustering assignments and HTML file I/O are replaced; aggregate generation,
loading, row selection, composite rendering and the TSV callback run normally.
"""
import io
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

PYTHON_DIR = Path(os.environ.get("COHORTCONTRAST_PYTHON",
    str(Path(__file__).resolve().parents[2] / "inst" / "python")))
sys.path.insert(0, str(PYTHON_DIR))
from config.constants import HERITAGE_ORDER
from data.loader import load_parquet_files
from data.occurrences import row_occurrence
from precompute import summarize
import callbacks.composite_plot as composite_callbacks
import export_viewer_composite as exporter


class CallbackApp:
    def __init__(self):
        self.callbacks = {}

    def callback(self, *args, **kwargs):
        def register(function):
            self.callbacks[function.__name__] = function
            return function
        return register


class ClusterPrevalenceRegressionTests(unittest.TestCase):
    sizes = np.asarray([142, 70, 105, 127])
    ct_counts = np.asarray([138, 68, 102, 123])
    repeat_counts = np.asarray([1, 2, 7, 4])
    death_counts = np.asarray([67, 33, 49, 60])
    detail_counts = np.asarray([30, 25, 40, 50])
    abstract_counts = np.asarray([10, 15, 20, 25])

    @classmethod
    def setUpClass(cls):
        cls.temporary = tempfile.TemporaryDirectory(prefix="cc-cluster-prevalence-")
        cls.addClassCleanup(cls.temporary.cleanup)
        cls.root = Path(cls.temporary.name)
        cls.folders = {scoped: cls.make_summary(scoped) for scoped in (False, True)}
        print("Cluster regression Python source:", exporter.__file__)

    @classmethod
    def make_summary(cls, scoped):
        source = cls.root / ("scoped_raw" if scoped else "ordinary_raw")
        output = cls.root / ("scoped_summary" if scoped else "ordinary_summary")
        source.mkdir()
        rows = []
        offset = 0
        def add(person, concept, name, heritage, times, level=-1):
            rows.append(dict(PERSON_ID=person, CONCEPT_ID=str(concept), CONCEPT_NAME=name,
                COHORT_DEFINITION_ID="target", HERITAGE=heritage, ABSTRACTION_LEVEL=level,
                PREVALENCE=len(times), TIME_TO_EVENT=json.dumps([float(value) for value in times])))
        for cluster, size in enumerate(cls.sizes):
            for local in range(size):
                person = f"p{offset + local:04d}"
                # All 444 members reach clustering even when they have no CT/death.
                add(person, 400, "Membership anchor", "condition_occurrence", [offset + local])
                if local < cls.ct_counts[cluster]:
                    times = [local % 15, local % 15]  # Duplicates are one distinct time.
                    if local < cls.repeat_counts[cluster]:
                        times.append(local % 15 + 30)
                    add(person, 100, "CT brain", "procedure_occurrence", times)
                if local < cls.death_counts[cluster]:
                    add(person, 200, "Death", "death", [365 - local])
                if scoped and local < cls.detail_counts[cluster]:
                    add(person, 100, "Same ID in Visit Detail", "visit_detail", [1000 + local])
                if scoped and local < cls.abstract_counts[cluster]:
                    add(person, 100, "Same ID at another level", "procedure_occurrence", [2000 + local], level=1)
            offset += size
        patients = pd.DataFrame(rows)
        keys = ["CONCEPT_ID", "CONCEPT_NAME", "ABSTRACTION_LEVEL", "HERITAGE"]
        features = patients.groupby(keys, as_index=False).PERSON_ID.nunique().rename(
            columns={"PERSON_ID": "TARGET_SUBJECT_COUNT"})
        features["CONTROL_SUBJECT_COUNT"] = 0
        features["TARGET_SUBJECT_PREVALENCE"] = features.TARGET_SUBJECT_COUNT / sum(cls.sizes)
        initial = pd.DataFrame(dict(SUBJECT_ID=[f"p{i:04d}" for i in range(sum(cls.sizes))],
            COHORT_DEFINITION_ID="target", COHORT_START_DATE=pd.Timestamp("2020-01-01")))
        for name, table in (("data_patients", patients), ("data_features", features), ("data_initial", initial)):
            table.to_parquet(source / f"{name}.parquet", index=False)
        def fixed_clusters(frame, **options):
            assert list(frame.index) == [f"p{i:04d}" for i in range(sum(cls.sizes))]
            return dict(cluster_labels=np.repeat(np.arange(4), cls.sizes), best_silhouette_score=.5,
                        algorithm="deterministic regression fixture")
        with patch.object(summarize, "cluster_patient_features", fixed_clusters):
            result = summarize.precompute_study_summary(str(source), str(output), cluster_k_values=[4],
                min_cell_count=5, preserve_target_population=True)
        assert result["status"]["state"] == "complete", result["status"]
        return output

    @staticmethod
    def key(item, heritage):
        concept = item.get("concept_id", item.get("CONCEPT_ID"))
        return (str(concept), heritage, int(item.get("ABSTRACTION_LEVEL", -1)), row_occurrence(item))

    def figure_cells(self, folder, repeats=False):
        captured = {}
        original = exporter.assemble_composite
        def assemble(*args, **options):
            captured["groups"] = args[2]
            return original(*args, **options)
        with patch.object(exporter, "assemble_composite", side_effect=assemble), \
             patch.object(exporter.pio, "write_html") as write:
            exporter.export_viewer_composite(dict(study_path=str(folder), cluster_k=4,
                concept_ids=["100", "200"], include_ordinals=repeats, show_age=False, show_male=False,
                output_path=str(folder / "plot.html")))
        figure = write.call_args.args[0]
        traces = [trace for trace in figure.data if trace.type == "scatter" and trace.customdata is not None
                  and trace.hovertext is not None and len(trace.hovertext)
                  and any(str(trace.hovertext[0]).startswith(f"C{i}<br>Cluster prevalence") for i in range(1,5))]
        groups = captured["groups"]
        heritages = [h for h in HERITAGE_ORDER if groups.get(h)]
        heritages.extend(h for h in groups if h not in HERITAGE_ORDER and groups[h])
        self.assertEqual(len(traces), 4 * len(heritages))
        values = {}
        for index, heritage in enumerate(heritages):
            for cluster in range(4):
                trace = traces[4 * index + cluster]
                self.assertEqual(len(trace.customdata), len(groups[heritage]))
                for item, cell in zip(groups[heritage], trace.customdata):
                    values[self.key(item, heritage) + (f"C{cluster+1}",)] = tuple(cell[:2])
        return values

    def tsv(self, folder, repeats=False):
        payload = load_parquet_files(folder)
        records = payload["concept_summaries"].copy()
        if repeats:
            records = pd.concat([records, payload["ordinal_summaries"]], ignore_index=True)
        records = records.loc[records.CONCEPT_ID.astype(str).isin(["100", "200"])].copy()
        records["_show"] = True
        records["_concept_id"] = records.CONCEPT_ID
        app = CallbackApp()
        with patch.object(composite_callbacks, "is_exports_enabled", return_value=True):
            composite_callbacks.register_composite_plot_callbacks(app, data_dir=self.root, cache_store=None,
                loaded_parquet_data_store={}, plot_figure_cache_store={}, max_plot_cache_size=2,
                logger_obj=logging.getLogger(__name__))
        with patch.object(composite_callbacks, "load_study_parquet_data", return_value=payload):
            result = app.callbacks["export_active_concepts_tsv"](
                1, records.to_dict("records"), records.to_dict("records"), folder.name, None, "summary")
        return pd.read_csv(io.StringIO(result["content"]), sep="\t")

    def test_screenshot_counts_main_ct_stays_97_percent_and_matches_tsv(self):
        folder = self.folders[False]
        matrix = pd.read_parquet(folder / "clustering_k4_summary.parquet")
        main = matrix.loc[(matrix.CONCEPT_ID == "100") & matrix.OCCURRENCE.isna()].sort_values("cluster")
        second = matrix.loc[(matrix.CONCEPT_ID == "100") & matrix.OCCURRENCE.eq(2)].sort_values("cluster")
        np.testing.assert_array_equal(main.patient_count, self.ct_counts)
        np.testing.assert_array_equal(main.total_cluster_patients, self.sizes)
        np.testing.assert_array_equal(second.patient_count, [5,5,7,5])
        self.assertEqual([f"{value:.0%}" for value in second.prevalence], ["4%","7%","7%","4%"])
        table = self.tsv(folder)
        ct = table.loc[table["Concept ID"].eq(100)].iloc[0]
        death = table.loc[table["Concept ID"].eq(200)].iloc[0]
        cells = self.figure_cells(folder)
        weighted = 0.
        for cluster in range(4):
            label = f"C{cluster+1}"
            expected = self.ct_counts[cluster] / self.sizes[cluster]
            self.assertAlmostEqual(ct[f"Cluster {label} Prevalence (%)"], 100 * expected, places=2)
            value, overall = cells[("100","procedure_occurrence",-1,None,label)]
            self.assertAlmostEqual(value, expected, msg=f"{label}: ordinary CT must not inherit occurrence 2")
            self.assertAlmostEqual(overall, sum(self.ct_counts) / sum(self.sizes))
            weighted += value * self.sizes[cluster]
            death_value = cells[("200","death",-1,None,label)][0]
            self.assertAlmostEqual(death_value, self.death_counts[cluster] / self.sizes[cluster])
            self.assertAlmostEqual(death[f"Cluster {label} Prevalence (%)"], death_value * 100, places=2)
        self.assertAlmostEqual(weighted / sum(self.sizes), sum(self.ct_counts) / sum(self.sizes))

    def test_full_key_and_numbered_rows_match_exported_statistics_independent_of_row_order(self):
        folder = self.folders[True]
        for reverse in (False, True):
            path = folder / "clustering_k4_summary.parquet"
            if reverse:
                pd.read_parquet(path).iloc[::-1].to_parquet(path, index=False)
            cells = self.figure_cells(folder, repeats=True)
            table = self.tsv(folder, repeats=True)
            for key, counts in ((('100','procedure_occurrence',-1,None),self.ct_counts),
                                (('100','visit_detail',-1,None),self.detail_counts),
                                (('100','procedure_occurrence',1,None),self.abstract_counts),
                                (('100','procedure_occurrence',-1,2),np.asarray([5,5,7,5]))):
                for cluster, count in enumerate(counts):
                    label = f"C{cluster+1}"
                    value, _ = cells[key + (label,)]
                    self.assertAlmostEqual(value, count/self.sizes[cluster],msg=str(key+(label,)))
            for _, row in table.iterrows():
                occurrence = None if pd.isna(row.OCCURRENCE) else int(row.OCCURRENCE)
                # TSV currently has domain but no abstraction column; the names
                # distinguish this fixture's two procedure abstraction levels.
                level = 1 if row["Concept Name"] == "Same ID at another level" else -1
                for cluster in range(4):
                    label = f"C{cluster+1}"
                    key = (str(row["Concept ID"]),row.Domain,level,occurrence,label)
                    self.assertAlmostEqual(cells[key][0]*100,row[f"Cluster {label} Prevalence (%)"],places=2)


if __name__ == "__main__":
    unittest.main()
