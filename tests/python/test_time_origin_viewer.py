"""Saved time origins change displayed coordinates, not clustering reference."""

from collections import OrderedDict
import io
import json
import logging
from pathlib import Path
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
import plotly.graph_objects as go

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst/python"))
import callbacks.clustering_callbacks as clustering_callbacks
import callbacks.composite_plot as composite_callbacks
import clustering.clustering as clustering
from data.loader import load_parquet_files
from data.time_origin import (validate_time_origin, read_time_origin, has_time_origin,
                              apply_time_origin_labels, read_time_origin_files)
import export_viewer_composite as exporter
import test_comparison_views as fixtures


class TimeOriginViewerTests(unittest.TestCase):
    def test_config_metadata_aliases_default_and_validation(self):
        self.assertEqual(read_time_origin(), 0)
        self.assertFalse(has_time_origin({"metadata": {}}))
        self.assertTrue(has_time_origin({"timeOriginDays": 0}))
        self.assertEqual(read_time_origin({"_metadata": {"time_origin_days": 90}},
                                        {"config": {"timeOriginDays": 90}}), 90)
        for value in (90, 90., "90", -30, 0):
            self.assertEqual(validate_time_origin(value), int(value))
        for value in (True, False, None, np.nan, np.inf, -np.inf, 1.5, "invalid", []):
            with self.subTest(value=value), self.assertRaisesRegex(ValueError, "finite whole"):
                validate_time_origin(value)
        with self.assertRaisesRegex(ValueError, "Conflicting"):
            read_time_origin({"time_origin_days": 90}, {"timeOriginDays": 60})

    def test_loader_reads_origin_without_shifting_patient_or_feature_times_again(self):
        with tempfile.TemporaryDirectory(prefix="cc-origin-loader-") as folder:
            root = Path(folder)
            fixtures.write_branch(root / "study", "patient", 10)
            root = root / "study"
            path = root / "data_patients.parquet"
            raw = pd.read_parquet(path)
            raw["TIME_TO_EVENT"] = "[-90,-88]"
            raw.to_parquet(path, index=False)
            (root / "config.json").write_text(json.dumps({"timeOriginDays": 90}))
            metadata = json.loads((root / "metadata.json").read_text())
            metadata["time_origin_days"] = 90
            (root / "metadata.json").write_text(json.dumps(metadata))
            payload = load_parquet_files(root)
            self.assertEqual(payload["_time_origin_days"], 90)
            self.assertTrue(payload["_time_origin_recorded"])
            self.assertEqual(list(payload["data_patients"].iloc[0].TIME_TO_EVENT), [-90, -88])
            self.assertEqual(payload["data_features"].iloc[0].TIME_TO_EVENT[:2], [-90, -88])
            (root / "config.json").write_text(json.dumps({"timeOriginDays": 60}))
            with self.assertRaisesRegex(ValueError, "Conflicting"):
                load_parquet_files(root)

    def test_model_matrix_restores_reference_including_shifted_minus_thirty(self):
        events = pd.DataFrame([
            dict(PERSON_ID=person, CONCEPT_ID=concept, TIME_TO_EVENT=time)
            for person, concept, time in [(1,"a",60), (1,"a",80), (2,"a",0), (3,"a",120),
                                          (1,"b",10), (2,"b",20), (3,"b",40)]])
        original = clustering.build_patient_feature_matrix(events, [1,2,3,4], time_col="TIME_TO_EVENT")
        for origin in (90,-30):
            shifted = events.copy()
            shifted["TIME_TO_EVENT"] -= origin
            model = clustering.build_patient_feature_matrix(shifted, [1,2,3,4], time_col="TIME_TO_EVENT",
                                                             time_origin_days=origin)
            pd.testing.assert_frame_equal(model, original)
            self.assertTrue(np.isfinite(model.to_numpy()).all())
            self.assertTrue(model.loc[4].eq(0).all())
            self.assertEqual(shifted.iloc[0].TIME_TO_EVENT, 60-origin)

    def patient_inputs(self, origin=0):
        patients = pd.DataFrame([
            dict(PERSON_ID=person, CONCEPT_ID=concept, CONCEPT_NAME=concept,
                 ABSTRACTION_LEVEL=-1, HERITAGE="condition_occurrence",
                 COHORT_DEFINITION_ID="target", PREVALENCE=len(times),
                 TIME_TO_EVENT=[time-origin for time in times])
            for person, concept, times in [(1,"1",[60,90]), (2,"1",[0,30]), (3,"1",[120]),
                                           (4,"1",[10]), (1,"2",[10]), (3,"2",[40,50])]])
        initial = pd.DataFrame(dict(SUBJECT_ID=[1,2,3,4], COHORT_DEFINITION_ID="target"))
        features = [dict(CONCEPT_ID=concept, CONCEPT_NAME=concept, ABSTRACTION_LEVEL=-1,
                         HERITAGE="condition_occurrence", IS_ORDINAL=False,
                         TARGET_SUBJECT_PREVALENCE=.5, _show=True) for concept in ("1","2")]
        return patients, initial, features

    def test_legacy_and_named_model_inputs_match_while_display_medians_shift_and_caches_separate(self):
        clustering.clear_clustering_cache()
        self.addCleanup(clustering.clear_clustering_cache)
        matrices = []
        def fake_cluster(matrix, **kwargs):
            matrices.append(matrix.copy())
            return dict(cluster_labels=np.arange(len(matrix)) % 2, best_silhouette_score=.5,
                        optimal_cluster_count=2, sampled=False, algorithm="mock")
        with patch.object(clustering,"cluster_patient_features",side_effect=fake_cluster):
            for named in (False,True):
                base = clustering.perform_patient_clustering(*self.patient_inputs(), k_value=2,
                    named_comparison=named, comparison_scope="self")
                moved = clustering.perform_patient_clustering(*self.patient_inputs(90), k_value=2,
                    named_comparison=named, comparison_scope="self", time_origin_days=90)
                pd.testing.assert_frame_equal(matrices[-1],matrices[-2])
                pd.testing.assert_frame_equal(base["patient_assignments"],moved["patient_assignments"])
                keys = ["concept_id","cluster"]
                expected = base["summary_matrix"].set_index(keys).median_days.sort_index()-90
                actual = moved["summary_matrix"].set_index(keys).median_days.sort_index()
                pd.testing.assert_series_equal(actual,expected)
                calls = len(matrices)
                again = clustering.perform_patient_clustering(*self.patient_inputs(90), k_value=2,
                    named_comparison=named, comparison_scope="self", time_origin_days=90)
                self.assertEqual(len(matrices), calls)
                pd.testing.assert_frame_equal(again["summary_matrix"], moved["summary_matrix"])
        self.assertEqual(len(matrices),4)

    def test_interactive_clustering_passes_saved_origin(self):
        patients, initial, features = self.patient_inputs(90)
        result = dict(summary_matrix=pd.DataFrame(),patient_assignments=pd.DataFrame(),
                      best_silhouette_score=0.,optimal_cluster_count=2)
        with patch.object(clustering_callbacks,"perform_patient_clustering",return_value=result) as run:
            payload,_ = clustering_callbacks._run_patient_clustering(
                parquet_data={"data_patients":patients,"data_initial":initial,"_time_origin_days":90},
                concepts_to_use=features,k_value=2,include_mode_flag=True)
        self.assertIsNotNone(payload)
        self.assertEqual(run.call_args.kwargs["time_origin_days"],90)

    def summary_row(self, mode):
        number = None if mode=="all" else 1 if mode=="first" else int(mode)
        return dict(CONCEPT_ID="1",CONCEPT_NAME="Example",HERITAGE="condition_occurrence",
                    ABSTRACTION_LEVEL=-1,OCCURRENCE=number,ORDINAL=number,IS_ORDINAL=False,
                    TARGET_SUBJECT_COUNT=10,CONTROL_SUBJECT_COUNT=5,TARGET_SUBJECT_PREVALENCE=.5,
                    CONTROL_SUBJECT_PREVALENCE=.25,PREVALENCE_DIFFERENCE_RATIO=2.,
                    time_min=-40.,time_max=-20.,time_q1=-35.,time_median=-30.,time_q3=-25.,
                    time_count=10,patient_count=10,time_kde_x="[]",time_kde_y="[]",timing_basis="first")

    def test_ui_tsv_and_cli_keep_shifted_times_and_report_origin_for_all_first_and_nth(self):
        app = fixtures.CallbackApp()
        composite_callbacks.register_composite_plot_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
            loaded_parquet_data_store={},plot_figure_cache_store=OrderedDict(),max_plot_cache_size=10,
            logger_obj=logging.getLogger(__name__))
        context = SimpleNamespace(triggered=[{"prop_id":"dashboard-data-store.data"}])
        for mode in ("all","first","2"):
            with self.subTest(mode=mode), tempfile.TemporaryDirectory(prefix="cc-origin-summary-") as folder:
                root=Path(folder)
                row=self.summary_row(mode)
                table=pd.DataFrame([row])
                records=[dict(row,_show=True,MEDIAN_TIME_TO_EVENT=-30.)]
                payload={"_mode":"summary","_occurrence_mode":mode,"_time_origin_days":90,
                         "_time_origin_recorded":True,"concept_summaries":table,
                         "first_occurrence_summaries":table}
                with patch.object(composite_callbacks,"load_study_parquet_data",return_value=payload), \
                     patch.object(composite_callbacks,"callback_context",context):
                    figure,_,_=app.callbacks["update_composite_plot"](1,f"study/occurrences/{mode}",records,None,
                        "all",[],records,0,0,None,[])
                    tsv=app.callbacks["export_active_concepts_tsv"](1,records,records,"study",None,"summary")
                exported=pd.read_csv(io.StringIO(tsv["content"]),sep="\t")
                self.assertEqual(exported.loc[0,"Median occurrence time (days)"],-30.)
                self.assertEqual(exported.loc[0,"Time origin (days from original index)"],90)
                table.to_parquet(root/"concept_summaries.parquet",index=False)
                table.to_parquet(root/"first_occurrence_summaries.parquet",index=False)
                (root/"metadata.json").write_text(json.dumps({"occurrence_mode":mode,"time_origin_days":90}))
                with patch.object(exporter.pio,"write_html") as write:
                    result=exporter.export_viewer_composite(dict(study_path=str(root),output_path=str(root/"plot.html"),
                        show_cluster_breakdown=False,time_origin_days=90))
                for actual in (figure,write.call_args.args[0]):
                    self.assertEqual(actual.layout.meta["time_origin_days"],90)
                    self.assertIn("Day 0 = original index + 90 days",actual.layout.xaxis.title.text)
                    self.assertTrue(any(trace.type=="scatter" and tuple(trace.x)==(-30.,) for trace in actual.data))
                    self.assertFalse(any(trace.type=="scatter" and tuple(trace.x)==(-120.,) for trace in actual.data))
                self.assertEqual(result["time_origin_days"],90)

    def test_absent_zero_preserves_plot_and_explicit_origins_label_without_moving_points(self):
        figure=go.Figure(go.Scatter(x=[-30.],y=[0.]))
        figure.update_xaxes(title="Event timing (days)")
        before=figure.to_json()
        apply_time_origin_labels(figure)
        self.assertEqual(figure.to_json(),before)
        apply_time_origin_labels(figure,-30)
        self.assertIn("Day 0 = original index − 30 days",figure.layout.xaxis.title.text)
        apply_time_origin_labels(figure,-30)
        self.assertEqual(figure.layout.xaxis.title.text.count("Day 0 ="),1)
        self.assertEqual(list(figure.data[0].x),[-30.])
        with tempfile.TemporaryDirectory(prefix="cc-origin-absent-") as folder:
            self.assertEqual(read_time_origin_files(folder),(0,False))


if __name__=="__main__":
    unittest.main()
