"""Sparse multi-domain plots must render through the viewer and HTML exporter."""

from collections import OrderedDict
import json
import logging
import os
from pathlib import Path
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, os.environ.get("COHORTCONTRAST_PYTHON", str(Path(__file__).resolve().parents[2] / "inst/python")))
import callbacks.composite_plot as callbacks
import export_viewer_composite as exporter
from config.constants import HERITAGE_ORDER
from plots.composite import create_composite_plot, create_composite_plot_from_summary


class CallbackApp:
    def __init__(self):
        self.callbacks = {}

    def callback(self, *args, **kwargs):
        def register(function):
            self.callbacks[function.__name__] = function
            return function
        return register


class CompositeManyHeritageTests(unittest.TestCase):
    def fixture(self, counts, repeats=False, missing=False):
        records, main, ordinal, patients, matrix = [], [], [], [], []
        for domain_index, count in enumerate(counts):
            heritage = HERITAGE_ORDER[domain_index]
            for index in range(count):
                cid = str(1000 + domain_index*100 + index)
                base = dict(CONCEPT_ID=cid, CONCEPT_NAME=f"Concept {cid}", HERITAGE=heritage,
                    ABSTRACTION_LEVEL=-1, ORIGINAL_CONCEPT_ID=cid, OCCURRENCE=None, ORDINAL=None,
                    IS_ORDINAL=False, TARGET_SUBJECT_COUNT=5, CONTROL_SUBJECT_COUNT=1,
                    TARGET_SUBJECT_PREVALENCE=.5, CONTROL_SUBJECT_PREVALENCE=.1,
                    PREVALENCE_DIFFERENCE_RATIO=5., _show=True, _concept_id=cid)
                main_row = dict(base, time_median=-80., time_q1=-85., time_q3=-75.,
                    time_min=-90., time_max=-70., patient_count=5, time_count=15,
                    time_kde_x="[]", time_kde_y="[]")
                if missing and index == 0 and domain_index == len(counts)-1:
                    for column in ("time_median", "time_q1", "time_q3", "time_min", "time_max"):
                        main_row[column] = np.nan
                records.append(base)
                main.append(main_row)
                rows = [main_row]
                if repeats and index == 0:
                    repeated = dict(main_row, OCCURRENCE=2, ORDINAL=2, IS_ORDINAL=True,
                        CONCEPT_NAME=f"Concept {cid} 2nd", time_median=-80., time_q1=-80.,
                        time_q3=-80., time_min=-80., time_max=-80., time_count=5)
                    records.append({**base, **{key:repeated[key] for key in ("OCCURRENCE","ORDINAL","IS_ORDINAL","CONCEPT_NAME")}})
                    ordinal.append(repeated)
                    rows.append(repeated)
                for row in rows:
                    for cluster in ("C1", "C2"):
                        matrix.append(dict(row, cluster=cluster, prevalence=1. if cluster == "C1" else 0.,
                            patient_count=5 if cluster == "C1" else 0, total_cluster_patients=5,
                            median_count=3 if row["OCCURRENCE"] is None else 1))
                for person in range(5):
                    patients.append(dict(base, PERSON_ID=f"p{person}", COHORT_DEFINITION_ID="target",
                                         PREVALENCE=3, TIME_TO_EVENT=[-90.,-80.,-70.]))
        initial = pd.DataFrame(dict(SUBJECT_ID=[f"p{i}" for i in range(10)],
            COHORT_DEFINITION_ID="target", COHORT_START_DATE=pd.Timestamp("2020-01-01")))
        history = pd.DataFrame([dict(CONCEPT_ID=str(source), CONCEPT_NAME=f"Source {source}",
            NEW_CONCEPT_ID="1000", ABSTRACTION_LEVEL=-1, HERITAGE=HERITAGE_ORDER[0]) for source in (9001,9002)])
        assignments = [dict(patient_id=f"p{i}", cluster="C1" if i < 5 else "C2") for i in range(10)]
        return dict(records=records, main=pd.DataFrame(main), ordinals=pd.DataFrame(ordinal),
            patients=pd.DataFrame(patients), initial=initial, matrix=pd.DataFrame(matrix),
            history=history, assignments=assignments)

    def assert_domains(self, figure, groups, columns=1):
        self.assertTrue(groups)
        expected = [heritage for heritage in HERITAGE_ORDER if heritage in groups]
        spans = []
        previous = None
        for row, heritage in enumerate(expected):
            index = row*columns+1
            axis = figure.layout["yaxis" if index == 1 else f"yaxis{index}"]
            lower, upper = axis.domain
            self.assertTrue(0 <= lower < upper <= 1, (heritage, axis.domain))
            if previous is not None:
                self.assertLessEqual(upper, previous + 1e-12)
            previous = lower
            spans.append((upper-lower)/len(groups[heritage]))
        self.assertTrue(all(abs(span-spans[0]) < 1e-10 for span in spans))
        self.assertGreater(sum(spans[0]*len(groups[heritage]) for heritage in expected), .1)
        self.assertIn("[merged]", str(figure.layout.yaxis.ticktext))

    def draw(self, data, mode, selected=False):
        if mode == "patient":
            return create_composite_plot(data["records"], data["patients"], data["records"],
                cluster_patient_ids={f"p{i}" for i in range(5)} if selected else None,
                show_all_background=selected, mapping_data=data["history"])
        return create_composite_plot_from_summary(data["records"], data["main"], data["records"],
            ordinal_summaries=data["ordinals"], mapping_data=data["history"],
            selected_cluster="C1" if selected else None, clustering_summary_matrix=data["matrix"])

    def test_sparse_summary_five_to_eight_heritages_keep_positive_domains(self):
        for number in (5,6,7,8):
            with self.subTest(heritages=number):
                data = self.fixture([1]*number)
                figure, labels, groups = self.draw(data, "summary")
                self.assertEqual(len(groups), number)
                self.assertEqual(len(labels), number)
                self.assert_domains(figure, groups)

    def test_uneven_summary_rows_clusters_ordinals_and_missing_timings(self):
        data = self.fixture([1,8,2,13,1,3,1,6], repeats=True, missing=True)
        figure, labels, groups = self.draw(data, "summary", selected=True)
        self.assertEqual(len(groups), 8)
        self.assertEqual(len(labels), len(data["records"]))
        self.assert_domains(figure, groups)
        self.assertTrue(any(trace.name == "Cluster C1" for trace in figure.data))
        last = groups[HERITAGE_ORDER[-1]]
        self.assertTrue(any(item["is_ordinal"] for item in last))
        self.assertTrue(any(not item["is_ordinal"] and pd.isna(item["median"]) for item in last))

    def test_patient_sparse_and_uneven_domain_geometry_is_preserved(self):
        for counts, repeats in (([1]*7,False),([1]*8,False),([1,8,2,13,1,3,1,6],True)):
            with self.subTest(counts=counts):
                data = self.fixture(counts, repeats=repeats)
                figure, labels, groups = self.draw(data, "patient", selected=True)
                self.assertEqual(len(groups), len(counts))
                self.assertEqual(len(labels), len(data["records"]))
                self.assert_domains(figure, groups)

    def test_registered_callback_accepts_seven_domains_in_both_modes_and_cluster_views(self):
        data = self.fixture([1]*7)
        expected = self.draw(data, "patient")[2]
        for mode in ("patient","summary"):
            for cluster in ("all","C1"):
                with self.subTest(mode=mode,cluster=cluster):
                    app = CallbackApp()
                    callbacks.register_composite_plot_callbacks(app, data_dir=Path('/tmp'), cache_store=None,
                        loaded_parquet_data_store={}, plot_figure_cache_store=OrderedDict(), max_plot_cache_size=2,
                        logger_obj=logging.getLogger(__name__))
                    payload = dict(_mode=mode, _occurrence_mode="all", _time_origin_days=90,
                        data_patients=data["patients"], data_initial=data["initial"],
                        concept_summaries=data["main"], ordinal_summaries=data["ordinals"],
                        complementaryMappingTable=data["history"], clustering_k2_summary=data["matrix"])
                    clusters = dict(optimal_cluster_count=2, summary_matrix=data["matrix"].to_dict("records"),
                                    patient_assignments=data["assignments"])
                    context = SimpleNamespace(triggered=[dict(prop_id="dashboard-data-store.data")])
                    with patch.object(callbacks,"load_study_parquet_data",return_value=payload), \
                         patch.object(callbacks,"callback_context",context):
                        figure, style, _ = app.callbacks["update_composite_plot"](
                            1,"many-domains",data["records"],clusters,cluster,[],data["records"],0,0,None,[])
                    self.assertTrue(figure.data)
                    self.assertEqual(figure.layout.meta["columns"],["events","prevalence"])
                    self.assert_domains(figure, expected, columns=2)

    def test_real_html_export_preserves_many_domain_rows_in_both_modes(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            for number, repeats in ((7,False),(8,True)):
                data = self.fixture([1]*number, repeats=repeats)
                expected = self.draw(data,"patient")[2]
                for mode in ("patient","summary"):
                    with self.subTest(heritages=number,mode=mode):
                        folder = root/f"{mode}{number}";folder.mkdir()
                        data["history"].to_parquet(folder/'complementaryMappingTable.parquet',index=False)
                        (folder/'metadata.json').write_text(json.dumps(dict(time_origin_days=90)))
                        if mode == "patient":
                            patients=data["patients"].copy();patients.TIME_TO_EVENT=patients.TIME_TO_EVENT.map(json.dumps)
                            patients.to_parquet(folder/'data_patients.parquet',index=False)
                            data["initial"].to_parquet(folder/'data_initial.parquet',index=False)
                            pd.DataFrame([row for row in data["records"] if not row["IS_ORDINAL"]]).to_parquet(folder/'data_features.parquet',index=False)
                        else:
                            data["main"].to_parquet(folder/'concept_summaries.parquet',index=False)
                            if repeats: data["ordinals"].to_parquet(folder/'ordinal_summaries.parquet',index=False)
                        output = root/f"{mode}{number}.html"
                        writer = exporter.pio.write_html
                        with patch.object(exporter.pio,"write_html",wraps=writer) as write:
                            exporter.export_viewer_composite(dict(study_path=str(folder),output_path=str(output),
                                include_ordinals=repeats,show_age=False,show_male=False,show_cluster_breakdown=False))
                        self.assertTrue(output.is_file())
                        self.assertIn("Plotly.newPlot",output.read_text())
                        figure = write.call_args.args[0]
                        self.assertEqual(figure.layout.meta["columns"],["events","prevalence"])
                        # Export may add other supported repeat rows; their domain
                        # weights are read from the actual plotted axis labels.
                        displayed = {}
                        for row, heritage in enumerate(expected):
                            axis = figure.layout["yaxis" if row == 0 else f"yaxis{row*2+1}"]
                            displayed[heritage] = list(axis.ticktext)
                        self.assert_domains(figure, displayed, columns=2)


if __name__ == "__main__":
    unittest.main()
