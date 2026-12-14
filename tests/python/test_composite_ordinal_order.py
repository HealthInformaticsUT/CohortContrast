"""Tied parent medians must not interleave clinical families or reuse labels as keys."""
import json
import logging
import os
from collections import OrderedDict
from pathlib import Path
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, os.environ.get("COHORTCONTRAST_PYTHON", str(Path(__file__).resolve().parents[2] / "inst" / "python")))
import callbacks.composite_plot as callbacks
import export_viewer_composite as exporter
from config.constants import HERITAGE_ORDER
from plots.composite import create_composite_plot, create_composite_plot_from_summary
from plots.composite_layout import assemble_composite
from plots.prevalence import create_prevalence_plot


class OrdinalOrderTests(unittest.TestCase):
    def setUp(self):
        # Equal zero medians deliberately arrive in nonnumeric CID order. Two
        # separate parents also have the same label, which must never be a key.
        self.families = [("20", "CT scan", "condition_occurrence", -1, 2, 0),
                         ("10", "CT scan", "condition_occurrence", -1, 1, 0),
                         ("30", "Third CT", "condition_occurrence", -1, 3, 0),
                         ("10", "CT abstraction", "condition_occurrence", 1, 4, 100),
                         ("10", "Drug with same ID", "drug_exposure", -1, 5, 50)]
        self.times = {}
        self.names = {}
        for cid, name, heritage, level, scale, centre in self.families:
            family = (cid, str(level), heritage)
            # Eleven unique times keep the legacy optional tenth row eligible
            # under its next-occurrence support rule, while the parent stays0.
            self.times[family] = np.asarray([-10,-8,-6,-4,-2,0,2,4,6,8,10], dtype=float) * scale + centre
            self.names[family] = name
        self.records = [self.record(family, None) for family in self.times]
        # This mimics a table sorted independently of the plot. Numeric sorting
        # must put 10 after 2, and each child must stay beside its own parent.
        self.records += [self.record(family, number) for number in (10,2,1) for family in self.times]
        self.patients = pd.DataFrame([dict(PERSON_ID=str(person), COHORT_DEFINITION_ID="target",
            CONCEPT_ID=family[0], ABSTRACTION_LEVEL=int(family[1]), HERITAGE=family[2],
            CONCEPT_NAME=self.names[family], PREVALENCE=len(times), TIME_TO_EVENT=times.tolist())
            for family, times in self.times.items() for person in range(5)])
        self.initial = pd.DataFrame(dict(SUBJECT_ID=[str(i) for i in range(10)],
            COHORT_DEFINITION_ID=["target"]*5+["control"]*5,
            COHORT_START_DATE=pd.to_datetime(["2020-01-01"]*10)))
        self.summary = pd.DataFrame([self.summary_row(row) for row in self.records if not row["IS_ORDINAL"]])
        self.ordinals = pd.DataFrame([self.summary_row(row) for row in self.records if row["IS_ORDINAL"]])

    def record(self, family, number):
        cid, level, heritage = family
        return dict(CONCEPT_ID=cid, ORIGINAL_CONCEPT_ID=cid, ABSTRACTION_LEVEL=int(level),
            HERITAGE=heritage, CONCEPT_NAME=self.names[family], OCCURRENCE=number, ORDINAL=number,
            IS_ORDINAL=number is not None, TARGET_SUBJECT_COUNT=5, CONTROL_SUBJECT_COUNT=0,
            TARGET_SUBJECT_PREVALENCE=1., CONTROL_SUBJECT_PREVALENCE=0.,
            PREVALENCE_DIFFERENCE_RATIO=100., _show=True)

    def summary_row(self, row):
        family = (row["CONCEPT_ID"], str(row["ABSTRACTION_LEVEL"]), row["HERITAGE"])
        values = self.times[family]
        number = row["OCCURRENCE"]
        if number is not None:
            values = values[[number-1]]
        return dict(row, time_min=float(min(values)), time_max=float(max(values)),
            time_median=float(np.median(values)), time_q1=float(np.quantile(values,.25)),
            time_q3=float(np.quantile(values,.75)), time_count=len(values)*5, patient_count=5,
            time_kde_x="[]", time_kde_y="[]")

    def item_key(self, item):
        cid = item.get("original_concept_id") if item.get("is_ordinal") else item.get("concept_id")
        return (str(cid), str(int(item["ABSTRACTION_LEVEL"])), item["heritage"])

    def ordered_families(self, heritage, include_missing=False, base_only=False):
        families = [family for family in self.times if family[2] == heritage and
                    (not base_only or family[1] == "-1")]
        # Python's stable sort preserves parent order when finite medians tie.
        families.sort(key=lambda family: float(np.median(self.times[family])))
        if include_missing and heritage == "condition_occurrence":
            families.append(("40", "-1", heritage))
        return families

    def expected_items(self, heritage, numbers=(1,2,10), include_missing=False, base_only=False):
        return [(family, number) for family in self.ordered_families(heritage, include_missing, base_only)
                for number in (None, *numbers)]

    def assert_groups(self, groups, **options):
        for heritage, items in groups.items():
            actual = [(self.item_key(item), int(item["ordinal"]) if item["is_ordinal"] else None) for item in items]
            self.assertEqual(actual, self.expected_items(heritage, **options))

    def expected_median(self, family, number):
        if family[0] == "40":
            return np.nan if number is None else {1:13.,2:14.,10:22.}[number]
        values = self.times[family]
        return float(np.median(values)) if number is None else values[number-1]

    def assert_median_markers(self, figure, groups, assembled=False):
        heritages = [h for h in HERITAGE_ORDER if groups.get(h)]
        columns = len(figure.layout.meta["columns"]) if assembled else 1
        observed = {}
        for trace in figure.data:
            if trace.type != "scatter" or trace.mode != "markers" or not trace.hovertemplate:
                continue
            axis = int((trace.xaxis or "x")[1:] or 1)
            if assembled and (axis-1) % columns:
                continue
            if len(trace.x) != 1 or len(trace.y) != 1:
                continue
            row = (axis-1)//columns
            position = int(round(float(trace.y[0])))
            item = groups[heritages[row]][position]
            family = self.item_key(item)
            number = int(item["ordinal"]) if item["is_ordinal"] else None
            expected = self.expected_median(family, number)
            if np.isfinite(expected):
                self.assertAlmostEqual(float(trace.x[0]), expected, msg=str((family,number)))
            else:
                self.assertTrue(trace.x[0] is None or pd.isna(trace.x[0]))
            self.assertIn(self.names.get(family,"Suppressed parent"), trace.hovertemplate)
            observed[(family,number)] = trace.x[0]
        expected_keys = {(self.item_key(item), int(item["ordinal"]) if item["is_ordinal"] else None)
                         for items in groups.values() for item in items}
        self.assertEqual(set(observed), expected_keys)

    def draw(self, mode):
        if mode == "patient":
            return create_composite_plot(self.records, self.patients, self.records)
        return create_composite_plot_from_summary(self.records, self.summary, self.records, ordinal_summaries=self.ordinals)

    def test_patient_tied_families_keep_their_own_timing_series_and_hover(self):
        timing, _, groups = self.draw("patient")
        # Timing is tested independently of adjacency, so a display-label lookup
        # cannot pass merely because the returned grouping metadata is correct.
        self.assert_median_markers(timing, groups)
        self.assert_groups(groups)

    def test_summary_tied_families_keep_numeric_child_order(self):
        timing, _, groups = self.draw("summary")
        self.assert_groups(groups)
        self.assert_median_markers(timing, groups)

    def test_summary_missing_parent_median_stays_with_its_children_after_finite_families(self):
        family = ("40", "-1", "condition_occurrence")
        self.names[family] = "Suppressed parent"
        rows = [dict(CONCEPT_ID="40", ORIGINAL_CONCEPT_ID="40", ABSTRACTION_LEVEL=-1,
            HERITAGE=family[2], CONCEPT_NAME=self.names[family], OCCURRENCE=number, ORDINAL=number,
            IS_ORDINAL=number is not None, TARGET_SUBJECT_PREVALENCE=.5, _show=True,
            time_median=np.nan if number is None else {1:13.,2:14.,10:22.}[number],
            time_q1=np.nan if number is None else 10., time_q3=np.nan if number is None else 25.,
            time_min=np.nan if number is None else 9., time_max=np.nan if number is None else 26.,
            time_count=5, time_kde_x="[]", time_kde_y="[]") for number in (None,10,2,1)]
        records = rows + self.records
        main = pd.concat([pd.DataFrame(rows[:1]), self.summary], ignore_index=True)
        repeated = pd.concat([pd.DataFrame(rows[1:]), self.ordinals], ignore_index=True)
        timing, _, groups = create_composite_plot_from_summary(records, main, records, ordinal_summaries=repeated)
        self.assert_groups(groups, include_missing=True)
        self.assert_median_markers(timing, groups)

    def test_hidden_parent_at_another_level_does_not_authorize_an_orphan(self):
        family = ("10", "2", "condition_occurrence")
        self.names[family] = "Hidden level parent"
        self.times[family] = np.arange(10,dtype=float)+200
        orphan = self.record(family, 2)
        records = self.records + [orphan]
        patients = pd.concat([self.patients, pd.DataFrame([dict(PERSON_ID="0",COHORT_DEFINITION_ID="target",
            CONCEPT_ID="10",ABSTRACTION_LEVEL=2,HERITAGE=family[2],PREVALENCE=10,TIME_TO_EVENT=self.times[family].tolist())])],ignore_index=True)
        for mode in ("patient","summary"):
            with self.subTest(mode=mode):
                if mode == "patient":
                    _, _, groups = create_composite_plot(records,patients,records)
                else:
                    _, _, groups = create_composite_plot_from_summary(records,self.summary,records,
                        ordinal_summaries=pd.concat([self.ordinals,pd.DataFrame([self.summary_row(orphan)])],ignore_index=True))
                self.assertNotIn(family,[self.item_key(item) for items in groups.values() for item in items])

    def test_shared_assembly_and_registered_ui_preserve_grouped_axes_and_timing(self):
        class App:
            def __init__(self): self.callbacks={}
            def callback(self,*args,**kwargs):
                def register(function): self.callbacks[function.__name__]=function; return function
                return register
        app=App()
        callbacks.register_composite_plot_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
            loaded_parquet_data_store={},plot_figure_cache_store=OrderedDict(),max_plot_cache_size=5,
            logger_obj=logging.getLogger(__name__))
        context=SimpleNamespace(triggered=[{"prop_id":"dashboard-data-store.data"}])
        for mode in ("patient","summary"):
            with self.subTest(mode=mode):
                timing,labels,groups=self.draw(mode)
                prevalence=create_prevalence_plot(self.records,self.records,labels,groups)
                assembled=assemble_composite(timing,prevalence,groups,dashboard_data=self.records,
                    data_patients=pd.DataFrame(),show_clusters=False)
                self.assert_groups(groups)
                self.assert_median_markers(assembled,groups,assembled=True)
                payload={"_mode":mode,"_occurrence_mode":"all","data_patients":self.patients,
                    "data_initial":self.initial,"concept_summaries":self.summary,"ordinal_summaries":self.ordinals}
                with patch.object(callbacks,"load_study_parquet_data",return_value=payload),patch.object(callbacks,"callback_context",context):
                    figure,_,_=app.callbacks['update_composite_plot'](1,'synthetic',self.records,None,'all',[],self.records,0,0,None,[])
                for heritage_index,heritage in enumerate(h for h in HERITAGE_ORDER if groups.get(h)):
                    axis=getattr(figure.layout,'yaxis' if heritage_index==0 else f'yaxis{heritage_index*2+1}')
                    self.assertEqual(list(axis.ticktext),[item['concept_name'] for item in groups[heritage]])
                self.assert_median_markers(figure,groups,assembled=True)

    def test_public_cli_patient_and_summary_group_real_parquet_rows(self):
        with tempfile.TemporaryDirectory() as temporary:
            root=Path(temporary)
            for mode in ("patient","summary"):
                with self.subTest(mode=mode):
                    folder=root/mode;folder.mkdir()
                    if mode == "patient":
                        patients=self.patients.copy();patients.TIME_TO_EVENT=patients.TIME_TO_EVENT.map(json.dumps)
                        patients.to_parquet(folder/'data_patients.parquet',index=False)
                        self.initial.to_parquet(folder/'data_initial.parquet',index=False)
                        pd.DataFrame([row for row in self.records if not row['IS_ORDINAL']]).to_parquet(folder/'data_features.parquet',index=False)
                    else:
                        self.summary.to_parquet(folder/'concept_summaries.parquet',index=False)
                        self.ordinals.to_parquet(folder/'ordinal_summaries.parquet',index=False)
                    with patch.object(exporter.pio,'write_html') as write:
                        exporter.export_viewer_composite(dict(study_path=str(folder),output_path=str(root/f'{mode}.html'),
                            include_ordinals=True,show_age=False,show_male=False,show_cluster_breakdown=False))
                    figure=write.call_args.args[0]
                    numbers=tuple(range(1,11)) if mode=='patient' else (1,2,10)
                    # Reconstruct the public CLI's allowed family set: patient
                    # export uses base-level features; aggregate export retains
                    # its explicitly stored levels.
                    expected={h:self.expected_items(h,numbers=numbers,base_only=mode=='patient')
                              for h in ('condition_occurrence','drug_exposure')}
                    groups={}
                    for row_index,heritage in enumerate(expected):
                        groups[heritage]=[dict(concept_id=family[0],original_concept_id=family[0],heritage=family[2],
                            ABSTRACTION_LEVEL=int(family[1]),is_ordinal=number is not None,ordinal=number or 0,
                            concept_name=(self.names[family] if number is None else f'{number}'+{1:'st',2:'nd',3:'rd'}.get(number,'th')))
                            for family,number in expected[heritage]]
                        axis=getattr(figure.layout,'yaxis' if row_index==0 else f'yaxis{row_index*2+1}')
                        self.assertEqual(list(axis.ticktext),[item['concept_name'] for item in groups[heritage]])
                    self.assert_median_markers(figure,groups,assembled=True)


if __name__ == '__main__':
    unittest.main()
