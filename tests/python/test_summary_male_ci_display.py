"""Stored male-proportion confidence limits reach every summary consumer."""

import io
import json
import logging
from collections import OrderedDict
from pathlib import Path
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / 'inst/python'))
import callbacks.composite_plot as callbacks
from callbacks.composite_stats_helpers import build_summary_cluster_overlay_data, build_patient_cluster_male_prop_stats
from data.occurrences import concept_row_key
from plots.male_proportion import summary_male_prop_stats, male_stat_entry, create_male_prop_plot
import export_viewer_composite as exporter


class CallbackApp:
    def __init__(self):
        self.callbacks = {}
    def callback(self, *args, **kwargs):
        def register(function):
            self.callbacks[function.__name__] = function
            return function
        return register


class SummaryMaleCIDisplayTests(unittest.TestCase):
    def setUp(self):
        self.base = dict(CONCEPT_ID='1', CONCEPT_NAME='Example', HERITAGE='condition_occurrence',
            ABSTRACTION_LEVEL=-1, OCCURRENCE=None, ORDINAL=None, IS_ORDINAL=False,
            TARGET_SUBJECT_PREVALENCE=.5, CONTROL_SUBJECT_PREVALENCE=.25,
            PREVALENCE_DIFFERENCE_RATIO=2., male_proportion=.4, male_ci_low=.2, male_ci_high=.6,
            age_mean=65., age_std=10., n_ages=100, patient_count=100,
            time_median=3., time_q1=1., time_q3=5., time_min=0., time_max=8., time_count=100,
            time_kde_x='[]', time_kde_y='[]')
        self.cluster = dict(self.base, cluster='C1', prevalence=.5, total_cluster_patients=20,
                            male_proportion=.7, male_ci_low=.5, male_ci_high=.9)
        self.records = [dict(self.base, _show=True, _concept_id='1', MEDIAN_TIME_TO_EVENT=3.)]
        self.summary = pd.DataFrame([self.base])
        self.matrix = pd.DataFrame([self.cluster])
        self.payload = {'_mode':'summary', '_occurrence_mode':'all', 'concept_summaries':self.summary,
                        'ordinal_summaries':pd.DataFrame(), 'clustering_k2_summary':self.matrix,
                        '_metadata':{'demographics':{'age_mean':60.,'male_proportion':.5}}}

    def registered(self):
        app = CallbackApp()
        callbacks.register_composite_plot_callbacks(app, data_dir=Path('/tmp'), cache_store=None,
            loaded_parquet_data_store={}, plot_figure_cache_store=OrderedDict(), max_plot_cache_size=10,
            logger_obj=logging.getLogger(__name__))
        return app.callbacks

    def test_reader_uses_only_stored_endpoints_and_preserves_zero(self):
        table = pd.DataFrame([self.base,
            dict(self.base, CONCEPT_ID='2', male_proportion=0., male_ci_low=0., male_ci_high=0.),
            dict(self.base, CONCEPT_ID='3', male_ci_low=np.nan, male_ci_high=np.nan,
                 patient_count=10000, n_ages=10000),
            dict(self.base, CONCEPT_ID='4', male_ci_low=.8, male_ci_high=.9),
            dict(self.base, CONCEPT_ID='5', male_proportion=np.nan)])
        stats = summary_male_prop_stats(table)
        self.assertEqual(male_stat_entry(stats, self.base)['ci_low'], .2)
        zero = male_stat_entry(stats, dict(self.base, CONCEPT_ID='2'))
        self.assertEqual((zero['mean_male_prop'],zero['ci_low'],zero['ci_high']), (0.,0.,0.))
        for cid in ('3','4'):
            self.assertTrue(np.isnan(male_stat_entry(stats, dict(self.base, CONCEPT_ID=cid))['ci_low']))
        self.assertIsNone(male_stat_entry(stats, dict(self.base, CONCEPT_ID='5')))

    def test_full_scope_and_occurrence_keys_keep_intervals_separate(self):
        rows = [dict(self.base, CONCEPT_ID='9007199254740993'),
                dict(self.base, CONCEPT_ID='9007199254740993', ABSTRACTION_LEVEL=1,
                     male_proportion=.25, male_ci_low=.1, male_ci_high=.4),
                dict(self.base, CONCEPT_ID='9007199254740993', HERITAGE='visit_detail',
                     male_proportion=.8, male_ci_low=.7, male_ci_high=.9),
                dict(self.base, CONCEPT_ID='9007199254740993', OCCURRENCE=2, ORDINAL=2,
                     IS_ORDINAL=False, male_proportion=.6, male_ci_low=.4, male_ci_high=.8)]
        stats = summary_male_prop_stats(pd.DataFrame(list(reversed(rows))))
        for row in rows:
            entry = male_stat_entry(stats,row)
            self.assertEqual((entry['mean_male_prop'],entry['ci_low'],entry['ci_high']),
                             (row['male_proportion'],row['male_ci_low'],row['male_ci_high']))
        self.assertIsNone(male_stat_entry(stats,dict(rows[0],ABSTRACTION_LEVEL=2)))
        groups = {'condition_occurrence':[dict(row,concept_id=row['CONCEPT_ID'],concept_name=str(index))
                  for index,row in enumerate(rows) if row['HERITAGE']=='condition_occurrence']}
        figure, _, _, _ = create_male_prop_plot(groups,stats)
        self.assertEqual([trace.x[0] for trace in figure.data], [.4,.25,.6])
        self.assertAlmostEqual(figure.data[2].error_x.array[0], .2)

    def test_cluster_reader_uses_its_own_stored_limits_without_age_denominator(self):
        cluster = pd.DataFrame([dict(self.cluster, n_ages=1, patient_count=500)])
        _, age, male = build_summary_cluster_overlay_data(clustering_summary_matrix=cluster,
            selected_cluster='C1',concept_summaries=self.summary,ordinal_summaries=pd.DataFrame())
        entry = male_stat_entry(male,self.base)
        self.assertEqual((entry['mean_male_prop'],entry['ci_low'],entry['ci_high']),(.7,.5,.9))
        self.assertTrue(np.isnan(age[('condition_occurrence',1,0)]['ci_low']))
        cluster = cluster.drop(columns=['male_ci_low','male_ci_high'])
        _, _, legacy = build_summary_cluster_overlay_data(clustering_summary_matrix=cluster,
            selected_cluster='C1',concept_summaries=self.summary,ordinal_summaries=pd.DataFrame())
        self.assertTrue(np.isnan(male_stat_entry(legacy,self.base)['ci_low']))

    def test_interactive_composite_and_tsv_show_stored_limits(self):
        registered = self.registered()
        context = SimpleNamespace(triggered=[{'prop_id':'composite-columns.value'}])
        clusters = dict(optimal_cluster_count=2, summary_matrix=self.matrix.to_dict('records'))
        with patch.object(callbacks,'load_study_parquet_data',return_value=self.payload), \
             patch.object(callbacks,'callback_context',context):
            figure, _, _ = registered['update_composite_plot'](1,'synthetic',self.records,clusters,'C1',
                ['male'],self.records,0,0,None,[])
            tsv = registered['export_active_concepts_tsv'](1,self.records,self.records,'synthetic',clusters,'summary')
        male = [trace for trace in figure.data if trace.type=='scatter' and trace.xaxis=='x3' and trace.mode=='markers']
        self.assertEqual([trace.x[0] for trace in male],[.4,.7])
        self.assertAlmostEqual(male[0].error_x.arrayminus[0],.2)
        self.assertAlmostEqual(male[1].error_x.array[0],.2)
        self.assertIn('95% CI',male[0].hovertemplate)
        table = pd.read_csv(io.StringIO(tsv['content']),sep='\t')
        self.assertEqual(table.loc[0,'Male Proportion 95% CI Lower (%)'],20.)
        self.assertEqual(table.loc[0,'Male Proportion 95% CI Upper (%)'],60.)
        self.assertEqual(table.loc[0,'Mean Age (Years)'],65.)
        self.assertTrue(np.isfinite(table.loc[0,'Age 95% CI Lower (Years)']))

    def test_standalone_html_and_png_receive_the_same_stored_intervals(self):
        with tempfile.TemporaryDirectory(prefix='cc-summary-male-ci-') as folder:
            root=Path(folder)
            self.summary.to_parquet(root/'concept_summaries.parquet',index=False)
            self.matrix.to_parquet(root/'clustering_k2_summary.parquet',index=False)
            (root/'metadata.json').write_text(json.dumps(self.payload['_metadata']))
            config=dict(study_path=str(root),show_male=True,show_age=True,selected_cluster='C1',show_cluster_breakdown=False)
            real_write_html=exporter.pio.write_html
            with patch.object(exporter.pio,'write_html',wraps=real_write_html) as write:
                result=exporter.export_viewer_composite(dict(config,output_path=str(root/'ci.html')))
            self.assertTrue((root/'ci.html').is_file())
            html_figure=write.call_args.args[0]
            with patch.object(exporter.pio,'write_image') as write_png:
                exporter.export_viewer_composite(dict(config,output_path=str(root/'ci.png')))
            png_figure=write_png.call_args.args[0]
            self.assertEqual(result['shown_columns'],['events','prevalence','age','male'])
            for figure in (html_figure,png_figure):
                male=[trace for trace in figure.data if trace.type=='scatter' and trace.xaxis=='x4' and trace.mode=='markers']
                self.assertEqual([trace.x[0] for trace in male],[.4,.7])
                self.assertAlmostEqual(male[0].error_x.array[0],.2)
                self.assertAlmostEqual(male[1].error_x.arrayminus[0],.2)

    def test_older_summaries_remain_point_only_and_missing_age_does_not_hide_male(self):
        legacy=self.summary.drop(columns=['male_ci_low','male_ci_high']).assign(age_mean=np.nan,patient_count=999,n_ages=999)
        stats=summary_male_prop_stats(legacy)
        groups={'condition_occurrence':[dict(self.base,concept_id='1',concept_name='Example')]}
        figure,_,_,_=create_male_prop_plot(groups,stats)
        self.assertEqual(figure.data[0].x[0],.4)
        self.assertIsNone(figure.data[0].error_x.array)
        self.assertNotIn('95% CI',figure.data[0].hovertemplate)

    def test_patient_overlay_keeps_clinical_scope_without_requiring_age_dates(self):
        rows = [dict(COHORT_DEFINITION_ID='target',PERSON_ID=str(pid),CONCEPT_ID='1',
                     ABSTRACTION_LEVEL=-1,HERITAGE=heritage,TIME_TO_EVENT=[1.,2.],PREVALENCE=2)
                for heritage,pids in [('condition_occurrence',range(1,7)),('visit_detail',range(7,13))]
                for pid in pids]
        people = pd.DataFrame([dict(PERSON_ID=str(pid),GENDER_CONCEPT_ID=8507 if pid<=3 or pid>=7 else 8532)
                               for pid in range(1,13)])
        groups = {self.base['HERITAGE']:[dict(self.base,concept_id='1',concept_name='Example')],
                  'visit_detail':[dict(self.base,HERITAGE='visit_detail',concept_id='1',concept_name='Visit')]}
        stats = build_patient_cluster_male_prop_stats(heritage_groups_order=groups,
            data_patients=pd.DataFrame(rows),data_person=people,cluster_patient_ids=set(map(str,range(1,13))))
        entry = male_stat_entry(stats,self.base)
        self.assertEqual(entry['mean_male_prop'],.5)
        self.assertLess(entry['ci_low'],.5)
        self.assertEqual(male_stat_entry(stats,dict(self.base,HERITAGE='visit_detail'))['mean_male_prop'],1.)


if __name__=='__main__':
    unittest.main()
