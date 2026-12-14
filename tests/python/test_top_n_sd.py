"""Top N cluster variation ranks complete clinical keys, never displayed CID aliases."""
from collections import OrderedDict
import copy
import logging
import os
from pathlib import Path
import sys
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd
from pandas.testing import assert_frame_equal

sys.path.insert(0, os.environ.get("COHORTCONTRAST_PYTHON", str(Path(__file__).resolve().parents[2] / "inst/python")))
import callbacks.composite_plot as callbacks
from data.occurrences import concept_row_key, project_occurrences
from utils.helpers import filter_top_n_concepts_by_sd


def concept(cid, heritage="procedure_occurrence", level=-1, occurrence=None, derived=False, label=None):
    return dict(CONCEPT_ID=str(cid), ORIGINAL_CONCEPT_ID=str(cid), CONCEPT_NAME=label or f"Concept {cid}",
        HERITAGE=heritage, ABSTRACTION_LEVEL=level, OCCURRENCE=occurrence, ORDINAL=occurrence,
        IS_ORDINAL=derived, _show=True, TARGET_SUBJECT_PREVALENCE=.5, CONTROL_SUBJECT_PREVALENCE=.1,
        PREVALENCE_DIFFERENCE_RATIO=5., TARGET_SUBJECT_COUNT=20, CONTROL_SUBJECT_COUNT=4)


def cluster_rows(record, prevalences, clusters=None):
    labels=clusters or [f"C{i+1}" for i in range(len(prevalences))]
    return [dict(record, cluster=label, prevalence=value, time_median=10.,time_q1=5.,time_q3=15.,
                 time_min=0.,time_max=20.,patient_count=20,total_cluster_patients=10)
            for label,value in zip(labels,prevalences)]


class TopNSDTests(unittest.TestCase):
    def keys(self, rows):
        return [concept_row_key(row) for row in rows]

    def screenshot_fixture(self, occurrence=None, include_derived=True):
        # Ten independently varying families have positive SD. A second domain
        # uses the winning CID but has100% in every cluster: it must rank below
        # all ten, rather than become an eleventh row via the shared identifier.
        mains=[concept(100+i,occurrence=occurrence,label=f"Varying concept {i+1}") for i in range(10)]
        constant=concept(109,"condition_occurrence",occurrence=occurrence,label="Dysphagia")
        constant.update(TARGET_SUBJECT_COUNT=40,TARGET_SUBJECT_PREVALENCE=1.)
        patients=[];matrix=[]
        for i,row in enumerate(mains,1):
            row.update(TARGET_SUBJECT_COUNT=2*i,TARGET_SUBJECT_PREVALENCE=i/20.)
            matrix += cluster_rows(row,[0.,i/10.,0.,i/10.])
            for group in (2,4):
                for person in range(i):
                    patients.append(dict(PERSON_ID=f"C{group}-{person}",COHORT_DEFINITION_ID="target",
                        CONCEPT_ID=row['CONCEPT_ID'],CONCEPT_NAME=row['CONCEPT_NAME'],HERITAGE=row['HERITAGE'],
                        ABSTRACTION_LEVEL=-1,PREVALENCE=2,TIME_TO_EVENT=[float(100+i),float(110+i)]))
        matrix += cluster_rows(constant,[1.,1.,1.,1.])
        for group in range(1,5):
            for person in range(10):
                patients.append(dict(PERSON_ID=f"C{group}-{person}",COHORT_DEFINITION_ID="target",CONCEPT_ID="109",
                    CONCEPT_NAME="Dysphagia",HERITAGE="condition_occurrence",ABSTRACTION_LEVEL=-1,
                    PREVALENCE=2,TIME_TO_EVENT=[0.,2.]))
        rows=mains+[constant]
        if include_derived:
            repeated=concept(109,occurrence=2,derived=True,label="Varying concept 10")
            matrix += cluster_rows(repeated,[0.,1.,0.,1.])
            rows.append(repeated)
        initial=pd.DataFrame([dict(SUBJECT_ID=f"C{group}-{person}",COHORT_DEFINITION_ID="target",
            COHORT_START_DATE=pd.Timestamp("2020-01-01")) for group in range(1,5) for person in range(10)])
        return rows,pd.DataFrame(matrix),pd.DataFrame(patients),initial,mains

    def test_ten_means_ten_full_keys_and_constant_dysphagia_is_not_an_eleventh(self):
        rows,matrix,_,_,wanted=self.screenshot_fixture()
        selected=filter_top_n_concepts_by_sd(rows,matrix,10)
        self.assertEqual(len(selected),10)
        self.assertEqual(set(self.keys(selected)),set(self.keys(wanted)))
        self.assertTrue(all(not row['IS_ORDINAL'] for row in selected))
        self.assertNotIn('Dysphagia',[row['CONCEPT_NAME'] for row in selected])

    def test_domains_levels_and_exact_large_concept_ids_rank_independently(self):
        cid='9007199254740993'
        high=concept(cid,'visit_occurrence')
        constant=concept(cid,'visit_detail')
        abstract=concept(cid,'visit_occurrence',level=1)
        runner=concept('9007199254740992','visit_occurrence')
        rows=[constant,abstract,high,runner]
        matrix=pd.DataFrame(cluster_rows(high,[0.,.9,0.,.9])+cluster_rows(constant,[1.]*4)+
            cluster_rows(abstract,[.2,.4,.2,.4])+cluster_rows(runner,[0.,.6,0.,.6]))
        selected=filter_top_n_concepts_by_sd(rows,matrix,2)
        self.assertEqual(len(selected),2)
        self.assertEqual(set(self.keys(selected)),set(self.keys([high,runner])))
        # Two domains sharing a CID are also allowed to occupy two places when
        # both genuinely outrank the other full keys.
        varied=pd.DataFrame(cluster_rows(high,[0.,.9,0.,.9])+cluster_rows(constant,[0.,.8,0.,.8])+
            cluster_rows(abstract,[.2,.4,.2,.4])+cluster_rows(runner,[0.,.6,0.,.6]))
        self.assertEqual(set(self.keys(filter_top_n_concepts_by_sd(rows,varied,2))),set(self.keys([high,constant])))

    def test_every_current_main_occurrence_uses_only_its_matching_cluster_rows(self):
        for number in (None,1,2,10):
            with self.subTest(occurrence=number):
                first=concept('1',occurrence=number)
                second=concept('2',occurrence=number)
                matrix=cluster_rows(first,[.2]*4)+cluster_rows(second,[0.,.8,0.,.8])
                # Other saved analyses of the same original concepts must not
                # contaminate this view, even when they are standalone main rows.
                for other in (None,1,2,10):
                    if other != number:
                        matrix += cluster_rows(concept('1',occurrence=other),[0.,1.,0.,1.])
                        matrix += cluster_rows(concept('2',occurrence=other),[.2]*4)
                derived=concept('1',occurrence=3,derived=True)
                matrix += cluster_rows(derived,[0.,1.,0.,1.])
                selected=filter_top_n_concepts_by_sd([first,second,derived],pd.DataFrame(matrix),1)
                self.assertEqual(self.keys(selected),self.keys([second]))

    def test_selected_cluster_scope_changes_the_ranking_and_one_cluster_keeps_documented_fallback(self):
        first,second=concept('1'),concept('2')
        matrix=pd.DataFrame(cluster_rows(first,[0.,1.,.2])+cluster_rows(second,[.1,.2,.9]))
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd([first,second],matrix,1)),self.keys([first]))
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd([first,second],matrix,1,['C1','C3'])),self.keys([second]))
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd([first,second],matrix,1,['C1'])),self.keys([first]))

    def test_unavailable_scores_are_not_fabricated_from_one_cluster_duplicates_or_infinite_values(self):
        one,good,infinite,unknown=[concept(str(i)) for i in range(1,5)]
        matrix=pd.DataFrame(cluster_rows(one,[.8,.8],['C1','C1'])+
            cluster_rows(good,[.1,.6],['C1','C2'])+
            cluster_rows(infinite,[np.inf,np.nan],['C1','C2'])+
            cluster_rows(unknown,[None,'unknown'],['C1','C2']))
        selected=filter_top_n_concepts_by_sd([one,good,infinite,unknown],matrix,10)
        self.assertEqual(self.keys(selected),self.keys([good]))
        self.assertEqual(filter_top_n_concepts_by_sd([one,unknown],matrix,10),[])

    def test_legacy_rows_can_supply_unambiguous_scope_but_never_mix_ordinal_prevalence(self):
        first,second=concept('1'),concept('2')
        raw=[dict(CONCEPT_ID='1',cluster='C1',prevalence=.5),dict(CONCEPT_ID='1',cluster='C2',prevalence=.5),
             dict(CONCEPT_ID='2',cluster='C1',prevalence=.1),dict(CONCEPT_ID='2',cluster='C2',prevalence=.9),
             dict(CONCEPT_ID='1_2',ORIGINAL_CONCEPT_ID='1',IS_ORDINAL=True,ORDINAL=2,cluster='C1',prevalence=0.),
             dict(CONCEPT_ID='1_2',ORIGINAL_CONCEPT_ID='1',IS_ORDINAL=True,ORDINAL=2,cluster='C2',prevalence=1.)]
        matrix=pd.DataFrame(raw)
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd([first,second],matrix,1)),self.keys([second]))
        ambiguous=concept('2','visit_detail')
        # Missing legacy domain/level cannot be attached to two distinct keys.
        self.assertEqual(filter_top_n_concepts_by_sd([second,ambiguous],matrix,1),[])

    def test_ties_are_stable_disabled_filter_is_unchanged_and_inputs_are_not_mutated(self):
        first,second=concept('1'),concept('2')
        rows=[second,first]
        matrix=pd.DataFrame(cluster_rows(first,[.1,.5])+cluster_rows(second,[.1,.5]))
        rows_before=copy.deepcopy(rows);matrix_before=matrix.copy(deep=True)
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd(rows,matrix,1)),self.keys([second]))
        self.assertEqual(filter_top_n_concepts_by_sd(rows,matrix,0),rows)
        self.assertEqual(rows,rows_before)
        assert_frame_equal(matrix,matrix_before)

    def test_true_zero_variation_fills_remaining_places_after_positive_scores(self):
        varying,constant,unknown=concept('1'),concept('2'),concept('3')
        matrix=pd.DataFrame(cluster_rows(varying,[.1,.9])+cluster_rows(constant,[1.,1.])+
                            cluster_rows(unknown,[None,None]))
        rows=[constant,unknown,varying]
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd(rows,matrix,1)),self.keys([varying]))
        filled=filter_top_n_concepts_by_sd(rows,matrix,10)
        self.assertEqual(len(filled),2)
        self.assertEqual(set(self.keys(filled)),set(self.keys([varying,constant])))

    def test_missing_cluster_does_not_become_zero_or_a_shorter_sd_vector(self):
        incomplete,complete=concept('1'),concept('2')
        matrix=pd.DataFrame(cluster_rows(incomplete,[0.,.9],['C1','C2'])+
            cluster_rows(complete,[.1,.3,.6],['C1','C2','C3']))
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd([incomplete,complete],matrix,1)),self.keys([complete]))
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd([incomplete,complete],matrix,1,['C1','C2'])),self.keys([incomplete]))
        # Only one requested cluster actually exists: retain the documented
        # fallback to all available clusters, where the incomplete row is unknown.
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd([incomplete,complete],matrix,1,['C1','missing'])),self.keys([complete]))

    def test_duplicate_cluster_records_do_not_reweight_sd_and_conflicts_are_unavailable(self):
        first,second=concept('1'),concept('2')
        a=cluster_rows(first,[0.,1.]);b=cluster_rows(second,[0.,.8])
        matrix=pd.DataFrame(a+[a[0]]*20+b)
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd([first,second],matrix,1)),self.keys([first]))
        conflicting=pd.DataFrame(a+[dict(a[0],prevalence=.9)]+b)
        self.assertEqual(self.keys(filter_top_n_concepts_by_sd([first,second],conflicting,1)),self.keys([second]))

    def test_legacy_scope_inference_uses_hidden_reference_rows_as_well_as_active_rows(self):
        active=concept('1');hidden=concept('1','visit_detail');runner=concept('2')
        legacy=[dict(CONCEPT_ID='1',cluster='C1',prevalence=0.),dict(CONCEPT_ID='1',cluster='C2',prevalence=1.)]
        matrix=pd.DataFrame(legacy+cluster_rows(runner,[.1,.7]))
        selected=filter_top_n_concepts_by_sd([active,runner],matrix,1,
            reference_concepts=[active,hidden,runner])
        self.assertEqual(self.keys(selected),self.keys([runner]))

    def draw(self, data_mode, occurrence=None, top_n=10, matrix_container="list", matrix_available=True):
        rows,matrix,patients,initial,wanted=self.screenshot_fixture(occurrence,include_derived=occurrence is None)
        if occurrence is not None:
            patients=project_occurrences(patients,occurrence)
        main=[row for row in rows if not row['IS_ORDINAL']]
        def summary_row(row):
            return dict(row,time_min=0.,time_q1=5.,time_median=float(row['CONCEPT_ID']),time_q3=15.,time_max=150.,
                time_count=40,patient_count=row['TARGET_SUBJECT_COUNT'],time_kde_x='[]',time_kde_y='[]')
        summary=pd.DataFrame([summary_row(row) for row in main])
        ordinal=pd.DataFrame([summary_row(row) for row in rows if row['IS_ORDINAL']])
        payload={'_mode':data_mode,'_occurrence_mode':'all' if occurrence is None else str(occurrence),
            'data_patients':patients,'data_initial':initial,'concept_summaries':summary,'ordinal_summaries':ordinal,
            'clustering_k4_summary':matrix}
        if not matrix_available:
            payload.pop('clustering_k4_summary')
        clustering=dict(summary_matrix=(matrix if matrix_container=="dataframe" else matrix.to_dict('records'))
            if matrix_available else None,optimal_cluster_count=4,
            cluster_counts={f'C{i}':10 for i in range(1,5)})
        class App:
            def __init__(self):self.callbacks={}
            def callback(self,*args,**kwargs):
                def register(function):self.callbacks[function.__name__]=function;return function
                return register
        app=App()
        callbacks.register_composite_plot_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
            loaded_parquet_data_store={},plot_figure_cache_store=OrderedDict(),max_plot_cache_size=5,
            logger_obj=logging.getLogger(__name__))
        context=SimpleNamespace(triggered=[{'prop_id':'dashboard-data-store.data'}])
        with patch.object(callbacks,'load_study_parquet_data',return_value=payload),patch.object(callbacks,'callback_context',context):
            figure,_,updated=app.callbacks['update_composite_plot'](1,'synthetic',rows,clustering,'all',['clusters'],rows,0,top_n,None,['show'])
        return rows,figure,updated,wanted

    def test_ui_top_ten_updates_table_and_plot_with_ten_main_keys_in_both_data_modes(self):
        for mode in ('patient','summary'):
            with self.subTest(mode=mode):
                rows,figure,updated,wanted=self.draw(mode)
                visible=[row for row in updated if row.get('_show')]
                self.assertEqual(len(visible),10)
                self.assertEqual(set(self.keys(visible)),set(self.keys(wanted)))
                self.assertTrue(all(not row['IS_ORDINAL'] for row in visible))
                labels=[text for key in figure.layout if key.startswith('yaxis')
                        for text in (figure.layout[key].ticktext or []) if text]
                self.assertEqual(len(labels),10)
                self.assertNotIn('Dysphagia',labels)
                self.assertNotIn('2nd',labels)
                self.assertTrue(all(row['_show'] for row in rows))

    def test_ui_numbered_main_view_filters_full_keys_without_reenabling_other_domains(self):
        for mode in ('patient','summary'):
            with self.subTest(mode=mode):
                _,figure,updated,wanted=self.draw(mode,occurrence=2,top_n=3)
                visible=[row for row in updated if row.get('_show')]
                expected=wanted[-3:]
                self.assertEqual(len(visible),3)
                self.assertEqual(set(self.keys(visible)),set(self.keys(expected)))
                self.assertEqual(figure.layout.meta['occurrence_mode'],'2')

    def test_patient_ui_accepts_a_dataframe_cluster_matrix(self):
        _,figure,updated,wanted=self.draw('patient',top_n=3,matrix_container="dataframe")
        visible=[row for row in updated if row.get('_show')]
        self.assertEqual(len(visible),3)
        self.assertEqual(set(self.keys(visible)),set(self.keys(wanted[-3:])))
        self.assertTrue(figure.layout.meta['columns'])

    def test_enabled_top_n_with_missing_cluster_matrix_does_not_silently_leave_all_rows_visible(self):
        for mode in ('patient','summary'):
            with self.subTest(mode=mode):
                _,figure,updated,_=self.draw(mode,top_n=3,matrix_available=False)
                self.assertIsInstance(updated,list)
                self.assertFalse(any(row.get('_show') for row in updated))
                self.assertTrue(any('no eligible concepts' in annotation.text.lower() or 'unavailable' in annotation.text.lower()
                                    or 'known prevalences' in annotation.text.lower()
                                    for annotation in figure.layout.annotations))

    def test_ui_n_scope_disable_and_fresh_store_changes_restore_only_the_original_candidates(self):
        for mode in ('patient','summary'):
            with self.subTest(mode=mode):
                rows,matrix,patients,initial,wanted=self.screenshot_fixture(include_derived=False)
                hidden=concept_row_key(wanted[-1])
                rows[-2]['_show']=False  # Manually hidden highest-variation main family.
                self.assertEqual(concept_row_key(rows[-2]),hidden)
                source_snapshot=copy.deepcopy(rows);matrix_snapshot=matrix.copy(deep=True)
                summary=pd.DataFrame([dict(row,time_min=0.,time_q1=5.,time_median=10.,time_q3=15.,time_max=20.,
                    time_count=40,patient_count=row['TARGET_SUBJECT_COUNT'],time_kde_x='[]',time_kde_y='[]') for row in rows])
                payload={'_mode':mode,'_occurrence_mode':'all','data_patients':patients,'data_initial':initial,
                    'concept_summaries':summary,'ordinal_summaries':pd.DataFrame(),'clustering_k4_summary':matrix}
                clustering=dict(summary_matrix=matrix.to_dict('records'),optimal_cluster_count=4,
                    cluster_counts={f'C{i}':10 for i in range(1,5)})
                class App:
                    def __init__(self):self.callbacks={}
                    def callback(self,*args,**kwargs):
                        def register(function):self.callbacks[function.__name__]=function;return function
                        return register
                app=App()
                callbacks.register_composite_plot_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
                    loaded_parquet_data_store={},plot_figure_cache_store=OrderedDict(),max_plot_cache_size=5,
                    logger_obj=logging.getLogger(__name__))
                def draw(current,n,scope=None,store=None,trigger='plots-update-trigger-store'):
                    context=SimpleNamespace(triggered=[{'prop_id':trigger+'.data'}])
                    with patch.object(callbacks,'load_study_parquet_data',return_value=payload),patch.object(callbacks,'callback_context',context):
                        _,_,updated=app.callbacks['update_composite_plot'](1,'synthetic',rows if store is None else store,
                            clustering,'all',['clusters'],current,0,n,scope,['show'])
                    return updated
                def visible(current):return set(self.keys([row for row in current if row.get('_show')]))
                selected=draw(rows,2)
                self.assertEqual(visible(selected),set(self.keys(wanted[-3:-1])))
                increased=draw(selected,4)
                self.assertEqual(visible(increased),set(self.keys(wanted[-5:-1])))
                # Across C1/C3 all available vectors genuinely have SD0, so
                # stable input order chooses the first two eligible families.
                scoped=draw(increased,2,['C1','C3'])
                self.assertEqual(visible(scoped),set(self.keys(wanted[:2])))
                manually_edited=copy.deepcopy(scoped)
                for row in manually_edited:
                    if concept_row_key(row)==concept_row_key(wanted[0]):row['_show']=False
                manual_snapshot=copy.deepcopy(manually_edited)
                disabled=draw(manually_edited,0)
                expected={concept_row_key(row) for row in rows if row['_show']}
                expected.remove(concept_row_key(wanted[0]))
                self.assertEqual(visible(disabled),expected)
                self.assertNotIn(hidden,visible(disabled))
                self.assertEqual(manually_edited,manual_snapshot)
                # A freshly loaded/filter-applied dashboard replaces the old
                # ranked table. Its legitimate zero-SD concept remains eligible.
                fresh=[copy.deepcopy(rows[-1])]
                fresh_result=draw(disabled,1,store=fresh,trigger='dashboard-data-store')
                self.assertEqual(len(fresh_result),1)
                self.assertEqual(visible(fresh_result),set(self.keys(fresh)))
                self.assertEqual(rows,source_snapshot)
                assert_frame_equal(matrix,matrix_snapshot)


if __name__=='__main__':
    unittest.main()
