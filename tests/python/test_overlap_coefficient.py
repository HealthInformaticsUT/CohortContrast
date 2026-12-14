"""Brief item1: overlap coefficient, permitted counts and stable click identity."""
from pathlib import Path
import copy
import logging
import os
import sys
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import numpy as np
import pandas as pd

sys.path.insert(0,os.environ.get('COHORTCONTRAST_PYTHON',str(Path(__file__).resolve().parents[2]/'inst/python')))
from plots.clustering_plots import create_overlap_plot, create_overlap_plot_from_summary, highlight_overlap_concept, overlap_click_selection
from precompute.summarize import compute_pairwise_overlap_vectorized
from precompute import summarize
from data.occurrences import project_occurrences
import callbacks.plot_tabs as tabs


class OverlapCoefficientTests(unittest.TestCase):
    def setUp(self):
        self.rows=[dict(CONCEPT_ID=str(cid),CONCEPT_NAME=name,HERITAGE='procedure_occurrence',ABSTRACTION_LEVEL=-1,
                       OCCURRENCE=None,IS_ORDINAL=False,_show=True) for cid,name in ((1,'A'),(2,'B'))]
        self.groups={'procedure_occurrence':self.rows}
        self.initial=pd.DataFrame(dict(SUBJECT_ID=[str(i) for i in range(100)],COHORT_DEFINITION_ID='target'))
        self.assignments=pd.DataFrame(dict(PERSON_ID=[str(i) for i in range(100)],cluster=['C1']*60+['C2']*40))
        self.clustering=dict(optimal_cluster_count=2,patient_assignments=self.assignments.rename(columns={'PERSON_ID':'patient_id'}).to_dict('records'))

    def matrix(self,a=range(10),b=range(50)):
        return pd.DataFrame({'1':[int(i in a) for i in range(100)],'2':[int(i in b) for i in range(100)]},index=[str(i) for i in range(100)])

    def patients(self,matrix):
        rows=[dict(PERSON_ID=person,CONCEPT_ID=cid,HERITAGE='procedure_occurrence',ABSTRACTION_LEVEL=-1,
            COHORT_DEFINITION_ID='target',PREVALENCE=2,TIME_TO_EVENT=[0.,2.])
            for cid in matrix for person in matrix.index[matrix[cid].gt(0)]]
        # An unplotted retained concept keeps the legacy Overall population100.
        rows += [dict(PERSON_ID=person,CONCEPT_ID='999',HERITAGE='observation',ABSTRACTION_LEVEL=-1,
            COHORT_DEFINITION_ID='target',PREVALENCE=2,TIME_TO_EVENT=[0.,2.]) for person in matrix.index]
        return pd.DataFrame(rows)

    def generate(self,matrix,minimum=5):
        return compute_pairwise_overlap_vectorized(matrix,list(matrix),self.assignments,minimum)

    def patient(self,matrix,group='overall',**options):
        return create_overlap_plot(self.clustering,self.patients(matrix),self.groups,{'1','2'},
            selected_group=group,**options)

    def summary(self,table,group='overall',minimum=5,**options):
        return create_overlap_plot_from_summary(self.clustering,table,self.groups,{'1','2'},selected_group=group,
            summary_metadata={'min_cell_count':minimum},**options)

    def test_nested_ten_in_fifty_is_one_with_actual_ten_over_ten_in_both_modes(self):
        matrix=self.matrix();table=self.generate(matrix)
        off=table.loc[table.concept_id_1.ne(table.concept_id_2)&table.group.eq('overall')].iloc[0]
        self.assertEqual(off.jaccard,.2)  # Existing consumers retain this field.
        self.assertEqual(off.overlap_coefficient,1.)
        self.assertEqual(off.co_occurrence_permitted,10)
        self.assertEqual(off.smaller_concept_count,10)
        for figure,pairs in (self.patient(matrix),self.summary(table)):
            self.assertEqual(pairs[0]['Overlap coefficient'],1.)
            self.assertEqual(pairs[0]['Co-occur'],10)
            self.assertEqual(pairs[0]['Smaller concept'],10)
            self.assertAlmostEqual(pairs[0]['Correlation'],1/3)
            self.assertEqual(figure.data[0].z[1][0],1.)
            self.assertIn('Overlap coefficient: 1.00',figure.data[0].text[1][0])
            self.assertIn('Co-occur (n): 10',figure.data[0].text[1][0])
            self.assertIn('Smaller concept (n): 10',figure.data[0].text[1][0])
            self.assertEqual(figure.layout.annotations[0].text,'10%')
            self.assertIn('Patients: 10',figure.data[0].text[0][0])

    def test_disjoint_known_zero_is_zero_but_zero_denominator_is_unavailable(self):
        for matrix,expected,denominator in ((self.matrix(b=range(10,60)),0.,10),(self.matrix(a=[]),None,0)):
            for figure,pairs in (self.patient(matrix),self.summary(self.generate(matrix))):
                self.assertEqual(pairs[0]['Co-occur'],0)
                self.assertEqual(pairs[0]['Smaller concept'],denominator)
                self.assertEqual(pairs[0]['Overlap coefficient'],expected)
                self.assertEqual(figure.layout.annotations[2].text,'0.00' if expected==0 else 'NA')

    def test_group_counts_do_not_leak_overall_support_into_an_empty_cluster(self):
        matrix=self.matrix();table=self.generate(matrix)
        for method,args in ((self.patient,(matrix,)),(self.summary,(table,))):
            _,overall=method(*args)
            _,first=method(*args,group='cluster_1' if method==self.patient else 'C1')
            _,second=method(*args,group='cluster_2' if method==self.patient else 'C2')
            self.assertEqual(overall[0]['Overlap coefficient'],1.)
            self.assertEqual(first[0]['Co-occur'],10)
            self.assertEqual(first[0]['Smaller concept'],10)
            self.assertEqual(second[0]['Co-occur'],0)
            self.assertIsNone(second[0]['Overlap coefficient'])

    def test_existing_phi_population_rule_is_not_expanded_by_this_metric_change(self):
        # Overall historically uses target IDs present in retained records;
        # unrepresented original cohort members are not added by this port.
        patients=self.patients(self.matrix())
        patients=patients.loc[patients.CONCEPT_ID.ne('999')]
        _,pairs=create_overlap_plot(self.clustering,patients,self.groups,{'1','2'})
        self.assertEqual(pairs[0]['Correlation'],0.)  # B is present in all50 represented people.
        self.assertEqual(pairs[0]['Overlap coefficient'],1.)
        _,cluster=create_overlap_plot(self.clustering,patients,self.groups,{'1','2'},selected_group='cluster_1')
        # Cluster population remains all60 assignment members, including ten
        # without either displayed concept.
        self.assertGreater(cluster[0]['Correlation'],0.)

    def test_named_numbered_precomputation_records_the_selected_occurrence_scope(self):
        patients=project_occurrences(self.patients(self.matrix()).query("CONCEPT_ID != '999'"),2)
        features=pd.DataFrame([dict(row,TARGET_SUBJECT_COUNT=count,CONTROL_SUBJECT_COUNT=0,
            TARGET_SUBJECT_PREVALENCE=count/100) for row,count in zip(self.rows,(10,50))])
        prepared=summarize.preprocess_data(patients,features,pd.DataFrame(),self.initial,preserve_target_population=True)
        prepared.occurrence_mode='2'
        # Fit only the deterministic assignments; feature and overlap builders
        # run unchanged against the real selected-occurrence patient records.
        with patch.object(summarize,'cluster_patient_features',lambda frame,**kwargs:
                          dict(cluster_labels=np.zeros(len(frame),dtype=int),best_silhouette_score=.5)):
            result=summarize.compute_clustering_for_k(prepared,features,self.initial,pd.DataFrame(),k=1,
                concept_limit=2,min_cell_count=5,generator_tables=False)
        overlap=result['pairwise_overlap']
        self.assertTrue(overlap.occurrence_1.eq(2).all())
        self.assertTrue(overlap.occurrence_2.eq(2).all())
        rows=[dict(row,OCCURRENCE=2) for row in self.rows]
        _,pairs=create_overlap_plot_from_summary({},overlap,{'procedure_occurrence':rows},{'1','2'},
            summary_metadata={'min_cell_count':5,'occurrence_mode':'2'})
        self.assertEqual((pairs[0]['Overlap coefficient'],pairs[0]['Co-occur'],pairs[0]['Smaller concept']),(1.,10,10))

    def test_suppressed_actual_support_never_uses_rounded_up_five(self):
        table=self.generate(self.matrix(a=range(3)),minimum=5)
        off=table.loc[table.concept_id_1.ne(table.concept_id_2)&table.group.eq('overall')].iloc[0]
        self.assertEqual(off.co_occurrence,5)  # Legacy rounded field retained.
        self.assertTrue(pd.isna(off.co_occurrence_permitted))
        self.assertTrue(pd.isna(off.smaller_concept_count))
        self.assertTrue(pd.isna(off.overlap_coefficient))
        figure,pairs=self.summary(table)
        self.assertIsNone(pairs[0]['Overlap coefficient'])
        self.assertIsNone(pairs[0]['Co-occur'])
        self.assertIsNone(pairs[0]['Smaller concept'])
        self.assertEqual(figure.layout.annotations[2].text,'NA')
        self.assertTrue(figure.data[0].hoverongaps)
        self.assertIn('Overlap coefficient: NA',figure.data[0].text[1][0])
        self.assertNotIn('Patients:',figure.data[0].text[0][0])

    def test_legacy_uses_permitted_counts_only_and_never_jaccard_inversion(self):
        added=['overlap_coefficient','co_occurrence_permitted','smaller_concept_count','patient_count_permitted']
        for minimum in (0,5):
            legacy=self.generate(self.matrix()).drop(columns=added)
            _,pairs=self.summary(legacy,minimum=minimum)
            self.assertEqual(pairs[0]['Overlap coefficient'],1.)
            self.assertEqual((pairs[0]['Co-occur'],pairs[0]['Smaller concept']),(10,10))
        legacy=self.generate(self.matrix(a=range(3))).drop(columns=added)
        _,pairs=self.summary(legacy,minimum=5)
        self.assertIsNone(pairs[0]['Overlap coefficient'])
        # Even with known10 and50 marginals plus union50, a missing shared
        # count must not be reconstructed from Jaccard or the other counts.
        legacy=self.generate(self.matrix()).drop(columns=added)
        legacy.loc[legacy.concept_id_1.ne(legacy.concept_id_2),'co_occurrence']=np.nan
        _,pairs=self.summary(legacy)
        self.assertIsNone(pairs[0]['Co-occur'])
        self.assertIsNone(pairs[0]['Overlap coefficient'])
        # Explicit new suppression is authoritative even when old fields exist.
        current=self.generate(self.matrix())
        current.loc[current.concept_id_1.ne(current.concept_id_2),'overlap_coefficient']=np.nan
        self.assertIsNone(self.summary(current)[1][0]['Overlap coefficient'])

    def test_patient_support_is_distinct_role_scoped_full_key_and_selected_occurrence(self):
        patients=self.patients(self.matrix())
        # Repeated records do not multiply distinct support; same IDs in control
        # and a second domain/level cannot change the target concept's counts.
        controls=patients.copy();controls.COHORT_DEFINITION_ID='control';controls.CONCEPT_ID='1'
        other=patients.copy();other.CONCEPT_ID='1';other.HERITAGE='visit_detail'
        higher=patients.copy();higher.CONCEPT_ID='1';higher.ABSTRACTION_LEVEL=1
        patients=pd.concat([patients,patients,controls,other,higher],ignore_index=True)
        patients.loc[patients.PERSON_ID.astype(int).ge(5)&patients.CONCEPT_ID.eq('1')&
            patients.HERITAGE.eq('procedure_occurrence')&patients.ABSTRACTION_LEVEL.eq(-1),'TIME_TO_EVENT']=pd.Series(
                [[0.]]*sum(patients.PERSON_ID.astype(int).ge(5)&patients.CONCEPT_ID.eq('1')&
                    patients.HERITAGE.eq('procedure_occurrence')&patients.ABSTRACTION_LEVEL.eq(-1)),
                index=patients.index[patients.PERSON_ID.astype(int).ge(5)&patients.CONCEPT_ID.eq('1')&
                    patients.HERITAGE.eq('procedure_occurrence')&patients.ABSTRACTION_LEVEL.eq(-1)],dtype=object)
        rows=[dict(row,OCCURRENCE=2) for row in self.rows]
        _,pairs=create_overlap_plot(self.clustering,patients,{'procedure_occurrence':rows},{'1','2'})
        self.assertEqual((pairs[0]['Co-occur'],pairs[0]['Smaller concept']),(5,5))
        self.assertEqual(pairs[0]['Overlap coefficient'],1.)

    def test_click_follows_row_identity_across_reorder_and_clears_when_removed(self):
        rows=[dict(row,CONCEPT_NAME='Same label') for row in self.rows]
        figure,_=create_overlap_plot(self.clustering,self.patients(self.matrix()),{'procedure_occurrence':rows},
                                    {'1','2'})
        identity=figure.layout.meta['overlap_concept_ids'][1]
        selected=overlap_click_selection({'points':[{'customdata':list(figure.data[0].customdata[1][0]),'pointNumber':[1,0]}]},
                                         figure.to_plotly_json(),'study')
        self.assertEqual(selected,{'study':'study','concept':identity})
        reversed_,_=create_overlap_plot(self.clustering,self.patients(self.matrix()),{'procedure_occurrence':list(reversed(rows))},
            {'1','2'},selected_concept=identity)
        self.assertEqual(reversed_.layout.meta['overlap_concept_ids'][0],identity)
        self.assertEqual(len(reversed_.layout.shapes),2)
        self.assertEqual((reversed_.layout.shapes[0].y0,reversed_.layout.shapes[0].y1),(identity,identity))
        self.assertEqual((reversed_.layout.shapes[1].x0,reversed_.layout.shapes[1].x1),(identity,identity))
        self.assertEqual((reversed_.layout.shapes[0].y0shift,reversed_.layout.shapes[0].y1shift),(-.5,.5))
        self.assertTrue(all(shape.editable is False and shape.fillcolor=='rgba(0,0,0,0)' for shape in reversed_.layout.shapes))
        removed,_=create_overlap_plot(self.clustering,self.patients(self.matrix()),{'procedure_occurrence':rows[:1]},
            {'1'},selected_concept=identity)
        self.assertFalse(removed.layout.shapes)
        self.assertIsNone(removed.layout.meta['overlap_selected_concept'])
        # A second click replaces the first and the column's identity is not used.
        second=overlap_click_selection({'points':[{'customdata':list(figure.data[0].customdata[0][1])}]},figure.to_plotly_json(),'study')
        self.assertNotEqual(second,selected)
        # Real Dash strips 2D customdata from heatmap clickData. Its categorical
        # y coordinate remains the SAME stable identity, never an index/label.
        self.assertEqual(overlap_click_selection({'points':[{'y':identity}]},figure.to_plotly_json(),'study'),selected)

    def test_registered_ui_table_and_selection_have_no_threshold_fills_or_stale_index(self):
        class App:
            def __init__(self):self.callbacks={}
            def callback(self,*args,**kwargs):
                def register(function):self.callbacks[function.__name__]=function;return function
                return register
        app=App();tabs.register_plot_tab_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
            loaded_parquet_data_store={},normalize_concept_id_fn=str)
        pairs=self.generate(self.matrix())
        payload={'_mode':'summary','_metadata':{'min_cell_count':5},'clustering_k2_pairwise_overlap':pairs}
        snapshot=copy.deepcopy(self.rows)
        with patch.object(tabs,'load_study_parquet_data',return_value=payload):
            component=app.callbacks['update_overlap_plot'](self.clustering,1,self.rows,'overall','combined',None,'study','summary')
        graph=component.children[0];table=component.children[-1]
        self.assertEqual(graph.id,'overlap-heatmap')
        self.assertEqual(table.style_data_conditional,[])
        names=[column['name'] for column in table.columns]
        self.assertIn('Overlap coefficient',names)
        self.assertIn('Smaller concept (n)',names)
        self.assertNotIn('Jaccard',names)
        figure=graph.figure.to_plotly_json()
        selection={'study':'study','concept':figure['layout']['meta']['overlap_concept_ids'][1]}
        filtered=highlight_overlap_concept(figure,selection['concept']).to_plotly_json()
        filtered['layout']['meta']['overlap_concept_ids']=filtered['layout']['meta']['overlap_concept_ids'][:1]
        with patch.object(tabs,'callback_context',SimpleNamespace(triggered=[{'prop_id':'overlap-heatmap.figure'}])):
            cleared=app.callbacks['select_overlap_concept'](None,filtered,'study',selection)
        self.assertIsNone(cleared)
        self.assertEqual(self.rows,snapshot)


if __name__=='__main__':unittest.main()
