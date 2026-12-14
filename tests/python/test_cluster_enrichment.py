"""Selected-cluster enrichment uses the matching comparison and exact row scope."""
from collections import OrderedDict
import copy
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
sys.path[:0]=[str(Path(__file__).resolve().parents[2]/'inst/python'),str(Path(__file__).resolve().parent)]
from callbacks.composite_stats_helpers import build_patient_cluster_prevalence_data,build_summary_cluster_overlay_data
from data.occurrences import concept_row_key,project_occurrences
from plots.prevalence import create_prevalence_plot
import callbacks.composite_plot as composite
import export_viewer_composite as exporter
from test_dashboard_selection import App
from test_top_n_sd import concept


def record(cid='7',heritage='visit_occurrence',level=-1,occurrence=None,control=.2):
    value=concept(cid,heritage,level,occurrence,derived=occurrence is not None)
    value.update(CONTROL_SUBJECT_PREVALENCE=control,TARGET_SUBJECT_PREVALENCE=.5,
                 PREVALENCE_DIFFERENCE_RATIO=100.,_study_key='study/comparisons/matched',
                 _row_id=str(concept_row_key(value)))
    return value


def groups(rows):
    result={}
    for value in rows:
        result.setdefault(value['HERITAGE'],[]).append(dict(value,concept_id=value['CONCEPT_ID'],
            concept_name=value['CONCEPT_NAME'],heritage=value['HERITAGE'],ordinal=value['OCCURRENCE'] or 0,
            is_ordinal=value['IS_ORDINAL'],original_concept_id=value['CONCEPT_ID']))
    return result


def diamonds(figure):
    return [(trace.x[0],trace.customdata[0][0]) for trace in figure.data
            if getattr(trace,'mode',None)=='markers' and trace.marker.symbol=='diamond'
            and (trace.hovertemplate or '').startswith('Selected cluster prevalence:')]


class ClusterEnrichmentTests(unittest.TestCase):
    def fixture(self):
        rows=[record(),record(heritage='visit_detail'),record(level=1),record(occurrence=2)]
        patients=[]
        for row,holders,times in [(rows[0],['1','2'],[1,2]),(rows[1],['3'],[9]),
                                  (rows[2],['4'],[8])]:
            patients.extend(dict(PERSON_ID=person,COHORT_DEFINITION_ID='target',CONCEPT_ID=row['CONCEPT_ID'],
                HERITAGE=row['HERITAGE'],ABSTRACTION_LEVEL=row['ABSTRACTION_LEVEL'],TIME_TO_EVENT=times,PREVALENCE=len(times)) for person in holders)
        patients.append(dict(patients[0],PERSON_ID='control-only',COHORT_DEFINITION_ID='control'))
        assignments=[dict(patient_id=i,cluster='C1' if i<=4 else 'C2') for i in range(1,9)]
        return rows,pd.DataFrame(patients),dict(patient_assignments=assignments)

    def test_patient_overlay_exact_ids_full_family_distinct_ranks_and_population(self):
        rows,patients,clusters=self.fixture();before=patients.copy(deep=True)
        values=build_patient_cluster_prevalence_data(clustering_results=clusters,data_patients=patients,
            dashboard_data=rows,active_concepts=rows,selected_cluster='C1')
        expected=[(.5,2.5),(.25,1.25),(.25,1.25),(.5,2.5)]
        for row,wanted in zip(rows,expected):
            entry=values[concept_row_key(row)]
            self.assertEqual((entry['prevalence'],entry['enrichment']),wanted)
        fig=create_prevalence_plot(rows,rows,[],groups(rows),values,True)
        self.assertEqual(diamonds(fig),[expected[i] for i in (0,2,3,1)])
        pd.testing.assert_frame_equal(patients,before)
        # Adjacent IDs larger than float precision remain separate patients.
        large=pd.DataFrame([dict(patients.iloc[0],PERSON_ID='9007199254740993')])
        ids=dict(patient_assignments=[dict(patient_id=9007199254740992,cluster='C1'),dict(patient_id=9007199254740993,cluster='C1')])
        entry=build_patient_cluster_prevalence_data(clustering_results=ids,data_patients=large,
            dashboard_data=rows[:1],active_concepts=rows[:1],selected_cluster='C1')[concept_row_key(rows[0])]
        self.assertEqual(entry['prevalence'],.5)

    def test_summary_overlay_does_not_cross_level_domain_rank_or_borrow_parent(self):
        rows=[record(),record(level=1,control=.4),record(heritage='visit_detail',control=.5),record(occurrence=2,control=.1),record(occurrence=3,control=None)]
        matrix=pd.DataFrame([dict(row,cluster='C1',prevalence=p) for row,p in zip(rows,[.6,.4,.1,0.,.2])])
        for order in (matrix,matrix.iloc[::-1]):
            values,_,_=build_summary_cluster_overlay_data(clustering_summary_matrix=order,selected_cluster='C1',
                concept_summaries=pd.DataFrame(rows[:3]),ordinal_summaries=pd.DataFrame(rows[3:]))
            for row,expected in zip(rows,[3.,1.,.2,0.,None]):
                entry=values[concept_row_key(row)]
                if expected is None:self.assertTrue(pd.isna(entry['enrichment']))
                else:self.assertAlmostEqual(entry['enrichment'],expected)
            plot=create_prevalence_plot(rows,rows,[],groups(rows),values,True)
            self.assertEqual([x for x,_ in diamonds(plot)],[.6,.4,0.,.2,.1])
            self.assertTrue(pd.isna(diamonds(plot)[3][1]))

    def test_known_zero_infinity_and_unknown_are_distinct_and_no_small_positive_rounds_to_zero(self):
        for numerator,control,expected in [(0.,.2,0.),(.3,0.,np.inf),(0.,0.,None),(.3,None,None),(.00001,.2,.00005)]:
            row=record(control=control)
            row['COMPARATOR_SUBJECT_PREVALENCE']=.9 # Explicit primary null/zero wins.
            matrix=pd.DataFrame([dict(row,cluster='C1',prevalence=numerator)])
            values,_,_=build_summary_cluster_overlay_data(clustering_summary_matrix=matrix,selected_cluster='C1',concept_summaries=pd.DataFrame([row]),ordinal_summaries=pd.DataFrame())
            item=values[concept_row_key(row)]
            if expected is None:self.assertTrue(pd.isna(item['enrichment']))
            else:self.assertEqual(item['enrichment'],expected)
            fig=create_prevalence_plot([row],[row],[],groups([row]),values,True)
            self.assertEqual(diamonds(fig)[0][0],numerator)
        tiny=record(control=.2);tiny['TARGET_SUBJECT_PREVALENCE']=.00001
        fig=create_prevalence_plot([tiny],[tiny],[],groups([tiny]))
        label=next(trace.text[1] for trace in fig.data if trace.mode=='text')
        self.assertNotEqual(label,'0×')

    def test_patient_numbered_views_are_not_ranked_again_and_empty_cluster_is_unknown(self):
        rows,patients,clusters=self.fixture();row=dict(rows[3],IS_ORDINAL=False)
        projected=project_occurrences(patients,2)
        values=build_patient_cluster_prevalence_data(clustering_results=clusters,data_patients=projected,
            dashboard_data=[row],active_concepts=[row],selected_cluster='C1')
        self.assertEqual(values[concept_row_key(row)]['prevalence'],.5)
        values=build_patient_cluster_prevalence_data(clustering_results=clusters,data_patients=projected,
            dashboard_data=[row],active_concepts=[row],selected_cluster='C99')
        self.assertTrue(pd.isna(values[concept_row_key(row)]['prevalence']))

    def test_legacy_missing_scope_is_only_resolved_when_unambiguous(self):
        a,b=record(),record(level=1)
        raw=pd.DataFrame([dict(CONCEPT_ID='7',cluster='C1',prevalence=.4)])
        values,_,_=build_summary_cluster_overlay_data(clustering_summary_matrix=raw,selected_cluster='C1',
            concept_summaries=pd.DataFrame([a,b]),ordinal_summaries=pd.DataFrame())
        plot=create_prevalence_plot([a,b],[a,b],[],groups([a,b]),values,True)
        self.assertFalse(diamonds(plot))
        values,_,_=build_summary_cluster_overlay_data(clustering_summary_matrix=raw,selected_cluster='C1',
            concept_summaries=pd.DataFrame([a]),ordinal_summaries=pd.DataFrame())
        plot=create_prevalence_plot([a],[a],[],groups([a]),values,True)
        self.assertEqual(diamonds(plot),[(.4,2.)])
        rows,patients,clusters=self.fixture()
        legacy=dict(rows[0]);legacy.pop('ABSTRACTION_LEVEL')
        values=build_patient_cluster_prevalence_data(clustering_results=clusters,data_patients=patients,
            dashboard_data=[legacy],active_concepts=[legacy],selected_cluster='C1')
        self.assertTrue(pd.isna(values[('7',None,'visit_occurrence',None)]['prevalence']))

    def test_actual_callback_cluster_filter_uses_matching_occurrence_full_denominator(self):
        rows,patients,clusters=self.fixture()
        for row in rows:row['_show']=True
        matrix=pd.DataFrame([dict(row,cluster=cluster,prevalence=p) for cluster in ['C1','C2']
            for row,p in zip(rows,[.5,.25,.25,.5] if cluster=='C1' else [0.,0.,0.,0.])])
        summaries=pd.DataFrame([dict(row,time_min=1.,time_max=2.,time_q1=1.,time_q3=2.,time_median=1.5,
            time_count=10,patient_count=10,time_kde_x='[]',time_kde_y='[]') for row in rows])
        clustering=dict(clusters,summary_matrix=matrix.to_dict('records'),optimal_cluster_count=2,cluster_counts={'C1':4,'C2':4})
        for mode in ('summary','patient'):
            app=App();composite.register_composite_plot_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
                loaded_parquet_data_store={},plot_figure_cache_store=OrderedDict(),max_plot_cache_size=10,logger_obj=logging.getLogger(__name__))
            payload=dict(_mode=mode,_occurrence_mode='all',data_patients=patients,
                data_initial=pd.DataFrame(dict(SUBJECT_ID=list(range(1,9)),COHORT_DEFINITION_ID='target')),
                concept_summaries=summaries.iloc[:3],ordinal_summaries=summaries.iloc[3:],clustering_k2_summary=matrix)
            ctx=SimpleNamespace(triggered=[{'prop_id':'plots-update-trigger-store.data'}])
            with patch.object(composite,'load_study_parquet_data',return_value=payload),patch.object(composite,'callback_context',ctx):
                fig,_,_=app.callbacks['update_composite_plot']({'action':'intersect','study':'study/comparisons/matched'},
                    'study/comparisons/matched',rows,clustering,'C1',[],rows,40,0,None,['show_ordinals'])
            self.assertEqual(fig.layout.meta['plotted_concept_rows'],2,mode)
            self.assertEqual(diamonds(fig),[(.5,2.5),(.5,2.5)],mode)

    def test_comparison_occurrence_cluster_and_order_switches_do_not_reuse_other_values(self):
        for data_mode in ('patient','summary'):
            app=App();composite.register_composite_plot_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
                loaded_parquet_data_store={},plot_figure_cache_store=OrderedDict(),max_plot_cache_size=30,logger_obj=logging.getLogger(__name__))
            _,raw,clusters=self.fixture();raw=raw.loc[(raw.HERITAGE=='visit_occurrence')&(raw.ABSTRACTION_LEVEL==-1)]
            previous_rows=None
            for comparison,mode,cluster in [(c,m,k) for c in ('matched','self','matched')
                    for m in ('all','first','2') for k in ('C1','C2')]:
                study=f'study/occurrences/{mode}/comparisons/{comparison}'
                number=None if mode=='all' else 1 if mode=='first' else 2
                control=.2 if comparison=='matched' else .4
                rows=[dict(record(occurrence=number,control=control),IS_ORDINAL=False,_study_key=study)]
                if mode=='all':rows.append(dict(record(occurrence=2,control=control),_study_key=study))
                rows=list(reversed(rows))
                summaries=pd.DataFrame([dict(row,time_min=1.,time_max=2.,time_q1=1.,time_q3=2.,time_median=1.5,
                    time_count=10,patient_count=10,time_kde_x='[]',time_kde_y='[]') for row in rows])
                if mode=='first':
                    summaries['timing_basis']='first'
                mains=summaries.loc[~summaries.IS_ORDINAL];ordinals=summaries.loc[summaries.IS_ORDINAL]
                matrix=pd.DataFrame([dict(row,cluster=k,prevalence=.5 if k=='C1' else 0.,total_cluster_patients=4)
                    for k in ('C2','C1') for row in rows])
                payload=dict(_mode=data_mode,_occurrence_mode=mode,concept_summaries=mains,
                    ordinal_summaries=ordinals,first_occurrence_summaries=mains,clustering_k2_summary=matrix,
                    _source_signature=comparison+mode,data_patients=project_occurrences(raw,mode),
                    data_initial=pd.DataFrame(dict(SUBJECT_ID=list(range(1,9)),COHORT_DEFINITION_ID='target')))
                clustering=dict(clusters,_study_key=study,summary_matrix=matrix.to_dict('records'),optimal_cluster_count=2,
                    cluster_counts={'C1':4,'C2':4})
                ctx=SimpleNamespace(triggered=[{'prop_id':'plots-update-trigger-store.data'}])
                with patch.object(composite,'load_study_parquet_data',return_value=payload),patch.object(composite,'callback_context',ctx):
                    callback=app.callbacks['update_composite_plot']
                    fig,_,_=callback({'action':'manual','study':study},study,rows,clustering,cluster,[],rows,90,1,None,[])
                    self.assertEqual(diamonds(fig),[(.5,.5/control) if cluster=='C1' else (0.,0.)]*len(rows),
                                     (data_mode,comparison,mode,cluster))
                    if previous_rows is not None and previous_rows[0]['_study_key']!=study:
                        stale,_,_=callback({'action':'manual','study':study},study,rows,clustering,cluster,[],previous_rows,0,0,None,[])
                        self.assertFalse(diamonds(stale))
                previous_rows=rows

    def test_public_patient_and_summary_html_and_png_use_the_same_cluster_ratio(self):
        with tempfile.TemporaryDirectory(prefix='cc-cluster-enrichment-export-') as folder:
            root=Path(folder)
            for mode in ('summary','patient'):
                study=root/mode;study.mkdir()
                base=record();base.update(TARGET_SUBJECT_PREVALENCE=.25,TARGET_SUBJECT_COUNT=2,CONTROL_SUBJECT_COUNT=2)
                if mode=='summary':
                    summary=pd.DataFrame([dict(base,time_min=1.,time_max=2.,time_q1=1.,time_q3=2.,time_median=1.5,
                        time_count=10,patient_count=10,time_kde_x='[]',time_kde_y='[]')])
                    summary.to_parquet(study/'concept_summaries.parquet',index=False)
                    pd.DataFrame([dict(base,cluster=k,prevalence=p,total_cluster_patients=4) for k,p in [('C1',.5),('C2',0.)]]).to_parquet(study/'clustering_k2_summary.parquet',index=False)
                    (study/'metadata.json').write_text('{}')
                    extra={}
                else:
                    ids=list(map(str,range(1,9)))+[f'c{i}' for i in range(1,11)]
                    initial=pd.DataFrame(dict(SUBJECT_ID=ids,COHORT_DEFINITION_ID=['target']*8+['control']*10,
                        COHORT_START_DATE=pd.Timestamp('2020-01-01')))
                    patients=pd.DataFrame([dict(CONCEPT_ID='7',CONCEPT_NAME=base['CONCEPT_NAME'],HERITAGE=base['HERITAGE'],
                        ABSTRACTION_LEVEL=-1,PERSON_ID=person,COHORT_DEFINITION_ID=role,PREVALENCE=2,TIME_TO_EVENT=[1.,2.])
                        for person,role in [('1','target'),('2','target'),('c1','control'),('c2','control')]])
                    people=pd.DataFrame(dict(PERSON_ID=ids,YEAR_OF_BIRTH=1960,GENDER_CONCEPT_ID=8507))
                    for name,frame in [('data_features',pd.DataFrame([base])),('data_patients',patients),('data_initial',initial),('data_person',people)]:
                        frame.to_parquet(study/f'{name}.parquet',index=False)
                    pd.DataFrame(dict(cluster_id=[1]*4+[2]*4,subject_id=range(1,9))).to_csv(study/'assignments.csv',index=False)
                    extra={'cluster_assignments_csv':str(study/'assignments.csv')}
                config=dict(study_path=str(study),selected_cluster='C1',show_cluster_breakdown=False,**extra)
                with patch.object(exporter.pio,'write_html',wraps=exporter.pio.write_html) as html:
                    exporter.export_viewer_composite(dict(config,output_path=str(study/'plot.html')))
                    self.assertEqual(diamonds(html.call_args.args[0]),[(.5,2.5)],mode)
                self.assertTrue((study/'plot.html').is_file())
                with patch.object(exporter.pio,'write_image') as png:
                    exporter.export_viewer_composite(dict(config,output_path=str(study/'plot.png')))
                    self.assertEqual(diamonds(png.call_args.args[0]),[(.5,2.5)],mode)


if __name__=='__main__':unittest.main()
