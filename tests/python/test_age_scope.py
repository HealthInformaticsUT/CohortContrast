"""Age points, intervals and downloads retain full clinical row identities."""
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
sys.path[:0]=[str(Path(__file__).resolve().parents[2]/'inst/python'),str(Path(__file__).resolve().parent)]
from plots.age import calculate_age_stats,create_age_plot
from callbacks.composite_stats_helpers import build_patient_cluster_age_stats,build_summary_age_stats,build_summary_cluster_overlay_data
from data.occurrences import concept_row_key
from test_cluster_enrichment import record,groups
from test_dashboard_selection import App
import callbacks.composite_plot as composite
import export_viewer_composite as exporter


def means(figure,prefix):
    return [float(trace.x[0]) for trace in figure.data if (getattr(trace,'hovertemplate','') or '').startswith(prefix)]


class AgeScopeTests(unittest.TestCase):
    def fixture(self):
        rows=[record(),record(level=1),record(heritage='visit_detail'),record(occurrence=2)]
        patients=[]
        for row,people in [(rows[0],[1,2]),(rows[1],[3,4]),(rows[2],[5,6])]:
            for person in people:
                times=[1.,2.] if person in (2,3) else [1.]
                patients.append(dict(PERSON_ID=str(person),COHORT_DEFINITION_ID='target',CONCEPT_ID='7',
                    ABSTRACTION_LEVEL=row['ABSTRACTION_LEVEL'],HERITAGE=row['HERITAGE'],TIME_TO_EVENT=times,PREVALENCE=len(times)))
        initial=pd.DataFrame([dict(SUBJECT_ID=person,COHORT_DEFINITION_ID=role,COHORT_START_DATE=pd.Timestamp(f'{year}-01-01'))
            for role,year in [('target',2020),('control',2030)] for person in range(1,7)])
        people=pd.DataFrame(dict(PERSON_ID=list(range(1,7)),YEAR_OF_BIRTH=[2000,1990,1960,1940,1980,1970],GENDER_CONCEPT_ID=8507))
        return rows,pd.DataFrame(patients),initial,people

    def test_patient_global_and_cluster_points_use_own_level_domain_rank_and_target_dates(self):
        rows,patients,initial,people=self.fixture();order=groups(rows)
        global_stats=calculate_age_stats(rows,patients,initial,people,order)
        cluster=build_patient_cluster_age_stats(heritage_groups_order=order,data_patients=patients,
            data_initial=initial,data_person=people,cluster_patient_ids={2,'3'})
        figure=create_age_plot(order,global_stats,50,cluster,True)
        self.assertEqual(means(figure,'All - Age:'),[25.,70.,30.,45.])
        self.assertEqual(means(figure,'Cluster - Age:'),[30.,60.,30.])
        for row,mean in zip(rows,[25.,70.,45.,30.]):
            self.assertEqual(global_stats[concept_row_key(row)]['mean_age'],mean)
        # Global intervals keep their existing age bounds; cluster intervals keep their existing method.
        self.assertEqual(global_stats[concept_row_key(rows[1])]['ci_high'],120.)
        self.assertEqual(cluster[concept_row_key(rows[1])]['ci_low'],60.)
        pd.testing.assert_frame_equal(initial,self.fixture()[2])
        large=lambda value:9007199254740991+int(value)
        large_patients=patients.assign(PERSON_ID=patients.PERSON_ID.map(lambda value:str(large(value))))
        large_initial=initial.assign(SUBJECT_ID=initial.SUBJECT_ID.map(large))
        large_people=people.assign(PERSON_ID=people.PERSON_ID.map(large))
        large_stats=calculate_age_stats(rows,large_patients,large_initial,large_people,order)
        self.assertEqual(means(create_age_plot(order,large_stats),'All - Age:'),[25.,70.,30.,45.])

    def summary(self,rows):
        return pd.DataFrame([dict(row,age_mean=mean,age_std=std,n_ages=n,time_min=1.,time_max=2.,
            time_q1=1.,time_q3=2.,time_median=1.5,time_count=10,patient_count=10,time_kde_x='[]',time_kde_y='[]')
            for row,mean,std,n in zip(rows,[25.,70.,45.,30.],[10.,20.,5.,0.],[10,10,10,5])])

    def test_summary_global_and_cluster_points_do_not_overwrite_scopes_or_withheld_values(self):
        rows,*_=self.fixture();summary=self.summary(rows)
        matrix=summary.assign(cluster='C1',prevalence=.5,age_mean=[31.,75.,48.,32.])
        for reverse in (False,True):
            source=summary.iloc[::-1] if reverse else summary
            cluster_source=matrix.iloc[::-1] if reverse else matrix
            stats=build_summary_age_stats(rows,source.loc[~source.IS_ORDINAL],source.loc[source.IS_ORDINAL])
            _,cluster,_=build_summary_cluster_overlay_data(clustering_summary_matrix=cluster_source,selected_cluster='C1',
                concept_summaries=source.loc[~source.IS_ORDINAL],ordinal_summaries=source.loc[source.IS_ORDINAL])
            figure=create_age_plot(groups(rows),stats,50,cluster,True)
            self.assertEqual(means(figure,'All - Age:'),[25.,70.,30.,45.])
            self.assertEqual(means(figure,'Cluster - Age:'),[31.,75.,32.,48.])
        withheld=summary.copy();withheld.loc[withheld.ABSTRACTION_LEVEL==1,'age_mean']=np.nan
        values=build_summary_age_stats(rows,withheld.loc[~withheld.IS_ORDINAL],withheld.loc[withheld.IS_ORDINAL])
        self.assertNotIn(70.,means(create_age_plot(groups(rows),values),'All - Age:'))

    def test_legacy_age_alias_is_only_used_for_one_displayed_family(self):
        rows,*_=self.fixture();legacy={(rows[0]['HERITAGE'],'7',0):dict(mean_age=42.,ci_low=40.,ci_high=44.)}
        self.assertEqual(means(create_age_plot(groups(rows[:1]),legacy),'All - Age:'),[42.])
        self.assertEqual(means(create_age_plot(groups(rows[:2]),legacy),'All - Age:'),[])
        unknown=build_summary_age_stats(rows[:2],pd.DataFrame([dict(rows[0],ABSTRACTION_LEVEL=None,
            age_mean=42.,age_std=0.,n_ages=10)]),pd.DataFrame())
        self.assertEqual(means(create_age_plot(groups(rows[:2]),unknown),'All - Age:'),[])

    def test_registered_composite_and_tsv_match_full_key_ages_in_both_modes(self):
        rows,patients,initial,people=self.fixture();summary=self.summary(rows)
        matrix=summary.assign(cluster='C1',prevalence=.5,total_cluster_patients=6)
        for mode in ('summary','patient'):
            app=App();composite.register_composite_plot_callbacks(app,data_dir=Path('/tmp'),cache_store=None,
                loaded_parquet_data_store={},plot_figure_cache_store=OrderedDict(),max_plot_cache_size=10,logger_obj=logging.getLogger(__name__))
            payload=dict(_mode=mode,_occurrence_mode='all',data_patients=patients,data_initial=initial,data_person=people,
                concept_summaries=summary.loc[~summary.IS_ORDINAL],ordinal_summaries=summary.loc[summary.IS_ORDINAL],clustering_k2_summary=matrix)
            cluster=dict(summary_matrix=matrix.to_dict('records'),optimal_cluster_count=2,cluster_counts={'C1':6},
                patient_assignments=[dict(patient_id=i,cluster='C1') for i in [2,3]])
            context=SimpleNamespace(triggered=[{'prop_id':'plots-update-trigger-store.data'}])
            with patch.object(composite,'load_study_parquet_data',return_value=payload),patch.object(composite,'callback_context',context):
                figure,_,_=app.callbacks['update_composite_plot']({'action':'manual','study':'study/comparisons/matched'},
                    'study/comparisons/matched',rows,cluster,'C1',['age'],rows,0,0,None,['show_ordinals'])
                tsv=app.callbacks['export_active_concepts_tsv'](1,rows,rows,'study/comparisons/matched',cluster,mode)
            self.assertEqual(means(figure,'All - Age:'),[25.,30.,70.,45.],mode)
            exported=pd.read_csv(io.StringIO(tsv['content']),sep='\t')
            self.assertEqual(exported['Mean Age (Years)'].tolist(),[25.,70.,45.,30.],mode)
            self.assertIn('Level',exported.columns,mode)
            self.assertEqual(exported['Level'].tolist(),[row['ABSTRACTION_LEVEL'] for row in rows],mode)
            self.assertFalse(exported.duplicated(['Concept ID','Domain','Level','OCCURRENCE']).any(),mode)
            same_family=exported.loc[exported['Domain'].eq(rows[0]['HERITAGE']) & exported.OCCURRENCE.isna()]
            self.assertEqual(set(zip(same_family['Level'],same_family['Mean Age (Years)'])),{(-1,25.),(1,70.)},mode)

    def test_public_summary_html_and_png_receive_distinct_age_points(self):
        rows,*_=self.fixture();summary=self.summary(rows)
        with tempfile.TemporaryDirectory(prefix='cc-age-scope-') as folder:
            root=Path(folder)
            summary.loc[~summary.IS_ORDINAL].to_parquet(root/'concept_summaries.parquet',index=False)
            summary.loc[summary.IS_ORDINAL].to_parquet(root/'ordinal_summaries.parquet',index=False)
            summary.assign(cluster='C1',prevalence=.5,total_cluster_patients=10,age_mean=[31.,75.,48.,32.]).to_parquet(root/'clustering_k2_summary.parquet',index=False)
            (root/'metadata.json').write_text('{}')
            config=dict(study_path=str(root),show_age=True,include_ordinals=True,selected_cluster='C1',show_cluster_breakdown=False)
            with patch.object(exporter.pio,'write_html',wraps=exporter.pio.write_html) as html:
                exporter.export_viewer_composite(dict(config,output_path=str(root/'plot.html')))
            with patch.object(exporter.pio,'write_image') as png:
                exporter.export_viewer_composite(dict(config,output_path=str(root/'plot.png')))
            for figure in (html.call_args.args[0],png.call_args.args[0]):
                self.assertEqual(means(figure,'All - Age:'),[25.,30.,70.,45.])
                self.assertEqual(means(figure,'Cluster - Age:'),[31.,32.,75.,48.])


if __name__=='__main__':unittest.main()
