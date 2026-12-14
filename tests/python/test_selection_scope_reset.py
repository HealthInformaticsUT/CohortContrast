"""A manual action applies only until the effective study context changes."""
from collections import OrderedDict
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
from dash import no_update
sys.path[:0]=[str(Path(__file__).resolve().parents[2]/'inst/python'),str(Path(__file__).resolve().parent)]
from callbacks.study import register_study_callbacks
from data.occurrences import occurrence_number,project_occurrences,row_identity
import callbacks.composite_plot as composite
from test_comparison_views import write_bundle
from test_dashboard_selection import App
from test_top_n_sd import concept,cluster_rows


class SelectionScopeResetTests(unittest.TestCase):
    def test_return_to_all_and_comparison_switch_reapply_top_n_but_same_scope_keeps_manual(self):
        with tempfile.TemporaryDirectory(prefix='cc-selection-scope-') as folder:
            root=Path(folder);write_bundle(root/'study','patient')
            for data_mode in ('patient','summary'):
                app=App();register_study_callbacks(app,pd.DataFrame(),None,data_dir=root)
                composite.register_composite_plot_callbacks(app,data_dir=root,cache_store=None,loaded_parquet_data_store={},
                    plot_figure_cache_store=OrderedDict(),max_plot_cache_size=10,logger_obj=logging.getLogger(__name__))
                select=app.callbacks['select_comparison'];draw=app.callbacks['update_composite_plot']
                first=select('study','self','all',{},None);current=first[5];preferences=first[6]
                manual={'action':'manual','study':current,'revision':1};trigger=manual

                def render(study,mode):
                    number=occurrence_number(mode)
                    rows=[dict(concept(str(i+100),occurrence=number),_study_key=study) for i in range(12)]
                    if mode=='all':
                        rows += [dict(row,OCCURRENCE=2,ORDINAL=2,IS_ORDINAL=True) for row in rows.copy()]
                    for row in rows:row['_row_id']=row_identity(row,study)
                    raw=pd.DataFrame([dict(CONCEPT_ID=str(cid+100),HERITAGE='procedure_occurrence',ABSTRACTION_LEVEL=-1,
                        PERSON_ID=str(person),COHORT_DEFINITION_ID='target',PREVALENCE=10,TIME_TO_EVENT=list(range(1,11)))
                        for cid in range(12) for person in range(8)])
                    patients=project_occurrences(raw,mode)
                    summaries=pd.DataFrame([dict(row,time_min=1.,time_max=10.,time_q1=3.,time_q3=8.,time_median=5.5,
                        time_count=80,patient_count=8,time_kde_x='[]',time_kde_y='[]',timing_basis='first' if mode=='first' else 'all') for row in rows])
                    mains=summaries.loc[~summaries.IS_ORDINAL];ordinals=summaries.loc[summaries.IS_ORDINAL]
                    matrix=pd.DataFrame(sum([cluster_rows(row,[.1,(index%12+1)/12]) for index,row in enumerate(rows)],[]))
                    payload=dict(_mode=data_mode,_occurrence_mode=mode,concept_summaries=mains,ordinal_summaries=ordinals,
                        first_occurrence_summaries=mains,data_patients=patients,
                        data_initial=pd.DataFrame(dict(SUBJECT_ID=list(map(str,range(8))),COHORT_DEFINITION_ID='target')),
                        clustering_k2_summary=matrix,_source_signature=study)
                    clustering=dict(_study_key=study,optimal_cluster_count=2,summary_matrix=matrix.to_dict('records'),
                        cluster_counts={'C1':4,'C2':4})
                    ctx=SimpleNamespace(triggered=[{'prop_id':'dashboard-data-store.data'}])
                    with patch.object(composite,'load_study_parquet_data',return_value=payload),patch.object(composite,'callback_context',ctx):
                        figure,_,_=draw(trigger,study,rows,clustering,'all',[],rows,0,8,None,['show_ordinals'])
                    return figure.layout.meta['plotted_concept_rows']

                self.assertEqual(render(current,'all'),24,data_mode)
                same=select('study','self','all',preferences,current)
                if len(same)>15 and same[15] is not no_update:trigger=same[15]
                self.assertEqual(render(current,'all'),24,data_mode)
                for comparison,mode in [('self','first'),('self','2'),('self','10'),('self','all'),('matched','all'),('self','all')]:
                    result=select('study',comparison,mode,preferences,current)
                    current=result[5];preferences=result[6]
                    if len(result)>15 and result[15] is not no_update:trigger=result[15]
                    self.assertEqual(render(current,mode),8,(data_mode,comparison,mode))

    def test_selector_contract_clears_action_for_reset_blank_error_and_keeps_old_indices(self):
        with tempfile.TemporaryDirectory(prefix='cc-selection-contract-') as folder:
            root=Path(folder);write_bundle(root/'study','patient')
            app=App();register_study_callbacks(app,pd.DataFrame(),None,data_dir=root)
            select=app.callbacks['select_comparison']
            first=select('study','self',{},None) # Retain the older callback invocation.
            self.assertEqual(len(first),16)
            self.assertEqual(first[13][0]['value'],'all')
            self.assertEqual(first[14],'all')
            self.assertIsNone(first[15])
            same=select('study','self','all',first[6],first[5])
            self.assertIs(same[15],no_update)
            for result in [select(None,None,'all',{},first[5]),select('../bad',None,'all',{},first[5])]:
                self.assertEqual(len(result),16)
                self.assertIsNone(result[15])


if __name__=='__main__':unittest.main()
