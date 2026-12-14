"""Unavailable mapping backends stay read-only; scoped previews remain inspectable."""

import copy
import json
import logging
from pathlib import Path
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

import pandas as pd
from dash import no_update

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst/python"))
import callbacks.mappings as mappings


class App:
    def __init__(self): self.callbacks = {}; self.outputs = {}
    def clientside_callback(self, *args, **kwargs): pass
    def callback(self, *args, **kwargs):
        def register(function):
            self.callbacks[function.__name__] = function
            self.outputs[function.__name__] = args[0]
            return function
        return register


class MappingGuardTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        study = self.root / "named"; study.mkdir()
        for name in ("self", "matched"):
            (study / "comparisons" / name).mkdir(parents=True)
        (study / "comparison_manifest.json").write_text(json.dumps(dict(schema_version=2,
            mode="patient", active_comparison="matched", occurrence_mode="all",
            comparisons=[dict(name=name, path=f"comparisons/{name}", revision=1) for name in ("self","matched")])))
        self.store = {}
        self.rows = {}
        for comparison in ("self","matched"):
            for mode in ("all","first","2"):
                selected = f"named/occurrences/{mode}/comparisons/{comparison}"
                records = [dict(CONCEPT_ID=str(cid), CONCEPT_NAME=f"Concept {cid}", HERITAGE="visit_detail",
                    ABSTRACTION_LEVEL=-1, OCCURRENCE=None if mode == "all" else 1 if mode == "first" else 2,
                    IS_ORDINAL=False, TARGET_SUBJECT_PREVALENCE=.5, _show=True, _map=True)
                    for cid in (1,2)]
                patients = pd.DataFrame([dict(row, PERSON_ID=f"p{i}", COHORT_DEFINITION_ID="target",
                    TIME_TO_EVENT=[1,2] if mode == "all" else [1] if mode == "first" else [2], PREVALENCE=1)
                    for row in records for i in range(3)])
                self.store[selected] = dict(_mode="patient", _comparison=comparison,
                    _comparison_root=study, _occurrence_mode=mode, data_patients=patients,
                    _canonical_patients=patients.copy(deep=True), data_features=pd.DataFrame(records),
                    data_initial=pd.DataFrame(dict(SUBJECT_ID=[f"p{i}" for i in range(6)],COHORT_DEFINITION_ID="target")),
                    complementaryMappingTable=pd.DataFrame(columns=["CONCEPT_ID","CONCEPT_NAME","NEW_CONCEPT_ID",
                        "NEW_CONCEPT_NAME","ABSTRACTION_LEVEL","HERITAGE","TYPE"]))
                self.rows[selected] = records
        # Flat legacy All and projected contexts are equally protected: their old
        # callback path retained primary-row tests and lost edits on mode switches.
        for mode in ("all", "first"):
            selected = f"legacy-{mode}"
            source = f"named/occurrences/{mode}/comparisons/matched"
            self.store[selected] = copy.deepcopy(self.store[source])
            self.store[selected]["_comparison"] = None
            self.rows[selected] = copy.deepcopy(self.rows[source])
            (self.root / selected).mkdir()
        self.app = App()
        mappings.register_mappings_callbacks(self.app, logger_obj=logging.getLogger(__name__),
            data_dir=self.root, cache_store=None, loaded_parquet_data_store=self.store)

    def assert_store_unchanged(self, before):
        self.assertEqual(set(self.store), set(before))
        for selected, payload in before.items():
            self.assertEqual(set(self.store[selected]), set(payload))
            for key, value in payload.items():
                if isinstance(value, pd.DataFrame): pd.testing.assert_frame_equal(self.store[selected][key], value)
                else: self.assertEqual(self.store[selected][key], value)

    def request(self, selected, action='merge', **fields):
        return dict(action=action,study=selected,session_id='guard-session',request_id='guard-request',
            rows=self.rows[selected],new_id='-777',new_name='Merged visits',heritage='visit_detail',**fields)

    def test_unavailable_canonical_backends_do_not_mutate_any_view(self):
        before=copy.deepcopy(self.store)
        files={str(p.relative_to(self.root)):p.read_bytes() for p in self.root.rglob('*') if p.is_file()}
        with patch.object(mappings,'_patient_mapping_capability',return_value=dict(available=False,
            reason='Mapping is read-only. Use applyConceptMapping() and saveCohortContrastStudy().')):
            for selected in self.rows:
                for action in ('merge','hierarchy','correlation','save'):
                    with self.subTest(selected=selected,action=action):
                        result=self.app.callbacks['execute_mapping_operation'](self.request(selected,action),
                            selected,'patient','guard-session',self.rows[selected])
                        self.assertEqual(result['status'],'error')
                        self.assertIn('applyConceptMapping',result['message'])
                        self.assertEqual(result['selected_study'],selected)
        self.assert_store_unchanged(before)
        self.assertEqual(files,{str(p.relative_to(self.root)):p.read_bytes() for p in self.root.rglob('*') if p.is_file()})

    def test_refresh_keeps_inspection_available_but_disables_unavailable_actions(self):
        selected='legacy-all'
        with patch.object(mappings,'_patient_mapping_capability',return_value=dict(available=False,reason='R backend unavailable')):
            result=self.app.callbacks['refresh_mappings_tab'](selected,self.rows[selected],'patient','guard-session')
        self.assertEqual(len(result[0]),2)
        self.assertEqual(result[4]['display'],'block')
        self.assertEqual(result[5]['display'],'block')
        self.assertIn('R backend unavailable',result[6])
        with patch.object(mappings,'_patient_mapping_capability',return_value=dict(available=False)):
            self.assertFalse(self.app.callbacks['refresh_mapping_capability'](selected,'patient','guard-session')['available'])
        outputs={(output.component_id,output.component_property) for output in self.app.outputs['refresh_mappings_tab']}
        self.assertFalse(any(prop == 'disabled' for _,prop in outputs))
        self.assertNotIn(('mapping-capability-store','data'),outputs)

    def test_unavailable_form_stays_closed_and_native_browse_is_disabled(self):
        selected='named/occurrences/all/comparisons/matched'
        with patch.object(mappings,'_patient_mapping_capability',return_value=dict(available=False,reason='Backend is read-only')):
            result=self.app.callbacks['execute_mapping_operation'](self.request(selected,'open'),selected,'patient','guard-session',self.rows[selected])
        self.assertEqual(result['form'][0]['display'],'none')
        self.assertIn('read-only',result['message'])
        with patch.object(mappings,'_browse_for_directory',side_effect=AssertionError('native dialog opened')):
            self.assertIs(self.app.callbacks['browse_save_study_path'](1,selected,''),no_update)

    def test_cold_cache_rejects_unavailable_save_without_loading_or_flattening(self):
        self.store.clear();selected='legacy-all';output=self.root/'cold-copy'
        with patch.object(mappings,'_patient_mapping_capability',return_value=dict(available=False,reason='Backend is read-only')),\
             patch.object(mappings,'get_or_load_parquet_data',side_effect=AssertionError('unneeded load')):
            result=self.app.callbacks['execute_mapping_operation'](self.request(selected,'save',output_path=str(output)),
                selected,'patient','guard-session',self.rows[selected])
        self.assertEqual(result['status'],'error');self.assertFalse(output.exists())

    def test_real_dash_registration_and_summary_mode_remain_guarded(self):
        from dash import Dash
        app=Dash(__name__,suppress_callback_exceptions=True,prevent_initial_callbacks='initial_duplicate')
        mappings.register_mappings_callbacks(app,logger_obj=logging.getLogger(__name__),data_dir=self.root,
            cache_store=None,loaded_parquet_data_store=self.store)
        self.assertEqual(len(app.callback_map),18)  # Live progress poll/cancel/render/recovery.
        result_callbacks=[value for value in app.callback_map.values()
            if getattr(value.get('output'),'component_id',None)=='mapping-operation-result-store']
        self.assertEqual(len(result_callbacks),1)
        self.assertEqual(result_callbacks[0]['callback'].__wrapped__.__name__,'execute_mapping_operation')
        result=self.app.callbacks['refresh_mappings_tab']('legacy-all',self.rows['legacy-all'],'summary','guard-session')
        self.assertEqual(result[0],[]);self.assertEqual(result[4]['display'],'none')
        self.assertIn('read-only',result[6])
        self.assertFalse(self.app.callbacks['refresh_mapping_capability']('legacy-all','summary','guard-session')['available'])


class MappingPreviewScopeTests(unittest.TestCase):
    def setUp(self):
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.rows = [dict(CONCEPT_ID=str(cid), CONCEPT_NAME=f"Concept {cid}", HERITAGE="condition_occurrence",
            ABSTRACTION_LEVEL=-1, TARGET_SUBJECT_PREVALENCE=prevalence, _show=True, IS_ORDINAL=False)
            for cid, prevalence in ((1,.5),(2,.75),(3,.25))]
        records = [dict(CONCEPT_ID=str(cid), PERSON_ID=person, HERITAGE="condition_occurrence",
            ABSTRACTION_LEVEL=-1, COHORT_DEFINITION_ID="target", PREVALENCE=1, TIME_TO_EVENT=[time], OCCURRENCE=2)
            for cid, people, time in ((1,("p1","p2"),20),(2,("p1","p2","p3"),25),(3,("p4",),60))
            for person in people]
        self.payload = dict(data_patients=pd.DataFrame(records), _occurrence_mode="2",
            concepts_concept_ancestor=pd.DataFrame(dict(ancestor_concept_id=[1],descendant_concept_id=[2],min_levels_of_separation=[1])))
        self.app = App()
        mappings.register_mappings_callbacks(self.app,logger_obj=logging.getLogger(__name__),
            data_dir=Path(self.temporary.name),cache_store=None,loaded_parquet_data_store={"legacy":self.payload})

    def preview(self, action):
        trigger = f'refresh-{action}-suggestions-btn'
        context = SimpleNamespace(triggered_id=trigger,triggered=[])
        args = ("legacy","patient",self.rows,1,1,[]) if action == "hierarchy" else ("legacy","patient",self.rows,1,.5,10,[])
        with patch.object(mappings,"callback_context",context):
            return self.app.callbacks[f'refresh_{action}_suggestions'](*args)

    def test_unambiguous_legacy_previews_keep_known_results_and_current_occurrence_times(self):
        # Canonical All records are deliberately different, and contain a hidden
        # second domain. The current N=2 target records above are authoritative.
        canonical = self.payload['data_patients'].copy(deep=True)
        canonical['TIME_TO_EVENT'] = canonical['CONCEPT_ID'].map({'1':[0,20],'2':[1,25],'3':[60]})
        hidden = canonical.iloc[0].copy();hidden['HERITAGE']='visit_detail'
        self.payload['_canonical_patients'] = pd.concat([canonical,hidden.to_frame().T],ignore_index=True)
        hierarchy,note = self.preview('hierarchy')
        self.assertEqual(len(hierarchy),1)
        self.assertEqual(hierarchy[0]['SOURCE_CONCEPT_IDS'],'1,2')
        correlation,note = self.preview('correlation')
        self.assertEqual(len(correlation),1)
        self.assertEqual(correlation[0]['SOURCE_CONCEPT_IDS'],'1,2')
        self.assertEqual(correlation[0]['AUX_VALUE'],5.0)
        self.assertAlmostEqual(correlation[0]['SCORE'],.5774,places=4)

    def test_hidden_dashboard_domain_and_level_families_block_both_previews(self):
        for field,value in (('HERITAGE','visit_detail'),('ABSTRACTION_LEVEL',1)):
            with self.subTest(field=field):
                hidden=dict(self.rows[0],_show=False);hidden[field]=value
                self.rows.append(hidden)
                try:
                    for action in ('hierarchy','correlation'):
                        result,note=self.preview(action)
                        self.assertEqual(result,[])
                        self.assertIn('abstraction',note)
                        self.assertIn('applyConceptMapping',note)
                finally:self.rows.pop()

    def test_hidden_target_patient_families_block_both_previews_without_mutation(self):
        before=copy.deepcopy(self.payload)
        for field,value in (('HERITAGE','visit_detail'),('ABSTRACTION_LEVEL',1)):
            with self.subTest(field=field):
                hidden=self.payload['data_patients'].iloc[0].copy();hidden[field]=value
                self.payload['data_patients']=pd.concat([before['data_patients'],hidden.to_frame().T],ignore_index=True)
                patient_before=self.payload['data_patients'].copy(deep=True)
                for action in ('hierarchy','correlation'):
                    result,note=self.preview(action)
                    self.assertEqual(result,[])
                    self.assertIn('HERITAGE',note)
                    self.assertIn('ABSTRACTION_LEVEL',note)
                pd.testing.assert_frame_equal(patient_before,self.payload['data_patients'])
                self.payload['data_patients']=before['data_patients'].copy(deep=True)

    def test_unrelated_hidden_ids_do_not_disable_selected_candidate_previews(self):
        self.rows.extend([dict(self.rows[0],CONCEPT_ID='99',HERITAGE=heritage,_show=False)
                          for heritage in ('condition_occurrence','visit_detail')])
        self.assertEqual(len(self.preview('hierarchy')[0]),1)
        self.assertEqual(len(self.preview('correlation')[0]),1)


class MappingInspectionTests(unittest.TestCase):
    def test_registered_loader_preserves_scoped_history_and_all_candidate_families(self):
        from callbacks.data_loading import register_data_loading_callbacks
        from data.occurrence_metrics import calculate_median_first_occurrence, calculate_ordinal_medians
        from utils.helpers import normalize_concept_id
        temporary=tempfile.TemporaryDirectory();self.addCleanup(temporary.cleanup)
        root=Path(temporary.name);study=root/'inspection';study.mkdir()
        keys=[(2001,'condition_occurrence',-1),(2001,'visit_occurrence',-1),
              (2003,'measurement',-1),(2003,'measurement',1),(-999001,'visit_detail',-1)]
        features=pd.DataFrame([dict(CONCEPT_ID=cid,HERITAGE=heritage,ABSTRACTION_LEVEL=level,
            CONCEPT_NAME=f'Concept {cid}',TARGET_SUBJECT_COUNT=1,CONTROL_SUBJECT_COUNT=1,
            TARGET_SUBJECT_PREVALENCE=.5,CONTROL_SUBJECT_PREVALENCE=.5,
            PREVALENCE_DIFFERENCE_RATIO=1.,OCCURRENCE=None)
            for cid,heritage,level in keys])
        patients=pd.DataFrame([dict(feature,PERSON_ID=cohort+'1',COHORT_DEFINITION_ID=cohort,
            PREVALENCE=2,TIME_TO_EVENT='[2,5]') for feature in features.to_dict('records')
            for cohort in ('target','control')])
        initial=pd.DataFrame([dict(SUBJECT_ID=cohort+str(number),COHORT_DEFINITION_ID=cohort,
            COHORT_START_DATE='2020-01-01') for cohort in ('target','control') for number in (1,2)])
        people=pd.DataFrame(dict(PERSON_ID=initial.SUBJECT_ID,YEAR_OF_BIRTH=1980,GENDER_CONCEPT_ID=8507))
        history=pd.DataFrame([dict(CONCEPT_ID=cid,CONCEPT_NAME=f'Source {cid}',NEW_CONCEPT_ID=-999001,
            NEW_CONCEPT_NAME='Merged visit detail',HERITAGE='visit_detail',ABSTRACTION_LEVEL=-1,TYPE='custom')
            for cid in (2001,2014)])
        for name,frame in dict(data_patients=patients,data_initial=initial,data_person=people,
            data_features=features,complementaryMappingTable=history).items():
            frame.to_parquet(study/(name+'.parquet'),index=False)
        summary=root/'inspection-summary';summary.mkdir()
        concepts=features.assign(patient_count=1,time_count=2,time_median=3.5,time_q1=2.,time_q3=5.,
            time_min=2.,time_max=5.,time_kde_x='[]',time_kde_y='[]')
        for name,frame in dict(data_features_summary=features,concept_summaries=concepts,
            complementaryMappingTable=history).items():
            frame.to_parquet(summary/(name+'.parquet'),index=False)
        app=App()
        register_data_loading_callbacks(app,data_dir=root,cache_store=None,loaded_parquet_data_store={},
            dashboard_show_state_store={},build_help_tab_content_fn=lambda:'Help',logger_obj=logging.getLogger(__name__),
            calculate_median_first_occurrence_fn=calculate_median_first_occurrence,
            calculate_ordinal_medians_fn=calculate_ordinal_medians,apply_filters_to_data_fn=lambda *args:None,
            filter_ordinal_concepts_for_filtered_mains_fn=lambda *args:None,
            show_ordinals_for_active_mains_fn=lambda *args:None,hide_ordinals_for_active_mains_fn=lambda *args:None)
        def grids(node):
            if isinstance(node,(tuple,list)):
                for child in node:yield from grids(child)
            elif hasattr(node,'to_plotly_json'):
                props=node.to_plotly_json()['props']
                if props.get('id') in ('mappings-history-table','mappings-candidate-table'):yield props
                yield from grids(props.get('children'))
        for name,mode in (('inspection','patient'),('inspection-summary','summary')):
            with self.subTest(mode=mode):
                result=app.callbacks['load_study_data'](name,[0,100],[0,100],None,[],'inspection-session')
                found={grid['id']:grid for grid in grids(result['table'])}
                self.assertEqual(set(found),{'mappings-history-table','mappings-candidate-table'})
                rendered=found['mappings-history-table']
                self.assertTrue({'CONCEPT_ID','HERITAGE','ABSTRACTION_LEVEL'}.issubset({c['field'] for c in rendered['columnDefs']}))
                self.assertEqual({normalize_concept_id(r['CONCEPT_ID']) for r in rendered['rowData']},{'2001','2014'})
                self.assertTrue(all(r['HERITAGE']=='visit_detail' and r['ABSTRACTION_LEVEL']==-1 for r in rendered['rowData']))
                candidates=found['mappings-candidate-table']
                fields={c['field']:c for c in candidates['columnDefs']}
                self.assertTrue({'CONCEPT_ID','HERITAGE','ABSTRACTION_LEVEL','OCCURRENCE'}.issubset(fields))
                self.assertEqual(fields['OCCURRENCE']['filter'],'agTextColumnFilter')
                self.assertIn('All',fields['OCCURRENCE']['filterValueGetter']['function'])
                main=[r for r in (candidates['rowData'] if mode=='patient' else result['dashboard']) if not r.get('IS_ORDINAL')]
                actual={(normalize_concept_id(r['CONCEPT_ID']),r['HERITAGE'],r['ABSTRACTION_LEVEL']) for r in main}
                self.assertEqual(actual,{(str(cid),heritage,level) for cid,heritage,level in keys})
                self.assertEqual(len(main),len(keys))
                dashboard_keys={(normalize_concept_id(r['CONCEPT_ID']),r['HERITAGE'],r['ABSTRACTION_LEVEL']) for r in result['dashboard'] if not r.get('IS_ORDINAL')}
                self.assertEqual(dashboard_keys,actual)
                self.assertTrue(all(r['OCCURRENCE'] is None or pd.isna(r['OCCURRENCE']) for r in main))


if __name__ == '__main__': unittest.main()
