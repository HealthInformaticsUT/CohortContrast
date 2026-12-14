"""Mapping feedback is causal, immediate, and independent of dynamic tab lifetime."""
import json
from pathlib import Path
import shutil
import subprocess
import unittest
from unittest.mock import patch

from dash import no_update
import test_mapping_actions as fixtures
import callbacks.mappings as mappings
from layout.app_shell import build_app_layout


class MappingBusyFeedbackTests(unittest.TestCase):
    def node(self, body):
        executable = shutil.which('node')
        if not executable: self.skipTest('Node is needed for actual clientside mapping callbacks')
        program = "const assert=require('assert');global.window={dash_clientside:{no_update:'NU'}};\n" + body
        result = subprocess.run([executable, '-e', program], capture_output=True, text=True, check=True)
        return json.loads(result.stdout)

    def scripts(self):
        return ('const action=(' + mappings._mapping_action_js('merge', 'grid', ['new_id','new_name','heritage']) + ');\n'
                + 'const settle=(' + mappings._mapping_state_js() + ');\n'
                + 'const render=(' + mappings._mapping_feedback_js() + ');\n')

    def test_action_claims_before_reading_edits_and_rejects_rapid_repeat(self):
        body = self.scripts() + """
let nested, edits=0;const rows=[{CONCEPT_ID:'9007199254740993',_map:false}];
window.dash_ag_grid={getApi:()=>{nested=action(2,'study','session','patient',null,'2','Merged','condition');return{
 stopEditing:()=>{edits++;rows[0]._map=true},forEachNode:fn=>rows.forEach(data=>fn({data}))}}};
const first=action(1,'study','session','patient',null,'2','Merged','condition');
assert(!first.then);assert.deepStrictEqual(nested,['NU','NU']);assert.equal(edits,1);
assert.equal(first[0].rows[0]._map,true);assert.equal(first[1].pending,true);
assert.equal(first[0].request_id,first[1].request_id);assert.equal(first[0].rows[0].CONCEPT_ID,'9007199254740993');
console.log(JSON.stringify(first));
"""
        request, state = self.node(body)
        self.assertEqual(request['session_id'], state['session_id'])
        self.assertEqual(state['action'], 'merge')

    def test_completion_clears_only_matching_request_and_session_not_open_info(self):
        body = self.scripts() + """
window.dash_ag_grid={getApi:()=>({forEachNode:()=>{}})};
const first=action(1,'study','session','patient',null,'2','Merged','condition'),state=first[1];
for(const result of [{request_id:'older',session_id:'session'},
 {request_id:state.request_id,session_id:'other'},
 {request_id:state.request_id,session_id:'session',action:'open'}])
 assert.equal(settle(result,'session',state),'NU');
const done=settle({request_id:state.request_id,session_id:'session',status:'error',action:'merge'},'session',state);
assert.equal(done.pending,false);
const second=action(2,'study','session','patient',done,'2','Merged','condition');assert.equal(second[1].pending,true);
assert.equal(settle({request_id:state.request_id,session_id:'session',status:'success',action:'merge'},'session',second[1]),'NU');
assert.equal(settle({},'new-session',second[1]),'NU');
console.log(JSON.stringify(done));
"""
        self.assertFalse(self.node(body)['pending'])

    def test_busy_render_survives_tab_remount_and_study_switch_until_completion(self):
        body = self.scripts() + """
const state={pending:true,request_id:'one',session_id:'session',study:'original',action:'save'};
const capability={study:'new-study',session_id:'session',mode:'patient',available:true,can_save:true};
const oldResult={status:'success',session_id:'session',selected_study:'new-study',message:'Old success'};
const first=render(state,capability,oldResult,'new-study','session','patient','mappings');
const remount=render(state,capability,oldResult,'new-study','session','patient','mappings');
assert.deepStrictEqual(first,remount);assert(first.slice(0,11).every(Boolean));
assert(first[11].includes('Saving'));assert(!JSON.stringify(first).includes('Old success'));
console.log(JSON.stringify(first));
"""
        self.assertIn('Saving', self.node(body)[13])

    def test_idle_restores_current_capability_and_keeps_summary_and_disabled_save_read_only(self):
        body = self.scripts() + """
const capability={study:'study',session_id:'session',mode:'patient',available:true,can_save:false};
const error={status:'error',action:'merge',session_id:'session',selected_study:'study',message:'R rejected mapping'};
const value=render({pending:false},capability,error,'study','session','patient','mappings');
assert(value.slice(0,4).every(x=>x===false));assert.equal(value[4],true);assert.equal(value[5],true);
assert.equal(value[11],'R rejected mapping');assert.equal(value[12].color,'#a52828');
const summary=render(null,capability,error,'study','session','summary','mappings');assert(summary.slice(0,6).every(Boolean));
const stale=render(null,{...capability,study:'old'},null,'study','session','patient','mappings');assert(stale.slice(0,6).every(Boolean));
const switched=render(null,{...capability,study:'other'},error,'other','session','patient','mappings');assert.equal(switched[11],'');
console.log(JSON.stringify(value));
"""
        self.assertTrue(self.node(body)[4])

    def test_server_result_preserves_client_request_identity_and_caught_errors_unlock(self):
        helper = fixtures.MappingActionTests('test_invalid_manual_batches_are_rejected_before_the_registry')
        helper.setUp(); self.addCleanup(helper.doCleanups)
        request = helper.request()
        result = helper.execute(request)
        self.assertEqual(result['request_id'], request['request_id'])
        self.assertEqual(result['backend_request_id'], 'registry-request')
        body = self.scripts() + "window.dash_ag_grid={getApi:()=>{throw Error('Grid unmounted')}};console.log(JSON.stringify(action(1," + json.dumps(helper.study) + ',' + json.dumps(helper.session) + ",'patient',null,'2','Merged','condition_occurrence')));"
        failed_request, failed_state = self.node(body)
        self.assertIn('Grid unmounted', failed_request['error'])
        rejected = helper.execute(failed_request)
        self.assertEqual(rejected['request_id'], failed_request['request_id'])
        self.assertEqual(rejected['status'], 'error')
        body = self.scripts() + 'const value=settle(' + json.dumps(rejected) + ",'mapping-session'," + json.dumps(failed_state) + ");console.log(JSON.stringify(value));"
        self.assertFalse(self.node(body)['pending'])

    def test_old_open_result_cannot_replace_newer_completed_operation_message(self):
        body = self.scripts() + """
const state={pending:false,request_id:'new',session_id:'session'};
const capability={study:'study',session_id:'session',mode:'patient',available:true};
const old={request_id:'old',session_id:'session',selected_study:'study',action:'open',status:'info',message:'Old form'};
assert.equal(render(state,capability,old,'study','session','patient','mappings')[11],'');
const current={...old,request_id:'new',action:'merge',status:'success',message:'Current success'};
assert.equal(render(state,capability,current,'study','session','patient','mappings')[11],'Current success');
window.dash_ag_grid={getApi:()=>({forEachNode:()=>{}})};
const open=(""" + mappings._mapping_action_js('open','grid') + """);
const event=open(1,'study','session','patient',state);
assert.equal(event[1].pending,false);
assert.equal(render(event[1],capability,{...old,request_id:event[0].request_id},'study','session','patient','mappings')[11],'Old form');
console.log(JSON.stringify(event[1]));
"""
        self.assertFalse(self.node(body)['pending'])

    def test_busy_state_stores_are_outer_memory_and_disabled_status_has_one_owner(self):
        helper = fixtures.MappingActionTests('test_invalid_manual_batches_are_rejected_before_the_registry')
        helper.setUp(); self.addCleanup(helper.doCleanups)
        top = {getattr(child,'id',None):child for child in build_app_layout(None).children}
        for name in ('mapping-operation-state-store','mapping-capability-store'):
            self.assertIn(name,top)
            self.assertEqual(top[name].to_plotly_json()['props'].get('storage_type','memory'),'memory')
        disabled = set(); status = set()
        for name,(args,kwargs) in helper.app.registrations.items():
            outputs=args[0] if isinstance(args[0],list) else [args[0]]
            outer={'mapping-operation-result-store','mapping-capability-store'}
            self.assertFalse(any(o.component_id in outer for o in outputs) and any(o.component_id not in outer for o in outputs),name)
            for output in outputs:
                self.assertNotEqual(output.component_property,'disabled',name)
                self.assertNotIn(output.component_id,{'mappings-action-status','mappings-save-state-status','hierarchy-suggestion-status','correlation-suggestion-status'},name)
        renderers=[args for args,_ in helper.app.clients if 'Merging concepts' in args[0]]
        self.assertEqual(len(renderers),1)
        outputs=renderers[0][1]
        self.assertEqual(sum(output.component_property=='disabled' for output in outputs),11)
        self.assertEqual(len(outputs),17)
        inner_outputs=helper.app.registrations['refresh_mappings_tab'][0][0]
        self.assertNotIn('mapping-capability-store',{output.component_id for output in inner_outputs})
        outer_output=helper.app.registrations['refresh_mapping_capability'][0][0]
        self.assertEqual(outer_output.component_id,'mapping-capability-store')

    def test_form_renderer_rejects_late_open_and_restores_current_info_on_remount(self):
        script='const form=(' + mappings._mapping_form_js() + ');\n'
        result=self.node(script + """
const value={action:'open',selected_study:'study',session_id:'session',request_id:'open-one',form:[{display:'block'},'2','Merged','condition']};
assert.deepStrictEqual(form(value,'study','session',{session_id:'session',request_id:'newer'}),Array(4).fill('NU'));
assert.deepStrictEqual(form(value,'other','session',null),Array(4).fill('NU'));
assert.deepStrictEqual(form(value,'study','other',null),Array(4).fill('NU'));
assert.deepStrictEqual(form(value,'study','session',{session_id:'session',request_id:'open-one'}),value.form);
console.log(JSON.stringify(value.form));
""")
        self.assertEqual(result[0]['display'],'block')


if __name__ == '__main__': unittest.main()
