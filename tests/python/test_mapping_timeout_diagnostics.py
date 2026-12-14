"""Timeout diagnostics stay aggregate; failed transactions retain prior drafts."""
import inspect
import json
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path[:0] = [str(Path(__file__).resolve().parents[2] / "inst/python"), str(Path(__file__).parent)]
from data import r_mapping
from callbacks.mappings import _mapping_feedback_js, _mapping_state_js
import test_study_drafts as draft_fixtures

hashes = draft_fixtures.hashes


def event(stage, elapsed):
    return r_mapping._STAGE_PREFIX + json.dumps(dict(stage=stage, elapsed_seconds=elapsed)) + "\n"


class MappingTimeoutDiagnosticsTests(unittest.TestCase):
    def test_checkpoint_parser_rejects_malformed_private_and_nonfinite_events(self):
        invalid = ["not-json", '{"stage":"save_study"', "null", "[]",
                   json.dumps(dict(stage="save_study", elapsed_seconds=2, patient_id="private")),
                   json.dumps(dict(stage="private-patient", elapsed_seconds=2))]
        invalid += [json.dumps(dict(stage="save_study", elapsed_seconds=value))
                    for value in (True, None, "2", -1, float("nan"), float("inf"), 10**400)]
        stderr = event("bootstrap", 0) + "private native output\n"
        stderr += "".join(r_mapping._STAGE_PREFIX + value + "\n" for value in invalid)
        stderr += event("load_study", 1.5) + event("save_study", 1) + event("apply_mapping", 2)
        self.assertEqual(r_mapping._checkpoints(stderr.encode()), (
            dict(stage="bootstrap", elapsed_seconds=0.0), dict(stage="load_study", elapsed_seconds=1.5),
            dict(stage="apply_mapping", elapsed_seconds=2.0)))
        self.assertEqual(r_mapping._checkpoints(None), ())

    def test_timeout_preserves_bounded_output_but_logs_and_ui_are_aggregate_only(self):
        diagnostic = "a" * 32
        stderr = ("private-patient-value " * 10000 + "\n" + event("save_study", 299)).encode()
        timeout = subprocess.TimeoutExpired("Rscript", 300, output=b"private-stdout", stderr=stderr)
        with patch.object(r_mapping, "_run_native", side_effect=timeout) as run:
            with self.assertLogs("data.r_mapping", level="INFO") as logged:
                with self.assertRaises(r_mapping.MappingBackendError) as caught:
                    r_mapping._invoke(("Rscript", "trusted", "helper", ""),
                                      dict(action="mapping", transaction=diagnostic), 300)
        error = caught.exception
        self.assertEqual(error.diagnostic_id, diagnostic)
        self.assertEqual(error.last_stage, "save_study")
        self.assertEqual(error.deadline_seconds, 300)
        self.assertIn("saving the complete study", str(error))
        self.assertIn("previous successful draft were retained", str(error))
        self.assertIn(diagnostic, str(error))
        self.assertNotIn("reduce", str(error))
        self.assertNotIn("private", str(error))
        self.assertNotIn("private", " ".join(logged.output))
        self.assertIn('"stage":"save_study"', " ".join(logged.output))
        self.assertLessEqual(len(error.stderr), r_mapping._OUTPUT_LIMIT)
        self.assertIn("private-patient-value", error.stderr)
        self.assertEqual(error.stdout, "private-stdout")
        self.assertEqual(run.call_args.kwargs["timeout"], 300)
        self.assertEqual(inspect.signature(r_mapping.run_mapping).parameters["timeout"].default, 300)
        self.assertEqual(inspect.signature(r_mapping.save_study).parameters["timeout"].default, 300)

    def test_older_helpers_without_checkpoints_remain_actionable(self):
        timeout = subprocess.TimeoutExpired("Rscript", 0.1, output="", stderr="legacy native output")
        with patch.object(r_mapping, "_run_native", side_effect=timeout):
            with self.assertRaises(r_mapping.MappingBackendError) as caught:
                r_mapping._invoke(("Rscript", "trusted", "helper", ""), dict(action="save"), 0.1)
        self.assertIsNone(caught.exception.last_stage)
        self.assertRegex(caught.exception.diagnostic_id, r"^[0-9a-f]{32}$")
        self.assertIn("save timed out", str(caught.exception))
        self.assertNotIn("legacy native output", str(caught.exception))
        failed = subprocess.CompletedProcess([], 1, "", "Error: The R mapping backend requires jsonlite.\nExecution halted\n")
        with patch.object(r_mapping.subprocess, "run", return_value=failed):
            with self.assertRaisesRegex(r_mapping.MappingBackendError, "requires jsonlite") as caught:
                r_mapping._invoke(("Rscript", "trusted", "helper", ""), dict(action="probe"), 45)
        self.assertNotIn(r_mapping._STAGE_PREFIX, str(caught.exception))
        native = subprocess.CompletedProcess([], 1, "", event("load_study", 1) + "Error: private-patient-value\nExecution halted\n")
        with patch.object(r_mapping, "_run_native", return_value=native):
            with self.assertLogs("data.r_mapping", level="WARNING") as logged:
                with self.assertRaises(r_mapping.MappingBackendError) as caught:
                    r_mapping._invoke(("Rscript", "trusted", "helper", ""), dict(action="mapping"), 300)
        self.assertIn("Diagnostic", str(caught.exception))
        self.assertNotIn("private-patient-value", str(caught.exception))
        self.assertNotIn("private-patient-value", " ".join(logged.output))
        self.assertIn("private-patient-value", caught.exception.stderr)

    def test_real_short_deadline_removes_only_owned_partial_output(self):
        with tempfile.TemporaryDirectory(prefix="cc-native-timeout-") as temporary:
            root = Path(temporary)
            source = root / "source"; source.mkdir(); (source / "original").write_text("unchanged")
            other = root / "existing"; other.mkdir(); (other / "keep").write_text("retained")
            wrapper = root / "fake-rscript"
            wrapper.write_text("#!" + sys.executable + "\n" + '''import json,sys,time
from pathlib import Path
request=json.loads(Path(sys.argv[-2]).read_text())
stage=Path(request['stage_root']);(stage/'partial').write_text('incomplete')
output=Path(request['output_root']);output.mkdir()
(output/'.viewer-bridge-transaction.json').write_text(json.dumps({'transaction':request['transaction']}))
print('COHORTCONTRAST_STAGE '+json.dumps({'stage':'save_study','elapsed_seconds':0.01}),file=sys.stderr,flush=True)
print('private native patient information',file=sys.stderr,flush=True)
time.sleep(5)
''')
            wrapper.chmod(0o700)
            before = hashes(source)
            with patch.object(r_mapping, "_backend_config", return_value=(str(wrapper), "trusted", "helper", "")):
                with self.assertLogs("data.r_mapping", level="INFO") as logged:
                    with self.assertRaises(r_mapping.MappingBackendError) as caught:
                        r_mapping.save_study(source, root / "output", timeout=0.5)
            self.assertEqual(caught.exception.last_stage, "save_study")
            self.assertEqual(caught.exception.deadline_seconds, 0.5)
            self.assertIsInstance(caught.exception.__cause__, subprocess.TimeoutExpired)
            self.assertEqual(hashes(source), before)
            self.assertEqual((other / "keep").read_text(), "retained")
            self.assertEqual({item.name for item in root.iterdir()}, {"source", "existing", "fake-rscript"})
            messages = " ".join(logged.output)
            self.assertIn("phase=transaction_cleanup", messages)
            self.assertIn("phase=source_fingerprint_before", messages)
            self.assertNotIn("private native", messages)

    def test_registry_timeout_keeps_prior_draft_logs_error_and_allows_retry(self):
        fixture = draft_fixtures.StudyDraftTests("test_generations_reload_all_comparators_and_occurrences_without_changing_original")
        fixture.setUp(); self.addCleanup(fixture.doCleanups)
        first = fixture.merge()
        alias = first["draft_alias"]
        selected = alias + "/occurrences/2/comparisons/matched"
        context = fixture.registry.context(fixture.data, selected, "session-a")
        prior_hashes = hashes(context["root"])
        prior_paths = set(fixture.registry.private_root.rglob("*"))
        error = r_mapping.MappingBackendError("Merge timed out; previous draft retained. Diagnostic " + "b" * 32,
            diagnostic_id="b" * 32, checkpoints=[dict(stage="apply_mapping", elapsed_seconds=0.1)],
            deadline_seconds=0.2, stderr="private-native-value")
        def timeout(request, **kwargs):
            raise error
        with patch("data.r_mapping.run_incremental_mapping", side_effect=timeout):
            with self.assertLogs("data.study_drafts", level="INFO") as logged:
                failed = fixture.registry.operate("merge", fixture.data, selected, "session-a", mapping_rows=[
                    dict(CONCEPT_ID="-10", NEW_CONCEPT_ID="-20", NEW_CONCEPT_NAME="Merged again",
                         HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1)])
        self.assertEqual(failed["status"], "error")
        self.assertEqual(failed["draft_alias"], alias)
        self.assertEqual(failed["view_root"], alias)
        self.assertEqual(failed["source_study"], "patient")
        self.assertEqual(failed["diagnostic_id"], "b" * 32)
        self.assertEqual(failed["last_stage"], "apply_mapping")
        self.assertEqual(failed["deadline_seconds"], 0.2)
        self.assertEqual(fixture.registry.current(fixture.data, "session-a", "patient"), alias)
        self.assertEqual(hashes(context["root"]), prior_hashes)
        self.assertEqual(hashes(fixture.source), fixture.original)
        self.assertEqual(set(fixture.registry.private_root.rglob("*")), prior_paths)
        self.assertIn("status=error diagnostic=" + "b" * 32, " ".join(logged.output))
        self.assertNotIn("private-native", " ".join(logged.output))
        retried = fixture.merge(selected, old="-10", new="-20")
        self.assertEqual(retried["status"], "success", retried)
        self.assertNotEqual(retried["draft_alias"], alias)

    def test_actual_client_feedback_tracks_logical_study_not_occurrence_or_comparator(self):
        node = shutil.which("node")
        if not node:
            self.skipTest("Node is needed for actual clientside callbacks")
        program = "const assert=require('assert');global.window={dash_clientside:{no_update:'NU'}};\n"
        program += "const render=(" + _mapping_feedback_js() + ");const settle=(" + _mapping_state_js() + ");\n"
        program += r'''
const state={pending:false,request_id:'latest',session_id:'session',action:'merge'};
const result={status:'error',kind:'merge',action:'merge',session_id:'session',request_id:'latest',
 selected_study:'patient/occurrences/all/comparisons/self',source_study:'patient',view_root:'patient',message:'Timed out. Diagnostic safe'};
const alias='_ccv_draft_'+'a'.repeat(32);
function renderAt(value,study,owner='session',current=state){
 return render(current,{study,session_id:owner,mode:'patient',available:true,can_save:true},value,study,owner,'patient','mappings');
}
const paths=['patient/occurrences/all/comparisons/self','patient/occurrences/first/comparisons/self',
 'patient/occurrences/2/comparisons/matched','patient/occurrences/10/comparisons/self'];
for(const path of paths){const value=renderAt(result,path);assert.equal(value[11],result.message);assert(value.slice(0,5).every(x=>x===false));}
const retained={...result,selected_study:alias+'/occurrences/all/comparisons/self',view_root:alias,draft_alias:alias};
assert.equal(renderAt(retained,alias+'/occurrences/2/comparisons/matched')[11],result.message);
assert.equal(renderAt(retained,'patient/occurrences/first/comparisons/matched')[11],result.message);
assert.equal(renderAt(result,'other/occurrences/2/comparisons/matched')[11],'');
assert.equal(renderAt(result,paths[2],'other-session')[11],'');
assert.equal(renderAt({...result,status:'success'},paths[2])[11],'');
assert.equal(renderAt(result,paths[2],'session',{...state,request_id:'new',pending:false})[11],'');
const pending={...state,request_id:'new',pending:true};
const busy=renderAt(result,paths[2],'session',pending);assert(busy.slice(0,11).every(Boolean));
assert(busy[11].includes('Merging'));assert(!busy[11].includes('Timed out'));
window.__cohortcontrast_mapping_pending=pending;
assert.equal(settle(result,'session',pending),'NU');assert.equal(window.__cohortcontrast_mapping_pending,pending);
const done=settle({...result,request_id:'new'},'session',pending);assert.equal(done.pending,false);
assert.equal(window.__cohortcontrast_mapping_pending,null);
const save={...retained,kind:'save',action:'save'};
assert.equal(renderAt(save,alias+'/occurrences/2/comparisons/matched')[13],result.message);
console.log(JSON.stringify({scopes:paths.length,retained_alias:true,session_guard:true,newer_request_guard:true}));
'''
        completed = subprocess.run([node, "-e", program], check=True, text=True, capture_output=True)
        self.assertEqual(json.loads(completed.stdout)["scopes"], 4)


if __name__ == "__main__":
    unittest.main()
