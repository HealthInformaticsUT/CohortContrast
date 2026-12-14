"""Long mappings stream safe progress without relaxing transaction ownership."""
import json
import logging
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from unittest.mock import patch

sys.path[:0] = [str(Path(__file__).resolve().parents[2] / "inst/python"), str(Path(__file__).parent)]
import psutil
import pandas as pd
from dash import Dash
from data import r_mapping, study_drafts
from callbacks import mappings
from callbacks.study import register_study_callbacks
from layout.app_shell import build_app_layout
import test_study_drafts as fixtures


class MappingLongJobTests(unittest.TestCase):
    def test_ui_deadline_configuration_is_validated_and_public_default_stays_300(self):
        for value, expected in [("3600", 3600), ("0.5", .5), ("none", None), ("NONE", None)]:
            with self.subTest(value=value), patch.dict(os.environ, {"CONTRAST_VIEWER_MAPPING_TIMEOUT_SECONDS": value}):
                self.assertEqual(study_drafts.viewer_mapping_timeout(), expected)
        for value in ("", "0", "-1", "inf", "nan", "true", "NaN", "1e9999"):
            with self.subTest(value=value), patch.dict(os.environ, {"CONTRAST_VIEWER_MAPPING_TIMEOUT_SECONDS": value}):
                with self.assertRaises(ValueError):
                    study_drafts.viewer_mapping_timeout()

    def test_typed_progress_accepts_only_aggregate_complete_count_groups(self):
        base = dict(stage="save_study", elapsed_seconds=1)
        valid = dict(base, completed=2, total=22, unit="occurrence_views")
        encode = lambda value: r_mapping._STAGE_PREFIX + json.dumps(value)
        self.assertEqual(r_mapping._checkpoints(encode(valid))[0]["completed"], 2)
        for change in (dict(completed=True), dict(total=10001), dict(completed=-1), dict(completed=23),
                       dict(unit="patient_ids"), dict(unit=[]), dict(total=2.0), dict(extra="private")):
            with self.subTest(change=change):
                self.assertEqual(r_mapping._checkpoints(encode(dict(valid, **change))), ())
        self.assertEqual(r_mapping._checkpoints(encode(dict(base, completed=1))), ())

    def test_real_native_stream_is_visible_before_completion_and_heartbeats_without_deadline(self):
        with tempfile.TemporaryDirectory() as temporary:
            done = Path(temporary) / "complete"
            script = """import json,sys,time
from pathlib import Path
print('COHORTCONTRAST_STAGE '+json.dumps({'stage':'apply_mapping','elapsed_seconds':0.01,'completed':0,'total':2,'unit':'comparisons'}),file=sys.stderr,flush=True)
sys.stdout.write('private'*20000);sys.stdout.flush()
time.sleep(1.15)
print('COHORTCONTRAST_STAGE '+json.dumps({'stage':'save_study','elapsed_seconds':1.16,'completed':1,'total':22,'unit':'occurrence_views'}),file=sys.stderr,flush=True)
time.sleep(.15)
Path(sys.argv[1]).write_text('complete')
"""
            observations = []
            def progress(value):
                observations.append((dict(value), done.exists()))
            result = r_mapping._run_native([sys.executable, "-u", "-c", script, str(done)], env=os.environ.copy(),
                                           timeout=None, diagnostic_id="a"*32, progress=progress)
            self.assertEqual(result.returncode, 0)
            self.assertLessEqual(len(result.stdout), r_mapping._OUTPUT_LIMIT)
            self.assertTrue(any(v["stage"] == "apply_mapping" and not finished for v, finished in observations))
            self.assertTrue(any(v["stage_elapsed_seconds"] > .5 for v, _ in observations))
            self.assertTrue(any(v["stage"] == "save_study" and v.get("completed") == 1 for v, _ in observations))
            self.assertTrue(all(v["deadline_seconds"] is None for v, _ in observations))
            self.assertFalse(any("private" in json.dumps(v) for v, _ in observations))

    @unittest.skipUnless(os.name == "posix", "Owned POSIX process-group test")
    def test_cancel_and_timeout_kill_owned_descendants_but_leave_unrelated_process(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            unrelated = subprocess.Popen([sys.executable, "-c", "import time;time.sleep(30)"])
            self.addCleanup(lambda: unrelated.poll() is None and unrelated.kill())
            try:
                for cancel in (True, False):
                    pidfile = root / str(cancel)
                    script = """import json,os,subprocess,sys,time
from pathlib import Path
child=subprocess.Popen([sys.executable,'-c','import time;time.sleep(30)'])
Path(sys.argv[1]).write_text(json.dumps([os.getpid(),child.pid]))
print('COHORTCONTRAST_STAGE '+json.dumps({'stage':'apply_mapping','elapsed_seconds':0}),file=sys.stderr,flush=True)
time.sleep(30)
"""
                    callback = lambda value: not (cancel and pidfile.exists())
                    expected = r_mapping.MappingBackendError if cancel else subprocess.TimeoutExpired
                    with self.assertRaises(expected) as caught:
                        r_mapping._run_native([sys.executable, "-u", "-c", script, str(pidfile)],
                            env=os.environ.copy(), timeout=3 if cancel else .4, diagnostic_id="b"*32, progress=callback)
                    pids = json.loads(pidfile.read_text())
                    def running(pid):
                        try:
                            return psutil.Process(pid).status() != psutil.STATUS_ZOMBIE
                        except psutil.NoSuchProcess:
                            return False
                    for _ in range(30):
                        if not any(running(pid) for pid in pids):
                            break
                        time.sleep(.05)
                    self.assertFalse(any(running(pid) for pid in pids))
                    self.assertIsNone(unrelated.poll())
                    if cancel:
                        self.assertTrue(caught.exception.cancelled)
                        self.assertEqual(caught.exception.last_stage, "apply_mapping")
            finally:
                unrelated.terminate(); unrelated.wait()

    def test_fast_exit_flushes_last_stage_and_long_stream_history_is_bounded(self):
        fast = "import sys;print('COHORTCONTRAST_STAGE {\"stage\":\"complete\",\"elapsed_seconds\":0}',file=sys.stderr,flush=True)"
        observed = []
        result = r_mapping._run_native([sys.executable, "-u", "-c", fast], env=os.environ.copy(), timeout=3,
                                      diagnostic_id="d"*32, progress=lambda value: observed.append(value))
        self.assertEqual(result.returncode, 0)
        self.assertEqual(observed[-1]["stage"], "complete")
        burst = """import json,sys,time
for i in range(240):
 print('COHORTCONTRAST_STAGE '+json.dumps({'stage':'save_study','elapsed_seconds':i/1000}),file=sys.stderr,flush=True)
 time.sleep(.001)
print('COHORTCONTRAST_STAGE '+json.dumps({'stage':'complete','elapsed_seconds':1}),file=sys.stderr,flush=True)
"""
        with self.assertRaises(r_mapping.MappingBackendError) as caught:
            r_mapping._run_native([sys.executable, "-u", "-c", burst], env=os.environ.copy(), timeout=3,
                diagnostic_id="e"*32, progress=lambda value: value["stage"] != "complete")
        self.assertLessEqual(len(caught.exception.checkpoints), 64)
        self.assertEqual(caught.exception.last_stage, "complete")

    def test_progress_storage_failure_stops_owned_process_without_exposing_raw_error(self):
        with tempfile.TemporaryDirectory() as temporary:
            marker = Path(temporary) / "pid"
            script = "import os,sys,time;from pathlib import Path;Path(sys.argv[1]).write_text(str(os.getpid()));time.sleep(10)"
            def unavailable(value):
                if marker.exists():
                    raise OSError("private patient path /private/patient42")
            with self.assertRaises(r_mapping.MappingBackendError) as caught:
                r_mapping._run_native([sys.executable, "-u", "-c", script, str(marker)], env=os.environ.copy(),
                                      timeout=3, diagnostic_id="f"*32, progress=unavailable)
            self.assertIn("progress storage is unavailable", str(caught.exception))
            self.assertNotIn("patient42", str(caught.exception))
            self.assertFalse(psutil.pid_exists(int(marker.read_text())))

    def fixture(self):
        fixture = fixtures.StudyDraftTests("test_generations_reload_all_comparators_and_occurrences_without_changing_original")
        fixture.setUp(); self.addCleanup(fixture.doCleanups)
        return fixture

    def test_registry_progress_cancel_scope_and_late_cancel_preserve_prior_draft(self):
        fixture = self.fixture()
        first = fixture.merge(); alias = first["draft_alias"]
        selected = alias + "/occurrences/all/comparisons/self"
        ready, release = threading.Event(), threading.Event()
        results, options = [], {}
        def backend(request, **kwargs):
            options.update(kwargs)
            kwargs["progress"](dict(stage="apply_mapping", elapsed_seconds=.1, stage_elapsed_seconds=.1,
                                    diagnostic_id="c"*32, deadline_seconds=None))
            ready.set(); release.wait(5)
            # Cancellation arriving after R has finished must still prevent CAS publication.
            return fixture.fake_map(request, **kwargs)
        rows = [dict(CONCEPT_ID="-10", NEW_CONCEPT_ID="-20", NEW_CONCEPT_NAME="Merged",
                     HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1)]
        with patch.dict(os.environ, {"CONTRAST_VIEWER_MAPPING_TIMEOUT_SECONDS": "none"}), patch("data.r_mapping.run_incremental_mapping", side_effect=backend):
            worker = threading.Thread(target=lambda: results.append(fixture.registry.operate(
                "merge", fixture.data, selected, "session-a", mapping_rows=rows, request_id="client-long")))
            worker.start()
            try:
                self.assertTrue(ready.wait(5))
                scope = alias + "/occurrences/2/comparisons/matched"
                value = fixture.registry.progress(fixture.data, scope, "session-a", "client-long")
                self.assertEqual(value["stage"], "apply_mapping")
                self.assertIsNone(value["deadline_seconds"])
                self.assertNotIn("token", value)
                self.assertIsNone(fixture.registry.progress(fixture.data, scope, "other-session", "client-long"))
                self.assertIsNone(fixture.registry.progress(fixture.data, "other", "session-a", "client-long"))
                self.assertFalse(fixture.registry.cancel(fixture.data, scope, "session-a", "older"))
                self.assertTrue(fixture.registry.cancel(fixture.data, scope, "session-a", "client-long"))
            finally:
                release.set(); worker.join(10)
        self.assertFalse(worker.is_alive())
        self.assertEqual(results[0]["status"], "error")
        self.assertIn("cancelled", results[0]["message"])
        self.assertEqual(fixture.registry.current(fixture.data, "session-a", "patient"), alias)
        self.assertEqual(fixtures.hashes(fixture.source), fixture.original)
        finished = fixture.registry.progress(fixture.data, selected, "session-a", "client-long")
        self.assertEqual(finished["status"], "complete")
        self.assertEqual(finished["result"]["request_id"], "client-long")
        self.assertEqual(fixture.merge(selected, old="-10", new="-30")["status"], "success")

    def test_long_lease_heartbeat_and_abandoned_callback_recovery(self):
        fixture = self.fixture()
        selected = "patient/occurrences/all/comparisons/self"
        ctx = fixture.registry.context(fixture.data, selected, "session-a")
        key, token = fixture.registry._begin(ctx, "long-job", "merge", None)
        busy = fixture.registry.cache.get(key)
        busy["started"] -= 7200
        fixture.registry.cache.set(key, busy, expire=3600)
        fixture.registry._report_progress(ctx, key, token, dict(stage="save_study", stage_elapsed_seconds=4))
        with self.assertRaisesRegex(ValueError, "in progress"):
            fixture.registry._begin(ctx, "newer", "merge", None)
        with patch.object(study_drafts, "_alive", return_value=False):
            record = fixture.registry.progress(fixture.data, selected, "session-a", "long-job")
        self.assertEqual(record["status"], "complete")
        self.assertIn("stopped unexpectedly", record["result"]["message"])
        self.assertIsNone(fixture.registry.current(fixture.data, "session-a", "patient"))

    def test_completed_A_is_recovered_while_independent_B_keeps_its_lease(self):
        fixture = self.fixture()
        sourceB = fixture.data / "studyB"
        shutil.copytree(fixture.source, sourceB)
        beforeB = fixtures.hashes(sourceB)
        ready = {name: threading.Event() for name in ("patient", "studyB")}
        release = {name: threading.Event() for name in ready}
        results = {}
        def backend(request, **kwargs):
            name = "patient" if request["mapping_rows"][0]["NEW_CONCEPT_ID"] == "-10" else "studyB"
            kwargs["progress"](dict(stage="apply_mapping", stage_elapsed_seconds=.1))
            ready[name].set(); release[name].wait(5)
            return fixture.fake_map(request, **kwargs)
        def perform(name, destination):
            results[name] = fixture.registry.operate("merge", fixture.data,
                name + "/occurrences/all/comparisons/self", "session-a", request_id=name+"-request",
                mapping_rows=[dict(CONCEPT_ID="1", NEW_CONCEPT_ID=destination, NEW_CONCEPT_NAME="Merged",
                                   HERITAGE="condition_occurrence", ABSTRACTION_LEVEL=-1)])
        threads = [threading.Thread(target=perform, args=("patient", "-10")),
                   threading.Thread(target=perform, args=("studyB", "-20"))]
        with patch("data.r_mapping.run_incremental_mapping", side_effect=backend):
            try:
                for thread in threads:
                    thread.start()
                self.assertTrue(all(event.wait(5) for event in ready.values()))
                release["patient"].set(); threads[0].join(5)
                self.assertEqual(results["patient"]["status"], "success")
                self.assertEqual(fixture.registry.progress(fixture.data, "studyB", "session-a")["status"], "running")
                app = fixtures.CallbackApp()
                register_study_callbacks(app, pd.DataFrame(), None, data_dir=fixture.data)
                selected = app.callbacks["select_comparison"]("patient", "matched", "2", {}, "session-a", {}, None)
                # Returning as a new study selection uses its saved active view.
                self.assertEqual(selected[5], results["patient"]["draft_alias"]+"/occurrences/all/comparisons/self")
                self.assertEqual(fixture.registry.progress(fixture.data, "patient", "session-a")["status"], "complete")
                self.assertIsNone(fixture.registry.current(fixture.data, "session-a", "studyB"))
            finally:
                for event in release.values():
                    event.set()
                for thread in threads:
                    thread.join(10)
        self.assertEqual(results["studyB"]["status"], "success")
        self.assertEqual(fixture.registry.current(fixture.data, "session-a", "patient"), results["patient"]["draft_alias"])
        self.assertEqual(fixtures.hashes(fixture.source), fixture.original)
        self.assertEqual(fixtures.hashes(sourceB), beforeB)

    def test_real_dash_registration_uses_only_persistent_poll_inputs_and_no_callback_cycle(self):
        with tempfile.TemporaryDirectory() as temporary:
            app = Dash(__name__, suppress_callback_exceptions=True)
            app.layout = build_app_layout(None)
            mappings.register_mappings_callbacks(app, logger_obj=logging.getLogger(__name__),
                data_dir=Path(temporary), cache_store=None, loaded_parquet_data_store={})
            response = app.server.test_client().get("/_dash-dependencies")
            self.assertEqual(response.status_code, 200)
            callbacks = response.get_json()
            poll = next(row for row in callbacks if row["output"] == "mapping-progress-store.data")
            self.assertEqual(poll["inputs"], [dict(id="mapping-progress-interval", property="n_intervals")])
            self.assertEqual({row["id"] for row in poll["state"]},
                             {"mapping-operation-state-store", "selected-study-store", "session-id-store"})
            top = {getattr(child, "id", None) for child in app.layout.children}
            self.assertIn("mapping-progress-store", top)
            def components(node):
                yield node
                children = getattr(node, "children", None)
                for child in children if isinstance(children, (list, tuple)) else [children]:
                    if child is not None:
                        yield from components(child)
            main = next(node for node in components(app.layout) if getattr(node, "id", None) == "main-content")
            self.assertIn("mapping-progress-panel", {getattr(child, "id", None) for child in main.children})
            # Use Dash's registered dependency graph, excluding State edges.
            graph = {}
            for callback in callbacks:
                outputs = callback["output"]
                outputs = outputs[2:-2].split("...") if outputs.startswith("..") else [outputs]
                outputs = [value.split("@")[0] for value in outputs]
                for source in callback["inputs"]:
                    graph.setdefault(source["id"]+"."+source["property"], set()).update(outputs)
            visited, active = set(), set()
            def visit(node):
                self.assertNotIn(node, active, "Callback dependency cycle: "+node)
                if node in visited:
                    return
                active.add(node)
                for target in graph.get(node, ()):
                    visit(target)
                active.remove(node); visited.add(node)
            for node in graph:
                visit(node)

    def test_actual_client_progress_restores_same_request_but_never_unlocks_newer_or_other_session(self):
        node = shutil.which("node")
        if not node:
            self.skipTest("Node is needed for actual clientside callbacks")
        program = "const assert=require('assert');global.window={dash_clientside:{no_update:'NU'}};\n"
        program += "const ui=("+mappings._mapping_progress_ui_js()+");const resume=("+mappings._mapping_progress_result_js()+");\n"
        program += "const feedback=("+mappings._mapping_feedback_js()+");\n"
        program += """
const p={status:'running',request_id:'one',session_id:'session',selected_study:'patient/occurrences/all/comparisons/self',
 kind:'merge',stage:'save_study',elapsed_seconds:9,stage_elapsed_seconds:3,deadline_seconds:3600,completed:2,total:22,unit:'occurrence_views'};
const restored=resume(p,null,null,'session');assert.equal(restored[1].pending,true);
assert.equal(ui(p,restored[1],'session')[0],'Saving complete study · 9 s elapsed · stage 3 s · Limit 3600 s · Occurrence views 2/22');
assert.equal(ui({...p,deadline_seconds:null},restored[1],'session')[0].includes('No deadline'),true);
assert.deepStrictEqual(resume(p,null,null,'other'),['NU','NU']);
const newer={...restored[1],request_id:'two'};assert.deepStrictEqual(resume(p,newer,null,'session'),['NU','NU']);
const done={...p,status:'complete',result:{request_id:'one',session_id:'session',status:'success'}};
assert.deepStrictEqual(resume(done,newer,null,'session'),['NU','NU']);
assert.equal(resume(done,restored[1],null,'session')[0].request_id,'one');
const rendered=feedback(restored[1],null,null,'patient/occurrences/2/comparisons/matched','session','patient','mappings',p);
assert(rendered.slice(0,11).every(Boolean));assert(rendered[11].includes('Occurrence views 2/22'));
assert.equal(ui({...p,status:'cancelling'},restored[1],'session')[2],true);
assert.equal(ui(p,null,'other')[1].display,'none');
const jobA={...p,request_id:'A',source_study:'A',view_root:'A',selected_study:'A/occurrences/all/comparisons/self',status:'complete',
 result:{request_id:'A',session_id:'session',status:'success',kind:'merge',selected_study:'A/occurrences/all/comparisons/self',draft_alias:'aliasA',message:'A retained'}};
const jobB={...p,request_id:'B',source_study:'B',selected_study:'B/occurrences/all/comparisons/self',selected_job:jobA};
const pendingB={pending:true,request_id:'B',session_id:'session',study:jobB.selected_study,action:'merge'};
window.__cohortcontrast_mapping_pending=pendingB;
assert.deepStrictEqual(resume(jobA,pendingB,null,'session'),['NU','NU']);
assert.equal(window.__cohortcontrast_mapping_pending,pendingB);
assert(ui(jobB,pendingB,'session')[0].includes('Current study: complete'));
assert.equal(ui(jobB,pendingB,'session')[0].includes('aliasA'),false);
const busyB=feedback(pendingB,null,jobA.result,'aliasA/occurrences/2/comparisons/matched','session','patient','mappings',jobB);
assert(busyB.slice(0,11).every(Boolean));assert(!busyB[11].includes('A retained'));
const completedB={...pendingB,pending:false};
assert.deepStrictEqual(resume(jobA,completedB,{request_id:'B'},'session'),['NU','NU']);
assert.equal(feedback(completedB,null,{request_id:'B'},'aliasA/occurrences/2/comparisons/matched','session','patient','mappings',jobA)[11],'A retained');
console.log(JSON.stringify({scoped:true,restored:true,deadline:true,newer_guard:true}));
"""
        result = subprocess.run([node, "-e", program], check=True, text=True, capture_output=True)
        self.assertTrue(json.loads(result.stdout)["newer_guard"])


if __name__ == "__main__":
    unittest.main()
