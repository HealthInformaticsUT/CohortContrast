"""Real helper validation shares mode selection without weakening rollback."""
import hashlib
import json
import os
import shutil
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

PYTHON_ROOT = Path(os.environ.get("COHORTCONTRAST_PYTHON", Path(__file__).resolve().parents[2] / "inst/python"))
sys.path.insert(0, str(PYTHON_ROOT))
from data import r_mapping


def hashes(folder):
    return {str(p.relative_to(folder)): hashlib.sha256(p.read_bytes()).hexdigest()
            for p in folder.rglob("*") if p.is_file()}


class RealHelperValidationTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        info = r_mapping.backend_info()
        if not info["available"]:
            raise unittest.SkipTest(info["reason"])
        cls.config = r_mapping._backend_config()
        cls.temp = tempfile.TemporaryDirectory(prefix="cc-helper-validation-")
        cls.root = Path(cls.temp.name).resolve()
        cls.source = cls.root / "original"
        cls.env = os.environ.copy()
        cls.env["CONTRAST_VIEWER_R_PACKAGE_DIR"] = cls.config[1]
        if cls.config[3]:
            cls.env["CONTRAST_VIEWER_R_LIBRARIES"] = cls.config[3]
        repo = Path(__file__).resolve().parents[2]
        fixture = cls.root / "fixture.R"
        fixture.write_text('''args<-commandArgs(TRUE)
root<-args[[1]]
if(dir.exists(file.path(root,"R")))pkgload::load_all(root,helpers=FALSE,quiet=TRUE) else library(CohortContrast,lib.loc=dirname(root))
source(args[[2]])
f<-comparison_fixture()
f$target$target$data_patients$TIME_TO_EVENT<-I(lapply(seq_len(nrow(f$target$target$data_patients)),function(i)as.numeric(1:10)))
for(name in c("self","matched")) f[[name]]$data_patients$TIME_TO_EVENT<-I(lapply(seq_len(nrow(f[[name]]$data_patients)),function(i)as.numeric(21:30)))
x<-addComparison(addComparison(f$target,"self",comparatorData=f$self),"matched",comparatorData=f$matched)
x<-setOccurrenceMode(x,2)
saveCohortContrastStudy(x,args[[3]])
empty<-removeConcepts(x,c(101,102,103),reason="empty selection validation fixture")
saveCohortContrastStudy(empty,file.path(dirname(args[[3]]),"empty-source"))
''')
        result = subprocess.run([cls.config[0], "--vanilla", str(fixture), cls.config[1],
                                 str(repo / "tests/testthat/helper-comparison-fixture.R"), str(cls.source)],
                                env=cls.env, capture_output=True, text=True, timeout=120)
        if result.returncode:
            cls.temp.cleanup()
            raise AssertionError(result.stdout + result.stderr)
        cls.before = hashes(cls.source)
        cls.previous = cls.root / "previous-successful-draft"
        shutil.copytree(cls.source, cls.previous)
        cls.previous_before = hashes(cls.previous)
        # Execute the production helper. Only commandArgs and the public API
        # lookup are observed in this private test process; trust/transactions,
        # real public save/load and all schema comparisons still run unchanged.
        cls.wrapper = cls.root / "observe.R"
        cls.wrapper.write_text('''args<-commandArgs(TRUE)
helper<-args[[1]];request<-args[[2]];response<-args[[3]];metrics<-args[[4]];fault<-args[[5]]
state<-new.env(parent=emptyenv());state$setters<-list();state$getters<-list();state$contexts<-0L;state$views<-list()
previousProgress<-function(...)NULL;options(CohortContrast.progress=previousProgress)
writeMetrics<-function()jsonlite::write_json(list(setters=state$setters,getters=state$getters,contexts=state$contexts,views=state$views,progress_restored=identical(getOption("CohortContrast.progress"),previousProgress)),metrics,auto_unbox=TRUE,pretty=TRUE,null="null")
commandArgs<-function(trailingOnly=FALSE)if(trailingOnly)c(request,response) else c("Rscript",paste0("--file=",helper),request,response)
# Observe private feature-only validation without changing its real result.
get<-function(x,envir=parent.frame(),inherits=TRUE,...){
 fn<-base::get(x,envir=envir,inherits=inherits,...);force(x);force(fn)
 if(x=="prepareOccurrenceViews")return(function(data){state$contexts<-state$contexts+1L;fn(data)})
 if(x=="occurrenceView")return(function(context,mode="all"){
  value<-fn(context,mode)
  state$views[[length(state$views)+1L]]<-list(mode=as.character(mode),comparisons=names(value$comparisons),columns=lapply(value$comparisons,function(branch)names(branch$data_features)))
  value
 })
 fn
}
getExportedValue<-function(ns,name){
 fn<-base::getExportedValue(ns,name);force(name);force(fn)
 if(name=="setOccurrenceMode")return(function(data,mode="all"){
  state$setters[[length(state$setters)+1L]]<-as.character(mode);fn(data,mode)
 })
 if(name=="applyConceptMapping")return(function(data,...){
  value<-fn(data,...)
  if(startsWith(fault,"membership:")){
   parts<-strsplit(fault,":",fixed=TRUE)[[1L]];scope<-parts[[2L]];component<-parts[[3L]]
   if(component=="targetIds")value$comparisons[[scope]]$targetIds<-"changed-membership" else {
    replacement<-data.frame(changed_membership=TRUE)
    if(scope=="target")value$target[[component]]<-replacement else value$comparisons[[scope]]$control[[component]]<-replacement
   }
  }
  value
 })
 if(name=="saveCohortContrastStudy")return(function(data,path,...){
  value<-fn(data,path,...)
  branch<-file.path(path,"occurrences","3","comparisons","matched")
  if(fault %in% c("missing-column","wrong-value","selection-column")){
   file<-file.path(branch,if(fault=="selection-column")"selected_features.parquet" else "data_features.parquet")
   table<-as.data.frame(nanoparquet::read_parquet(file))
   if(fault=="wrong-value")table$TARGET_SUBJECT_COUNT[[1L]]<-table$TARGET_SUBJECT_COUNT[[1L]]+1 else table$CONTROL_SUBJECT_COUNT<-NULL
   nanoparquet::write_parquet(table,file,row_groups=if(nrow(table))NULL else 1L)
  }
  if(fault=="omitted-mode"){
   file<-file.path(path,"comparison_manifest.json");manifest<-jsonlite::fromJSON(file,simplifyVector=FALSE)
   manifest$occurrence_views[["3"]]<-NULL;jsonlite::write_json(manifest,file,auto_unbox=TRUE,null="null",digits=NA)
  }
  if(fault=="wrong-config"){
   file<-file.path(branch,"config.json");config<-jsonlite::fromJSON(file,simplifyVector=FALSE)
   config$occurrenceMode<-"4";jsonlite::write_json(config,file,auto_unbox=TRUE,null="null",digits=NA)
  }
  if(fault=="missing-family")unlink(file.path(path,"comparisons","matched","tested_concepts.parquet"))
  value
 })
 if(name=="getDataFeatures")return(function(data,comparison=NULL,...){
  extra<-list(...);value<-fn(data,comparison,...)
  index<-length(state$getters)+1L
  state$getters[[index]]<-list(comparison=comparison,mode=data$occurrenceMode,explicit_occurrence="occurrence" %in% names(extra),columns=names(value))
  value
 })
 fn
}
quit<-function(...){writeMetrics();base::quit(...)}
sys.source(helper,envir=.GlobalEnv)
writeMetrics()
''')

    @classmethod
    def tearDownClass(cls):
        cls.temp.cleanup()

    def invoke(self, label, fault="none", action="save", source=None):
        transaction = "a" * 32
        output = self.root / label
        stage = self.root / ("." + label + "-viewer-" + transaction)
        stage.mkdir()
        (stage / ".viewer-bridge-transaction.json").write_text(json.dumps({"transaction": transaction}))
        request = self.root / (label + "-request.json")
        response = self.root / (label + "-response.json")
        metrics = self.root / (label + "-metrics.json")
        payload = dict(action=action, transaction=transaction,
            source_root=str(source or self.source), output_root=str(output), stage_root=str(stage),
            comparison="matched", occurrence="2")
        if action == "mapping":
            payload["mapping_rows"] = [dict(CONCEPT_ID="101", NEW_CONCEPT_ID="-901",
                NEW_CONCEPT_NAME="Mapped condition", HERITAGE="condition_occurrence", ABSTRACTION_LEVEL="-1")]
        request.write_text(json.dumps(payload))
        result = subprocess.run([self.config[0], "--vanilla", str(self.wrapper), self.config[2],
                                 str(request), str(response), str(metrics), fault],
                                env=self.env, capture_output=True, text=True, timeout=120)
        observed = json.loads(metrics.read_text())
        self.assertTrue(observed["progress_restored"])
        return result, json.loads(response.read_text()), observed, output, stage

    def checkpoints(self, process):
        prefix = "COHORTCONTRAST_STAGE "
        events = [json.loads(line[len(prefix):]) for line in process.stderr.splitlines() if line.startswith(prefix)]
        self.assertTrue(events)
        for event in events:
            base = {"stage", "elapsed_seconds"}
            progress = {"completed", "total", "unit"}
            self.assertIn(set(event), (base, base | progress))
            if progress <= set(event):
                self.assertIs(type(event["completed"]), int)
                self.assertIs(type(event["total"]), int)
                self.assertGreaterEqual(event["completed"], 0)
                self.assertLessEqual(event["completed"], event["total"])
                self.assertLessEqual(event["total"], 10000)
                self.assertIn(event["unit"], ("comparisons", "occurrence_views"))
            self.assertIsInstance(event["elapsed_seconds"], (int, float))
            self.assertGreaterEqual(event["elapsed_seconds"], 0)
        elapsed = [event["elapsed_seconds"] for event in events]
        self.assertEqual(elapsed, sorted(elapsed))
        self.assertNotIn(str(self.source), json.dumps(events))
        stages = []
        for event in events:
            if not stages or stages[-1] != event["stage"]:
                stages.append(event["stage"])
        return stages

    def test_two_comparators_validate_all_saved_tables_with_one_readonly_context(self):
        process, response, metrics, output, stage = self.invoke("valid-copy")
        self.assertEqual(process.returncode, 0, process.stdout + process.stderr)
        self.assertTrue(response["success"])
        self.assertEqual(metrics["getters"], [])
        # Only the request needs a full public study selection. Validation
        # reuses one context, computes all eleven feature views, and compares
        # both clinical schemas to the actual persisted sidecars.
        self.assertEqual(metrics["setters"], ["2"])
        modes = ["all", "first"] + list(map(str, range(2, 11)))
        self.assertEqual(metrics["contexts"], 1)
        self.assertEqual([view["mode"] for view in metrics["views"]], modes)
        for view in metrics["views"]:
            self.assertEqual(view["comparisons"], ["self", "matched"])
            self.assertEqual(set(view["columns"]), {"self", "matched"})
            for columns in view["columns"].values():
                self.assertTrue({"CONCEPT_ID", "HERITAGE", "ABSTRACTION_LEVEL", "OCCURRENCE",
                                 "TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT"} <= set(columns))
        manifest = json.loads((output / "comparison_manifest.json").read_text())
        self.assertEqual(set(manifest["occurrence_views"]), set(modes))
        self.assertEqual([x["name"] for x in manifest["comparisons"]], ["self", "matched"])
        self.assertFalse(stage.exists())
        self.assertEqual(hashes(self.source), self.before)
        self.assertEqual(self.checkpoints(process), ["bootstrap", "load_study", "select_view",
            "validate_membership", "save_study", "reload_study", "validate_roundtrip", "publish_study", "complete"])

    def test_zero_feature_views_keep_empty_selection_schema_and_membership(self):
        source = self.root / "empty-source"
        before = hashes(source)
        process, response, metrics, output, stage = self.invoke("empty-copy", source=source)
        self.assertEqual(process.returncode, 0, process.stdout + process.stderr)
        self.assertTrue(response["success"])
        self.assertEqual(response["occurrence_modes"], ["all", "first", "2"])
        self.assertEqual(metrics["setters"], ["2"])
        self.assertEqual(metrics["contexts"], 1)
        self.assertEqual([view["mode"] for view in metrics["views"]], ["all", "first", "2"])
        self.assertEqual(metrics["getters"], [])
        self.assertTrue((output / "target/data_initial.parquet").exists())
        self.assertFalse(stage.exists())
        self.assertEqual(hashes(source), before)
        self.assertEqual(hashes(self.previous), self.previous_before)

    def test_mapping_checkpoints_are_aggregate_monotonic_and_complete_only_after_publish(self):
        process, response, metrics, output, stage = self.invoke("mapped-copy", action="mapping")
        self.assertEqual(process.returncode, 0, process.stdout + process.stderr)
        self.assertTrue(response["success"])
        self.assertEqual(self.checkpoints(process), ["bootstrap", "load_study", "select_view",
            "validate_mapping", "apply_mapping", "validate_membership", "save_study", "reload_study",
            "validate_roundtrip", "publish_study", "complete"])
        self.assertTrue(output.exists())
        self.assertFalse(stage.exists())
        self.assertEqual(hashes(self.source), self.before)

    def test_membership_snapshot_rejects_every_canonical_population_change(self):
        faults = [(scope, component) for scope in ("target", "self", "matched")
                  for component in ("data_initial", "data_person", "cohort_table")]
        faults.extend((scope, "targetIds") for scope in ("self", "matched"))
        for scope, component in faults:
            with self.subTest(scope=scope, component=component):
                fault = f"membership:{scope}:{component}"
                process, response, metrics, output, stage = self.invoke(
                    f"membership-{scope}-{component}", fault, action="mapping")
                self.assertNotEqual(process.returncode, 0)
                self.assertFalse(response["success"])
                self.assertIn("validation failed", response["error"])
                self.assertFalse(output.exists())
                self.assertFalse(stage.exists())
                self.assertEqual(hashes(self.source), self.before)
                self.assertEqual(hashes(self.previous), self.previous_before)
                self.assertEqual(self.checkpoints(process)[-1], "validate_membership")

    def test_corrupt_nonactive_sidecars_or_omitted_modes_prevent_publication(self):
        for fault in ("missing-column", "wrong-value", "selection-column", "omitted-mode", "wrong-config", "missing-family"):
            with self.subTest(fault=fault):
                process, response, metrics, output, stage = self.invoke(fault, fault)
                self.assertNotEqual(process.returncode, 0)
                self.assertFalse(response["success"])
                self.assertIn("validation failed", response["error"])
                if fault == "omitted-mode":
                    self.assertIn("occurrence views", response["error"])
                elif fault == "missing-family":
                    self.assertIn("tested concept family", response["error"])
                else:
                    self.assertIn("matched occurrence 3", response["error"])
                self.assertEqual(metrics["getters"], [])
                self.assertFalse(output.exists())
                self.assertFalse(stage.exists())
                self.assertEqual(hashes(self.source), self.before)
                self.assertEqual(hashes(self.previous), self.previous_before)
                stages = self.checkpoints(process)
                self.assertEqual(stages[-1], "validate_roundtrip")
                self.assertNotIn("publish_study", stages)
                self.assertNotIn("complete", stages)


if __name__ == "__main__":
    unittest.main()
