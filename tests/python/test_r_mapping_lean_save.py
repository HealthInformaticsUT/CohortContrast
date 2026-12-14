"""Explicit saves replay RAM batches and verify every written component once."""
import json
from pathlib import Path
import subprocess
import unittest

import test_r_mapping_validation as reference


class LeanSaveTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        reference.RealHelperValidationTests.setUpClass()
        cls.fixture = reference.RealHelperValidationTests()
        cls.root = cls.fixture.root
        cls.config = cls.fixture.config
        cls.wrapper = cls.root / "lean-observe.R"
        text = cls.fixture.wrapper.read_text()
        text = text.replace("state<-new.env(parent=emptyenv());", "state<-new.env(parent=emptyenv());state$loads<-0L;")
        text = text.replace("list(setters=state$setters", "list(loads=state$loads,setters=state$setters")
        text = text.replace(' if(x=="prepareOccurrenceViews")', ''' if(x=="reportStudyProgress")return(function(stage,completed=NULL,total=NULL,unit=NULL){
  fn(stage,completed,total,unit)
  if(startsWith(fault,"receipt:") && identical(stage,"save_study") &&
     !is.null(completed) && identical(completed,total) && identical(unit,"occurrence_views")){
   requestValue<-jsonlite::fromJSON(request,simplifyVector=FALSE)
   roots<-list.dirs(requestValue$stage_root,full.names=TRUE,recursive=FALSE)
   root<-roots[startsWith(basename(roots),".study-staging-")][[1L]]
   branch<-file.path(root,"occurrences","3","comparisons","matched")
   if(fault=="receipt:missing-file")unlink(file.path(branch,"selected_features.parquet"))
   if(fault=="receipt:missing-mode")unlink(file.path(root,"occurrences","3","comparison_manifest.json"))
   if(fault=="receipt:wrong-statistic"){
    file<-file.path(branch,"data_features.parquet");table<-as.data.frame(nanoparquet::read_parquet(file))
    table$TARGET_SUBJECT_COUNT[[1L]]<-table$TARGET_SUBJECT_COUNT[[1L]]+1L
    nanoparquet::write_parquet(table,file)
   }
   if(fault=="receipt:wrong-config"){
    file<-file.path(branch,"config.json");value<-jsonlite::fromJSON(file,simplifyVector=FALSE)
    value$occurrenceMode<-"4";jsonlite::write_json(value,file,auto_unbox=TRUE)
   }
   if(fault=="receipt:canonical-timing"){
    file<-file.path(root,"target","data_patients.parquet");table<-as.data.frame(nanoparquet::read_parquet(file))
    table$TIME_TO_EVENT[[1L]]<-"[999]";nanoparquet::write_parquet(table,file)
   }
  }
 })
 if(x=="prepareOccurrenceViews")''')
        text = text.replace(' if(name=="setOccurrenceMode")', ''' if(name=="loadCohortContrastStudy")return(function(...){
  state$loads<-state$loads+1L
  assignInNamespace("comparisonTimestamp",function()"2026-01-01T00:00:00.000000Z",ns="CohortContrast")
  fn(...)
 })
 if(name=="setOccurrenceMode")''')
        cls.wrapper.write_text(text)
        legacy = cls.root / "legacy-all"
        script = cls.root / "make-legacy.R"
        script.write_text('''args<-commandArgs(TRUE)
root<-args[[1L]]
if(dir.exists(file.path(root,"R")))pkgload::load_all(root,helpers=FALSE,quiet=TRUE) else library(CohortContrast,lib.loc=dirname(root))
x<-loadCohortContrastStudy(basename(args[[2L]]),dirname(args[[2L]]))
x<-setOccurrenceMode(setActiveComparison(x,"self"),"all")
CohortContrast:::writeLegacyStudyFolder(CohortContrast:::comparisonAsLegacy(x,"self"),args[[3L]])
''')
        process = subprocess.run([cls.config[0], "--vanilla", str(script), cls.config[1],
                                  str(cls.fixture.source), str(legacy)], env=cls.fixture.env,
                                 capture_output=True, text=True, timeout=120)
        if process.returncode:
            raise AssertionError(process.stdout + process.stderr)

    @classmethod
    def tearDownClass(cls):
        reference.RealHelperValidationTests.tearDownClass()

    @staticmethod
    def row(source, destination, name):
        return dict(CONCEPT_ID=str(source), NEW_CONCEPT_ID=str(destination),
                    NEW_CONCEPT_NAME=name, HERITAGE="condition_occurrence", ABSTRACTION_LEVEL="-1")

    def batches(self):
        return [dict(comparison="matched", occurrence="2", mapping_rows=[
                    self.row(101, -901, "Merged condition"), self.row(103, -901, "Merged condition")]),
                dict(comparison="self", occurrence="first", mapping_rows=[
                    self.row(-901, -902, "Chained condition")])]

    def invoke(self, label, validation="lean", batches=None, fault="none", source=None, comparison="matched"):
        transaction = "a" * 32
        output = self.root / label
        stage = self.root / ("." + label + "-viewer-" + transaction)
        stage.mkdir()
        (stage / ".viewer-bridge-transaction.json").write_text(json.dumps({"transaction": transaction}))
        request = self.root / (label + "-request.json")
        response = self.root / (label + "-response.json")
        metrics = self.root / (label + "-metrics.json")
        payload = dict(action="save", transaction=transaction,
                       source_root=str(source or self.fixture.source), output_root=str(output),
                       stage_root=str(stage), comparison=comparison, occurrence="2", validation=validation)
        if batches is not None:
            payload["mapping_batches"] = batches
        request.write_text(json.dumps(payload))
        process = subprocess.run([self.config[0], "--vanilla", str(self.wrapper), self.config[2],
                                  str(request), str(response), str(metrics), fault],
                                 env=self.fixture.env, capture_output=True, text=True, timeout=120)
        return process, json.loads(response.read_text()), json.loads(metrics.read_text()), output, stage

    def test_replayed_lean_save_matches_full_all22_without_duplicate_validation(self):
        full = self.invoke("full-replayed", validation="full", batches=self.batches())
        lean = self.invoke("lean-replayed", batches=self.batches())
        for process, response, metrics, output, stage in (full, lean):
            self.assertEqual(process.returncode, 0, process.stdout + process.stderr)
            self.assertTrue(response["success"])
            self.assertEqual(response["mapping_batches"], 2)
            self.assertEqual(response["mapping_rows"], 3)
            self.assertEqual(len(response["occurrence_modes"]), 11)
            self.assertEqual(metrics["setters"], ["2", "first", "2"])
            self.assertFalse(stage.exists())
        self.assertEqual(full[2]["loads"], 2)
        self.assertEqual(lean[2]["loads"], 1)
        self.assertEqual(full[2]["contexts"], 1)
        self.assertEqual(len(full[2]["views"]), 11)
        self.assertEqual(lean[2]["contexts"], 0)
        self.assertEqual(lean[2]["views"], [])
        self.assertEqual(reference.hashes(full[3]), reference.hashes(lean[3]))
        self.assertEqual(reference.hashes(self.fixture.source), self.fixture.before)

    def test_empty_selection_keeps_schema_and_complete_available_views(self):
        source = self.root / "empty-source"
        process, response, metrics, output, stage = self.invoke("lean-empty", source=source)
        self.assertEqual(process.returncode, 0, process.stdout + process.stderr)
        self.assertEqual(response["occurrence_modes"], ["all", "first", "2"])
        self.assertEqual(metrics["loads"], 1)
        self.assertEqual(metrics["contexts"], 0)
        self.assertFalse(stage.exists())
        self.assertTrue((output / "occurrences/2/comparisons/matched/selected_features.parquet").exists())

    def test_missing_or_changed_saved_content_rejects_without_publication(self):
        for fault in ("missing-file", "missing-mode", "wrong-statistic", "wrong-config", "canonical-timing"):
            with self.subTest(fault=fault):
                process, response, _, output, stage = self.invoke("lean-" + fault, fault="receipt:" + fault)
                self.assertNotEqual(process.returncode, 0)
                self.assertFalse(response["success"])
                self.assertIn("validation failed", response["error"])
                self.assertFalse(output.exists())
                self.assertFalse(stage.exists())
                self.assertEqual(reference.hashes(self.fixture.source), self.fixture.before)
                self.assertEqual(reference.hashes(self.fixture.previous), self.fixture.previous_before)

    def test_later_batches_validate_against_the_evolving_full_scoped_study(self):
        batches = self.batches()
        batches[1]["mapping_rows"] = [self.row(103, -902, "Already merged")]
        process, response, _, output, stage = self.invoke("invalid-chain", batches=batches)
        self.assertNotEqual(process.returncode, 0)
        self.assertIn("Every mapping source", response["error"])
        self.assertFalse(output.exists())
        self.assertFalse(stage.exists())
        self.assertEqual(reference.hashes(self.fixture.source), self.fixture.before)

    def test_complete_legacy_all_replays_default_comparison_into_portable_views(self):
        source = self.root / "legacy-all"
        before = reference.hashes(source)
        batches = self.batches()
        for batch in batches:
            batch["comparison"] = "default"
        full = self.invoke("legacy-full", validation="full", batches=batches,
                           source=source, comparison=None)
        lean = self.invoke("legacy-lean", batches=batches, source=source, comparison=None)
        for process, response, metrics, output, stage in (full, lean):
            self.assertEqual(process.returncode, 0, process.stdout + process.stderr)
            self.assertEqual(response["comparison"], "default")
            self.assertEqual(response["comparisons"], ["default"])
            self.assertEqual(len(response["occurrence_modes"]), 11)
            self.assertFalse(stage.exists())
        self.assertEqual(reference.hashes(full[3]), reference.hashes(lean[3]))
        self.assertEqual(reference.hashes(source), before)


if __name__ == "__main__":
    unittest.main()
