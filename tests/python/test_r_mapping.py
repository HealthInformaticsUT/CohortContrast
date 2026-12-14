"""The viewer delegates canonical, scoped mappings to the exact public R API."""
import copy
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest
from unittest.mock import patch

PYTHON_ROOT = Path(os.environ.get("COHORTCONTRAST_PYTHON", Path(__file__).resolve().parents[2] / "inst/python"))
sys.path.insert(0, str(PYTHON_ROOT))
from data import r_mapping


def hashes(folder):
    return {str(path.relative_to(folder)): hashlib.sha256(path.read_bytes()).hexdigest()
            for path in folder.rglob("*") if path.is_file()}


def mapping():
    return [dict(CONCEPT_ID=str(source), NEW_CONCEPT_ID="-900", NEW_CONCEPT_NAME="Merged condition",
                 HERITAGE="condition_occurrence", ABSTRACTION_LEVEL="-1") for source in (101, 102)]


class MappingBridgeValidationTests(unittest.TestCase):
    def test_exact_concept_only_rows_scopes_and_no_input_mutation(self):
        rows = mapping(); before = copy.deepcopy(rows)
        cleaned = r_mapping._mapping_rows(rows)
        self.assertEqual(rows, before)
        self.assertTrue(all(isinstance(row[field], str) for row in cleaned for field in ("CONCEPT_ID", "NEW_CONCEPT_ID", "ABSTRACTION_LEVEL")))
        for change in (dict(CONCEPT_ID=101.0), dict(PERSON_ID="private"), dict(HERITAGE=""),
                       dict(NEW_HERITAGE="procedure_occurrence"), dict(NEW_ABSTRACTION_LEVEL="1"),
                       dict(CONCEPT_ID="9007199254740993"), dict(ABSTRACTION_LEVEL=True)):
            bad = mapping(); bad[0].update(change)
            with self.subTest(change=change), self.assertRaises(r_mapping.MappingBackendError):
                r_mapping._mapping_rows(bad)
        bad = mapping(); bad[1]["HERITAGE"] = "procedure_occurrence"
        with self.assertRaisesRegex(r_mapping.MappingBackendError, "destination group"):
            r_mapping._mapping_rows(bad)

    def test_wrong_package_pin_is_unavailable_without_starting_R(self):
        with tempfile.TemporaryDirectory() as temporary, patch.dict(os.environ, {"CONTRAST_VIEWER_R_PACKAGE_DIR": temporary}), patch.object(r_mapping.subprocess, "run") as run:
            info = r_mapping.backend_info()
        self.assertFalse(info["available"])
        self.assertIn("differs", info["reason"])
        run.assert_not_called()

    def test_timeout_removes_only_owned_staging_and_keeps_source_and_existing_folder(self):
        with tempfile.TemporaryDirectory(prefix="cc-r-bridge-timeout-") as temporary:
            root = Path(temporary); source = root / "source"; source.mkdir(); (source / "keep").write_text("original")
            other = root / "existing"; other.mkdir(); (other / "keep").write_text("other")
            before = hashes(source)
            def timeout(config, request, seconds):
                stage = Path(request["stage_root"]); (stage / "partial").write_text("incomplete")
                internal = stage / ".study-staging-random"; internal.mkdir()
                raise r_mapping.MappingBackendError("timed out")
            with patch.object(r_mapping, "_backend_config", return_value=("Rscript", "root", "helper", "")), patch.object(r_mapping, "_invoke", side_effect=timeout):
                with self.assertRaisesRegex(r_mapping.MappingBackendError, "timed out"):
                    r_mapping.run_mapping(source, root / "new", mapping())
                with self.assertRaisesRegex(r_mapping.MappingBackendError, "already exists"):
                    r_mapping.save_study(source, other)
                with self.assertRaisesRegex(r_mapping.MappingBackendError, "without nesting"):
                    r_mapping.save_study(source, source / "nested")
            self.assertEqual(hashes(source), before)
            self.assertEqual((other / "keep").read_text(), "other")
            self.assertEqual({path.name for path in root.iterdir()}, {"source", "existing"})

    def test_source_change_discards_owned_result_but_does_not_restore_old_source(self):
        with tempfile.TemporaryDirectory(prefix="cc-r-bridge-change-") as temporary:
            root = Path(temporary); source = root / "source"; source.mkdir(); (source / "keep").write_text("old")
            output = root / "output"
            def changed(config, request, seconds):
                output.mkdir(); (output / ".viewer-bridge-transaction.json").write_text(json.dumps({"transaction": request["transaction"]}))
                (output / "draft").write_text("new draft")
                (source / "keep").write_text("changed externally")
                return {"success": True, "output_root": str(output)}
            with patch.object(r_mapping, "_backend_config", return_value=("Rscript", "root", "helper", "")), patch.object(r_mapping, "_invoke", side_effect=changed):
                with self.assertRaisesRegex(r_mapping.MappingBackendError, "source study changed"):
                    r_mapping.run_mapping(source, output, mapping())
            self.assertFalse(output.exists())
            self.assertEqual((source / "keep").read_text(), "changed externally")
            self.assertEqual({path.name for path in root.iterdir()}, {"source"})

    def test_exports_disabled_blocks_save_before_any_backend_work(self):
        with patch.dict(os.environ, {"CONTRAST_VIEWER_ALLOW_EXPORTS": "0"}), patch.object(r_mapping, "_backend_config") as config:
            with self.assertRaisesRegex(r_mapping.MappingBackendError, "disabled"):
                r_mapping.save_study("source", "output")
            config.assert_not_called()

    def test_missing_R_dependency_error_remains_actionable_without_response_json(self):
        completed = subprocess.CompletedProcess([], 1, "", "Error: The R mapping backend requires jsonlite.\nExecution halted\n")
        with patch.object(r_mapping.subprocess, "run", return_value=completed):
            with self.assertRaisesRegex(r_mapping.MappingBackendError, "requires jsonlite"):
                r_mapping._invoke(("Rscript", "trusted package", "helper.R", ""), {"action": "probe"}, 30)

    def test_subprocess_uses_arguments_and_json_without_shell_interpolation(self):
        seen = {}
        def process(arguments, **kwargs):
            seen.update(arguments=arguments, kwargs=kwargs)
            request = json.loads(Path(arguments[-2]).read_text())
            seen["request"] = request
            Path(arguments[-1]).write_text(json.dumps({"success": True}))
            return subprocess.CompletedProcess(arguments, 0, "", "")
        with patch.object(r_mapping.subprocess, "run", side_effect=process):
            r_mapping._invoke(("/R path/Rscript", "trusted package", "/helper path/viewer_mapping.R", json.dumps(["/custom lib", "/base library"])),
                              {"action": "probe", "text": "$(touch NOT_RUN); `literal`"}, 30)
        self.assertEqual(seen["arguments"][:3], ["/R path/Rscript", "--vanilla", "/helper path/viewer_mapping.R"])
        self.assertFalse(seen["kwargs"]["shell"])
        self.assertEqual(seen["kwargs"]["env"]["R_LIBS"], os.pathsep.join(["/custom lib", "/base library"]))
        self.assertEqual(json.loads(seen["kwargs"]["env"]["CONTRAST_VIEWER_R_LIBRARIES"]), ["/custom lib", "/base library"])
        self.assertEqual(seen["request"]["text"], "$(touch NOT_RUN); `literal`")


class MappingBridgeRealRTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        info = r_mapping.backend_info()
        if not info["available"]:
            raise unittest.SkipTest(info["reason"])
        cls.config = r_mapping._backend_config()
        cls.temporary = tempfile.TemporaryDirectory(prefix="cc-r-bridge-real-")
        cls.root = Path(cls.temporary.name).resolve()
        cls.source = cls.root / "source study `literal`"
        cls.env = os.environ.copy()
        cls.env["CONTRAST_VIEWER_R_PACKAGE_DIR"] = cls.config[1]
        cls.env["CONTRAST_VIEWER_RSCRIPT"] = cls.config[0]
        cls.repo = Path(__file__).resolve().parents[2]
        script = cls.root / "fixture.R"
        script.write_text('''args <- commandArgs(TRUE)
root <- args[[1]]
if (dir.exists(file.path(root,"R"))) pkgload::load_all(root,helpers=FALSE,quiet=TRUE) else library(CohortContrast,lib.loc=dirname(root))
source(args[[2]])
f <- comparison_fixture()
f$target$target$data_patients$HERITAGE[f$target$target$data_patients$CONCEPT_ID==102] <- "condition_occurrence"
f$target$target$data_patients$TIME_TO_EVENT[f$target$target$data_patients$CONCEPT_ID==102] <- lapply(which(f$target$target$data_patients$CONCEPT_ID==102),function(i)c(1,4))
for (name in c("self","matched")) {
 f[[name]]$data_patients$HERITAGE[f[[name]]$data_patients$CONCEPT_ID==102] <- "condition_occurrence"
 f[[name]]$data_patients$TIME_TO_EVENT[f[[name]]$data_patients$CONCEPT_ID==102] <- lapply(which(f[[name]]$data_patients$CONCEPT_ID==102),function(i)c(1001,1002))
}
extra <- f$target$target$data_patients[1:2,]
extra$PERSON_ID <- c("t16","t18"); extra$CONCEPT_ID <- 101; extra$HERITAGE <- c("procedure_occurrence","condition_occurrence"); extra$ABSTRACTION_LEVEL <- c(-1,1)
f$target$target$data_patients <- rbind(f$target$target$data_patients,extra)
study <- addComparison(addComparison(f$target,"self",comparatorData=f$self),"matched",comparatorData=f$matched)
study <- setTimeOrigin(setOccurrenceMode(setActiveComparison(study,"matched"),2),90)
saveCohortContrastStudy(study,args[[3]])
for (mode in c("all","2")) {
 folder <- file.path(args[[4]],paste0("legacy_",mode));dir.create(folder)
 CohortContrast:::writeLegacyStudyFolder(CohortContrast:::comparisonAsLegacy(setOccurrenceMode(study,mode),"self"),folder,paste0("legacy_",mode))
}
''')
        completed = subprocess.run([cls.config[0], "--vanilla", str(script), cls.config[1],
                                    str(cls.repo / "tests/testthat/helper-comparison-fixture.R"), str(cls.source), str(cls.root)],
                                   env=cls.env, capture_output=True, text=True, timeout=120)
        if completed.returncode:
            cls.temporary.cleanup()
            raise AssertionError(completed.stderr + completed.stdout)
        cls.original = hashes(cls.source)

    @classmethod
    def tearDownClass(cls):
        cls.temporary.cleanup()

    def test_real_global_mapping_recomputes_new_Nth_union_and_preserves_every_scope(self):
        output = self.root / "mapped study ; no shell"
        rows = mapping(); before = copy.deepcopy(rows)
        result = r_mapping.run_mapping(self.source, output, rows, comparison="self", occurrence=3)
        self.assertEqual(rows, before)
        self.assertEqual(result["comparisons"], ["self", "matched"])
        self.assertEqual(result["comparison"], "self")
        self.assertEqual(result["occurrence"], "3")
        self.assertIn("4", result["occurrence_modes"])
        self.assertTrue(result["canonical"])
        self.assertEqual(hashes(self.source), self.original)
        copied = self.root / "saved copy"
        saved = r_mapping.save_study(output, copied, comparison="matched", occurrence="all")
        self.assertEqual(saved["comparisons"], ["self", "matched"])
        verify = self.root / "verify.R"
        verify.write_text('''args <- commandArgs(TRUE)
root <- args[[1]]
if (dir.exists(file.path(root,"R"))) pkgload::load_all(root,helpers=FALSE,quiet=TRUE) else library(CohortContrast,lib.loc=dirname(root))
x <- loadCohortContrastStudy(basename(args[[2]]),dirname(args[[2]]))
y <- loadCohortContrastStudy(basename(args[[3]]),dirname(args[[3]]))
stopifnot(x$activeComparison=="self",x$occurrenceMode=="3",y$activeComparison=="matched",y$occurrenceMode=="all")
for (name in c("self","matched")) {
 for (mode in c("all","first","2","3","4","10")) {
  a <- getDataFeatures(x,name,occurrence=mode);b <- getDataFeatures(y,name,occurrence=mode)
  stopifnot(isTRUE(all.equal(a,b,check.attributes=FALSE)))
 }
 a <- subset(getDataFeatures(x,name,occurrence="all"),CONCEPT_ID== -900)
 stopifnot(a$TARGET_SUBJECT_COUNT==15,a$CONTROL_SUBJECT_COUNT==if(name=="self")10 else 14)
 n <- subset(getDataFeatures(x,name,occurrence=3),CONCEPT_ID== -900)
 stopifnot(n$TARGET_SUBJECT_COUNT==6,n$CONTROL_SUBJECT_COUNT==if(name=="self")2 else 0)
 tab <- matrix(c(6,14,if(name=="self")2 else 0,if(name=="self")18 else 20),nrow=2)
 stopifnot(isTRUE(all.equal(n$CHI2Y_P_VALUE,suppressWarnings(chisq.test(tab,correct=TRUE)$p.value))))
 stopifnot(length(n$TIME_TO_EVENT[[1]])==6,all(n$TIME_TO_EVENT[[1]]== -87))
}
stopifnot(nrow(x$complementaryMappingTable)==2,all(x$complementaryMappingTable$HERITAGE=="condition_occurrence"))
stopifnot(!any(x$target$data_patients$CONCEPT_ID %in% c(101,102)&x$target$data_patients$HERITAGE=="condition_occurrence"&x$target$data_patients$ABSTRACTION_LEVEL== -1))
stopifnot(any(x$target$data_patients$CONCEPT_ID==101&x$target$data_patients$HERITAGE=="procedure_occurrence"),any(x$target$data_patients$CONCEPT_ID==101&x$target$data_patients$ABSTRACTION_LEVEL==1))
stopifnot(nrow(x$target$data_initial)==20,all(x$target$data_initial$COHORT_START_DATE==as.Date("2020-01-01")),x$timeOriginDays==90)
''')
        completed = subprocess.run([self.config[0], "--vanilla", str(verify), self.config[1], str(output), str(copied)],
                                   env=self.env, capture_output=True, text=True, timeout=120)
        self.assertEqual(completed.returncode, 0, completed.stderr + completed.stdout)

    def test_missing_source_and_cycle_roll_back_without_partial_draft_or_original_changes(self):
        for label, rows in (("missing", mapping() + [dict(mapping()[0], CONCEPT_ID="999999")]),
                            ("cycle", [dict(mapping()[0], NEW_CONCEPT_ID="102"), dict(mapping()[1], NEW_CONCEPT_ID="101")])):
            output = self.root / label
            with self.subTest(label=label), self.assertRaises(r_mapping.MappingBackendError):
                r_mapping.run_mapping(self.source, output, rows, "matched", 2)
            self.assertFalse(output.exists())
            self.assertFalse(list(self.root.glob("." + label + "-viewer-*")))
            self.assertEqual(hashes(self.source), self.original)

    def test_legacy_all_allowed_projected_legacy_Nth_and_summary_rejected(self):
        result = r_mapping.save_study(self.root / "legacy_all", self.root / "legacy_copy", occurrence=2)
        self.assertEqual(result["comparisons"], ["default"])
        self.assertEqual(result["occurrence"], "2")
        with self.assertRaisesRegex(r_mapping.MappingBackendError, "canonical All"):
            r_mapping.save_study(self.root / "legacy_2", self.root / "invalid_legacy", occurrence=2)
        with self.assertRaisesRegex(r_mapping.MappingBackendError, "occurrence projection"):
            r_mapping.save_study(self.source / "occurrences/2", self.root / "invalid_sidecar", occurrence=2)
        self.assertFalse((self.root / "invalid_legacy").exists())
        self.assertFalse((self.root / "invalid_sidecar").exists())

    def test_direct_R_helper_rejects_mixed_scope_and_unowned_staging_without_deleting_it(self):
        for label, modification in (("mixed", "mapping"), ("unowned", "stage")):
            transaction = "a" * 32
            output = self.root / label
            stage = self.root / ("." + label + "-viewer-" + transaction)
            request = dict(action="mapping", source_root=str(self.source), output_root=str(output), stage_root=str(stage),
                           transaction=transaction, comparison="self", occurrence="2", mapping_rows=mapping())
            if modification == "mapping":
                stage.mkdir(); (stage / ".viewer-bridge-transaction.json").write_text(json.dumps({"transaction": transaction}))
                request["mapping_rows"][1]["HERITAGE"] = "procedure_occurrence"
            else:
                stage = self.root / "existing-user-folder"; stage.mkdir(); (stage / "keep").write_text("original")
                request["stage_root"] = str(stage)
            req,res = self.root / (label+".json"), self.root / (label+"-response.json")
            req.write_text(json.dumps(request))
            completed = subprocess.run([self.config[0], "--vanilla", self.config[2], str(req), str(res)],
                                       env=self.env, capture_output=True, text=True, timeout=120)
            self.assertNotEqual(completed.returncode, 0)
            response = json.loads(res.read_text())
            self.assertFalse(response["success"])
            self.assertIn("destination group" if modification == "mapping" else "staging folder", response["error"])
            self.assertFalse(output.exists())
            if modification == "stage":self.assertEqual((stage / "keep").read_text(), "original")
        self.assertEqual(hashes(self.source), self.original)


if __name__ == "__main__":
    unittest.main()
