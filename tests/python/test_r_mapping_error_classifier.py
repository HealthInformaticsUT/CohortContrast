import importlib.util,json,os,subprocess,sys,unittest
from unittest.mock import patch
from pathlib import Path
if os.environ.get('CC_CLASSIFIER_MODULE'):
 spec=importlib.util.spec_from_file_location('measured_r_mapping',os.environ['CC_CLASSIFIER_MODULE']);module=importlib.util.module_from_spec(spec);spec.loader.exec_module(module)
else:
 sys.path.insert(0,str(Path(__file__).resolve().parents[2]/'inst/python'))
 from data import r_mapping as module
def stage(name):return 'COHORTCONTRAST_STAGE '+json.dumps(dict(stage=name,elapsed_seconds=1))+'\n'
class NativeErrorClassifierTests(unittest.TestCase):
 def error(self,stderr):
  completed=subprocess.CompletedProcess([],1,'',stderr)
  with patch.object(module,'_run_native',return_value=completed):
   with self.assertRaises(module.MappingBackendError) as caught:module._invoke(('Rscript','package','helper.R',''),{'action':'mapping','transaction':'a'*32},300)
  return caught.exception
 def test_real_startup_dependency_diagnostics_remain_actionable(self):
  for message in ('The R mapping backend requires jsonlite.','The R mapping backend requires the installed jsonlite dependency.'):
   error=self.error('Error: '+message+'\nExecution halted\n');self.assertIn('requires jsonlite',str(error));self.assertEqual(error.checkpoints,())
 def test_source_call_literal_is_not_a_dependency_diagnostic(self):
  text='Error in local({ : vector memory limit of 12.0 Gb reached\n  if (!requireNamespace("jsonlite")) stop("The R mapping backend requires the installed jsonlite dependency.")\nExecution halted\n'
  error=self.error(text);self.assertNotIn('requires jsonlite',str(error));self.assertIn('status 1',str(error));self.assertNotIn('vector memory',str(error));self.assertEqual(error.stderr,text)
 def test_completed_bootstrap_proves_dependency_already_loaded(self):
  text=stage('bootstrap')+stage('load_study')+'Error: The R mapping backend requires jsonlite.\nExecution halted\n'
  error=self.error(text);self.assertNotIn('requires jsonlite',str(error));self.assertEqual(error.last_stage,'load_study');self.assertIn('Diagnostic',str(error));self.assertEqual(error.stderr,text)
 def test_quoted_indented_or_extended_diagnostics_are_not_startup_lines(self):
  for text in ('  Error: The R mapping backend requires jsonlite.\n','"Error: The R mapping backend requires jsonlite."\n','Error: The R mapping backend requires jsonlite. extra clinical detail\n'):
   error=self.error(text);self.assertNotIn('requires jsonlite',str(error));self.assertNotIn('clinical detail',str(error))
 def test_live_completion_history_survives_long_native_error_output(self):
  text='Error in local({ : vector memory limit reached; source says requires jsonlite\n'
  script="import sys;sys.stderr.write("+repr(stage('bootstrap')+stage('load_study'))+");sys.stderr.flush();sys.stderr.write('x'*200000+"+repr(text)+");sys.stderr.flush();sys.exit(1)"
  completed=module._run_native([sys.executable,'-u','-c',script],env=os.environ.copy(),timeout=3,diagnostic_id='b'*32)
  self.assertEqual(module._checkpoints(completed.stderr),())
  self.assertEqual(completed.checkpoints[-1]['stage'],'load_study');self.assertLessEqual(len(completed.checkpoints),64)
  with patch.object(module,'_run_native',return_value=completed):
   with self.assertRaises(module.MappingBackendError) as caught:module._invoke(('Rscript','package','helper.R',''),{'action':'mapping'},3)
  self.assertEqual(caught.exception.last_stage,'load_study');self.assertNotIn('requires jsonlite',str(caught.exception));self.assertNotIn('vector memory',str(caught.exception))
 def test_live_timeout_history_survives_stderr_tail_rollover(self):
  script="import sys,time;sys.stderr.write("+repr(stage('bootstrap')+stage('load_study'))+");sys.stderr.flush();sys.stderr.write('x'*200000);sys.stderr.flush();time.sleep(2)"
  with self.assertRaises(subprocess.TimeoutExpired) as native:
   module._run_native([sys.executable,'-u','-c',script],env=os.environ.copy(),timeout=.3,diagnostic_id='c'*32)
  self.assertEqual(module._checkpoints(native.exception.stderr),());self.assertEqual(native.exception.checkpoints[-1]['stage'],'load_study')
  with patch.object(module,'_run_native',side_effect=native.exception):
   with self.assertRaises(module.MappingBackendError) as caught:module._invoke(('Rscript','package','helper.R',''),{'action':'mapping'},.3)
  self.assertEqual(caught.exception.last_stage,'load_study');self.assertIn('loading the complete study',str(caught.exception))
if __name__=='__main__':unittest.main()
