"""Keep static-export setup failures actionable without launching a browser."""
import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from export_viewer_composite import export_viewer_composite


class PngExportSetupTests(unittest.TestCase):
    def test_renderer_failure_explains_versions_and_browser_prerequisite(self):
        with tempfile.TemporaryDirectory() as folder:
            study = Path(folder)
            pd.DataFrame([dict(
                CONCEPT_ID="1", CONCEPT_NAME="Synthetic condition",
                HERITAGE="condition_occurrence", patient_count=30,
                TARGET_SUBJECT_PREVALENCE=.3, CONTROL_SUBJECT_PREVALENCE=.1,
                PREVALENCE_DIFFERENCE_RATIO=3, time_min=0, time_max=50,
                time_median=20, time_q1=10, time_q3=30,
                time_kde_x="[]", time_kde_y="[]",
            )]).to_parquet(study / "concept_summaries.parquet")
            with patch("export_viewer_composite.pio.write_image",
                       side_effect=RuntimeError("Chrome not found")):
                with self.assertRaises(RuntimeError) as caught:
                    export_viewer_composite(dict(
                        study_path=str(study), output_path=str(study / "plot.png")
                    ))
            message = str(caught.exception)
            self.assertIn("installPythonDeps()", message)
            self.assertIn("Plotly >= 6.1.1", message)
            self.assertIn("Kaleido >= 1.0.0", message)
            self.assertIn("Chrome or Chromium", message)
            self.assertIn("BROWSER_PATH", message)
            self.assertIn("Chrome not found", message)
            self.assertFalse((study / "plot.png").exists())


if __name__ == "__main__":
    unittest.main()
