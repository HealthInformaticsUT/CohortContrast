"""A disclosed timing aggregate cannot replace withheld comparison statistics."""
import json
import logging
import os
from pathlib import Path
import sys
import tempfile
import unittest

import diskcache
import numpy as np
import pandas as pd

PYTHON_DIR = Path(os.environ.get("COHORTCONTRAST_PYTHON",
    str(Path(__file__).resolve().parents[2] / "inst" / "python")))
sys.path.insert(0, str(PYTHON_DIR))
from callbacks.data_loading import register_data_loading_callbacks
from data.loader import load_parquet_files
from data.occurrence_metrics import calculate_median_first_occurrence, calculate_ordinal_medians


class CallbackApp:
    def __init__(self):
        self.callbacks = {}

    def callback(self, *args, **kwargs):
        def register(function):
            self.callbacks[function.__name__] = function
            return function
        return register


class SummaryMissingStatisticsTests(unittest.TestCase):
    def test_matched_privacy_nulls_survive_loading_and_callback_without_invented_ratio(self):
        with tempfile.TemporaryDirectory(prefix="cc-summary-statistics-") as temporary:
            root = Path(temporary)
            folder = root / "summary"
            folder.mkdir()
            keys = dict(CONCEPT_ID=["101", "102"],
                CONCEPT_NAME=["Common target with rare controls", "Known zero controls"],
                ABSTRACTION_LEVEL=[-1, -1], HERITAGE=["drug_exposure", "drug_exposure"])
            # The first concept has 60/80 target patients and 1/80 controls.
            # R comparisonFeatureSummary(minCellCount=5) withholds the entire
            # comparison row because the actual control count is below five.
            # Ordinary all-record timing can still be supported by 60 targets.
            timing = pd.DataFrame(dict(**keys, patient_count=[60, 16], time_count=[60, 16],
                TARGET_SUBJECT_PREVALENCE=[.75, .2], CONTROL_SUBJECT_PREVALENCE=[5/80, 0.],
                PREVALENCE_DIFFERENCE_RATIO=[12., 100.], time_min=[0., 0.], time_max=[50., 45.],
                time_q1=[12., 11.], time_median=[23., 22.], time_q3=[35., 33.],
                time_kde_x=["[]", "[]"], time_kde_y=["[]", "[]"]))
            timing["OCCURRENCE"] = pd.array([pd.NA, pd.NA], dtype="Int64")
            authoritative = pd.DataFrame(dict(**keys,
                TARGET_SUBJECT_COUNT=[np.nan, 16.], CONTROL_SUBJECT_COUNT=[np.nan, 0.],
                TARGET_SUBJECT_PREVALENCE=[np.nan, .2], CONTROL_SUBJECT_PREVALENCE=[np.nan, 0.],
                PREVALENCE_DIFFERENCE_RATIO=[np.nan, 100.], CHI2Y=[np.nan, 1.],
                CHI2Y_P_VALUE=[np.nan, .001], LOGITTEST=[np.nan, 0.], LOGITTEST_P_VALUE=[np.nan, np.nan]))
            authoritative["OCCURRENCE"] = timing.OCCURRENCE.copy()
            timing.to_parquet(folder / "concept_summaries.parquet", index=False)
            authoritative.to_parquet(folder / "data_features_summary.parquet", index=False)
            (folder / "metadata.json").write_text(json.dumps(dict(mode="summary", occurrence_mode="all",
                min_cell_count=5, demographics=dict(target_patients=80, control_patients=80))))

            loaded = load_parquet_files(folder)["concept_summaries"]
            withheld = loaded.loc[loaded.CONCEPT_ID == "101"].iloc[0]
            self.assertEqual(withheld.time_median, 23.)
            for field in ("TARGET_SUBJECT_COUNT", "CONTROL_SUBJECT_COUNT", "TARGET_SUBJECT_PREVALENCE",
                          "CONTROL_SUBJECT_PREVALENCE", "PREVALENCE_DIFFERENCE_RATIO",
                          "CHI2Y", "CHI2Y_P_VALUE", "LOGITTEST", "LOGITTEST_P_VALUE"):
                self.assertTrue(pd.isna(withheld[field]), field)

            app = CallbackApp()
            cache = diskcache.Cache(str(root / "cache"))
            try:
                register_data_loading_callbacks(app, data_dir=root, cache_store=cache,
                    loaded_parquet_data_store={}, dashboard_show_state_store={},
                    build_help_tab_content_fn=lambda: "Help", logger_obj=logging.getLogger(__name__),
                    calculate_median_first_occurrence_fn=calculate_median_first_occurrence,
                    calculate_ordinal_medians_fn=calculate_ordinal_medians,
                    apply_filters_to_data_fn=lambda *args: None,
                    filter_ordinal_concepts_for_filtered_mains_fn=lambda *args: None,
                    show_ordinals_for_active_mains_fn=lambda *args: None,
                    hide_ordinals_for_active_mains_fn=lambda *args: None)
                result = app.callbacks["load_study_data"]("summary", [0,100], [0,100], None, [], "test")
                records = app.callbacks["commit_study_data"](result, "summary")[1]
            finally:
                cache.close()
            by_id = {str(row["CONCEPT_ID"]): row for row in records}
            withheld = by_id["101"]
            self.assertEqual(withheld["MEDIAN_TIME_TO_EVENT"], 23.)
            self.assertTrue(pd.isna(withheld["TARGET_SUBJECT_PREVALENCE_PCT"]))
            self.assertTrue(pd.isna(withheld["PREVALENCE_DIFFERENCE_RATIO"]))
            self.assertTrue(pd.isna(withheld["PREVALENCE_DIFFERENCE_RATIO_DISPLAY"]))
            self.assertTrue(pd.isna(withheld["CHI2Y_P_VALUE"]))
            self.assertTrue(pd.isna(withheld["LOGITTEST_P_VALUE"]))
            known = by_id["102"]
            self.assertEqual(known["CONTROL_SUBJECT_PREVALENCE"], 0.)
            self.assertEqual(known["TARGET_SUBJECT_PREVALENCE_PCT"], 20.)
            self.assertEqual(known["PREVALENCE_DIFFERENCE_RATIO_DISPLAY"], 100.)
            self.assertEqual(known["CHI2Y_P_VALUE"], .001)


if __name__ == "__main__":
    unittest.main()
