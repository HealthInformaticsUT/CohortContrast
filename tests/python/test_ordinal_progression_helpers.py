"""Progression search and charts preserve clinical scope and true occurrence ranks."""

import json
from pathlib import Path
import sys
import unittest

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst/python"))
from callbacks.demographics_helpers import _build_ordinal_dropdown_options, _create_ordinal_demographics_figures


class OrdinalProgressionHelperTests(unittest.TestCase):
    def row(self, occurrence=1, **values):
        return dict(CONCEPT_ID="9007199254740993", CONCEPT_NAME="Repeated concept",
                    HERITAGE="visit_occurrence", ABSTRACTION_LEVEL=-1,
                    OCCURRENCE=occurrence, IS_ORDINAL=False, patient_count=10,
                    age_mean=50., male_proportion=.4, **values)

    def context(self, rows):
        return {"ordinal_summaries": pd.DataFrame(rows), "demo": {"age_mean": 45.}}

    def test_public_occurrence_controls_sorted_axes_without_ordinal_flags(self):
        context = self.context([self.row(10), self.row(2), self.row(1)])
        before = context["ordinal_summaries"].copy(deep=True)
        options, selected = _build_ordinal_dropdown_options(context)
        self.assertEqual(len(options), 1)
        self.assertEqual(json.loads(selected.removeprefix("family:")), ["9007199254740993", "-1", "visit_occurrence"])
        age, sex = _create_ordinal_demographics_figures(context, selected)
        self.assertEqual(list(age.data[0].x), [1, 2, 10])
        self.assertEqual(list(sex.data[0].x), [1, 2, 10])
        pd.testing.assert_frame_equal(context["ordinal_summaries"], before)

    def test_identical_ids_and_names_remain_distinct_by_domain_and_level(self):
        rows = [self.row(), dict(self.row(), HERITAGE="visit_detail", age_mean=60.),
                dict(self.row(), ABSTRACTION_LEVEL=1, age_mean=70.),
                dict(self.row(), CONCEPT_ID="9007199254740992", age_mean=80.)]
        context = self.context(rows)
        options, _ = _build_ordinal_dropdown_options(context)
        self.assertEqual(len({option["value"] for option in options}), 4)
        self.assertTrue(any("visit_detail / level -1" in option["label"] for option in options))
        self.assertTrue(any("visit_occurrence / level 1" in option["label"] for option in options))
        for option in options:
            cid, level, heritage = json.loads(option["value"].removeprefix("family:"))
            source = next(row for row in rows if row["CONCEPT_ID"] == cid
                          and str(row["ABSTRACTION_LEVEL"]) == level and row["HERITAGE"] == heritage)
            age, _ = _create_ordinal_demographics_figures(context, option["value"])
            self.assertEqual(age.data[0].y[0], source["age_mean"])

    def test_legacy_cid_selection_requires_one_unambiguous_family(self):
        one = self.context([self.row(2)])
        age, _ = _create_ordinal_demographics_figures(one, "9007199254740993")
        self.assertEqual(list(age.data[0].x), [2])
        ambiguous = self.context([self.row(), dict(self.row(), HERITAGE="visit_detail")])
        age, sex = _create_ordinal_demographics_figures(ambiguous, "9007199254740993")
        for figure in (age, sex):
            self.assertFalse(figure.data)
            self.assertTrue(any("domain and abstraction level" in annotation.text for annotation in figure.layout.annotations))
        for value in ("unknown", 'family:["unknown","-1","visit_occurrence"]', "family:invalid"):
            age, sex = _create_ordinal_demographics_figures(one, value)
            self.assertFalse(age.data)
            self.assertFalse(sex.data)

    def test_legacy_synthetic_id_uses_original_and_ordinal_alias(self):
        rows = []
        for number in (1, 2):
            row = self.row(number)
            del row["OCCURRENCE"]
            row.update(CONCEPT_ID=f"12_{number}", ORIGINAL_CONCEPT_ID="12", ORDINAL=number,
                       IS_ORDINAL=True, CONCEPT_NAME=f"Legacy {number}{'st' if number == 1 else 'nd'}")
            rows.append(row)
        context = self.context(rows)
        options, selected = _build_ordinal_dropdown_options(context)
        self.assertEqual(json.loads(selected.removeprefix("family:"))[0], "12")
        self.assertTrue(options[0]["label"].startswith("Legacy —"))
        age, _ = _create_ordinal_demographics_figures(context, "12")
        self.assertEqual(list(age.data[0].x), [1, 2])

    def test_all_marker_is_authoritative_and_single_projected_nth_is_not_reranked(self):
        row = dict(self.row(None), ORDINAL=7, IS_ORDINAL=True)
        self.assertEqual(_build_ordinal_dropdown_options(self.context([row])), ([], None))
        context = self.context([row, self.row(10)])
        _, selected = _build_ordinal_dropdown_options(context)
        age, sex = _create_ordinal_demographics_figures(context, selected)
        self.assertEqual(list(age.data[0].x), [10])
        self.assertEqual(list(sex.data[0].x), [10])

    def test_sex_progression_omits_intervals_and_preserves_zero_and_missing_percentages(self):
        context = self.context([
            dict(self.row(1), male_proportion=0., male_ci_low=0., male_ci_high=0.),
            dict(self.row(2), male_proportion=.5, male_ci_low=np.nan, male_ci_high=np.nan, patient_count=100000),
            dict(self.row(3), age_mean=np.nan, male_proportion=np.nan)])
        _, selected = _build_ordinal_dropdown_options(context)
        _, sex = _create_ordinal_demographics_figures(context, selected)
        self.assertEqual(list(sex.data[0].x), [1, 2])
        self.assertEqual(list(sex.data[0].y), [0., 50.])
        self.assertEqual(list(sex.data[1].y), [100., 50.])
        for trace in sex.data:
            self.assertFalse(trace.to_plotly_json().get("error_y"))

    def test_withheld_support_is_not_advertised_as_zero(self):
        context = self.context([dict(self.row(), patient_count=np.nan)])
        options, _ = _build_ordinal_dropdown_options(context)
        self.assertIn("n=unavailable", options[0]["label"])
        self.assertNotIn("n=0", options[0]["label"])

    def test_conflicting_same_family_rank_is_not_merged_into_an_estimate(self):
        context = self.context([self.row(1), dict(self.row(1), age_mean=99.), self.row(2)])
        _, selected = _build_ordinal_dropdown_options(context)
        age, sex = _create_ordinal_demographics_figures(context, selected)
        self.assertEqual(list(age.data[0].x), [2])
        self.assertEqual(list(sex.data[0].x), [2])


if __name__ == "__main__":
    unittest.main()
