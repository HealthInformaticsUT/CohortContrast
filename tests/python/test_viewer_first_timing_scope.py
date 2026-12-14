"""Study loading must not confuse shared concept IDs across clinical families."""
import os
from pathlib import Path
import sys
import unittest
import numpy as np
import pandas as pd
from pandas.testing import assert_frame_equal
sys.path.insert(0,os.environ.get('COHORTCONTRAST_PYTHON',str(Path(__file__).resolve().parents[2]/'inst/python')))
from callbacks.data_loading import _summary_first_occurrence_column


class FirstTimingScopeTests(unittest.TestCase):
    def test_scoped_first_times_load_without_many_to_one_error_or_row_expansion(self):
        features=pd.DataFrame([dict(CONCEPT_ID='9007199254740993',HERITAGE=h,ABSTRACTION_LEVEL=level,OCCURRENCE=number)
            for h,level in [('visit_occurrence',-1),('visit_detail',-1),('visit_detail',1)] for number in [None,1,2]])
        first=pd.DataFrame([dict(CONCEPT_ID='9007199254740993',HERITAGE=h,ABSTRACTION_LEVEL=level,time_median=value)
            for h,level,value in [('visit_occurrence',-1,-89.),('visit_detail',-1,-70.),('visit_detail',1,-20.)]])
        before=features.copy(deep=True);source=first.copy(deep=True)
        for summary in [first,first.iloc[::-1]]:
            result=_summary_first_occurrence_column(features,summary)
            self.assertEqual(len(result),len(features))
            np.testing.assert_array_equal(result.MEDIAN_FIRST_OCCURRENCE,[-89.]*3+[-70.]*3+[-20.]*3)
            assert_frame_equal(result.drop(columns='MEDIAN_FIRST_OCCURRENCE'),features)
        assert_frame_equal(features,before);assert_frame_equal(first,source)

    def test_legacy_missing_scope_only_supplies_a_unique_family(self):
        features=pd.DataFrame([dict(CONCEPT_ID='1',HERITAGE='visit_detail',ABSTRACTION_LEVEL=level) for level in [-1,1]]+
            [dict(CONCEPT_ID='2',HERITAGE='procedure_occurrence',ABSTRACTION_LEVEL=-1)])
        legacy=pd.DataFrame([dict(CONCEPT_ID='1',time_median=3.),dict(CONCEPT_ID='2',time_median=7.)])
        result=_summary_first_occurrence_column(features,legacy)
        self.assertTrue(result.MEDIAN_FIRST_OCCURRENCE.iloc[:2].isna().all())
        self.assertEqual(result.MEDIAN_FIRST_OCCURRENCE.iloc[2],7.)

    def test_duplicate_identical_values_are_safe_but_conflicts_and_nulls_stay_missing(self):
        features=pd.DataFrame([dict(CONCEPT_ID=str(i),HERITAGE='measurement',ABSTRACTION_LEVEL=-1) for i in [1,2,3]])
        first=pd.DataFrame([dict(CONCEPT_ID=str(i),HERITAGE='measurement',ABSTRACTION_LEVEL=-1,time_median=value)
            for i,values in [(1,[2.,2.]),(2,[3.,9.]),(3,[4.,None])] for value in values])
        result=_summary_first_occurrence_column(features,first)
        self.assertEqual(result.MEDIAN_FIRST_OCCURRENCE.iloc[0],2.)
        self.assertTrue(result.MEDIAN_FIRST_OCCURRENCE.iloc[1:].isna().all())

    def test_missing_first_table_preserves_feature_rows_and_reports_unknown(self):
        features=pd.DataFrame([dict(CONCEPT_ID='1',MEDIAN_FIRST_OCCURRENCE=99)])
        result=_summary_first_occurrence_column(features,pd.DataFrame())
        self.assertEqual(len(result),1)
        self.assertTrue(result.MEDIAN_FIRST_OCCURRENCE.isna().all())


if __name__=='__main__':unittest.main()
