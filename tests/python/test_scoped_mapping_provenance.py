import sys
import unittest
from pathlib import Path

import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "inst" / "python"))
from plots.composite import _mapping_lookup, _mapping_sources


class ScopedMappingProvenanceTests(unittest.TestCase):
    def test_domain_and_level_provenance_does_not_cross_visit_keys(self):
        history = pd.DataFrame([
            dict(NEW_CONCEPT_ID=9201, CONCEPT_NAME="Occurrence child", ABSTRACTION_LEVEL=-1, HERITAGE="visit_occurrence"),
            dict(NEW_CONCEPT_ID=9201, CONCEPT_NAME="Detail child", ABSTRACTION_LEVEL=-1, HERITAGE="visit_detail"),
            dict(NEW_CONCEPT_ID=9201, CONCEPT_NAME="Abstract child", ABSTRACTION_LEVEL=1, HERITAGE="visit_occurrence"),
        ])
        lookup = _mapping_lookup(history)
        self.assertEqual(_mapping_sources(lookup, "9201", "visit_occurrence", -1), ["Occurrence child"])
        self.assertEqual(_mapping_sources(lookup, 9201, "visit_detail", -1), ["Detail child"])
        self.assertEqual(_mapping_sources(lookup, 9201, "visit_occurrence", 1), ["Abstract child"])

    def test_legacy_unscoped_history_still_applies_without_domain_column(self):
        lookup = _mapping_lookup(pd.DataFrame([dict(NEW_CONCEPT_ID=9201.0, CONCEPT_NAME="Legacy child", ABSTRACTION_LEVEL=-1)]))
        self.assertEqual(_mapping_sources(lookup, 9201, "visit_detail", -1), ["Legacy child"])
        self.assertEqual(_mapping_sources(lookup, 9201, "visit_detail", 1), [])


if __name__ == "__main__":
    unittest.main()
