"""Regression checks for the fixture and contingency reference."""

import csv
from pathlib import Path
import tempfile
import unittest

from scenarios import (COLUMNS, PAIRS, ROWS, VALUES, contingency_cases,
                       contingency_reference, numeric_fixture, percent)


class ScenarioTests(unittest.TestCase):
    def test_numeric_fixture_and_display_precision(self):
        with tempfile.TemporaryDirectory() as temporary:
            fixture = Path(temporary) / "fixture.csv"
            numeric_fixture(fixture)
            with fixture.open(newline="", encoding="utf-8") as file:
                rows = list(csv.DictReader(file))
        self.assertEqual(len(rows), 83)
        self.assertEqual([int(row["NumericLow"]) for row in rows[:-2]], VALUES)
        self.assertEqual([row["NumericLow"] for row in rows[-2:]], ["", ""])
        self.assertEqual(percent(23, 81), "28.4%")
        self.assertEqual(percent(81, 81), "100.0%")

    def test_reference_preserves_unused_levels_and_excludes_missing_pairs(self):
        reference = contingency_reference(PAIRS, ROWS, COLUMNS)
        self.assertEqual(reference["total"], 7)
        self.assertEqual(reference["row_totals"], {"A": 3, "B": 4, "UnusedRow": 0})
        self.assertEqual(reference["column_totals"], {"X": 3, "Y": 4, "UnusedColumn": 0})
        self.assertEqual(reference["cells"][0], {
            "row": "A", "column": "X", "observed": 2, "expected": 9 / 7,
            "row_proportion": 2 / 3, "column_proportion": 2 / 3,
            "total_proportion": 2 / 7,
        })
        empty = reference["cells"][-1]
        self.assertEqual(empty["observed"], 0)
        self.assertEqual(empty["expected"], 0)
        self.assertIsNone(empty["row_proportion"])
        self.assertIsNone(empty["column_proportion"])

    def test_expected_counts_are_a_nominal_option(self):
        nominal, ordinal = contingency_cases()
        self.assertIn("exp", nominal["options"])
        self.assertNotIn("exp", ordinal["options"])
        self.assertEqual(nominal["steps"], ordinal["steps"])


if __name__ == "__main__":
    unittest.main()
