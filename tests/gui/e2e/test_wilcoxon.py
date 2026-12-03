"""Regression cases for the Wilcoxon GUI fixture and numeric oracle."""

import tempfile
import unittest
from pathlib import Path

from wilcoxon import (OTHER, PAIR, SHORT, SPARSE, ZERO, make_wilcoxon_fixture,
                      numeric, rank_statistics, ranks_for, samples)


class WilcoxonFixtureTests(unittest.TestCase):
    def test_csv_and_complete_case_policies(self):
        with tempfile.TemporaryDirectory() as directory:
            first, second = (Path(directory) / file for file in ("one.csv", "two.csv"))
            make_wilcoxon_fixture(first)
            make_wilcoxon_fixture(second)
            self.assertEqual(first.read_bytes(), second.read_bytes())
        self.assertEqual([len(samples(pair, [pair])) for pair in (PAIR, OTHER)], [13, 12])
        self.assertEqual([len(samples(pair, [PAIR, OTHER])) for pair in (PAIR, OTHER)], [11, 11])
        self.assertEqual(len(samples(PAIR, [PAIR, OTHER, SPARSE])), 1)

    def test_ranks_and_short_exact_probability(self):
        positive, negative, zeros, _ = ranks_for(samples(ZERO, [ZERO]))
        self.assertEqual((positive, negative, zeros), ([], [], 13))
        positive, negative, zeros, counts = ranks_for(samples(SHORT, [SHORT]))
        self.assertEqual((positive, negative, zeros), ([1, 2, 3, 4], [], 0))
        values = rank_statistics(positive, negative, zeros, counts)
        self.assertEqual(values[:2], (10, .125))
        self.assertEqual(values[-1], 1)
        numeric("−2.43", -2.429)
        numeric("< .001", .0008)
        with self.assertRaises(AssertionError):
            numeric("−2.43", -2.42)


if __name__ == "__main__":
    unittest.main()
