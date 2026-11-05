# SPDX-License-Identifier: Apache-2.0
"""Statistics tests: fork statistics, paired ratios, block bootstrap, gates."""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

HARNESS = Path(__file__).resolve().parents[2] / "benchmarks" / "harness"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))

from statistics import (  # noqa: E402
    block_bootstrap_ci,
    classify_compare,
    drop_censored_blocks,
    fork_statistic,
    log_mean_ratio,
    paired_ratios,
)


class ForkStatisticTests(unittest.TestCase):
    def test_mean_of_fixed_iterations(self) -> None:
        self.assertAlmostEqual(fork_statistic([10.0, 20.0, 30.0]), 20.0)

    def test_empty_series_rejected(self) -> None:
        with self.assertRaises(ValueError):
            fork_statistic([])


class PairedRatioTests(unittest.TestCase):
    def test_ratios_pair_blocks(self) -> None:
        self.assertEqual(paired_ratios([20.0, 30.0], [10.0, 10.0]), [2.0, 3.0])

    def test_mismatched_lengths_rejected(self) -> None:
        with self.assertRaises(ValueError):
            paired_ratios([1.0], [1.0, 2.0])

    def test_log_mean_geometric_ratio(self) -> None:
        # exp(mean(log(2), log(8))) = exp(log(4)) = 4.
        self.assertAlmostEqual(log_mean_ratio([2.0, 8.0]), 4.0)

    def test_nonpositive_ratio_rejected(self) -> None:
        with self.assertRaises(ValueError):
            log_mean_ratio([1.0, 0.0])


class BlockBootstrapTests(unittest.TestCase):
    def test_ci_covers_point_estimate(self) -> None:
        ratios = [1.9, 2.1, 2.0, 1.8, 2.2, 2.05, 1.95, 2.0]
        point = log_mean_ratio(ratios)
        lo, hi = block_bootstrap_ci(ratios, seed=1234)
        self.assertLessEqual(lo, point)
        self.assertGreaterEqual(hi, point)
        self.assertLess(lo, hi)

    def test_resampling_is_deterministic_for_seed(self) -> None:
        ratios = [1.5, 2.5, 1.8, 2.2, 2.0, 1.9]
        first = block_bootstrap_ci(ratios, seed=99)
        second = block_bootstrap_ci(ratios, seed=99)
        self.assertEqual(first, second)

    def test_whole_blocks_are_resampled(self) -> None:
        # A degenerate skew: the interval must reflect block pairing, i.e.
        # resampling blocks of identical pairs keeps the ratio exact.
        ratios = [3.0] * 6
        lo, hi = block_bootstrap_ci(ratios, seed=7)
        self.assertAlmostEqual(lo, 3.0)
        self.assertAlmostEqual(hi, 3.0)

    def test_empty_input_rejected(self) -> None:
        with self.assertRaises(ValueError):
            block_bootstrap_ci([], seed=1)


class ClassificationTests(unittest.TestCase):
    def test_regression_above_threshold(self) -> None:
        self.assertEqual(classify_compare(1.06, 1.20), "regression")

    def test_improvement_below_threshold(self) -> None:
        self.assertEqual(classify_compare(0.70, 0.90), "improvement")

    def test_wide_interval_is_inconclusive(self) -> None:
        self.assertEqual(classify_compare(0.90, 1.30), "inconclusive")

    def test_boundary_is_inconclusive(self) -> None:
        self.assertEqual(classify_compare(1.05, 1.06), "inconclusive")


class CensoringTests(unittest.TestCase):
    def test_timeouts_are_right_censored(self) -> None:
        blocks = [
            {"ratio": 2.0, "censored": False},
            {"ratio": 30.0, "censored": True},
        ]
        complete, censored = drop_censored_blocks(blocks)
        self.assertEqual(len(complete), 1)
        self.assertEqual(censored, 1)
        # The censored timeout value must not leak into the complete mean.
        self.assertNotIn(30.0, [b["ratio"] for b in complete])


if __name__ == "__main__":
    unittest.main()
