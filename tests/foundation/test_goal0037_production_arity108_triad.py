#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 arity108 triad: flattened fields in datacon descriptors.

Regression: unpack_sums_8's BoxS has one unpacked unboxed-sum field
(# Int | Char #). Post-unarise that slot reaches the emitted
application as two flattened arguments (tag slot + merged payload
slot, reps [int, lifted]), but conRef emitted the pre-unarise
dataConRepArity (1) beside the flattened FieldReps, so the capture
lint refused the module: "constructor arity disagrees with field
reps". The lint is sound and unchanged; the producer now counts
each known slot's expansion max(0, len(primReps)-1) on top of the
declared rep arity.
Positive (+): ordinary, void, erased/coercion, tuple-field,
payloadless-sum and mixed flattened shapes satisfy
len(fieldReps) <= rep_arity with the exact expected arity.
Negative (-): an unknown slot representation still records the
fail-closed diagnostic with zero invented expansion, and the lint
predicate itself still refuses reps-longer-than-arity and negative
arity descriptors. Source-level: no compiler run is needed to
discriminate the producer arithmetic from the lint invariant.
"""
from __future__ import annotations
import re, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
STG = (ROOT / "native-hs/mstg/StgToMstg.hs").read_text()
LINT = (ROOT / "native-hs/mstg/MstgLint.hs").read_text()

def conref_region() -> str:
    start = STG.index("conRef :: DataCon")
    return STG[start:STG.index("\ntyConRef ::", start)]

def flattened_arity(rep_arity: int, slot_primrep_lens: list[int]) -> int:
    # Independent model of the producer contract (GHC unarise):
    # declared slots + per-slot expansion beyond the first lane.
    return rep_arity + sum(max(0, n - 1) for n in slot_primrep_lens)

def lint_mismatch(arity: int, n_reps: int) -> bool:
    # Mirror of MstgLint.arityLayoutMismatch for FieldReps rows.
    return arity < 0 or n_reps > arity

class RegressionTest(unittest.TestCase):
    def test_regression_boxs_unpacked_sum_field(self):
        # BoxS: rep_arity 1, one slot expanding to [int, lifted].
        self.assertTrue(lint_mismatch(1, 2))  # old descriptor refused
        arity = flattened_arity(1, [2])
        self.assertEqual(arity, 2)
        self.assertFalse(lint_mismatch(arity, 2))
    def test_regression_producer_emits_expanded_arity(self):
        region = conref_region()
        self.assertIn("max 0 (length rs - 1)", region)
        self.assertIn("(fromIntegral (dataConRepArity dc) + fromIntegral extraArity)", region)
        self.assertNotRegex(region, r"MstgDataCon cid tc \(fromIntegral \(dataConTag dc\)\) "
                                     r"\(fromIntegral \(dataConRepArity dc\)\) shape")

class PositiveTest(unittest.TestCase):
    CASES = [  # (name, declared rep_arity, slot primrep lengths, expected arity)
        ("ordinary", 2, [1, 1], 2),
        ("nullary", 0, [], 0),
        ("boxs_sum_field", 1, [2], 2),
        ("wide_sum_field", 1, [3], 3),
        ("tuple_field", 1, [3], 3),
        ("payloadless_sum_field", 1, [1], 1),   # BoxEnum: tag slot only
        ("void_field", 1, [0], 1),              # logical/erased slot kept
        ("erased_coercions", 2, [], 2),         # HRefl-shaped base kept
        ("mixed_slots", 3, [2, 0, 1], 4),
    ]
    def test_positive_flattened_shapes_satisfy_lint(self):
        for name, rep_arity, lens, expected in self.CASES:
            with self.subTest(name=name):
                arity = flattened_arity(rep_arity, lens)
                self.assertEqual(arity, expected)
                self.assertFalse(lint_mismatch(arity, sum(lens)))
    def test_positive_producer_keeps_flattened_physical_reps(self):
        region = conref_region()
        self.assertIn("FieldReps (concatMap fst fields)", region)
        self.assertIn("Just rs -> do", region)
        self.assertIn("fs <- mapM repJ rs", region)
    def test_positive_unboxed_layouts_unchanged(self):
        region = conref_region()
        self.assertIn('pure (UnboxedLayout "tuple", 0)', region)
        self.assertIn('pure (UnboxedLayout "sum", 0)', region)

class NegativeTest(unittest.TestCase):
    def test_negative_unknown_slot_representation_fails_closed(self):
        region = conref_region()
        self.assertIn('failWith ("constructor field representation '
                      'not known: " ++ k) >> pure ([], 0)', region)
    def test_negative_lint_not_eased(self):
        self.assertIn("toInteger (length reps) > arity", LINT)
        self.assertIn("arity < 0 ||", LINT)
        self.assertIn("constructor arity disagrees with field reps", LINT)
    def test_negative_malformed_descriptors_still_refused(self):
        self.assertTrue(lint_mismatch(1, 2))
        self.assertTrue(lint_mismatch(-1, 0))
        self.assertTrue(lint_mismatch(0, 1))

if __name__ == "__main__":
    unittest.main()
