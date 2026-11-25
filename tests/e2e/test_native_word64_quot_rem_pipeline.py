# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Functional Word64# quotient/remainder pipeline; execution UNRUN.

The inherited case driver runs the exact maintained fixture at native GHC
-O0/-O1, then through the ordinary installed CLI, and launches only its copied
JAR twice. Exact output, status, empty runtime stderr, source/tool/profile
bindings, and owned cleanup are inherited. This checks functional behavior;
fresh capture and selected-worker receipts remain separate obligations.
Raw zero divisors are excluded because their primop behavior is undefined.
"""
from __future__ import annotations

import importlib.util
import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MASK64 = (1 << 64) - 1
PAIRS = (
    (0, 1), (0, MASK64), (1, 1), (7, 3), (3, 7), (100, 7),
    (MASK64, 1), (MASK64, 2), (MASK64, 3), (MASK64, MASK64),
    (1 << 63, 1), (1 << 63, 2), (1 << 63, 3), (1 << 63, 1 << 32),
    (MASK64, 1 << 63), ((1 << 63) - 1, MASK64),
    (0x0123456789ABCDEF, 0x0FEDCBA987654321),
    (0xFEDCBA9876543210, 17), (0xFFFFFFFF, 1 << 32),
    (1 << 32, 0xFFFFFFFF),
)


def _expected_output() -> bytes:
    rows = []
    for dividend, divisor in PAIRS:
        if not (0 <= dividend <= MASK64 and 1 <= divisor <= MASK64):
            raise ValueError("invalid or undefined Word64 input")
        quotient, remainder = divmod(dividend, divisor)
        if quotient * divisor + remainder != dividend or not 0 <= remainder < divisor:
            raise AssertionError("independent unsigned Integer invariant")
        rows.append(f"({dividend},{divisor},{quotient},{remainder})\n".encode("ascii"))
    return b"".join(rows)


SPEC = importlib.util.spec_from_file_location(
    "async_stm_case_base_for_word64_quot_rem",
    ROOT / "tests/e2e/test_native_async_stm_thunk_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
base = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = base
SPEC.loader.exec_module(base)


class _Word64QuotRemCase(base._Case):
    definition_file = Path(__file__)
    label = "word64-quot-rem"
    fixture = ROOT / "native-hs/plan/fixtures/plan-word64-quot-rem/word64/Main.hs"
    fixture_sha256 = "535815f95d4226f73d712fd7b6fb37215debd5851ef046c4ebcb9da5aa3aeae7"
    expected_exact = _expected_output()
    required_markers = (
        "rawQuotWord64 x y = quotWord64# x y",
        "rawRemWord64 x y = remWord64# x y",
        "observe (x,y) = print (x,y,observeQuot x y,observeRem x y)",
        "main = mapM_ observe pairs",
    )
    jar_stem = "Word64QuotRem"
    expected_lines = 20
    lines_noun = "twenty"


class NativeWord64QuotRemPipeline(unittest.TestCase):
    CASE = _Word64QuotRemCase

    def test_defined_results(self) -> None:
        if os.environ.get("GHC_JVM_NATIVE_PLAN_LEASED") != "1":
            self.skipTest("UNRUN: requires the existing admitted native pipeline controller")
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
