# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Functional signed Int64# quotient/remainder acceptance; execution UNRUN.

Inside the existing admitted controller, run:
  python3 -B tests/e2e/test_native_int64_quot_rem_pipeline.py \
    NativeInt64QuotRemPipeline.test_defined_results -v

The unchanged driver compiles/runs the original fixture with pinned native
GHC at O0/O1, then the ordinary installed native CLI, then launches ONLY its
copied JAR twice. Exact full streams, status0, empty runtime stderr, source/
tool/profile bindings and owned cleanup are inherited. Outside an admitted
configuration the explicit skip is UNRUN, never acceptance; a configured
invocation with missing tools/profile fails through the maintained driver.

The fixed expected stream comes from independent unbounded Integer arithmetic,
not the lowering's signed-magnitude algorithm, JDK output or a cached program.
Raw zero divisors and minBound/-1 are excluded. Ordinary source compilation
proves functional behavior only: NOINLINE is not a captured-shape guarantee. Fresh JSTG and an
actual v1.13 receipt/selected worker remain separate qualification obligations;
native-plan selection also needs Muse's shared Int64QuotRem wiring.
"""
from __future__ import annotations

import importlib.util
import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MIN_INT, MAX_INT = -(1 << 63), (1 << 63) - 1
PAIRS = (
    (0, 1), (0, -1), (1, 1), (-1, 1), (1, -1), (-1, -1),
    (7, 3), (-7, 3), (7, -3), (-7, -3),
    (3, 7), (-3, 7), (3, -7), (-3, -7),
    (100, 7), (-100, 7), (100, -7), (-100, -7),
    (MIN_INT, 1), (MIN_INT, 3), (MIN_INT, -3),
    (MAX_INT, 1), (MAX_INT, -1), (MAX_INT, 3),
    (MIN_INT, MIN_INT), (MAX_INT, MIN_INT), (MIN_INT, MAX_INT),
)


def _expected_output() -> bytes:
    """Fixed 27-row source pool; quot truncates toward zero, rem follows x."""
    rows = []
    for dividend, divisor in PAIRS:
        if not (MIN_INT <= dividend <= MAX_INT and MIN_INT <= divisor <= MAX_INT):
            raise ValueError("operand outside signed Int64 source width")
        if divisor == 0 or (dividend, divisor) == (MIN_INT, -1):
            raise ValueError("undefined/unqualified raw division boundary")
        quotient = abs(dividend) // abs(divisor)
        if (dividend < 0) != (divisor < 0):
            quotient = -quotient
        remainder = dividend - quotient * divisor
        if not (MIN_INT <= quotient <= MAX_INT
                and quotient * divisor + remainder == dividend
                and abs(remainder) < abs(divisor)
                and (remainder == 0 or (remainder < 0) == (dividend < 0))):
            raise AssertionError("independent Integer quotient/remainder invariant")
        rows.append(f"({dividend},{divisor},{quotient},{remainder})\n".encode("ascii"))
    return b"".join(rows)


SPEC = importlib.util.spec_from_file_location(
    "async_stm_case_base_for_int64_quot_rem",
    ROOT / "tests/e2e/test_native_async_stm_thunk_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
base = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = base
SPEC.loader.exec_module(base)


class _Int64QuotRemCase(base._Case):
    definition_file = Path(__file__)
    label = "int64-quot-rem"
    fixture = ROOT / "native-hs/plan/fixtures/plan-int64-quot-rem/int64/Main.hs"
    fixture_sha256 = "aa17947c1cb2f67a221c90ef8241a988a932e64506c419631f8afe607c84f2e2"
    expected_exact = _expected_output()
    required_markers = (
        "rawQuotInt64 :: Int64# -> Int64# -> Int64#",
        "rawQuotInt64 x y = quotInt64# x y",
        "rawRemInt64 :: Int64# -> Int64# -> Int64#",
        "rawRemInt64 x y = remInt64# x y",
        "observe (x,y) = print (x,y,observeQuot x y,observeRem x y)",
        "pairs :: [(Int64, Int64)]",
        "main = mapM_ observe pairs",
    )
    jar_stem = "Int64QuotRem"
    expected_lines = 27
    lines_noun = "twenty-seven"


class NativeInt64QuotRemPipeline(unittest.TestCase):
    CASE = _Int64QuotRemCase

    def test_defined_results(self) -> None:
        if os.environ.get("GHC_JVM_NATIVE_PLAN_LEASED") != "1":
            self.skipTest("UNRUN: requires the existing admitted native pipeline controller")
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
