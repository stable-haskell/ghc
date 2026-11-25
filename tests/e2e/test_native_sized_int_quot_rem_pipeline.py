# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Functional Int8#/Int16#/Int32# quotient/remainder regression; execution UNRUN.

Inside the existing admitted controller, run:
  python3 -B tests/e2e/test_native_sized_int_quot_rem_pipeline.py \
    NativeSizedIntQuotRemPipeline.test_defined_results -v

Reuse the maintained _Case driver unchanged: fresh pinned native O0/O1
oracles, fresh ordinary installed source compilation, then ONLY the copied
JAR launched twice. Exact full streams/status0/empty runtime stderr and
source/tool/profile/owned-cleanup checks are inherited. An unconfigured skip
is UNRUN, never acceptance; configured missing prerequisites fail in the
maintained driver. No compiler/build/installer is silently supplied here.

The independent unbounded Python Integer oracle follows the fixed source
pools, with truncation toward zero and remainder sign following the dividend.
It does not use signed-magnitude lowering, machine wrap, JDK output or cached
program output. All raw zero and minimum-width/-1 cases are excluded.
A functional pass does NOT prove that any source worker selected a native
plan. NOINLINE is not a captured-shape guarantee; fresh JSTG and exact v1.13
selection/receipt evidence remain separate obligations, as does shared Muse
route/build integration. This wrapper changes no backend or RTS contract.
"""
from __future__ import annotations

import importlib.util
import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WIDTHS = (8, 16, 32)


def _pairs(width: int) -> tuple[tuple[int, int], ...]:
    """Fourteen original fixture rows, independently instantiated per width."""
    minimum, maximum = -(1 << (width - 1)), (1 << (width - 1)) - 1
    return (
        (0, 1), (7, 3), (-7, 3), (7, -3), (-7, -3), (3, 7),
        (minimum, 1), (minimum, 3), (minimum, -3), (maximum, 1),
        (maximum, -1), (maximum, 3), (minimum, minimum), (maximum, minimum),
    )


def _expected_output() -> bytes:
    rows = []
    for width in WIDTHS:
        minimum, maximum = -(1 << (width - 1)), (1 << (width - 1)) - 1
        for dividend, divisor in _pairs(width):
            if not (minimum <= dividend <= maximum and minimum <= divisor <= maximum):
                raise ValueError("operand outside signed source width")
            if divisor == 0 or (dividend, divisor) == (minimum, -1):
                raise ValueError("undefined/unqualified raw division boundary")
            quotient = abs(dividend) // abs(divisor)
            if (dividend < 0) != (divisor < 0):
                quotient = -quotient
            remainder = dividend - quotient * divisor
            if not (minimum <= quotient <= maximum
                    and quotient * divisor + remainder == dividend
                    and abs(remainder) < abs(divisor)
                    and (remainder == 0 or (remainder < 0) == (dividend < 0))):
                raise AssertionError("independent Integer quotient/remainder invariant")
            # Haskell Show prints a quoted String label and no tuple spaces.
            rows.append(
                f'("int{width}",{dividend},{divisor},{quotient},{remainder})\n'.encode("ascii"))
    return b"".join(rows)


SPEC = importlib.util.spec_from_file_location(
    "async_stm_case_base_for_sized_int_quot_rem",
    ROOT / "tests/e2e/test_native_async_stm_thunk_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
base = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = base
SPEC.loader.exec_module(base)


class _SizedIntQuotRemCase(base._Case):
    definition_file = Path(__file__)
    label = "sized-int-quot-rem"
    fixture = ROOT / "native-hs/plan/fixtures/plan-sized-int-quot-rem/int8/Main.hs"
    fixture_sha256 = "dcf9eaef320faa1a35fc4b78ea528c5f825b0a563c00a0fc55e34a956c10dfc6"
    expected_exact = _expected_output()
    required_markers = (
        "rawQuotInt8 x y = quotInt8# x y",
        "rawRemInt8 x y = remInt8# x y",
        "rawQuotInt16 x y = quotInt16# x y",
        "rawRemInt16 x y = remInt16# x y",
        "rawQuotInt32 x y = quotInt32# x y",
        "rawRemInt32 x y = remInt32# x y",
        "observeQuot8 (I8# x) (I8# y) = I8# (rawQuotInt8 x y)",
        "observeRem16 (I16# x) (I16# y) = I16# (rawRemInt16 x y)",
        "observeRem32 (I32# x) (I32# y) = I32# (rawRemInt32 x y)",
        "(pairs :: [(Int8,Int8)])",
        "(pairs :: [(Int16,Int16)])",
        "(pairs :: [(Int32,Int32)])",
    )
    jar_stem = "SizedIntQuotRem"
    expected_lines = 42
    lines_noun = "forty-two"


class NativeSizedIntQuotRemPipeline(unittest.TestCase):
    CASE = _SizedIntQuotRemCase

    def test_defined_results(self) -> None:
        if os.environ.get("GHC_JVM_NATIVE_PLAN_LEASED") != "1":
            self.skipTest("UNRUN: requires the existing admitted native pipeline controller")
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
