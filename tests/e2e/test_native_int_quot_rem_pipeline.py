# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Functional signed Int# quotient/remainder acceptance; execution UNRUN.

Inside the existing admitted controller, run:
  python3 -B tests/e2e/test_native_int_quot_rem_pipeline.py \
    NativeIntQuotRemPipeline.test_defined_results -v

The unchanged driver compiles/runs the original fixture with pinned native
GHC at O0/O1, then the ordinary installed native CLI, then launches ONLY its
copied JAR twice. Exact full streams, status0, empty runtime stderr, source/
tool/profile bindings and owned cleanup are inherited. Outside an admitted
configuration the explicit skip is UNRUN, never acceptance; a configured
invocation with missing tools/profile fails through the maintained driver.

The fixed expected stream comes from independent unbounded Integer arithmetic,
not the lowering's signed-magnitude algorithm, JDK output or a cached program.
Raw zero divisors and minBound/-1 are excluded. The fixture's raw-overflow
mode is NEVER requested here. Ordinary source compilation proves functional
behavior only: NOINLINE is not a captured-shape guarantee. Fresh JSTG and an
actual v1.13 receipt/selected worker remain separate qualification obligations;
the synthetic route checker also needs Muse's shared IntQuotRem wiring.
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
        if divisor == 0 or (dividend, divisor) == (MIN_INT, -1):
            raise ValueError("undefined/unqualified raw division boundary")
        quotient = abs(dividend) // abs(divisor)
        if (dividend < 0) != (divisor < 0):
            quotient = -quotient
        remainder = dividend - quotient * divisor
        if not (quotient * divisor + remainder == dividend
                and abs(remainder) < abs(divisor)
                and (remainder == 0 or (remainder < 0) == (dividend < 0))):
            raise AssertionError("independent Integer quotient/remainder invariant")
        rows.append(f"({dividend},{divisor},{quotient},{remainder})\n".encode("ascii"))
    return b"".join(rows)


SPEC = importlib.util.spec_from_file_location(
    "async_stm_case_base_for_int_quot_rem",
    ROOT / "tests/e2e/test_native_async_stm_thunk_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
base = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = base
SPEC.loader.exec_module(base)


class _IntQuotRemCase(base._Case):
    definition_file = Path(__file__)
    label = "int-quot-rem"
    fixture = ROOT / "native-hs/plan/fixtures/plan-int-quot-rem/int/Main.hs"
    fixture_sha256 = "fac373a76830e823a31691ec92408aa2674f79663af73f0f59019daba2d077da"
    expected_exact = _expected_output()
    required_markers = (
        "rawQuotInt x y = quotInt# x y",
        "rawRemInt x y = remInt# x y",
        "observe (x,y) = print (x,y,observeQuot x y,observeRem x y)",
        "[] -> mapM_ observe pairs",
    )
    jar_stem = "IntQuotRem"
    expected_lines = 27
    lines_noun = "twenty-seven"


class NativeIntQuotRemPipeline(unittest.TestCase):
    CASE = _IntQuotRemCase

    def test_defined_results(self) -> None:
        if os.environ.get("GHC_JVM_NATIVE_PLAN_LEASED") != "1":
            self.skipTest("UNRUN: requires the existing admitted native pipeline controller")
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
