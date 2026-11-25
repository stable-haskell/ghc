# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Functional Word8#/Word16#/Word32# quotient/remainder; execution UNRUN.

The unchanged acceptance driver compiles this fixture with pinned native GHC
at -O0/-O1, then uses the ordinary installed native CLI and runs only the
copied JAR twice. All exact-stream, status, stderr, provenance, and cleanup
checks come from that driver. This is functional acceptance, not proof of a
captured JSTG shape or selected v1.13 worker. Zero divisors remain excluded.
"""
from __future__ import annotations

import importlib.util
import os
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
POOLS = (
    (8, ((0, 1), (1, 1), (7, 3), (255, 2), (200, 17), (128, 127))),
    (16, ((0, 1), (1, 1), (1000, 3), (65535, 2), (49152, 255), (32768, 32767))),
    (32, ((0, 1), (1, 1), (100000, 3), (0xFFFFFFFF, 2),
          (0x80000000, 0xFFFF), (0xFEDCBA98, 17))),
)


def _list_line(values: list[int]) -> bytes:
    return ("[" + ",".join(str(value) for value in values) + "]\n").encode("ascii")


def _expected_output() -> bytes:
    lines = []
    for width, pairs in POOLS:
        mask = (1 << width) - 1
        for operation in ("quot", "rem"):
            results = []
            for dividend, divisor in pairs:
                if not (0 <= dividend <= mask and 1 <= divisor <= mask):
                    raise ValueError("invalid or undefined sized Word input")
                quotient, remainder = divmod(dividend, divisor)
                if quotient * divisor + remainder != dividend or not 0 <= remainder < divisor:
                    raise AssertionError("independent unsigned Integer invariant")
                results.append(quotient if operation == "quot" else remainder)
            lines.append(_list_line(results))
    return b"".join(lines)


SPEC = importlib.util.spec_from_file_location(
    "async_stm_case_base_for_sized_word_quot_rem",
    ROOT / "tests/e2e/test_native_async_stm_thunk_pipeline.py")
assert SPEC is not None and SPEC.loader is not None
base = importlib.util.module_from_spec(SPEC)
sys.modules[SPEC.name] = base
SPEC.loader.exec_module(base)


class _SizedWordQuotRemCase(base._Case):
    definition_file = Path(__file__)
    label = "sized-word-quot-rem"
    fixture = ROOT / "native-hs/plan/fixtures/plan-sized-word-quot-rem/word8/Main.hs"
    fixture_sha256 = "d128f27f29605dbe9185aacdded6d70768317384a4ccf4c04f40ee18fc09b35f"
    expected_exact = _expected_output()
    required_markers = (
        "rawQuotWord8 dividend divisor = quotWord8# dividend divisor",
        "rawRemWord8 dividend divisor = remWord8# dividend divisor",
        "rawQuotWord16 dividend divisor = quotWord16# dividend divisor",
        "rawRemWord16 dividend divisor = remWord16# dividend divisor",
        "rawQuotWord32 dividend divisor = quotWord32# dividend divisor",
        "rawRemWord32 dividend divisor = remWord32# dividend divisor",
        "print [observeQ8 a b | (a,b) <- pairs8]",
        "print [observeR32 a b | (a,b) <- pairs32]",
    )
    jar_stem = "SizedWordQuotRem"
    expected_lines = 6
    lines_noun = "six"


class NativeSizedWordQuotRemPipeline(unittest.TestCase):
    CASE = _SizedWordQuotRemCase

    def test_defined_results(self) -> None:
        if os.environ.get("GHC_JVM_NATIVE_PLAN_LEASED") != "1":
            self.skipTest("UNRUN: requires the existing admitted native pipeline controller")
        base.NativeAsyncStmThunkPipeline.test_async_stm_atomically_thunk(self)


if __name__ == "__main__":
    unittest.main()
