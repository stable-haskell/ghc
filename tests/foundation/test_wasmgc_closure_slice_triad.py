#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 29 Slot 5A (Class M) triad: WasmGC rec type-group closure layout.

`native-hs/wasmgc/` gains a canonical WasmGC `rec` type-group closure
encoding slice on top of the real MSTG-driven lowering
(`WasmGcClosureLayout` over `MstgToWasmGc.compileModule`, checked by
`WasmGcClosureSliceCheck` via `make check-wasmgc-closure-slice`):
FUN/CON/THUNK struct descriptors plus RTT/subtyping edges, the
`return_call`/`return_call_ref` tail-call census, LEB128/Wasm binary
section structural verification, and an external `wasmtime compile` /
`wasm-tools validate` probe when present on PATH.

Triad layout (INV-QUAL-007): regression tests pin the exact
failing-first reproducer (recursive `fib20` lowers to a leading `rec`
group with FUN index 0 / THUNK index 1 and tail recursion as
`return_call`); positive tests exercise valid general, boundary and
real-corpus shapes (mutual recursion, higher-order polymorphism with
element-segment coverage, thunk-sharing PAP shapes, all 12 canonical
programs, LEB128 round-trips); negative tests verify fail-closed
refusal (`verify-wasmgc:`) on an invalid rec-group supertype index,
cyclic subtyping, truncated Wasm magic, truncated LEB128/section
bytes, and an out-of-range local index.

INV-TEST-004: the slice lowers real MSTG 3.0 modules only. The layout
and check modules must not touch the hand-coded benchmark emitters
(`WasmGcLiveWasiEmitter` and friends) or neighbouring backends.
"""
from __future__ import annotations

import os
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

LAYOUT = ROOT / "native-hs" / "wasmgc" / "WasmGcClosureLayout.hs"
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcClosureSliceCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_closure_slice_triad.py")

REGRESSION_LINES = (
    "PASS regression/rec-group-closure-descriptors",
    "PASS regression/tail-recursion-return-call",
)

POSITIVE_LINES = (
    "PASS positive/recursion-mutual-even-odd",
    "PASS positive/higher-order-element-segment",
    "PASS positive/thunk-sharing-shape",
    "PASS positive/all-canonical-verify",
    "PASS positive/leb128-section-sizes",
)

NEGATIVE_LINES = (
    "PASS negative/invalid-rec-super-index",
    "PASS negative/cyclic-subtyping",
    "PASS negative/truncated-magic",
    "PASS negative/truncated-leb128-section",
    "PASS negative/out-of-range-local",
)

# Hand-coded benchmark emitters / neighbouring backends the slice must
# never import (INV-TEST-004 scope discipline).
FORBIDDEN_IMPORTS = (
    "WasmGcLiveWasiEmitter",
    "WasmGcLiveBenchCorpus",
    "WasmGcLiveNofibCorpus",
    "Llvm",
    "Clr",
    "InTreeMstgPipeline",
)


def run_slice_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-closure-slice"],
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=900,
    )


class WasmGcClosureSliceTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_slice_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_slice_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-closure-slice failed:\n" + self.output[-4000:],
        )

    def test_regression_rec_group_descriptors_pinned(self) -> None:
        """Failing-first reproducer: fib20 pins FUN(0)/THUNK(1) + return_call."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertRegex(
            self.output, r"recGroups=\d+ flatTypes=\d+ tailCalls=\d+"
        )

    def test_positive_valid_shapes_verify(self) -> None:
        """Valid recursion/polymorphism/PAP shapes compile and verify."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertIn("canonicalCount=12", self.output)

    def test_negative_plants_fail_closed(self) -> None:
        """Corrupt/truncated/out-of-range inputs refuse with verify-wasmgc:."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"closure-slice: 12/12 passed")

    def test_external_validators_reported(self) -> None:
        """wasmtime/wasm-tools run when present, SKIP otherwise (never fail)."""
        self.assertIn("INFO external/wasmtime:", self.output)
        self.assertIn("INFO external/wasm-tools:", self.output)

    def test_real_mstg_lowering_only(self) -> None:
        """No hand-coded benchmark emitters: INV-TEST-004 scope discipline."""
        for path in (LAYOUT, CHECK):
            with self.subTest(path=path.name):
                self.assertTrue(path.is_file(), msg=str(path))
                text = path.read_text(encoding="utf-8")
                self.assertTrue(
                    "compileModule" in text or "layoutClosureModule" in text,
                    msg="%s bypasses the real MSTG lowering" % path.name,
                )
                for forbidden in FORBIDDEN_IMPORTS:
                    self.assertNotIn(
                        forbidden,
                        text,
                        msg="%s leaks %s" % (path.name, forbidden),
                    )

    def test_makefile_target_wired(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-wasmgc-closure-slice:", text)
        self.assertIn("WasmGcClosureSliceCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:") and "check-wasmgc-closure-slice" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
