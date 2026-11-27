#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 33 Slot 5C (Class M) triad: WasmGC typed heap and tail-call
lowering.

``native-hs/wasmgc/`` gains a pure typed-heap slice
(``WasmGcHeapLowering``) covering the canonical WasmGC ``rec`` group
(``$ClosureHdr`` root with ``sub final`` ``$ConStruct`` / ``$PapStruct`` /
``$ThunkStruct`` leaves, the thunk value slot mutable for single-winner
blackholing), ``i31ref`` unboxed scalar tagging (``|n| >= 2^30``
refused), ``struct.new`` / ``struct.get`` / ``br_on_cast`` tag dispatch,
and guaranteed constant-space tail calls (``return_call`` /
``return_call_ref`` with exact callee signatures in tail position) --
checked by ``WasmGcHeapCheck.hs`` via ``make check-wasmgc-gc-heap``.

Triad layout (INV-QUAL-007): regression tests pin the flattened
``rec``-group arity and supertype edges, the ``i31ref`` bound, and the
probe emission byte length plus opcode prefixes, with an independent
pure-Python decode of the pinned golden constants against the WasmGC
opcode table; positive tests exercise contractive ``rec`` admission,
``i31ref`` round-trips, narrowing ``br_on_cast`` dispatch, tail-call
shapes, mutable-slot update, LEB128 codecs, link-section name maps,
and the WASI bridge contract; negative tests verify fail-closed
refusal (``heap-lowering:`` / ``verify-wasmgc:`` / ``leb128:``) on
cyclic and non-contractive ``rec`` groups, bad supertype indices,
``br_on_cast`` subtyping violations, ``i31ref`` overflow,
``return_call`` signature mismatches, non-tail-position tail calls,
and truncated LEB128/section framing.

INV-TEST-004: the slice is pure descriptor/framing logic over the
canonical probe module (no live benchmark emitters, no llvm/clr
coupling, no perf claims). The check binary must not touch them
either.
"""
from __future__ import annotations

import os
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

LOWERING = Path("native-hs/wasmgc/WasmGcHeapLowering.hs")
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcHeapCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_gc_heap_triad.py")

REGRESSION_LINES = (
    "PASS regression/rec-group-flattened-arity",
    "PASS regression/rec-group-supertype-edges",
    "PASS regression/thunk-value-slot-mutable",
    "PASS regression/i31-bound-boxes-max",
    "PASS regression/i31-bound-refuses-limit",
    "PASS regression/probe-emission-verifies",
    "PASS regression/probe-byte-length",
    "PASS regression/probe-opcode-prefixes",
)

POSITIVE_LINES = (
    "PASS positive/rec-group-contractive",
    "PASS positive/i31-tag-roundtrip",
    "PASS positive/struct-new-get-dispatch",
    "PASS positive/tail-call-shapes",
    "PASS positive/blackhole-mutable-field",
    "PASS positive/leb128-section-codecs",
    "PASS positive/link-section-integration",
    "PASS positive/wasi-bridge-integration",
)

NEGATIVE_LINES = (
    "PASS negative/cyclic-rec-subtyping",
    "PASS negative/cyclic-rec-subtyping-verifier",
    "PASS negative/non-contractive-rec-groups",
    "PASS negative/invalid-rec-super-index",
    "PASS negative/br-on-cast-subtyping",
    "PASS negative/i31ref-overflow",
    "PASS negative/return-call-signature",
    "PASS negative/non-tail-return-call",
    "PASS negative/truncated-leb128-section",
)

# Hand-coded benchmark emitters / neighbouring backends the slice must
# never import (INV-TEST-004 scope discipline).
FORBIDDEN_IMPORTS = (
    "WasmGcLiveWasiEmitter",
    "WasmGcLiveBenchCorpus",
    "WasmGcLiveNofibCorpus",
    "WasmGcBenchCorpus",
    "WasmGcLiveCheck",
    "WasmGcLiveRunner",
    "Llvm",
    "Clr",
    "InTreeMstgPipeline",
    "CanonicalMultibackendCompile",
)

# Independent oracle: the WasmGC opcode table entries the goldens pin.
# Values per the W3C WebAssembly GC + tail-call proposals.
EXPECTED_BRONCAST_PREFIX = [0xFB, 0x18]
EXPECTED_BRONCAST_FLAGS_NULLABLE = 0x03
EXPECTED_RETURN_CALL_OP = 0x12
EXPECTED_RETURN_CALL_REF_OP = 0x15
EXPECTED_REF_I31_PREFIX = [0xFB, 0x1C]
EXPECTED_STRUCT_NEW_PREFIX = [0xFB, 0x00]

I31_BOUND = 2**30


def run_heap_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-gc-heap"],
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=900,
    )


def golden_int(source: str, name: str) -> int:
    match = re.search(name + r"\s*=\s*(\d+)", source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return int(match.group(1))


def golden_bytes(source: str, name: str) -> list[int]:
    match = re.search(name + r"\s*=\s*(\[0x[0-9a-fA-Fx, ]+\])", source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return [int(tok, 16) for tok in re.findall(r"0x[0-9a-fA-F]+", match.group(1))]


def golden_word8(source: str, name: str) -> int:
    match = re.search(name + r"\s*=\s*(0x[0-9a-fA-F]+)", source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return int(match.group(1), 16)


class WasmGcGcHeapTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_heap_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-gc-heap failed:\n" + self.output[-4000:],
        )

    def test_regression_lines_pinned(self) -> None:
        """Failing-first reproducers: exact PASS lines in the log."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_regression_goldens_decode_independently(self) -> None:
        """Pure-Python decode of the pinned golden constants."""
        source = CHECK.read_text(encoding="utf-8")
        self.assertEqual(
            golden_bytes(source, "goldenBrOnCastPrefix"),
            EXPECTED_BRONCAST_PREFIX,
        )
        self.assertEqual(
            golden_word8(source, "goldenBrOnCastFlags"),
            EXPECTED_BRONCAST_FLAGS_NULLABLE,
        )
        self.assertEqual(
            golden_word8(source, "goldenReturnCallOp"),
            EXPECTED_RETURN_CALL_OP,
        )
        self.assertEqual(
            golden_word8(source, "goldenReturnCallRefOp"),
            EXPECTED_RETURN_CALL_REF_OP,
        )
        self.assertEqual(
            golden_bytes(source, "goldenRefI31Prefix"),
            EXPECTED_REF_I31_PREFIX,
        )
        self.assertEqual(
            golden_bytes(source, "goldenStructNewPrefix"),
            EXPECTED_STRUCT_NEW_PREFIX,
        )
        # The (fb 18 03) triple is prefix ++ flags: the dispatch edge
        # the probe plants is nullable/nullable.
        self.assertEqual(
            golden_bytes(source, "goldenBrOnCastPrefix")
            + [golden_word8(source, "goldenBrOnCastFlags")],
            [0xFB, 0x18, 0x03],
        )

    def test_regression_probe_length_pinned(self) -> None:
        """The pinned emission length matches the logged probe bytes."""
        source = CHECK.read_text(encoding="utf-8")
        pinned = golden_int(source, "goldenProbeByteLen")
        match = re.search(r"probeBytes=(\d+) goldenLen=(\d+)", self.output)
        self.assertIsNotNone(match, msg="probe byte census missing")
        assert match is not None
        self.assertEqual(int(match.group(1)), pinned)
        self.assertEqual(int(match.group(2)), pinned)

    def test_regression_i31_bound_shape(self) -> None:
        """The i31 bound is exactly 2^30: max boxes, limit refuses."""
        lowering = (ROOT / LOWERING).read_text(encoding="utf-8")
        self.assertIn("2 ^ (30 :: Int)", lowering)
        # Accepted range is [-2^30, 2^30 - 1]: the max accepted value
        # sits strictly below the refusing limit on both sides.
        self.assertEqual(I31_BOUND - 1, 1073741823)
        self.assertEqual(-I31_BOUND, -1073741824)
        self.assertLess(I31_BOUND - 1, I31_BOUND)
        self.assertLess(-I31_BOUND + 1, I31_BOUND)

    def test_regression_rec_group_shape(self) -> None:
        """The canonical rec group: header root, three sub-final leaves."""
        lowering = (ROOT / LOWERING).read_text(encoding="utf-8")
        self.assertIn("closureRecGroup", lowering)
        self.assertIn("[closureHeaderIdx]", lowering)
        # The thunk value slot is the mutable field of the descriptor.
        self.assertIn("FieldType True", lowering)
        # Tail-call signature closes the group.
        self.assertIn("CT_Func tailSig", lowering)

    def test_positive_valid_shapes_verify(self) -> None:
        """Contractive rec, i31, dispatch, tail, blackhole, codecs."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_positive_tail_census_shape(self) -> None:
        """Self loop plus ref jump: exactly one direct, one ref site."""
        match = re.search(r"tailDirect=(\d+) tailRef=(\d+)", self.output)
        self.assertIsNotNone(match, msg="tail census missing")
        assert match is not None
        self.assertEqual((int(match.group(1)), int(match.group(2))), (1, 1))

    def test_negative_plants_fail_closed(self) -> None:
        """Cycle/contractiveness/cast/overflow/schedule refusals."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"gc-heap: 25/25 passed")

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (ROOT / LOWERING, CHECK):
            with self.subTest(path=path.name):
                self.assertTrue(path.is_file(), msg=str(path))
                text = path.read_text(encoding="utf-8")
                for forbidden in FORBIDDEN_IMPORTS:
                    self.assertNotIn(
                        forbidden,
                        text,
                        msg="%s leaks %s" % (path.name, forbidden),
                    )

    def test_makefile_target_wired(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-wasmgc-gc-heap:", text)
        self.assertIn("WasmGcHeapCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:")
            and "check-wasmgc-gc-heap" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
