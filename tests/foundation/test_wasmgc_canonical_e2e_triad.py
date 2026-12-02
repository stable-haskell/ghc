#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 34 Slot 5A (Class M) triad: WasmGC canonical end-to-end
``.hs -> MSTG -> WasmGC`` structural & exception/heap parity.

``native-hs/wasmgc/`` gains a canonical end-to-end slice
(``WasmGcPipeline`` + ``WasmGcE2eBridge``, driven by
``WasmGcCanonicalE2eCheck.hs`` via ``make check-wasmgc-canonical-e2e``)
carrying real multi-function MSTG 3.0 programs (fibonacci,
tail-recursive sum, mutual tail recursion, algebraic tree
allocation, list allocation) through the stock 6-pass optimizer and
the real ``MstgToWasmGc`` compiler, linked with ``name`` /
``linking`` / ``reloc.CODE`` / ``reloc.DATA`` sections, and
parity-checked against the heap (``ConStruct`` + ``br_on_cast``,
``i31ref`` arithmetic), exception-tag (``tag`` table, ``try_table``,
``throw``), and WASI canonical-ABI (``utf8`` / ``result`` /
hostcap) descriptor slices.

Triad layout (INV-QUAL-007): regression tests pin the selected
program set, the tailsum tail-call census, the pinned GC/tail-call
opcode bytes, the tag-section id and throw opcode, the linked
tailsum byte length, and module/bytes summary agreement, with an
independent pure-Python decode of the pinned golden constants
against the WasmGC opcode table; positive tests exercise
per-program verification with intact ``main`` exports,
tail-recursion shapes, heap-probe parity, the exception table and
try/throw legs, the WASI string/result/hostcap legs, linked-section
round-trips, and the two-unit static-link merge; negative tests
verify fail-closed refusal (``heap-lowering:`` / ``verify-wasmgc:``
/ ``exn-dispatch:`` / ``e2e-pipeline:``) on mismatched subtyping
casts, cyclic and non-contractive ``rec`` groups, invalid
exception tag indices, corrupted LEB128 section lengths, missing
start/export symbols, and truncated linked bytes.

INV-TEST-004: the slice is pure descriptor/framing logic over the
canonical programs (no live benchmark emitters, no llvm/clr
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

PIPELINE = Path("native-hs/wasmgc/WasmGcPipeline.hs")
BRIDGE = Path("native-hs/wasmgc/WasmGcE2eBridge.hs")
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcCanonicalE2eCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_canonical_e2e_triad.py")

REGRESSION_LINES = (
    "PASS regression/e2e-program-selection",
    "PASS regression/tailsum-tail-census",
    "PASS regression/opcode-prefixes",
    "PASS regression/tag-section-id",
    "PASS regression/throw-opcode",
    "PASS regression/linked-length",
    "PASS regression/summary-agreement",
)

POSITIVE_LINES = (
    "PASS positive/program-fib20",
    "PASS positive/program-tailsum100000",
    "PASS positive/program-mutualEvenOdd",
    "PASS positive/program-adtTreeSum",
    "PASS positive/program-listMapFold",
    "PASS positive/tail-recursion-shapes",
    "PASS positive/heap-probe-parity",
    "PASS positive/exn-tag-table",
    "PASS positive/try-table-and-throw",
    "PASS positive/wasi-strings",
    "PASS positive/wasi-result",
    "PASS positive/wasi-hostcaps",
    "PASS positive/linked-sections-present",
    "PASS positive/linked-sections-roundtrip",
    "PASS positive/static-link-merge",
)

NEGATIVE_LINES = (
    "PASS negative/subtyping-cast-mismatch",
    "PASS negative/non-contractive-rec-group",
    "PASS negative/cyclic-rec-subtyping",
    "PASS negative/invalid-exn-tag-index",
    "PASS negative/corrupted-leb128-section-length",
    "PASS negative/truncated-linked-binary",
    "PASS negative/missing-start-export-symbol",
    "PASS negative/linear-memory-export-refused",
)

# Real multi-function MSTG programs the e2e slice must carry.
E2E_PROGRAMS = (
    "fib20",
    "tailsum100000",
    "mutualEvenOdd",
    "adtTreeSum",
    "listMapFold",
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
# Values per the W3C WebAssembly GC + tail-call + exception-handling
# proposals.
EXPECTED_BRONCAST_PREFIX = [0xFB, 0x18]
EXPECTED_BRONCAST_FLAGS_NULLABLE = 0x03
EXPECTED_RETURN_CALL_OP = 0x12
EXPECTED_RETURN_CALL_REF_OP = 0x15
EXPECTED_REF_I31_PREFIX = [0xFB, 0x1C]
EXPECTED_STRUCT_NEW_PREFIX = [0xFB, 0x00]
EXPECTED_TAG_SECTION_ID = 13
EXPECTED_THROW_OP = 0x08


def run_e2e_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-canonical-e2e"],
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


def golden_names(source: str, name: str) -> list[str]:
    match = re.search(name + r"\s*=\s*\[(.*?)\]", source, re.DOTALL)
    if match is None:
        raise AssertionError("golden %s not pinned in pipeline" % name)
    return re.findall(r'"([^"]+)"', match.group(1))


class WasmGcCanonicalE2eTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_e2e_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-canonical-e2e failed:\n" + self.output[-4000:],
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
        self.assertEqual(
            golden_int(source, "goldenTagSectionId"),
            EXPECTED_TAG_SECTION_ID,
        )
        self.assertEqual(
            golden_word8(source, "goldenThrowOp"),
            EXPECTED_THROW_OP,
        )
        # The (fb 18 03) triple is prefix ++ flags: the dispatch edge
        # the probe plants is nullable/nullable.
        self.assertEqual(
            golden_bytes(source, "goldenBrOnCastPrefix")
            + [golden_word8(source, "goldenBrOnCastFlags")],
            [0xFB, 0x18, 0x03],
        )

    def test_regression_program_selection(self) -> None:
        """The pinned program set matches the five canonical names."""
        pipeline = (ROOT / PIPELINE).read_text(encoding="utf-8")
        self.assertEqual(golden_names(pipeline, "canonicalE2eNames"), list(E2E_PROGRAMS))
        programs = (ROOT / "native-hs" / "wasmgc" / "WasmGcPrograms.hs").read_text(
            encoding="utf-8"
        )
        for name in E2E_PROGRAMS:
            with self.subTest(name=name):
                self.assertIn('"%s"' % name, programs)

    def test_regression_tailsum_census_pinned(self) -> None:
        """The tailsum tail-call census matches the pinned goldens."""
        source = CHECK.read_text(encoding="utf-8")
        want_direct = golden_int(source, "goldenTailsumDirect")
        want_ref = golden_int(source, "goldenTailsumRef")
        match = re.search(r"tailsumDirect=(\d+) tailsumRef=(\d+)", self.output)
        self.assertIsNotNone(match, msg="tailsum census missing")
        assert match is not None
        self.assertEqual((int(match.group(1)), int(match.group(2))), (want_direct, want_ref))
        # The pinned values: accumulator loop plus entry trampoline.
        self.assertEqual((want_direct, want_ref), (2, 0))

    def test_regression_linked_length_pinned(self) -> None:
        """The pinned linked length matches the logged sample."""
        source = CHECK.read_text(encoding="utf-8")
        pinned = golden_int(source, "goldenE2eLinkedLen")
        match = re.search(r"linkedLen=(\d+) goldenLen=(\d+)", self.output)
        self.assertIsNotNone(match, msg="linked length census missing")
        assert match is not None
        self.assertEqual(int(match.group(1)), pinned)
        self.assertEqual(int(match.group(2)), pinned)

    def test_positive_valid_shapes_verify(self) -> None:
        """Programs, tail shapes, heap/exn/WASI legs, link merge."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_positive_tail_census_shape(self) -> None:
        """Both tail programs lower to real return_call sites."""
        match = re.search(r"tailShapes tailsum=\((\d+),(\d+)\) mutual=\((\d+),(\d+)\)", self.output)
        self.assertIsNotNone(match, msg="tail shape census missing")
        assert match is not None
        tailsum = (int(match.group(1)), int(match.group(2)))
        mutual = (int(match.group(3)), int(match.group(4)))
        self.assertGreaterEqual(tailsum[0] + tailsum[1], 1)
        self.assertGreaterEqual(mutual[0] + mutual[1], 1)

    def test_positive_exn_type_count_sane(self) -> None:
        """The ambient type count covers both exception tags."""
        match = re.search(r"exnTypeCount=(\d+)", self.output)
        self.assertIsNotNone(match, msg="exn type count missing")
        assert match is not None
        self.assertGreaterEqual(int(match.group(1)), 2)

    def test_negative_plants_fail_closed(self) -> None:
        """Cast/contractiveness/tag/length/symbol/truncation refusals."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"e2e: 30/30 passed")

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (ROOT / PIPELINE, ROOT / BRIDGE, CHECK):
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
        self.assertIn("check-wasmgc-canonical-e2e:", text)
        self.assertIn("WasmGcCanonicalE2eCheck.hs", text)
        # The slice builds under the strict industrial-quality flags.
        target_block = text.split("check-wasmgc-canonical-e2e:")[1].split("\n\n")[0]
        for flag in ("-Wcompat", "-Wincomplete-uni-patterns", "-Wmissing-export-lists"):
            with self.subTest(flag=flag):
                self.assertIn(flag, target_block)
        # Regression: the cold 22-module --make build (MstgToWasmGc plus
        # the MSTG/JSTG stack) overruns a 180s single-threaded budget
        # (timeout KILL, Error 137), so the build step stays parallel
        # (-j4) with a 600s budget matching the other GHC --make gates.
        # The 180s run-step budget below is a test threshold and is
        # intentionally not pinned here.
        self.assertIn("--make -j4", target_block)
        build_line = next(
            line
            for line in target_block.splitlines()
            if "--make -j4" in line
        )
        self.assertIn("timeout -k 60 600", build_line)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:")
            and "check-wasmgc-canonical-e2e" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
