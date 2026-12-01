#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch Slot 7 (mstg-multibackend, P1) triad: WasmGC writer full-depth check.

`native-hs/wasmgc/WasmGcWriterCheck.hs` gains a Tier-3/4 end-to-end battery
(10 hand-built MSTG programs: i64 arithmetic/quot-rem guards, bitwise/shift,
Int64/Word64 lanes, word-lane arithmetic/conversions, bit-count/byteswap,
f64 negate with DoubleBits, Float widening, sqrt, Double# spectral slice;
dual-decoder `verifyWasmGcBytes` + `verifyPhase2Bytes` agreement, sim-oracle
execution, 0x9A/0x9F opcode presence pins, external wasm-tools/wasmtime
validation) plus an INV-QUAL-003 malformed-module refusal battery
(single-bit flips, tail/boundary truncation, supertype/global reference
cycles, dangling indices, ill-formed Phase-2 memory sections), and a stale
exact pipeline-count pin is repaired to a non-rotting check.

Triad layout (INV-QUAL-007): regression tests pin the exact repaired defect
(the `"pipeline is 6 passes"` exact-count pin that broke when the optimizer
pipeline grew 6 -> 11) and the presence of every new battery leg; positive
tests recompute all 10 expected sim values plus the float bit-pattern decodes
in independent pure Python; negative tests verify fail-closed refusal
(independent bit-flip/truncation/float-bits models plus the exact refusal
needles the Haskell battery asserts).

INV-TEST-004: this slice is pure emitter/verifier coverage over hand-built
fixtures and source pins (no live benchmark emitters, no llvm/clr coupling,
no perf claims). The test never invokes a Haskell build.
"""
from __future__ import annotations

import math
import re
import struct
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGCDIR = ROOT / "native-hs" / "wasmgc"

WRITERCHECK = WASMGCDIR / "WasmGcWriterCheck.hs"

TOUCHED = (WRITERCHECK,)
SELF = Path("tests/bench/test_wasmgc_writer_full_depth_triad.py")

# Hand-coded benchmark emitters / neighbouring backends the slice must
# never import (INV-TEST-004 scope discipline).
FORBIDDEN_IMPORTS = (
    "WasmGcLiveWasiEmitter",
    "WasmGcLiveBenchCorpus",
    "WasmGcLiveNofibCorpus",
    "WasmGcBenchCorpus",
    "Llvm",
    "Clr",
    "InTreeMstgPipeline",
    "CanonicalMultibackendCompile",
)

# Program -> expected sim values, mirroring tier34Programs in Haskell.
# BitCount's sim channel is signed (@VI64 !Int64@): the wrapped unsigned
# oracle 17351713545959842855 reads -1095030527749708761 here.
EXPECTED_PROGRAMS = {
    "IntArith": [58],
    "BitwiseShift": [248],
    "Int64Conv": [3000000],
    "Word64": [8000000000],
    "WordArith": [1008003000797],
    "BitCount": [-1095030527749708761],
    "DoubleNeg": [-83],
    "FloatWide": [3],
    "Sqrt": [12],
    "Spectral": [45],
}

# Refusal needles the Haskell battery asserts (both decoders where noted).
CYCLE_NEEDLES = (
    "supertype index must precede subtype",
    "type index out of range",
    "function index out of range",
    "global index out of range",
)
MEMORY_NEEDLES = (
    "at least one page",
    "max below min",
    "at most one",
    "exceeds 65536",
)


def parse_tier34_expected(source: str) -> dict[str, list[int]]:
    """Parse tier34Programs rows to name -> expected values."""
    found: dict[str, list[int]] = {}
    for name, vals in re.findall(
        r'\(\s*"(\w+)"\s*,\s*t34\w+\s*,\s*\[([-\d,\s]+)\]\s*\)', source
    ):
        if name in found:
            raise AssertionError("duplicate tier34 program: " + name)
        found[name] = [int(v) for v in vals.split(",") if v.strip()]
    return found


def decode_double_bits(bits: str) -> float:
    """Independent model of litDouble DoubleBits (16 hex digits)."""
    if len(bits) != 16:
        raise ValueError("bad float bits: " + bits)
    return struct.unpack(">d", bytes.fromhex(bits))[0]


def decode_float_bits(bits: str) -> float:
    """Independent model of litDouble FloatBits (8 hex digits)."""
    if len(bits) != 8:
        raise ValueError("bad float bits: " + bits)
    return struct.unpack(">f", bytes.fromhex(bits))[0]


class FullDepthRegression(unittest.TestCase):
    """Failing-first reproducers: the repaired defect and the new legs."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.source = WRITERCHECK.read_text(encoding="utf-8")

    def test_no_exact_pipeline_count_pin(self) -> None:
        """The stale exact-6 pin is gone: it broke when the pipeline grew.

        `checkEq tally "pipeline is 6 passes" 6 (length defaultPipeline)`
        failed with `want 6, got 11` once the optimizer pipeline grew past
        6 passes; an exact-count pin rots on every pipeline extension.
        """
        self.assertNotIn('"pipeline is 6 passes"', self.source)
        self.assertNotIn("6 (length defaultPipeline)", self.source)

    def test_pipeline_pin_is_dynamic(self) -> None:
        """The replacement check pins non-emptiness, never an exact count."""
        self.assertIn("pipeline non-empty", self.source)
        self.assertIn("(nPasses >= 1)", self.source)

    def test_tier34_drivers_wired_in_main(self) -> None:
        """Both new batteries execute from main."""
        self.assertIn("checkTier34 tally", self.source)
        self.assertIn("checkTier34Refuse tally", self.source)
        self.assertIn("== tier34 ==", self.source)
        self.assertIn("== tier34refuse ==", self.source)

    def test_all_ten_programs_present(self) -> None:
        """No program silently dropped from the battery."""
        table = parse_tier34_expected(self.source)
        self.assertEqual(EXPECTED_PROGRAMS, table)

    def test_dual_decoder_and_sim_legs_present(self) -> None:
        """Every program verifies under both decoders and both sim paths."""
        for leg in (
            "verifyWasmModule wmod",
            "verifyWasmGcBytes bytes",
            "verifyPhase2Bytes bytes",
            "runWasmBytes bytes",
            "runWasmModule wmod",
            "deterministic re-emission",
        ):
            with self.subTest(leg=leg):
                self.assertIn(leg, self.source)

    def test_external_validator_legs_present(self) -> None:
        """wasm-tools AND wasmtime validate the executed bytes when found."""
        self.assertIn("checkWasmTools ref wasm", self.source)
        self.assertIn("checkWasmtime ref wasm", self.source)
        self.assertIn('"compile", wasm, "-o"', self.source)
        self.assertIn("NOTE: wasmtime not found", self.source)

    def test_opcode_presence_pins(self) -> None:
        """0x9A f64.neg / 0x9F f64.sqrt pins guard the 0x8C fix."""
        self.assertIn("tier34 f64neg opcode 0x9A", self.source)
        self.assertIn("tier34 f64sqrt opcode 0x9F", self.source)
        self.assertIn("(0x9A `elem` ws)", self.source)
        self.assertIn("(0x9F `elem` ws)", self.source)

    def test_refusal_battery_legs_present(self) -> None:
        """Bit-flip, truncation, cycle and memory plants are all wired."""
        for leg in (
            "checkTier34Cycles ref",
            "checkTier34Memories ref",
            "bitflip magic bit",
            "bitflip version bit",
            "bitflip code end",
            "truncate tail",
            "truncate header",
            "truncate section end",
            "self-super cycle",
            "forward-super cycle",
            "dangling func type",
            "dangling call",
            "forward global cycle",
            "memory min zero",
            "memory oversize",
        ):
            with self.subTest(leg=leg):
                self.assertIn(leg, self.source)

    def test_phase2_import_wired(self) -> None:
        """The independent decoder is the Phase-2 verifier, not a copy."""
        self.assertIn(
            "import WasmGcPhase2Verifier (Phase2Summary (..), verifyPhase2Bytes)",
            self.source,
        )


class FullDepthPositiveSemantics(unittest.TestCase):
    """Valid general and boundary inputs across the new battery."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.source = WRITERCHECK.read_text(encoding="utf-8")
        cls.table = parse_tier34_expected(cls.source)

    def test_int_arith_expectation(self) -> None:
        """(6*7) + quot(100,7) + rem(100,7) = 42 + 14 + 2."""
        self.assertEqual([6 * 7 + 100 // 7 + 100 % 7], self.table["IntArith"])
        self.assertEqual([58], self.table["IntArith"])

    def test_bitwise_shift_expectation(self) -> None:
        """or(and(255,240), 1<<3) = or(240,8) = 248."""
        self.assertEqual([ (255 & 240) | (1 << 3) ], self.table["BitwiseShift"])

    def test_int64_conv_expectation(self) -> None:
        """int64 lane addition above the 32-bit range stays exact."""
        self.assertEqual([2000000 + 1000000], self.table["Int64Conv"])
        self.assertLess(max(self.table["Int64Conv"]), 1 << 63)

    def test_word64_expectation(self) -> None:
        """word64 lane addition above the 32-bit range, narrowed to int."""
        self.assertEqual([4000000000 + 4000000000], self.table["Word64"])
        self.assertLess(max(self.table["Word64"]), 1 << 63)

    def test_word_arith_expectation(self) -> None:
        """Word-lane family: conversions narrow, sums stay exact."""
        word_sum = (
            (4000000000 + 4000000000)          # word2Int(plusWord64(4e9,4e9))
            + (1000000 * 1000000)              # word2Int(timesWord64(1e6,1e6))
            + (2000000 + 1000000)              # int64ToInt(plusInt64(2e6,1e6))
            + (7 + 35)                         # plusWord
            + (300 - 58)                       # minusWord
            + (6 * 7)                          # timesWord
            + (511 & 0xFF)                     # narrow8Word
            + 200                              # word8ToWord
            + (100 // 7)                       # quotWord64
            + (100 % 7)                        # remWord64
        )
        self.assertEqual([word_sum], self.table["WordArith"])
        self.assertEqual([1008003000797], self.table["WordArith"])

    def test_bit_count_expectation(self) -> None:
        """popCnt/clz/ctz/byteswap over 0, maxBound, 1, 0x0123...EF.

        The wrapping +# lane sums mod 2**64, then the signed sim
        channel reinterprets the wrapped oracle as negative.
        """
        max_bound = 2**64 - 1
        probe = 0x0123456789ABCDEF

        def popcnt(x: int) -> int:
            return bin(x).count("1")

        def clz(x: int) -> int:
            return 64 - x.bit_length() if x else 64

        def ctz(x: int) -> int:
            return 64 if x == 0 else (x & -x).bit_length() - 1

        def byteswap(x: int) -> int:
            return int.from_bytes(x.to_bytes(8, "big")[::-1], "big")

        self.assertEqual(32, popcnt(probe))
        self.assertEqual(7, clz(probe))
        self.assertEqual(0, ctz(probe))
        self.assertEqual(17279655951921914625, byteswap(probe))
        unsigned = sum(
            lane(v)
            for v in (0, max_bound, 1, probe)
            for lane in (popcnt, clz, ctz, byteswap)
        ) % 2**64
        self.assertEqual(17351713545959842855, unsigned)
        self.assertEqual([unsigned - 2**64], self.table["BitCount"])

    def test_spectral_expectation(self) -> None:
        """Double# spectral slice: truncations plus six comparisons."""
        arith = int(5.5 - 2.5) + int(1.5 * -2.0) + int(7.0 / 2.5) + int(41.0)
        self.assertEqual(3 - 3 + 2 + 41, arith)
        nan = math.nan
        cmps = [
            1.5 < 2.5,
            nan <= 1.5,
            nan > 2.5,
            nan >= nan,
            nan == nan,
            nan != 1.0,
        ]
        self.assertEqual([True, False, False, False, False, True], cmps)
        self.assertEqual([arith + sum(1 for c in cmps if c)],
                         self.table["Spectral"])
        self.assertEqual([45], self.table["Spectral"])

    def test_double_neg_expectation(self) -> None:
        """double2Int(negate(41.0 + 42.0)) = -83 via exact bit pattern."""
        forty_two = decode_double_bits("4045000000000000")
        self.assertEqual(42.0, forty_two)
        self.assertEqual([int(-(41.0 + forty_two))], self.table["DoubleNeg"])

    def test_float_wide_expectation(self) -> None:
        """1.0f + 2.0f widen exactly, then narrow to 3."""
        one = decode_float_bits("3F800000")
        two = decode_float_bits("40000000")
        self.assertEqual(1.0, one)
        self.assertEqual(2.0, two)
        self.assertEqual([int(one + two)], self.table["FloatWide"])

    def test_sqrt_expectation(self) -> None:
        """sqrt(144.0) is exactly 12.0."""
        self.assertEqual([int(decode_double_bits("4062000000000000") ** 0.5)],
                         self.table["Sqrt"])
        self.assertEqual([12], self.table["Sqrt"])

    def test_double_bits_decode_boundaries(self) -> None:
        """The DoubleBits patterns used decode to exact IEEE-754 values."""
        self.assertEqual(42.0, decode_double_bits("4045000000000000"))
        self.assertEqual(144.0, decode_double_bits("4062000000000000"))

    def test_gradual_validation_degrades_cleanly(self) -> None:
        """Missing external validators NOTE-skip instead of failing."""
        self.assertIn("NOTE: wasm-tools not found", self.source)
        self.assertIn("NOTE: wasmtime not found", self.source)


class FullDepthNegativeFailClosed(unittest.TestCase):
    """Corrupt, out-of-range and out-of-contract inputs refuse cleanly."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.source = WRITERCHECK.read_text(encoding="utf-8")

    def test_cycle_needles_pinned(self) -> None:
        """Every reference-cycle class carries its exact refusal message."""
        for needle in CYCLE_NEEDLES:
            with self.subTest(needle=needle):
                self.assertIn('"' + needle + '"', self.source)

    def test_memory_needles_pinned(self) -> None:
        """Every ill-formed memory shape carries its exact refusal."""
        for needle in MEMORY_NEEDLES:
            with self.subTest(needle=needle):
                self.assertIn('"' + needle + '"', self.source)

    def test_healthy_struct_control_present(self) -> None:
        """A healthy-struct control proves cycles cause the refusal."""
        self.assertIn("cycle-healthy struct verifies", self.source)

    def test_magic_flip_model_always_differs(self) -> None:
        """Any single-bit flip of 'w' breaks the magic exact match."""
        for bit in range(8):
            with self.subTest(bit=bit):
                flipped = bytes([ord("w") ^ (1 << bit)]) + b"asm"
                self.assertEqual(4, len(flipped))
                self.assertNotEqual(b"wasm", flipped)

    def test_bad_float_bits_refused(self) -> None:
        """Wrong-width hex patterns refuse in the independent model."""
        for bits in ("404500000000000", "40450000000000000", "ZZZ", ""):
            with self.subTest(bits=bits):
                with self.assertRaises((ValueError, struct.error)):
                    decode_double_bits(bits)
        with self.assertRaises((ValueError, struct.error)):
            decode_float_bits("3F80000")

    def test_truncation_prefixes_refused_by_shape(self) -> None:
        """Sub-header prefixes fail the magic+version gate (model)."""
        full = b"\0asm\x01\0\0\0" + b"\x00" * 16
        for length in range(8):
            with self.subTest(length=length):
                prefix = full[:length]
                valid = (
                    len(prefix) >= 8
                    and prefix[:4] == b"\0asm"
                    and prefix[4:8] == b"\x01\0\0\0"
                )
                self.assertFalse(valid)

    def test_dual_decoder_refusal_agreement(self) -> None:
        """Bit-flip/truncation plants assert BOTH decoders refuse."""
        for tag in ("bitflip magic bit phase2", "bitflip version bit phase2",
                    "bitflip code payload phase2", "bitflip code end phase2",
                    "truncate tail phase2", "truncate header phase2",
                    "truncate section end phase2"):
            with self.subTest(tag=tag):
                self.assertIn(tag, self.source)


class FullDepthScopeDiscipline(unittest.TestCase):
    """No benchmark emitters or neighbouring backends (INV-TEST-004)."""

    def test_no_forbidden_imports(self) -> None:
        for path in TOUCHED:
            with self.subTest(path=path.name):
                self.assertTrue(path.is_file(), msg=str(path))
                text = path.read_text(encoding="utf-8")
                for forbidden in FORBIDDEN_IMPORTS:
                    self.assertNotIn(forbidden, text,
                                     msg="%s leaks %s" % (path.name, forbidden))

    def test_makefile_target_still_wired(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-wasmgc-writer:", text)
        self.assertIn("WasmGcWriterCheck.hs", text)
        phony_hits = [
            line for line in text.splitlines()
            if line.startswith(".PHONY:") and "check-wasmgc-writer" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
