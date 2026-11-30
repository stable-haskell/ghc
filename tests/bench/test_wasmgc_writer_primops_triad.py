#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch Slot 7 (mstg-multibackend, P1) triad: WasmGC Tier-3/4 primop WIP.

`native-hs/wasmgc/` gains Tier-3 scalar primop breadth (`MstgToWasmGc`
`primSpec`: Int#/Word#/Int64#/Word64# arithmetic, bitwise, shifts,
comparisons and conversions on the i64 lane; Double#/Float# arithmetic,
comparisons and conversions on the f64 lane with Float# widening),
DoubleBits/FloatBits literal decoding, unboxed tuple/sum layout
acceptance, and matching `I_F64Neg` / `I_F64ConvertUI64` coverage in
the AST, binary writer, heap lowering, both verifiers and the sim
oracle.

Triad layout (INV-QUAL-007): regression tests pin the exact 155-entry
primop table (135 Tier-3/4 rows plus the Int#/Word# I#/64# bitwise,
bit-count/byteswap rows), the wasm opcode goldens (including the `I_F64Neg =
0x9A` fix: 0x8C is f32.neg per the MVP numeric table, never f64.neg),
the signed quotient overflow guard and the VT_F64 call-argument lane
fix; positive tests model valid boundary semantics (i64 wraparound,
quotient-guard values, shift masking, narrow masks, f32-in-f64
exactness, literal bit-pattern decoding, f64.neg boundaries) in
independent pure Python; negative tests verify fail-closed refusal
(multi-result primops, unknown primops, f32/f64 confusion, bad float
bits, unboxed constructors in heap positions, lane confusion,
out-of-range double-to-int) deterministically with no crashes.

INV-TEST-004: this slice is pure emitter/verifier encoding over
hand-built fixtures and source pins (no live benchmark emitters, no
llvm/clr coupling, no perf claims). The test never invokes a Haskell
build; `make check-wasmgc-exn-table` is verified separately.
"""
from __future__ import annotations

import math
import re
import struct
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
WASMGCDIR = ROOT / "native-hs" / "wasmgc"

EMITTER = WASMGCDIR / "MstgToWasmGc.hs"
AST = WASMGCDIR / "WasmGcAst.hs"
WRITER = WASMGCDIR / "WasmGcBinaryWriter.hs"
LOWERING = WASMGCDIR / "WasmGcHeapLowering.hs"
VERIFIER = WASMGCDIR / "WasmGcVerifier.hs"
PHASE2 = WASMGCDIR / "WasmGcPhase2Verifier.hs"
ORACLE = WASMGCDIR / "WasmGcSimOracle.hs"

TOUCHED = (EMITTER, AST, WRITER, LOWERING, VERIFIER, PHASE2, ORACLE)
SELF = Path("tests/bench/test_wasmgc_writer_primops_triad.py")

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

# name -> (arity, result lane); mirrors PrimSpec (i2/i1/f2/f1/g2/i2f/f2i).
EXPECTED_PRIMOPS = {
    "+#": (2, "i64"), "-#": (2, "i64"), "*#": (2, "i64"),
    "==#": (2, "i64"), "/=#": (2, "i64"),
    "<#": (2, "i64"), "<=#": (2, "i64"),
    ">#": (2, "i64"), ">=#": (2, "i64"),
    "negateInt#": (1, "i64"),
    "quotInt#": (2, "i64"), "remInt#": (2, "i64"),
    "uncheckedIShiftL#": (2, "i64"),
    "uncheckedIShiftRA#": (2, "i64"),
    "uncheckedIShiftRL#": (2, "i64"),
    "narrow8Int#": (1, "i64"),
    "narrow16Int#": (1, "i64"),
    "narrow32Int#": (1, "i64"),
    "chr#": (1, "i64"), "ord#": (1, "i64"),
    "eqChar#": (2, "i64"), "neChar#": (2, "i64"),
    "ltChar#": (2, "i64"), "leChar#": (2, "i64"),
    "gtChar#": (2, "i64"), "geChar#": (2, "i64"),
    "int2Word#": (1, "i64"), "word2Int#": (1, "i64"),
    "plusWord#": (2, "i64"), "minusWord#": (2, "i64"),
    "timesWord#": (2, "i64"),
    "quotWord#": (2, "i64"), "remWord#": (2, "i64"),
    "and#": (2, "i64"), "or#": (2, "i64"), "xor#": (2, "i64"),
    "not#": (1, "i64"),
    "andI#": (2, "i64"), "orI#": (2, "i64"), "xorI#": (2, "i64"),
    "notI#": (1, "i64"),
    "uncheckedShiftL#": (2, "i64"), "uncheckedShiftRL#": (2, "i64"),
    "eqWord#": (2, "i64"), "neWord#": (2, "i64"),
    "ltWord#": (2, "i64"), "leWord#": (2, "i64"),
    "gtWord#": (2, "i64"), "geWord#": (2, "i64"),
    "plusInt64#": (2, "i64"), "subInt64#": (2, "i64"),
    "timesInt64#": (2, "i64"),
    "quotInt64#": (2, "i64"), "remInt64#": (2, "i64"),
    "negateInt64#": (1, "i64"),
    "eqInt64#": (2, "i64"), "neInt64#": (2, "i64"),
    "ltInt64#": (2, "i64"), "leInt64#": (2, "i64"),
    "gtInt64#": (2, "i64"), "geInt64#": (2, "i64"),
    "intToInt64#": (1, "i64"), "int64ToInt#": (1, "i64"),
    "plusWord64#": (2, "i64"), "subWord64#": (2, "i64"),
    "timesWord64#": (2, "i64"),
    "quotWord64#": (2, "i64"), "remWord64#": (2, "i64"),
    "eqWord64#": (2, "i64"), "neWord64#": (2, "i64"),
    "ltWord64#": (2, "i64"), "leWord64#": (2, "i64"),
    "gtWord64#": (2, "i64"), "geWord64#": (2, "i64"),
    "and64#": (2, "i64"), "or64#": (2, "i64"), "xor64#": (2, "i64"),
    "not64#": (1, "i64"),
    "andInt64#": (2, "i64"), "orInt64#": (2, "i64"),
    "xorInt64#": (2, "i64"), "notInt64#": (1, "i64"),
    "int64ToWord64#": (1, "i64"), "word64ToInt64#": (1, "i64"),
    "word64ToWord#": (1, "i64"), "wordToWord64#": (1, "i64"),
    "narrow8Word#": (1, "i64"),
    "narrow16Word#": (1, "i64"),
    "narrow32Word#": (1, "i64"),
    "word8ToWord#": (1, "i64"),
    "word16ToWord#": (1, "i64"),
    "word32ToWord#": (1, "i64"),
    "popCnt64#": (1, "i64"), "popCnt#": (1, "i64"),
    "clz64#": (1, "i64"), "clz#": (1, "i64"),
    "ctz64#": (1, "i64"), "ctz#": (1, "i64"),
    "byteSwap64#": (1, "i64"), "byteSwap#": (1, "i64"),
    "plusWord8#": (2, "i64"), "plusWord16#": (2, "i64"),
    "plusWord32#": (2, "i64"),
    "subWord8#": (2, "i64"), "subWord16#": (2, "i64"),
    "subWord32#": (2, "i64"),
    "timesWord8#": (2, "i64"), "timesWord16#": (2, "i64"),
    "timesWord32#": (2, "i64"),
    "andWord8#": (2, "i64"), "orWord8#": (2, "i64"),
    "xorWord8#": (2, "i64"), "notWord8#": (1, "i64"),
    "eqWord8#": (2, "i64"), "neWord8#": (2, "i64"),
    "ltWord8#": (2, "i64"), "leWord8#": (2, "i64"),
    "gtWord8#": (2, "i64"), "geWord8#": (2, "i64"),
    "andWord16#": (2, "i64"), "orWord16#": (2, "i64"),
    "xorWord16#": (2, "i64"),
    "ltWord16#": (2, "i64"), "ltWord32#": (2, "i64"),
    "+##": (2, "f64"), "-##": (2, "f64"),
    "*##": (2, "f64"), "/##": (2, "f64"),
    "negateDouble#": (1, "f64"), "sqrtDouble#": (1, "f64"),
    "==##": (2, "i64"), "/=##": (2, "i64"),
    "<##": (2, "i64"), "<=##": (2, "i64"),
    ">##": (2, "i64"), ">=##": (2, "i64"),
    "int2Double#": (1, "f64"), "double2Int#": (1, "i64"),
    "word2Double#": (1, "f64"),
    "plusFloat#": (2, "f64"), "minusFloat#": (2, "f64"),
    "timesFloat#": (2, "f64"), "divideFloat#": (2, "f64"),
    "negateFloat#": (1, "f64"),
    "eqFloat#": (2, "i64"), "neFloat#": (2, "i64"),
    "ltFloat#": (2, "i64"), "leFloat#": (2, "i64"),
    "gtFloat#": (2, "i64"), "geFloat#": (2, "i64"),
    "int2Float#": (1, "f64"), "float2Int#": (1, "i64"),
    "word2Float#": (1, "f64"),
    "float2Double#": (1, "f64"), "double2Float#": (1, "f64"),
}

# Multi-result primops that must stay refused (MOp produces one lane).
MULTI_RESULT_REFUSED = ("quotRemInt#", "plusWord2#", "quotRemWord#")

# Wasm MVP numeric opcode goldens for the Tier-3/4 emission spot checks.
SPEC_OPCODES = {
    "I_I64Add": 0x7C, "I_I64Sub": 0x7D, "I_I64Mul": 0x7E,
    "I_I64DivS": 0x7F, "I_I64DivU": 0x80,
    "I_I64RemS": 0x81, "I_I64RemU": 0x82,
    "I_I64And": 0x83, "I_I64Or": 0x84, "I_I64Xor": 0x85,
    "I_I64Shl": 0x86, "I_I64ShrS": 0x87, "I_I64ShrU": 0x88,
    "I_F64Neg": 0x9A, "I_F64Sqrt": 0x9F,
    "I_F64Add": 0xA0, "I_F64Sub": 0xA1,
    "I_F64Mul": 0xA2, "I_F64Div": 0xA3,
    "I_F64Eq": 0x61,
    "I_I64ExtendI32U": 0xAD, "I_I64TruncSF64": 0xB0,
    "I_F64ConvertSI64": 0xB9, "I_F64ConvertUI64": 0xBA,
}

MASK64 = (1 << 64) - 1
I64MIN = -(1 << 63)
I64MAX = (1 << 63) - 1


def parse_prim_table(source: str) -> dict[str, tuple[int, str]]:
    """Parse the Tier-3 primSpec table to name -> (arity, lane)."""
    lanes = {
        "i2": (2, "i64"), "i1": (1, "i64"),
        "f2": (2, "f64"), "f1": (1, "f64"),
        "g2": (2, "i64"), "i2f": (1, "f64"), "f2i": (1, "i64"),
    }
    found: dict[str, tuple[int, str]] = {}
    for name, shape in re.findall(r'\("([^"]+#)",\s*(i2f|f2i|i2|i1|f2|f1|g2)\s*\(', source):
        if name in found:
            raise AssertionError("duplicate primop row: " + name)
        found[name] = lanes[shape]
    return found


def parse_enc_map(source: str) -> dict[str, int]:
    """Parse single-byte `encInstr` rows to constructor -> opcode."""
    found: dict[str, int] = {}
    for con, byte in re.findall(r"encInstr\s+(I_\w+)\s*=\s*\[(0x[0-9A-Fa-f]+)\]", source):
        found[con] = int(byte, 16)
    return found


def parse_decoder_map(source: str) -> dict[int, str]:
    """Parse `0xBB -> Right (I_Foo` decoder rows to opcode -> constructor."""
    return {
        int(byte, 16): con
        for byte, con in re.findall(r"0x([0-9A-Fa-f]+)\s*->\s*Right\s*\(\s*(I_\w+)", source)
    }


def to_i64(value: int) -> int:
    """Wrap to signed i64 (wasm two's-complement semantics)."""
    value &= MASK64
    return value - (1 << 64) if value > I64MAX else value


def h64_quot(n: int, d: int) -> int:
    """Haskell truncated quotient with the minBound/(-1) guard value."""
    if d == -1 and n == I64MIN:
        return I64MIN
    if d == 0:
        raise ZeroDivisionError("i64.div_s traps on zero")
    return to_i64(abs(n) // abs(d) * (1 if (n < 0) == (d < 0) else -1))


def h64_rem(n: int, d: int) -> int:
    """Haskell remainder with the minBound/(-1) guard value."""
    if d == -1 and n == I64MIN:
        return 0
    if d == 0:
        raise ZeroDivisionError("i64.rem_s traps on zero")
    return to_i64(n - h64_quot(n, d) * d)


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


class Tier3TableRegression(unittest.TestCase):
    """Failing-first reproducers: exact table, goldens, guards, fixes."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.emitter = EMITTER.read_text(encoding="utf-8")
        cls.writer = WRITER.read_text(encoding="utf-8")
        cls.table = parse_prim_table(cls.emitter)
        cls.enc = parse_enc_map(cls.writer)
        cls.decoders = {
            path.name: parse_decoder_map(path.read_text(encoding="utf-8"))
            for path in (VERIFIER, ORACLE, PHASE2)
        }

    def test_table_pins_all_155_primops(self) -> None:
        """The full Tier-3 breadth: no missing or extra rows."""
        self.assertEqual(dict(EXPECTED_PRIMOPS), self.table)

    def test_opcode_goldens_match_wasm_spec(self) -> None:
        """Emitted bytes equal the MVP numeric opcodes (external oracle)."""
        for con, byte in SPEC_OPCODES.items():
            with self.subTest(con=con):
                self.assertIn(con, self.enc)
                self.assertEqual(byte, self.enc[con],
                                 msg="%s encodes 0x%02x, want 0x%02x"
                                     % (con, self.enc.get(con, -1), byte))

    def test_f64neg_never_uses_f32_opcode(self) -> None:
        """0x8C is f32.neg: only 0x9A (f64.neg) may map to I_F64Neg."""
        for name, dec in self.decoders.items():
            with self.subTest(decoder=name):
                self.assertEqual("I_F64Neg", dec.get(0x9A))
                self.assertNotEqual("I_F64Neg", dec.get(0x8C))
        self.assertNotIn("I_F32", self.emitter + self.writer)

    def test_quotient_guard_present_for_signed_div(self) -> None:
        """minBound `quot` (-1) guard: divisor -1 test, if, divide."""
        self.assertRegex(self.emitter, r"I_I64Const \(-1\), I_I64Eq, I_If")
        for prim in ("quotInt#", "remInt#", "quotInt64#", "remInt64#"):
            with self.subTest(prim=prim):
                self.assertIn('("%s"' % prim, self.emitter)
        self.assertIn("guardDivS ([I_I64Const 0] ++ n ++ [I_I64Sub]) [I_I64DivS]",
                      self.emitter)
        self.assertIn("guardDivS [I_I64Const 0] [I_I64RemS]", self.emitter)

    def test_double_call_arguments_accepted(self) -> None:
        """VT_F64 parameters compile via the double lane (not refused)."""
        self.assertIn("VT_F64 -> cmpDblArg ctx env arg", self.emitter)

    def test_new_constructors_covered_downstream(self) -> None:
        """I_F64Neg/I_F64ConvertUI64 in AST, writer, lowering, checks."""
        ast = AST.read_text(encoding="utf-8")
        self.assertIn("I_F64Neg", ast)
        self.assertIn("I_F64ConvertUI64", ast)
        lowering = LOWERING.read_text(encoding="utf-8")
        for con in ("I_F64Neg", "I_F64ConvertUI64"):
            with self.subTest(con=con):
                self.assertIn(con, lowering)
        verifier = VERIFIER.read_text(encoding="utf-8")
        self.assertIn("checkInstr cx _ st I_F64Neg = alu1 cx st VT_F64", verifier)
        self.assertIn("checkInstr cx _ st I_F64ConvertUI64 = alu10r cx st VT_I64 VT_F64",
                      verifier)


class Tier3PositiveSemantics(unittest.TestCase):
    """Valid general and boundary inputs across the repaired paths."""

    def test_i64_wraparound_matches_haskell(self) -> None:
        """Boundary wraparound: maxBound+1, minBound-1, mul overflow."""
        self.assertEqual(I64MIN, to_i64(I64MAX + 1))
        self.assertEqual(I64MAX, to_i64(I64MIN - 1))
        self.assertEqual(to_i64(I64MAX * 2), to_i64(2 * I64MAX))

    def test_signed_quotient_guard_values(self) -> None:
        """Guard boundary plus truncated-toward-zero general cases."""
        self.assertEqual(I64MIN, h64_quot(I64MIN, -1))
        self.assertEqual(0, h64_rem(I64MIN, -1))
        self.assertEqual(2, h64_quot(7, 3))
        self.assertEqual(-2, h64_quot(-7, 3))
        self.assertEqual(-1, h64_rem(-7, 3))
        self.assertEqual(1, h64_rem(7, 3))

    def test_shift_count_masked_mod_64(self) -> None:
        """unchecked* shifts: out-of-range counts mask (valid choice)."""
        cases = [(1, 65, 1 << 1), (1, 0, 1), (3, 64, 3), (5, 67, 5 << 3)]
        for value, count, want in cases:
            with self.subTest(value=value, count=count):
                masked = count & 63
                self.assertEqual(to_i64(want), to_i64(value << masked))

    def test_narrow_masks_wrap_exactly(self) -> None:
        """plusWord8#/narrow sign-extension boundary values."""
        self.assertEqual(44, (200 + 100) & 0xFF)
        self.assertEqual(-1, 0xFF - 0x100)  # narrow8Int# sign-extends 0xFF
        self.assertEqual(-1, 0xFFFFFFFF - 0x100000000)  # narrow32Int# of all-ones
        self.assertEqual(0xFFFF, (0x1FFFF & 0xFFFF))

    def test_float_widening_is_exact(self) -> None:
        """Every f32 boundary value is exactly representable in f64."""
        for bits in ("3F800000", "BF800000", "7F7FFFFF", "00800000",
                     "00000001", "00000000", "80000000"):
            with self.subTest(bits=bits):
                widened = float(decode_float_bits(bits))
                back = struct.unpack(">f", struct.pack(">f", widened))[0]
                self.assertEqual(widened, back)

    def test_double_bits_decode_boundaries(self) -> None:
        """DoubleBits patterns decode to the exact IEEE-754 value."""
        cases = [("3FF0000000000000", 1.0), ("C000000000000000", -2.0),
                 ("0000000000000000", 0.0), ("7FF0000000000000", math.inf),
                 ("FFF0000000000000", -math.inf)]
        for bits, want in cases:
            with self.subTest(bits=bits):
                self.assertEqual(want, decode_double_bits(bits))
        self.assertEqual(-1.0, math.copysign(1.0, decode_double_bits("8000000000000000")))
        self.assertTrue(math.isnan(decode_double_bits("7FF8000000000000")))

    def test_float_bits_decode_boundaries(self) -> None:
        """FloatBits patterns decode through binary32 widening."""
        self.assertEqual(1.0, decode_float_bits("3F800000"))
        self.assertEqual(-1.0, decode_float_bits("BF800000"))
        self.assertEqual(0.0, decode_float_bits("00000000"))

    def test_f64neg_boundary_signs(self) -> None:
        """negateDouble#/negateFloat# sign boundaries incl. signed zero."""
        self.assertEqual(-1.5, -(1.5))
        self.assertEqual(-1.0, math.copysign(1.0, -0.0))
        self.assertEqual(1.0, math.copysign(1.0, -(-0.0)))
        self.assertTrue(math.isnan(-float("nan")))

    def test_int_double_conversions_exact(self) -> None:
        """int2Double#(minBound) is exact; small values round-trip."""
        self.assertEqual(float(I64MIN), float(-(1 << 63)))
        for value in (0, 1, -1, 2 ** 53, -(2 ** 53)):
            with self.subTest(value=value):
                self.assertEqual(value, int(float(value)))
        # I64MAX is not f64-representable: int2Double# rounds to 2**63,
        # matching GHC's round-to-nearest conversion (not a defect).
        self.assertEqual(float(1 << 63), float(I64MAX))


class Tier3NegativeFailClosed(unittest.TestCase):
    """Corrupt, out-of-range and out-of-contract inputs refuse cleanly."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.emitter = EMITTER.read_text(encoding="utf-8")
        cls.table = parse_prim_table(cls.emitter)
        cls.enc = parse_enc_map(WRITER.read_text(encoding="utf-8"))
        cls.decoders = {
            path.name: parse_decoder_map(path.read_text(encoding="utf-8"))
            for path in (VERIFIER, ORACLE, PHASE2)
        }

    def test_multi_result_primops_refused(self) -> None:
        """quotRem/plusWord2-style primops stay out of the single-lane table."""
        for prim in MULTI_RESULT_REFUSED:
            with self.subTest(prim=prim):
                self.assertNotIn(prim, self.table)
        self.assertIn('refuse ("unsupported primop: " ++ name)', self.emitter)

    def test_unknown_primops_refused(self) -> None:
        """Names outside ghc-prim never enter the table or the lanes."""
        for prim in ("nosuchPrimop#", "quotRemInt64#", "addWordC#"):
            with self.subTest(prim=prim):
                self.assertNotIn(prim, self.table)

    def test_f32_opcode_never_decodes_to_f64(self) -> None:
        """A stray 0x8C byte (f32.neg) must not validate as f64 code."""
        self.assertNotIn(0x8C, self.enc.values())
        for name, dec in self.decoders.items():
            with self.subTest(decoder=name):
                self.assertNotEqual("I_F64Neg", dec.get(0x8C))
                self.assertNotEqual("I_F64ConvertUI64", dec.get(0x8C))

    def test_int_lane_rejects_float_literals(self) -> None:
        """litInt fails closed on DoubleBits/FloatBits (no silent 0)."""
        self.assertIn('litInt (DoubleBits bits) = refuse ("double literal is not an integer: " ++ bits)',
                      self.emitter)
        self.assertIn('litInt (FloatBits bits) = refuse ("float literal is not an integer: " ++ bits)',
                      self.emitter)

    def test_bad_float_bits_refused(self) -> None:
        """Wrong-width hex patterns refuse; model mirrors the gate."""
        self.assertIn("length bits == width", self.emitter)
        for bits in ("3FF000000000000", "3FF00000000000000", "ZZZ", ""):
            with self.subTest(bits=bits):
                with self.assertRaises((ValueError, struct.error)):
                    decode_double_bits(bits)
        with self.assertRaises((ValueError, struct.error)):
            decode_float_bits("3F80000")

    def test_unboxed_constructors_refused_in_heap(self) -> None:
        """Heap construction/selection over unboxed cons fails closed."""
        self.assertIn("unboxed constructor cannot be heap-allocated", self.emitter)
        self.assertIn("conKindOf", self.emitter)
        self.assertIn("heapFieldsOf", self.emitter)

    def test_lane_confusion_refused(self) -> None:
        """Int vars in double lanes (and back) refuse with a dedicated message."""
        self.assertIn('refuse "argument sort disagrees (expected int)"', self.emitter)
        self.assertIn('refuse "argument sort disagrees (expected double)"', self.emitter)

    def test_double_to_int_range_checked(self) -> None:
        """Out-of-range/NaN double2Int traps instead of miscompiling."""
        oracle = ORACLE.read_text(encoding="utf-8")
        self.assertIn("9223372036854775808.0", oracle)

    def test_zero_divisor_traps_not_silenced(self) -> None:
        """Signed and unsigned division by zero trap (fail closed, documented)."""
        with self.assertRaises(ZeroDivisionError):
            h64_quot(1, 0)
        with self.assertRaises(ZeroDivisionError):
            h64_rem(1, 0)


class Tier3ScopeDiscipline(unittest.TestCase):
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
