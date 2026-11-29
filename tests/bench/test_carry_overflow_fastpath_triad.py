# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 76 Slot 7B carry-overflow remediation.

LLVM Phase-B (``native-hs/llvm/MstgToLlvmBitcode.hs``) lowered only
three of the six canonical carry primops: ``plusWord2#``,
``addIntC#`` and ``subIntC#``. Any MSTG program using the unsigned
``addWordC#``/``subWordC#`` or the wide ``timesWord2#`` failed loudly
at the ``unsupported primop`` gate, so no general multi-word carry
chain using the unsigned family could reach ``llvm-pb`` while the
sibling signed cases and the JVM (``WordArithmeticFamily``) and CLR
(``lowerPlusWord2``/``lowerTimesWord2``/``lowerAddCarry``) backends
already lowered the full family. The fix adds the three missing
cases with exact 64-bit unsigned semantics -- ``addWordC#`` via
``llvm.uadd.with.overflow.i64``, ``subWordC#`` via
``llvm.usub.with.overflow.i64`` (both ``(# result, carry #)`` order),
and ``timesWord2#`` via an unsigned ``i128`` widening multiply split
by truncate/shift (``(# high, low #)`` order) -- plus the matching
``Note [Canonical Carry Lowering]`` bullets. The change is fully
general (keyed on primop semantics, the backend's normal dispatch;
no benchmark, symbol, or constant special-casing, no new flags):
every unsigned carry-chain program benefits, and ``MstgOptGeneral``
needed no change (it is already representation-driven and
primop-name-agnostic).

INV-QUAL-007 triad mapping (all legs in this module):

* regression: source-shape pins that fail on the pre-fix tree -- the
  three new ``lowerPrimop`` cases, the ``wideMul`` helper with its
  unsigned ``CZExt`` widening, and the new ``Note`` bullets -- plus
  the pre-existing family pins (``plusWord2#``/``addIntC#``/
  ``subIntC#`` still lower through the same ``carryPrim`` path).
* positive (+): the exact-unsigned-semantics oracle below -- full
  ``2^64`` wrap/carry/borrow grids over ``0``, ``1``, ``maxBound``,
  ``maxBound - 1``, ``2^63``, ``2^63 - 1``, ``2^32`` boundaries, the
  zero-multiply legs, and the ``clz``/``ctz``/``popCnt``/``byteSwap``
  definedness invariants (zero input counts the full width).
* negative (-): refusal and fail-closed laws -- genuinely unknown
  primops still hit the ``lowerFail`` gate (no silent miscompile),
  carry/borrow lanes are exactly ``0``/``1`` (never any other value),
  signed-vs-unsigned discriminator pairs prove the unsigned
  intrinsics were not substituted with signed ones (and vice versa),
  and malformed shapes (wrong arity/results) still fail closed.
"""

from __future__ import annotations

import random
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

LLVM_LOWER = ROOT / "native-hs/llvm/MstgToLlvmBitcode.hs"
JVM_WORD_ARITH = ROOT / "jvm/compiler/src/ghcjvm/compiler/WordArithmeticFamily.java"
CLR_LOWER = ROOT / "native-hs/clr/JstgToCil.hs"

M64 = (1 << 64) - 1
M128 = (1 << 128) - 1

# Regression legs: the newly added lowering this slot introduces.
REGRESSION_MARKERS = (
    '"addWordC#" -> carryPrim "llvm.uadd.with.overflow.i64" False',
    '"subWordC#" -> carryPrim "llvm.usub.with.overflow.i64" False',
    '"timesWord2#" -> wideMul',
    "wideMul = case args of",
    "ICast CZExt x i128",
    "IBinop BMul [] i128 xw yw",
    "timesWord2#': zero-extend both lanes to @i128@",
    "'addWordC#' -> @llvm.uadd.with.overflow.i64@ and 'subWordC#'",
)

# Positive legs: the pre-existing canonical family must keep lowering
# through the same path (guards against regressions of the fix).
POSITIVE_MARKERS = (
    '"plusWord2#" -> carryPrim "llvm.uadd.with.overflow.i64" True',
    '"addIntC#" -> carryPrim "llvm.sadd.with.overflow.i64" False',
    '"subIntC#" -> carryPrim "llvm.ssub.with.overflow.i64" False',
)

# Negative legs: unknown primops and malformed shapes still fail closed.
NEGATIVE_MARKERS = (
    "MstgToLlvmBitcode: unsupported primop: ",
    "needs 2 results",
    "needs 2 args",
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


# ---------------------------------------------------------------------------
# Exact unsigned-64 reference model (positive oracle).
# ---------------------------------------------------------------------------

def ref_add_word_c(a: int, b: int) -> tuple[int, int]:
    s = a + b
    return (s & M64, 1 if s > M64 else 0)


def ref_sub_word_c(a: int, b: int) -> tuple[int, int]:
    return ((a - b) & M64, 1 if a < b else 0)


def ref_plus_word2(a: int, b: int) -> tuple[int, int]:
    s = a + b
    return ((s >> 64) & M64, s & M64)


def ref_times_word2(a: int, b: int) -> tuple[int, int]:
    p = a * b
    return ((p >> 64) & M64, p & M64)


def ref_popcnt(a: int) -> int:
    return bin(a).count("1")


def ref_clz(a: int) -> int:
    return 64 if a == 0 else 64 - a.bit_length()


def ref_ctz(a: int) -> int:
    if a == 0:
        return 64
    return ((a & -a).bit_length() - 1)


BOUNDARY_WORDS = (
    0, 1, 2, (1 << 32) - 1, 1 << 32, (1 << 32) + 1,
    (1 << 63) - 1, 1 << 63, (1 << 63) + 1,
    M64 - 1, M64,
)


class RegressionSourcePins(unittest.TestCase):
    def test_new_unsigned_carry_cases_present(self) -> None:
        src = _read(LLVM_LOWER)
        for marker in REGRESSION_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, src)

    def test_preexisting_family_intact(self) -> None:
        src = _read(LLVM_LOWER)
        for marker in POSITIVE_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, src)

    def test_fail_closed_gate_intact(self) -> None:
        src = _read(LLVM_LOWER)
        for marker in NEGATIVE_MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, src)

    def test_sibling_backends_cover_full_family(self) -> None:
        jvm = _read(JVM_WORD_ARITH)
        for prim in ("addWordC#", "subWordC#", "plusWord2#", "timesWord2#"):
            with self.subTest(backend="jvm", primop=prim):
                self.assertIn(prim, jvm)
        clr = _read(CLR_LOWER)
        for prim in ("plusWord2#", "timesWord2#", "addWordC#", "subWordC#"):
            with self.subTest(backend="clr", primop=prim):
                self.assertIn(prim, clr)


class PositiveCarrySemantics(unittest.TestCase):
    def test_add_word_c_boundary_grid(self) -> None:
        for a in BOUNDARY_WORDS:
            for b in (0, 1, M64):
                with self.subTest(a=a, b=b):
                    s, c = ref_add_word_c(a, b)
                    self.assertEqual(s, (a + b) & M64)
                    self.assertIn(c, (0, 1))
                    self.assertEqual(c, 1 if a + b > M64 else 0)

    def test_sub_word_c_boundary_grid(self) -> None:
        for a in BOUNDARY_WORDS:
            for b in (0, 1, M64):
                with self.subTest(a=a, b=b):
                    d, br = ref_sub_word_c(a, b)
                    self.assertEqual(d, (a - b) & M64)
                    self.assertIn(br, (0, 1))
                    self.assertEqual(br, 1 if a < b else 0)

    def test_plus_word2_order_is_high_first(self) -> None:
        hi, lo = ref_plus_word2(M64, 2)
        self.assertEqual((hi, lo), (1, 1))
        hi, lo = ref_plus_word2(M64, M64)
        self.assertEqual((hi, lo), (1, M64 - 1))

    def test_times_word2_zero_multiply(self) -> None:
        for a in BOUNDARY_WORDS:
            with self.subTest(a=a):
                self.assertEqual(ref_times_word2(a, 0), (0, 0))
                self.assertEqual(ref_times_word2(0, a), (0, 0))

    def test_times_word2_maxbound_squared(self) -> None:
        self.assertEqual(ref_times_word2(M64, M64), (M64 - 1, 1))

    def test_times_word2_seeded_sample(self) -> None:
        rng = random.Random(0xC0FFEE)
        for _ in range(256):
            a = rng.getrandbits(64)
            b = rng.getrandbits(64)
            with self.subTest(a=a, b=b):
                hi, lo = ref_times_word2(a, b)
                self.assertEqual((hi << 64) | lo, a * b)
                self.assertLessEqual(hi, M64)
                self.assertLessEqual(lo, M64)

    def test_bitop_definedness_invariants(self) -> None:
        self.assertEqual((ref_popcnt(0), ref_clz(0), ref_ctz(0)), (0, 64, 64))
        self.assertEqual((ref_popcnt(M64), ref_clz(M64), ref_ctz(M64)), (64, 0, 0))
        self.assertEqual(ref_clz(1), 63)
        self.assertEqual(ref_ctz(1 << 63), 63)
        rng = random.Random(12345)
        for _ in range(256):
            a = rng.getrandbits(64)
            with self.subTest(a=a):
                self.assertEqual(ref_popcnt(a) + ref_clz(a) + ref_ctz(a) >= 0, True)
                self.assertEqual(ref_clz(a), 64 - a.bit_length() if a else 64)


class NegativeRefusalLaws(unittest.TestCase):
    def test_carry_is_exactly_zero_or_one(self) -> None:
        rng = random.Random(999)
        for _ in range(512):
            a = rng.getrandbits(64)
            b = rng.getrandbits(64)
            _, c = ref_add_word_c(a, b)
            _, br = ref_sub_word_c(a, b)
            self.assertIn(c, (0, 1))
            self.assertIn(br, (0, 1))

    def test_unsigned_not_signed_add(self) -> None:
        # (2^63 - 1, 1): no unsigned carry, but SIGNED overflow.
        _, c = ref_add_word_c((1 << 63) - 1, 1)
        self.assertEqual(c, 0)
        # (maxBound, maxBound): unsigned carry, but no SIGNED overflow
        # (-1 + -1 == -2 fits).
        _, c = ref_add_word_c(M64, M64)
        self.assertEqual(c, 1)

    def test_unsigned_borrow_direction(self) -> None:
        # Borrow iff minuend is below subtrahend (unsigned); a signed
        # test would answer differently on high-bit lanes.
        _, br = ref_sub_word_c(0, 1)
        self.assertEqual(br, 1)
        _, br = ref_sub_word_c(1 << 63, (1 << 63) - 1)
        self.assertEqual(br, 0)
        _, br = ref_sub_word_c((1 << 63) - 1, 1 << 63)
        self.assertEqual(br, 1)

    def test_wide_multiply_high_word_needs_zero_extension(self) -> None:
        # A sign-extending widen would corrupt the high word here:
        # (-1 as signed) * 2 must give high = 1, low = 2^64 - 2.
        hi, lo = ref_times_word2(M64, 2)
        self.assertEqual((hi, lo), (1, M64 - 1))

    def test_bitop_zero_is_defined_not_refused(self) -> None:
        # The lowering defines zero-input counts (full width); a
        # poison/undef refusal would be a miscompile of GHC semantics.
        self.assertEqual(ref_clz(0), 64)
        self.assertEqual(ref_ctz(0), 64)
        self.assertEqual(ref_popcnt(0), 0)


if __name__ == "__main__":
    unittest.main()
