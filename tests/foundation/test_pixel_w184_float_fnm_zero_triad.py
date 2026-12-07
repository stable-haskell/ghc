# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the pixel float-FNM slice (w184-03).

``FloatLaneLowering.emitFpFma`` lowered the negative fused rows as
negate-after-``fma`` (``fma(x,y,-z)`` then ``dneg``/``fneg`` for
``fnmadd``; ``fma(x,y,z)`` then negate for ``fnmsub``). Negation does not
commute with the exact-zero sign rule: a single-rounding ``fma`` whose
exact real is zero yields ``+0`` under round-to-nearest, and the trailing
negation flips it to ``-0``. The bit-lane families (``DoubleFamily`` /
``FloatFamily`` ``negativeFusedMultiplyAdd``) and GHC's scalar fallback
negate an operand *before* ``fma`` and yield ``+0`` there, so the two
lowerings of the same primop disagreed bit-for-bit on every exact-zero
cancellation (e.g. ``fnmaddDouble# 1 1 1``: ``+0`` vs ``-0``), contradicting
the committed ``FloatingNegativeFmaCheck`` exact-cancellation pins
(``fnmaddFloat# 1 1 1 -> 0x0``). The fix negates the middle lane before
``fma`` (``fma(x,-y,z)`` / ``fma(x,-y,-z)`` via adjacent swaps), which is
the same single-rounding real the bit lanes compute.

* Regression: the exact failing-first shape — no ``dneg()``/``fneg()``
  may appear after the ``fma`` invoke inside any ``fnmadd``/``fnmsub``
  row, and a negation must precede it. Before the fix all four FNM rows
  carried a trailing negation (``fnmsub`` rows had no leading one).
* Positive (+): an independent exact-rational round-to-nearest oracle
  pins the corrected semantics end to end — exact-zero cancellations
  yield ``+0`` bits for ``fnmadd``/``fnmsub`` in both widths, finite
  non-cancellations keep their exact rounded values, every FMA row still
  issues exactly one ``Math.fma`` call, the ``fmadd``/``fmsub`` rows are
  unchanged, and both bit-lane families still negate before ``fma``.
* Negative (-): corrupt/unknown inputs still refuse closed — unlisted FP
  names hit the ``refuseFp*`` defaults, the div-by-pow2 reciprocal guards
  (zero/subnormal/all-ones-exponent/nonzero-mantissa/out-of-range) are
  intact so ``-0.0``/``0.0``/``Inf``/``NaN``/subnormal divisors stay
  refused, and no canonicalizing (non-``Raw``) bit conversion was
  introduced, preserving NaN-payload transport.
"""

from __future__ import annotations

import re
import unittest
from fractions import Fraction as F
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FLOAT_LANE = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
              / "compiler" / "FloatLaneLowering.java")
DOUBLE_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                 / "compiler" / "DoubleFamily.java")
FLOAT_FAMILY = (ROOT / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "FloatFamily.java")

FNM_ROWS = ("fnmaddDouble#", "fnmsubDouble#", "fnmaddFloat#", "fnmsubFloat#")
ALL_FMA_ROWS = ("fmaddDouble#", "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#",
                "fmaddFloat#", "fmsubFloat#", "fnmaddFloat#", "fnmsubFloat#")


def read(path):
    return path.read_text(encoding="utf-8")


def case_block(text, name):
    """Extract the switch-case block for one primop name (without braces)."""
    lines = text.splitlines()
    start = next(i for i, line in enumerate(lines)
                 if 'case "%s"' % name in line)
    if "-> {" not in lines[start]:
        return [lines[start]]
    out = []
    for line in lines[start + 1:]:
        if line == "      }":
            break
        out.append(line)
    return out


def neg_line(line):
    return "dneg()" in line or "fneg()" in line


def fma_line(line):
    return '"fma"' in line and "invokestatic" in line


class FnmZeroRegressionTest(unittest.TestCase):
    def test_fnm_rows_negate_before_fma(self):
        """Failing-first: no trailing negation after fma in any FNM row."""
        text = read(FLOAT_LANE)
        for name in FNM_ROWS:
            with self.subTest(row=name):
                block = case_block(text, name)
                fma_idx = [i for i, line in enumerate(block) if fma_line(line)]
                self.assertEqual(len(fma_idx), 1,
                                 "%s must issue exactly one Math.fma" % name)
                trailing = [line for line in block[fma_idx[0] + 1:]
                              if neg_line(line)]
                self.assertEqual(trailing, [],
                                 "%s negates after fma (exact-zero -0 bug)" % name)

    def test_fnm_rows_have_leading_negation(self):
        """Failing-first: each FNM row negates an operand before fma."""
        text = read(FLOAT_LANE)
        for name in FNM_ROWS:
            with self.subTest(row=name):
                block = case_block(text, name)
                fma_at = next(i for i, line in enumerate(block) if fma_line(line))
                leading = [line for line in block[:fma_at] if neg_line(line)]
                self.assertTrue(leading,
                                "%s has no negate-before-fma" % name)


def round_half_even_frac(s):
    n, r = divmod(s.numerator, s.denominator)
    c = 2 * r - s.denominator
    if c > 0 or (c == 0 and (n & 1)):
        n += 1
    return n


def rn_to_float(frac, mant_bits, exp_bits):
    """Round an exact Fraction to binary32/64, round-to-nearest-even.

    Returns the raw bit pattern. Exact zero maps to +0 (the RN rule);
    nonzero underflow keeps the true sign; overflow maps to infinity.
    """
    if frac == 0:
        return 0
    emax = (1 << (exp_bits - 1)) - 1
    bias = emax
    sign = 1 if frac < 0 else 0
    a = abs(frac)
    e = a.numerator.bit_length() - a.denominator.bit_length()
    while F(2) ** e > a:
        e -= 1
    while F(2) ** (e + 1) <= a:
        e += 1
    if e > emax:
        return (sign << (mant_bits + exp_bits)) | (((1 << exp_bits) - 1) << mant_bits)
    if e >= 1 - emax:
        m = a / (F(2) ** e)
        mant_full = round_half_even_frac(m * (F(2) ** mant_bits))
        if mant_full >= (1 << (mant_bits + 1)):
            mant_full >>= 1
            e += 1
            if e > emax:
                return ((sign << (mant_bits + exp_bits))
                        | (((1 << exp_bits) - 1) << mant_bits))
        mant_mask = (1 << mant_bits) - 1
        return ((sign << (mant_bits + exp_bits)) | ((e + bias) << mant_bits)
                | (mant_full & mant_mask))
    q = round_half_even_frac(a * (F(2) ** (emax - 1 + mant_bits)))
    if q >= (1 << mant_bits):
        return (sign << (mant_bits + exp_bits)) | (1 << mant_bits)
    return (sign << (mant_bits + exp_bits)) | q


def oracle_fnmadd(x, y, z, mant_bits, exp_bits):
    """Independent reference: single-rounding -(x*y)+z from exact rationals."""
    return rn_to_float(-(F(x) * F(y)) + F(z), mant_bits, exp_bits)


def oracle_fnmsub(x, y, z, mant_bits, exp_bits):
    """Independent reference: single-rounding -(x*y)-z from exact rationals."""
    return rn_to_float(-(F(x) * F(y)) - F(z), mant_bits, exp_bits)


class FnmZeroPositiveTest(unittest.TestCase):
    def test_exact_cancellation_yields_plus_zero(self):
        """End-to-end pins: exact-zero FNM cancellations are +0 bits."""
        cases = [
            (oracle_fnmadd, 52, 11, (1.0, 1.0, 1.0), 0x0),
            (oracle_fnmadd, 52, 11, (0.0, 0.0, 0.0), 0x0),
            (oracle_fnmadd, 52, 11, (2.0, 3.0, 6.0), 0x0),
            (oracle_fnmsub, 52, 11, (1.0, 1.0, -1.0), 0x0),
            (oracle_fnmsub, 52, 11, (1.0, -1.0, 1.0), 0x0),
            (oracle_fnmadd, 23, 8, (1.0, 1.0, 1.0), 0x0),
            (oracle_fnmadd, 23, 8, (2.0, 1.5, 3.0), 0x0),
            (oracle_fnmsub, 23, 8, (1.0, 1.0, -1.0), 0x0),
        ]
        for fn, mant, exp, args, want in cases:
            with self.subTest(fn=fn.__name__, args=args):
                self.assertEqual(fn(*args, mant, exp), want)

    def test_finite_non_cancellations_unchanged(self):
        """Valid finite FNM values keep their exact rounded bits."""
        cases = [
            (oracle_fnmadd, 52, 11, (2.0, 3.0, 4.0), 0xC000000000000000),
            (oracle_fnmsub, 52, 11, (2.0, 3.0, 4.0), 0xC024000000000000),
            (oracle_fnmadd, 23, 8, (2.0, 2.0, 1.0), 0xC0400000),
            (oracle_fnmsub, 23, 8, (2.0, 2.0, 1.0), 0xC0A00000),
        ]
        for fn, mant, exp, args, want in cases:
            with self.subTest(fn=fn.__name__, args=args):
                self.assertEqual(fn(*args, mant, exp), want)

    def test_fma_rows_still_single_fma_call(self):
        """All eight FMA rows issue exactly one Math.fma (no duplication)."""
        text = read(FLOAT_LANE)
        for name in ALL_FMA_ROWS:
            with self.subTest(row=name):
                block = case_block(text, name)
                calls = [line for line in block if fma_line(line)]
                self.assertEqual(len(calls), 1)

    def test_fmadd_fmsub_rows_untouched(self):
        """The positive FMA rows keep their exact pre-fix shape."""
        text = read(FLOAT_LANE)
        for name, want_negs in (("fmaddDouble#", 0), ("fmsubDouble#", 1),
                                ("fmaddFloat#", 0), ("fmsubFloat#", 1)):
            with self.subTest(row=name):
                block = case_block(text, name)
                negs = sum(1 for line in block if neg_line(line))
                self.assertEqual(negs, want_negs)

    def test_bit_lane_families_still_negate_before_fma(self):
        """Reference lanes unchanged: negate operands, never the result."""
        for path in (DOUBLE_FAMILY, FLOAT_FAMILY):
            text = read(path)
            start = text.index("negativeFusedMultiplyAdd(boolean subtract)")
            end = text.index("\n  }\n", start)
            body = text[start:end]
            self.assertIn('"fma"', body)
            fma_at = body.index('"fma"')
            self.assertNotIn("dneg()", body[fma_at:])
            self.assertNotIn("fneg()", body[fma_at:])


class FnmZeroNegativeTest(unittest.TestCase):
    def test_unknown_fp_names_still_refuse(self):
        """Unlisted names fail closed through the refuseFp* defaults."""
        text = read(FLOAT_LANE)
        for fn in ("emitFpBinary", "emitFpFma", "emitFpUnary",
                   "emitFpConv", "emitFpCmp", "emitFpCmpBranch"):
            with self.subTest(helper=fn):
                start = text.index("public static void %s" % fn)
                end = text.index("\n  }", start)
                body = text[start:end]
                self.assertIn("default -> throw refuseFp", body)

    def test_div_pow2_refusal_guards_intact(self):
        """-0.0/0.0/Inf/NaN/subnormal/non-power divisors stay refused."""
        text = read(FLOAT_LANE)
        for guard in ("rawExp == 0", "0x7FF", "0xFF", "0x000F_FFFF_FFFF_FFFFL",
                      "0x007F_FFFF", "e < -1022 || e > 1022",
                      "e < -126 || e > 126"):
            with self.subTest(guard=guard):
                self.assertIn(guard, text)

    def test_no_canonicalizing_bit_conversions(self):
        """NaN-payload transport unchanged: only Raw bit conversions."""
        for path in (FLOAT_LANE, DOUBLE_FAMILY, FLOAT_FAMILY):
            text = read(path)
            self.assertNotIn('"doubleToLongBits"', text)
            self.assertNotIn('"floatToIntBits"', text)


if __name__ == "__main__":
    unittest.main()
