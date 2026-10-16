# SPDX-License-Identifier: Apache-2.0
"""Staged scalar-model driver for the FMA edge-case corpus (Goal 0024).

Runnable NOW: pure stdlib Python, no GHC/java/nix/network. The Haskell
corpus under test (tests/primops/fixtures/vecfmaedge/*.hs) is parked
unexecuted (sources only); the coordinator stages native/model outputs
later. This suite pins the case table, the observation folds, the
hand-verified IEEE-754 regression pins, and the parked-source lints.

Stage 1 (runs now): case-table geometry, fold unit checks, pin rules
cross-checked against hardcoded spot literals AND against an independent
exact single-rounding IEEE-754 lane model (all 192 rows x 2 observations
pinned, class 2 included), 74 extended FP edge-case lane spots in seven
categories (subnormal boundaries, NaN propagation, overflow-to-inf,
underflow, inf-vs-zero products, signed-zero identities, exact
cancellation/fused-proof/ties) with zero/NaN/inf rule sweeps and
negation/commutativity identities, entry/model arm exactness,
worker/builder structure, edge-class coverage, disjointness from the
delivered vecfmaminmax namespace, and the retained-repair lints.

Stage 2 (staged): differential agreement against coordinator-staged
outputs. Runs when VECFMAEDGE_STAGED points at a directory holding
expected.json of the form {"count": 192, "arms": {"0": {"slice": int,
"model": int}, ...}}: slice/model values at pinned (op, class, obs)
triples must equal the pins below with NO class carve-out, and obs-1
values must lie in [0, width]. Without staged data the suite does NOT
silently skip: it pins the STAGED_BLOCKER record (owner: integrator),
which names the pending leased-window capture leg.

Run: `python3 tests/primops/fixtures/vecfmaedge/test_vecfmaedge_scalarmodel.py`
from the repository root, or via pytest collection.
"""

from __future__ import annotations

import json
import os
import re
import unittest
from fractions import Fraction
from pathlib import Path

HERE = Path(__file__).resolve().parent
SLICE = HERE / "VecFmaEdgeSlice.hs"
MODEL = HERE / "VecFmaEdgeModel.hs"
MAIN = HERE / "VecFmaEdgeSliceNativeMain.hs"
ENTRY = HERE / "VecFmaEdgeEntry.hs"

CASE_COUNT = 192
WIDTHS = {"FloatX4": 4, "FloatX8": 8, "FloatX16": 16,
          "DoubleX2": 2, "DoubleX4": 4, "DoubleX8": 8}
ELEMS = {"FloatX4": "F", "FloatX8": "F", "FloatX16": "F",
         "DoubleX2": "D", "DoubleX4": "D", "DoubleX8": "D"}
CANON = {"F": 0x7FC00000, "D": 0x7FF8000000000000}
NEGZERO = {"F": 0x80000000, "D": 0x8000000000000000}
POSINF = {"F": 0x7F800000, "D": 0x7FF0000000000000}
NEGINF = {"F": 0xFF800000, "D": 0xFFF0000000000000}
M64 = (1 << 64) - 1

# Canonical op order; block b covers flat cases [8b, 8b+7].
# (index, e-worker, k-worker, scalar primop, vector primop, shape)
OPS = []
for _shape in ("FloatX4", "FloatX8", "FloatX16",
               "DoubleX2", "DoubleX4", "DoubleX8"):
    _elem = "Float" if ELEMS[_shape] == "F" else "Double"
    for _op in ("Fmadd", "Fmsub", "Fnmadd", "Fnmsub"):
        _low = _op[0].lower() + _op[1:]
        OPS.append({"e": "e%s%s" % (_op, _shape),
                    "k": "k%s%s" % (_op, _shape),
                    "op": _op,
                    "scalar": "%s%s#" % (_low, _elem),
                    "vector": "%s%s%s#" % (_low, _elem,
                                           _shape.replace("Float", "").replace("Double", "")),
                    "shape": _shape})


def fold_obs0(lanes, elem):
    """Index-weighted wrapping sum; None lane = NaN -> canonical.

    lanes: sequence of int bit-patterns or None (NaN), lane 0 first.
    Returns the signed 64-bit obs-0 value (word2Int# of the Word sum).
    """
    acc = 0
    for j, bits in enumerate(lanes):
        w = j + 1
        b = CANON[elem] if bits is None else bits
        acc = (acc + w * b) & M64
    return acc - (1 << 64) if acc >= (1 << 63) else acc


def fold_obs1(nan_flags):
    """NaN lane count."""
    return sum(1 for f in nan_flags if f)


def tri(w):
    return w * (w + 1) // 2


def even_weight_sum(w):
    """Sum of 1-based weights of 0-indexed even lanes: 1+3+...+(w-1)."""
    return sum(j + 1 for j in range(w) if j % 2 == 0)


def odd_weight_sum(w):
    """Sum of 1-based weights of 0-indexed odd lanes: 2+4+...+w."""
    return sum(j + 1 for j in range(w) if j % 2 == 1)


# ---------------------------------------------------------------------------
# Independent exact lane model: single-rounding binary IEEE-754 FMA.
#
# This model recomputes every (op, class, lane) result bit-for-bit from the
# frozen eBld input tables plus IEEE-754 round-to-nearest-even, using exact
# rational arithmetic: the product and sum are formed exactly (Fraction)
# and rounded ONCE. It is the independent leg against the closed-form pin
# rules below (classes 0/1/3, checked lane-by-lane over all 144 rows) and
# the derivation engine for the class-2 (subnormal-mix) pins, which admit
# no closed form. Class-2 outputs are anchored by hand-derived LANE_SPOTS
# with full derivations; the model only carries them across widths (the
# lane pattern repeats every 4 lanes: X cycles on i&3, Y/Z on i&1).
# ---------------------------------------------------------------------------

def _fp_format(elem):
    """(precision bits, emin, emax, bias) for the element kind."""
    if elem == "F":
        return (24, -126, 127, 127)
    return (53, -1022, 1023, 1023)


def _fp_decode(bits, elem):
    """Decode raw bits to (sign, kind, value).

    kind is one of "zero", "sub", "normal", "inf", "nan"; value is the
    exact non-negative Fraction magnitude for finite non-zero inputs,
    else None.
    """
    if elem == "F":
        exp = (bits >> 23) & 0xFF
        frac = bits & 0x7FFFFF
        sign = (bits >> 31) & 1
        width, emin, exp_max = 24, -126, 0xFF
    else:
        exp = (bits >> 52) & 0x7FF
        frac = bits & 0xFFFFFFFFFFFFF
        sign = (bits >> 63) & 1
        width, emin, exp_max = 53, -1022, 0x7FF
    if exp == exp_max:
        return (sign, "nan" if frac else "inf", None)
    if exp == 0:
        if frac == 0:
            return (sign, "zero", None)
        return (sign, "sub", Fraction(frac) * Fraction(2) ** (emin - width + 1))
    bias = exp_max >> 1
    return (sign, "normal", Fraction((1 << (width - 1)) + frac)
            * Fraction(2) ** (exp - bias - width + 1))


def _fp_zero_bits(elem, negative):
    if elem == "F":
        return 0x80000000 if negative else 0x0
    return 0x8000000000000000 if negative else 0x0


def _fp_inf_bits(elem, negative):
    if elem == "F":
        return 0xFF800000 if negative else 0x7F800000
    return 0xFFF0000000000000 if negative else 0x7FF0000000000000


def _fp_round_rne(signed, elem):
    """Round a non-zero exact Fraction to elem bits (round-to-nearest-even).

    Subnormal-aware; overflow yields the signed infinity bits. A non-zero
    value that rounds to zero keeps the sign of the exact value.
    """
    assert signed != 0
    width, emin, emax, bias = _fp_format(elem)
    negative = signed < 0
    mag = -signed if negative else signed
    # floor(log2(mag)) via bit lengths, then at most one correction step.
    exp2 = mag.numerator.bit_length() - mag.denominator.bit_length()
    if Fraction(2) ** exp2 > mag:
        exp2 -= 1
    if Fraction(2) ** (exp2 + 1) <= mag:
        exp2 += 1
    if exp2 >= emin:
        quantum = Fraction(2) ** (exp2 - width + 1)
    else:
        quantum = Fraction(2) ** (emin - width + 1)
    scaled = mag / quantum
    below = scaled.numerator // scaled.denominator
    rest = scaled - below
    round_up = rest > Fraction(1, 2) or (rest == Fraction(1, 2) and below & 1)
    rounded = below + 1 if round_up else below
    sign_bits = _fp_zero_bits(elem, negative)
    if exp2 >= emin:
        exp_out = exp2
        if rounded == (1 << width):
            rounded = 1 << (width - 1)
            exp_out += 1
        if exp_out > emax:
            return _fp_inf_bits(elem, negative)
        assert 1 <= rounded < (1 << width)
        if elem == "F":
            return sign_bits | ((exp_out + bias) << 23) | (rounded - (1 << 23))
        return sign_bits | ((exp_out + bias) << 52) | (rounded - (1 << 52))
    if rounded == 0:
        return sign_bits
    if rounded >= (1 << (width - 1)):
        # Rounded up across the subnormal boundary to min-normal.
        assert rounded == (1 << (width - 1))
        if elem == "F":
            return sign_bits | (1 << 23)
        return sign_bits | (1 << 52)
    return sign_bits | rounded


def fma_lane(op, elem, xb, yb, zb):
    """Exact single-rounding scalar FMA lane: bits, or None for NaN.

    op is one of "Fmadd", "Fmsub", "Fnmadd", "Fnmsub"; xb/yb/zb are raw
    narrowed input bits. Any-NaN propagates; 0*inf and inf+(-inf) are
    invalid -> NaN; anything else finite rounds once.
    """
    x_sign, x_kind, x_val = _fp_decode(xb, elem)
    y_sign, y_kind, y_val = _fp_decode(yb, elem)
    z_sign, z_kind, z_val = _fp_decode(zb, elem)
    if x_kind == "nan" or y_kind == "nan" or z_kind == "nan":
        return None
    negate_product = op in ("Fnmadd", "Fnmsub")
    negate_addend = op in ("Fmsub", "Fnmsub")
    if ((x_kind == "zero" and y_kind == "inf")
            or (x_kind == "inf" and y_kind == "zero")):
        return None
    if x_kind == "inf" or y_kind == "inf":
        prod_sign = x_sign ^ y_sign ^ negate_product
        prod_kind = "inf"
        prod_val = None
    else:
        prod_sign = x_sign ^ y_sign ^ negate_product
        prod_val = (x_val or Fraction(0)) * (y_val or Fraction(0))
        prod_kind = "zero" if prod_val == 0 else "fin"
    add_sign = z_sign ^ negate_addend
    if prod_kind == "inf" and z_kind == "inf":
        if prod_sign != add_sign:
            return None
        return _fp_inf_bits(elem, prod_sign == 1)
    if prod_kind == "inf":
        return _fp_inf_bits(elem, prod_sign == 1)
    if z_kind == "inf":
        return _fp_inf_bits(elem, add_sign == 1)
    total = ((-prod_val if prod_sign else prod_val)
             + (-(z_val or Fraction(0)) if add_sign
                else (z_val or Fraction(0))))
    if total == 0:
        # Exact zero sum: -0 iff both addends are negative (product sign
        # and effective addend sign, zeros included), else +0 (RNE).
        return _fp_zero_bits(elem, prod_sign == 1 and add_sign == 1)
    return _fp_round_rne(total, elem)


def ebld(elem, operand, c, i):
    """Frozen eBld input word (mod 2^64) for lane i, any shape of elem kind.

    Transliterated arm-for-arm from VecFmaEdgeSlice.hs; same-kind shapes
    carry byte-identical builder bodies (see
    SliceStructureTest.test_builders_uniform_across_widths) and the Model
    shares every body (see
    ModelStructureTest.test_builders_shared_with_slice).
    """
    if elem == "F":
        if operand == "X":
            if c == 0:
                if (i & 3) == 0:
                    return (0x7FC00000 + i) & M64
                if (i & 3) == 1:
                    return 0x3F800000
                if (i & 3) == 2:
                    return (0xFFC00000 + i) & M64
                return 0x40000000
            if c == 1:
                return 0x80000000 if (i & 1) == 0 else 0x0
            if c == 2:
                return (0x1, 0x7FFFFF, 0x800000, 0x33800000)[i & 3]
            if c == 3:
                return 0x7F800000 if (i & 1) == 0 else 0xFF800000
        elif operand == "Y":
            if c == 0:
                if (i & 3) == 0:
                    return 0x40400000
                if (i & 3) == 1:
                    return (0x7FC00000 + i) & M64
                if (i & 3) == 2:
                    return 0x40800000
                return (0xFFC00000 + i) & M64
            if c == 1:
                return 0x0 if (i & 1) == 0 else 0x80000000
            if c == 2:
                return 0x3F000000 if (i & 1) == 0 else 0x3F800000
            if c == 3:
                return 0x0 if (i & 1) == 0 else 0x3F800000
        elif operand == "Z":
            if c == 0:
                return (0x7FC00000 + i) & M64
            if c == 1:
                return 0x0 if (i & 1) == 0 else 0x80000000
            if c == 2:
                return 0x1 if (i & 1) == 0 else 0x80000001
            if c == 3:
                return 0x0 if (i & 1) == 0 else 0x7F800000
    else:
        if operand == "X":
            if c == 0:
                if (i & 3) == 0:
                    return (0x7FF8000000000000 + i) & M64
                if (i & 3) == 1:
                    return 0x3FF0000000000000
                if (i & 3) == 2:
                    return (0xFFF8000000000000 + i) & M64
                return 0x4000000000000000
            if c == 1:
                return 0x8000000000000000 if (i & 1) == 0 else 0x0
            if c == 2:
                return (0x1, 0xFFFFFFFFFFFFF, 0x10000000000000,
                        0x3E70000000000000)[i & 3]
            if c == 3:
                return 0x7FF0000000000000 if (i & 1) == 0 else 0xFFF0000000000000
        elif operand == "Y":
            if c == 0:
                if (i & 3) == 0:
                    return 0x4008000000000000
                if (i & 3) == 1:
                    return (0x7FF8000000000000 + i) & M64
                if (i & 3) == 2:
                    return 0x4010000000000000
                return (0xFFF8000000000000 + i) & M64
            if c == 1:
                return 0x0 if (i & 1) == 0 else 0x8000000000000000
            if c == 2:
                return 0x3FE0000000000000 if (i & 1) == 0 else 0x3FF0000000000000
            if c == 3:
                return 0x0 if (i & 1) == 0 else 0x3FF0000000000000
        elif operand == "Z":
            if c == 0:
                return (0x7FF8000000000000 + i) & M64
            if c == 1:
                return 0x0 if (i & 1) == 0 else 0x8000000000000000
            if c == 2:
                return 0x1 if (i & 1) == 0 else 0x8000000000000001
            if c == 3:
                return 0x0 if (i & 1) == 0 else 0x7FF0000000000000
    raise KeyError((elem, operand, c))


# ---------------------------------------------------------------------------
# Hand-verified pin rules. Each rule derives from the frozen edge-class
# builders plus IEEE-754 (round-to-nearest); every rule is cross-checked
# below against hardcoded spot literals with full derivations.
# ---------------------------------------------------------------------------

def pin_obs1(op_index, edge_class):
    """NaN-count pin for (op, class); raises KeyError when unpinned."""
    op = OPS[op_index]
    w = WIDTHS[op["shape"]]
    if edge_class == 0:
        # Z all-NaN: every lane output is NaN for every op.
        return w
    if edge_class == 1:
        # Zero-only lanes: products and sums of signed zeros; never NaN.
        return 0
    if edge_class == 2:
        # Bounded subnormal/small-normal lanes; no inf/NaN producible.
        return 0
    if edge_class == 3:
        # Even lanes: inf * (+0) = NaN for every op. Odd lanes with
        # X=-inf, Y=1.0, Z=+inf: fmadd -> -inf+inf = NaN; fmsub ->
        # -inf-inf = -inf; fnmadd -> +inf+inf = +inf; fnmsub ->
        # +inf-inf = NaN.
        if op["op"] in ("Fmadd", "Fnmsub"):
            return w
        return w // 2
    raise KeyError((op_index, edge_class))


def pin_obs0(op_index, edge_class):
    """Exact obs-0 pin for (op, class); raises KeyError when unpinned."""
    op = OPS[op_index]
    w = WIDTHS[op["shape"]]
    elem = ELEMS[op["shape"]]
    if edge_class == 0:
        # All lanes NaN -> canonical-weighted triangular sum.
        return fold_obs0([None] * w, elem)
    if edge_class == 1:
        # Even lanes: X=-0,Y=+0,Z=+0, prod -0. Odd lanes: X=+0,Y=-0,Z=-0,
        # prod -0. Round-to-nearest zero sums: fmadd even +0 / odd -0;
        # fmsub even -0 / odd +0; fnmadd/fnmsub all +0.
        lanes = []
        for j in range(w):
            if op["op"] == "Fmadd":
                lanes.append(0 if j % 2 == 0 else NEGZERO[elem])
            elif op["op"] == "Fmsub":
                lanes.append(NEGZERO[elem] if j % 2 == 0 else 0)
            else:
                lanes.append(0)
        return fold_obs0(lanes, elem)
    if edge_class == 2:
        # Subnormal mix: bounded finite lanes, no closed form; each lane is
        # the exact single-rounding FMA of the frozen builder words. A NaN
        # lane here would contradict pin_obs1 (== 0) and is a loud bug.
        mask = 0xFFFFFFFF if elem == "F" else M64
        lanes = []
        for j in range(w):
            xb = ebld(elem, "X", 2, j) & mask
            yb = ebld(elem, "Y", 2, j) & mask
            zb = ebld(elem, "Z", 2, j) & mask
            lane = fma_lane(op["op"], elem, xb, yb, zb)
            if lane is None:
                raise AssertionError(
                    "class-2 NaN lane contradicts pin_obs1 == 0: op %d lane %d"
                    % (op_index, j))
            lanes.append(lane)
        return fold_obs0(lanes, elem)
    if edge_class == 3:
        # Even lanes NaN -> canonical. Odd lanes: fmadd/fnmsub NaN;
        # fmsub -inf exact; fnmadd +inf exact.
        lanes = []
        for j in range(w):
            if j % 2 == 0:
                lanes.append(None)
            elif op["op"] in ("Fmadd", "Fnmsub"):
                lanes.append(None)
            elif op["op"] == "Fmsub":
                lanes.append(NEGINF[elem])
            else:
                lanes.append(POSINF[elem])
        return fold_obs0(lanes, elem)
    raise KeyError((op_index, edge_class))


# Spot literals: independently hand-computed values. Each entry is
# ((op_index, class, obs), value, derivation). The tests assert
# rule == literal, so a transcription slip fails loudly.
SPOTS = [
    # obs-1 rules.
    ((0, 0, 1), 4, "c0 all-NaN, w=4"),
    ((11, 0, 1), 16, "c0 all-NaN, w=16"),
    ((5, 3, 1), 4, "c3 fmsub X8: even lanes NaN only (8/2)"),
    ((4, 3, 1), 8, "c3 fmadd X8: all lanes NaN"),
    ((14, 3, 1), 1, "c3 fnmadd DX2: even lane NaN only (2/2)"),
    ((23, 3, 1), 8, "c3 fnmsub DX8: all lanes NaN"),
    ((7, 1, 1), 0, "c1 zero-only: never NaN"),
    ((19, 2, 1), 0, "c2 bounded subnormal: never NaN"),
    # obs-0 class 0 (all-NaN triangular folds).
    ((0, 0, 0), 21432893440, "10 * 0x7FC00000 (X4, T=10)"),
    ((8, 0, 0), 291487350784, "136 * 0x7FC00000 (X16, T=136)"),
    ((12, 0, 0), 9216616637413720064,
     "3 * 0x7FF8000000000000 mod 2^64 (DX2, T=3)"),
    ((20, 0, 0), -81064793292668928,
     "36 * 0x7FF8000000000000 mod 2^64 signed (DX8, T=36)"),
    # obs-0 class 1 (signed-zero folds; NEGZ32 = 0x80000000).
    ((0, 1, 0), 12884901888, "odd weights 2+4=6 times NEGZ32 (X4 fmadd)"),
    ((1, 1, 0), 8589934592, "even weights 1+3=4 times NEGZ32 (X4 fmsub)"),
    ((13, 1, 0), -9223372036854775808,
     "1 * 0x8000000000000000 signed (DX2 fmsub)"),
    ((6, 1, 0), 0, "all +0 lanes (X8 fnmadd)"),
    # obs-0 class 3 (inf/cancellation folds).
    ((1, 3, 0), 34292629504,
     "4*C32 + 6*NEGINF32, E=4 O=6 (X4 fmsub)"),
    ((2, 3, 0), 21407727616,
     "4*C32 + 6*POSINF32, E=4 O=6 (X4 fnmadd)"),
    ((13, 3, 0), 9212113037786349568,
     "C64 + 2*NEGINF64 mod 2^64 (DX2 fmsub)"),
    ((22, 3, 0), -126100789566373888,
     "16*C64 + 20*POSINF64 mod 2^64 signed (DX8 fnmadd; "
     "20 even so identical to the fmsub value)"),
    ((17, 3, 0), -36028797018963968,
     "4*C64 + 6*NEGINF64 mod 2^64 signed (DX4 fmsub)"),
    # obs-1 class 2 (f32 side; the D-side anchor is (19, 2, 1) above).
    ((0, 2, 1), 0, "c2 bounded subnormal: never NaN (X4 fmadd)"),
    # obs-0 class 2 (subnormal mix; lane values are LANE_SPOTS anchors).
    ((0, 2, 0), 3485466625,
     "fmadd X4 c2 lanes 0x2,0x7FFFFE,0x400001,0x33800000 weighted 1..4: "
     "2 + 2*8388606 + 3*4194305 + 4*864026624 "
     "(odd Z lanes are -min-subnormal, not min-normal)"),
    ((12, 2, 0), 9007199254740990,
     "fmadd DX2 c2 lanes 0x2,0xFFFFFFFFFFFFE weighted 1..2: "
     "2 + 2*(2^52-2) = 2^53-2"),
]


# Lane-level class-2 anchors: ((op, elem, lane), bits, derivation), each
# worked by hand from the frozen builder arms plus single-rounding
# IEEE-754. The exact lane model must reproduce every anchor; the pins
# above then carry them across widths through the observation fold.
LANE_SPOTS = [
    (("Fmadd", "F", 0), 0x2,
     "2^-150 + 2^-149 = 1.5 subnormal ulps, tie -> 2"),
    (("Fmadd", "F", 1), 0x7FFFFE,
     "(2^23-1) - 1 ulps = (2^23-2) ulps exact subnormal (Z is -2^-149)"),
    (("Fmadd", "F", 2), 0x400001,
     "2^-127 + 2^-149 = (2^22+1) ulps exact subnormal"),
    (("Fmadd", "F", 3), 0x33800000,
     "2^-24 + 2^-126*(1+2^-23) rounds to 2^-24 (addend below half-ulp)"),
    (("Fmsub", "F", 0), 0x80000000,
     "2^-150 - 2^-149 = -0.5 ulps, tie -> signed -0"),
    (("Fnmadd", "F", 0), 0x0,
     "-2^-150 + 2^-149 = +0.5 ulps, tie -> +0"),
    (("Fnmsub", "F", 1), 0x807FFFFE,
     "-(2^23-1) + 1 ulps = -(2^23-2) ulps exact negative subnormal"),
    (("Fmadd", "D", 0), 0x2,
     "2^-1075 + 2^-1074 = 1.5 subnormal ulps, tie -> 2"),
    (("Fmadd", "D", 1), 0xFFFFFFFFFFFFE,
     "(2^52-1) - 1 ulps = (2^52-2) ulps exact subnormal (Z is -2^-1074)"),
    (("Fmsub", "D", 1), 0x10000000000000,
     "(2^52-1) + 1 ulps = 2^52 ulps = min-normal 2^-1022 exact"),
    (("Fnmadd", "D", 2), 0x8007FFFFFFFFFFFF,
     "-2^-1023 + 2^-1074 = -(2^51-1) ulps exact negative subnormal"),
    (("Fnmsub", "D", 0), 0x8000000000000002,
     "-2^-1075 - 2^-1074 = -1.5 ulps, tie -> -2"),
]

# ---------------------------------------------------------------------------
# Extended FP edge-case tables (runnable now; lane-level, no case-table
# change). Each entry is ((op, elem, xb, yb, zb), expected, derivation)
# with raw narrowed input bits and expected lane bits (None = NaN). Every
# literal is hand-derived from IEEE-754 single-rounding exact arithmetic;
# the tests below assert fma_lane reproduces each one, so the
# fractions-based model and the hand derivations corroborate each other.
# The rule-based sweeps (zero matrix, NaN patterns, inf products) use
# one-line closed forms straight from IEEE-754 6.3/7.2, independent of the
# rounder, and the algebraic identities hold regardless of rounding.
# ---------------------------------------------------------------------------

SUBNORMAL_SPOTS = [
    ((("Fmadd", "F", 0x1, 0x3F800000, 0x0)), 0x1,
     "minsub*1.0 + 0 = 2^-149 exact subnormal"),
    ((("Fmadd", "F", 0x7FFFFF, 0x3F800000, 0x1)), 0x800000,
     "(2^23-1)+1 = 2^23 ulps = min-normal 2^-126 exact"),
    ((("Fmadd", "D", 0xFFFFFFFFFFFFF, 0x3FF0000000000000, 0x1)),
     0x10000000000000,
     "(2^52-1)+1 = 2^52 ulps = min-normal 2^-1022 exact"),
    ((("Fmadd", "F", 0x7FFFFF, 0x3F800000, 0x7FFFFF)), 0xFFFFFE,
     "(2^23-1)+(2^23-1) = 2^24-2 ulps = 2^-126*(2-2^-22) exact, "
     "frac 2^23-2"),
    ((("Fmadd", "F", 0x3, 0x3F000000, 0x7FFFFE)), 0x800000,
     "1.5 + (2^23-2) = (2^23-0.5) ulps, tie below odd -> up to min-normal"),
    ((("Fmadd", "F", 0x1, 0x3F000000, 0x0)), 0x0,
     "0.5 ulps, tie below even -> +0"),
    ((("Fnmadd", "F", 0x1, 0x3F000000, 0x0)), 0x80000000,
     "-0.5 ulps, tie -> signed -0"),
    ((("Fmadd", "D", 0x1, 0x3FE0000000000000, 0x0)), 0x0,
     "0.5 ulps, tie below even -> +0"),
    ((("Fnmadd", "D", 0x1, 0x3FE0000000000000, 0x0)), 0x8000000000000000,
     "-0.5 ulps, tie -> signed -0"),
    ((("Fmsub", "F", 0x2, 0x3F000000, 0x1)), 0x0,
     "1 - 1 ulps exact +0 (prod +, add +)"),
    ((("Fmsub", "D", 0x3, 0x3FE0000000000000, 0x1)), 0x0,
     "1.5 - 1 = 0.5 ulps, tie below even -> +0"),
    ((("Fnmsub", "F", 0x1, 0x3F800000, 0x1)), 0x80000002,
     "-1 - 1 = -2 ulps exact negative subnormal"),
    ((("Fmadd", "F", 0x800000, 0x3F000000, 0x0)), 0x400000,
     "2^-126*0.5 = 2^-127 = 2^22 ulps exact"),
    ((("Fmadd", "D", 0x10000000000000, 0x3FE0000000000000, 0x0)),
     0x8000000000000,
     "2^-1022*0.5 = 2^-1023 = 2^51 ulps exact"),
    ((("Fmsub", "F", 0x800000, 0x3F800000, 0x400000)), 0x400000,
     "2^-126 - 2^-127 = 2^-127 exact"),
    ((("Fmadd", "F", 0x7FFFFF, 0x3F000000, 0x0)), 0x400000,
     "(2^23-1)/2 = (2^22-0.5) ulps, tie below odd -> up to 2^22 ulps"),
    ((("Fmadd", "D", 0xFFFFFFFFFFFFF, 0x3FE0000000000000, 0x0)),
     0x8000000000000,
     "(2^52-1)/2 = (2^51-0.5) ulps, tie below odd -> up to 2^51 ulps"),
    ((("Fmadd", "F", 0x1, 0x1, 0x1)), 0x1,
     "2^-298 + 2^-149 rounds to 2^-149 (product below half-ulp)"),
]

NAN_SPOTS = [
    ((("Fmadd", "F", 0x7FC00000, 0x3F800000, 0x0)), None,
     "X-NaN propagates (payload/sign classification-only)"),
    ((("Fnmsub", "D", 0x3FF0000000000000, 0xFFF8000000000000, 0x0)), None,
     "Y -NaN propagates"),
    ((("Fmsub", "F", 0x7F800000, 0x3F800000, 0x7FFFFFFF)), None,
     "Z max-payload +NaN dominates +inf product"),
    ((("Fmadd", "D", 0x7FF0000000000001, 0x0, 0x0)), None,
     "sNaN-pattern X classifies NaN (NaN check precedes 0*inf check)"),
    ((("Fnmadd", "F", 0xFF800001, 0xFF800000, 0xFF800000)), None,
     "-sNaN-pattern X with inf operands -> NaN"),
]

OVERFLOW_SPOTS = [
    ((("Fmadd", "F", 0x7F7FFFFF, 0x40000000, 0x0)), 0x7F800000,
     "maxfin*2 overflows -> +inf"),
    ((("Fmsub", "F", 0xFF7FFFFF, 0x7F7FFFFF, 0x0)), 0xFF800000,
     "-(maxfin^2) overflows -> -inf"),
    ((("Fmadd", "D", 0x7FEFFFFFFFFFFFFF, 0x4000000000000000, 0x0)),
     0x7FF0000000000000,
     "maxfin*2 overflows -> +inf"),
    ((("Fmadd", "F", 0x7F7FFFFF, 0x3F800000, 0x7F7FFFFF)), 0x7F800000,
     "2*maxfin via addend overflows -> +inf"),
    ((("Fnmadd", "F", 0x7F7FFFFF, 0x40000000, 0x0)), 0xFF800000,
     "-(maxfin*2) overflows -> -inf"),
    ((("Fmadd", "F", 0x7F7FFFFF, 0x3F800000, 0x80000001)), 0x7F7FFFFF,
     "maxfin - 2^-149 rounds back to maxfin (below half-ulp of 2^104)"),
    ((("Fnmsub", "D", 0x7FEFFFFFFFFFFFFF, 0x4000000000000000, 0x0)),
     0xFFF0000000000000,
     "-(maxfin*2) overflows -> -inf"),
    ((("Fmsub", "D", 0x7FEFFFFFFFFFFFFF, 0x3FF0000000000000,
       0xFFEFFFFFFFFFFFFF)),
     0x7FF0000000000000,
     "maxfin - (-maxfin) = 2*maxfin -> +inf"),
]

UNDERFLOW_SPOTS = [
    ((("Fmadd", "F", 0x800000, 0x800000, 0x0)), 0x0,
     "2^-252 rounds to +0"),
    ((("Fmadd", "F", 0x1, 0x1, 0x0)), 0x0,
     "2^-298 rounds to +0"),
    ((("Fnmadd", "F", 0x800000, 0x800000, 0x0)), 0x80000000,
     "-2^-252 rounds to -0"),
    ((("Fmadd", "D", 0x10000000000000, 0x10000000000000, 0x0)), 0x0,
     "2^-2044 rounds to +0"),
    ((("Fmsub", "F", 0x1, 0x3F800000, 0x1)), 0x0,
     "1 - 1 ulps exact +0"),
    ((("Fmsub", "D", 0x1, 0x3FF0000000000000, 0x8000000000000001)), 0x2,
     "1 - (-1) = 2 ulps exact subnormal"),
    ((("Fmadd", "F", 0x33800000, 0x33800000, 0x0)), 0x27800000,
     "2^-48 exact normal (underflow logic must not misfire)"),
    ((("Fnmsub", "F", 0x1, 0x1, 0x80000000)), 0x80000000,
     "-2^-298 - (-0) = -2^-298 rounds to -0"),
]

INFPROD_SPOTS = [
    ((("Fmadd", "F", 0x0, 0x7F800000, 0x0)), None,
     "+0 * +inf invalid"),
    ((("Fmsub", "F", 0xFF800000, 0x80000000, 0x0)), None,
     "-inf * -0 invalid"),
    ((("Fnmadd", "D", 0x8000000000000000, 0x7FF0000000000000,
       0x7FF0000000000000)),
     None,
     "-0 * +inf invalid despite +inf addend"),
    ((("Fnmsub", "F", 0x0, 0xFF800000, 0xFF800000)), None,
     "+0 * -inf invalid"),
    ((("Fmadd", "F", 0x7F800000, 0xC0000000, 0x0)), 0xFF800000,
     "+inf * -2.0 = -inf"),
    ((("Fnmadd", "F", 0x7F800000, 0x40000000, 0x0)), 0xFF800000,
     "-(+inf * 2.0) = -inf"),
    ((("Fnmsub", "F", 0xFF800000, 0x40000000, 0x0)), 0x7F800000,
     "-(-inf*2) + -0 = +inf"),
    ((("Fmadd", "D", 0xFFF0000000000000, 0xBFF0000000000000, 0x0)),
     0x7FF0000000000000,
     "-inf * -1.0 = +inf"),
    ((("Fmadd", "F", 0x7F800000, 0x3F800000, 0xFF800000)), None,
     "+inf + -inf invalid"),
    ((("Fmsub", "F", 0x7F800000, 0x3F800000, 0x7F800000)), None,
     "+inf - +inf invalid"),
    ((("Fnmadd", "F", 0xFF800000, 0x3F800000, 0xFF800000)), None,
     "+inf + -inf invalid (negated product)"),
    ((("Fmadd", "F", 0xFF800000, 0x3F800000, 0xFF800000)), 0xFF800000,
     "-inf + -inf = -inf"),
    ((("Fmsub", "D", 0x7FF0000000000000, 0x3FF0000000000000,
       0xFFF0000000000000)),
     0x7FF0000000000000,
     "+inf - -inf = +inf"),
    ((("Fnmsub", "F", 0x7F800000, 0x3F800000, 0x7F800000)), 0xFF800000,
     "-inf + -inf = -inf (both negations)"),
    ((("Fmadd", "F", 0x1, 0x7F800000, 0x0)), 0x7F800000,
     "minsub * +inf = +inf (subnormal is finite, not invalid)"),
    ((("Fmadd", "F", 0x7F800000, 0x800000, 0x80000000)), 0x7F800000,
     "+inf * minnormal + -0 = +inf"),
]

ZERO_SPOTS = [
    ((("Fmadd", "F", 0x0, 0x0, 0x0)), 0x0,
     "+0 (prod +, add +)"),
    ((("Fmadd", "F", 0x80000000, 0x0, 0x80000000)), 0x80000000,
     "-0 (prod -, add -)"),
    ((("Fmsub", "F", 0x80000000, 0x0, 0x0)), 0x80000000,
     "-0 (prod -, add -(neg of +0))"),
    ((("Fnmadd", "F", 0x0, 0x0, 0x80000000)), 0x80000000,
     "-0 (prod negated, add -)"),
    ((("Fnmsub", "F", 0x0, 0x0, 0x0)), 0x80000000,
     "-0 (both negations on +0)"),
    ((("Fmadd", "D", 0x8000000000000000, 0x8000000000000000, 0x0)), 0x0,
     "+0 (same-sign zeros give positive product)"),
    ((("Fmsub", "D", 0x0, 0x8000000000000000, 0x8000000000000000)), 0x0,
     "+0 (prod -, add +(neg of -0))"),
    ((("Fnmsub", "D", 0x8000000000000000, 0x8000000000000000,
       0x8000000000000000)),
     0x0,
     "+0 (prod -, add +(neg of -0))"),
]

CANCEL_SPOTS = [
    ((("Fmadd", "F", 0x3F800000, 0x3F800000, 0xBF800000)), 0x0,
     "1*1 + -1 exact +0 (prod +, add -)"),
    ((("Fmsub", "F", 0x3F800000, 0x3F800000, 0x3F800000)), 0x0,
     "1 - 1 exact +0"),
    ((("Fnmadd", "F", 0x3F800000, 0x3F800000, 0xBF800000)), 0xC0000000,
     "-1 + -1 = -2 sanity"),
    ((("Fnmsub", "D", 0x3FF0000000000000, 0x3FF0000000000000,
       0xBFF0000000000000)),
     0x0,
     "-1 - -1 exact +0"),
    ((("Fmadd", "D", 0xBFF0000000000000, 0x3FF0000000000000,
       0x3FF0000000000000)),
     0x0,
     "-1 + 1 exact +0"),
    ((("Fmadd", "F", 0x4B000001, 0x4B000001, 0xD6800002)), 0x3F800000,
     "fused proof: (2^23+1)^2 - (2^46+2^24) = 1 exact; "
     "unfused mul rounds first and yields +0"),
    ((("Fmadd", "D", 0x4330000000000001, 0x4330000000000001,
       0xC670000000000002)),
     0x3FF0000000000000,
     "fused proof: (2^52+1)^2 - (2^104+2^53) = 1 exact; unfused yields +0"),
    ((("Fmadd", "F", 0x4B7FFFFF, 0x3F800000, 0x3F000000)), 0x4B800000,
     "16777215.5 tie rounds to even 2^24 (carry to exp 24)"),
    ((("Fmadd", "F", 0x4B7FFFFE, 0x3F800000, 0x3F000000)), 0x4B7FFFFE,
     "16777214.5 tie rounds to even (down)"),
    ((("Fmadd", "D", 0x433FFFFFFFFFFFFF, 0x3FF0000000000000,
       0x3FE0000000000000)),
     0x4340000000000000,
     "(2^53-1)+0.5 tie rounds to even 2^53 (carry)"),
    ((("Fmadd", "D", 0x433FFFFFFFFFFFFE, 0x3FF0000000000000,
       0x3FE0000000000000)),
     0x433FFFFFFFFFFFFE,
     "(2^53-2)+0.5 tie rounds to even (down)"),
]

FMA_EDGE_EXTRA = (SUBNORMAL_SPOTS + NAN_SPOTS + OVERFLOW_SPOTS +
                  UNDERFLOW_SPOTS + INFPROD_SPOTS + ZERO_SPOTS +
                  CANCEL_SPOTS)

# NaN bit patterns for the propagation sweep: quiet canonical both signs,
# signaling-pattern (quiet bit clear) both signs, quiet-bit-only payload,
# and max payloads both signs. Every one must classify NaN in every
# operand position for every op (payload/sign classification-only).
EDGE_NAN_PATTERNS = {
    "F": [0x7FC00000, 0xFFC00000, 0x7F800001, 0xFF800001,
          0x7FC00001, 0x7FFFFFFF, 0xFFFFFFFF],
    "D": [0x7FF8000000000000, 0xFFF8000000000000,
          0x7FF0000000000001, 0xFFF0000000000001,
          0x7FF8000000000001, 0x7FFFFFFFFFFFFFFF, 0xFFFFFFFFFFFFFFFF],
}

EDGE_FINITE_INF_PARTNERS = {
    "F": [0x3F800000, 0xC0000000, 0x1, 0x800000, 0x7F7FFFFF, 0xFF7FFFFF],
    "D": [0x3FF0000000000000, 0xC000000000000000, 0x1,
          0x10000000000000, 0x7FEFFFFFFFFFFFFF, 0xFFEFFFFFFFFFFFFF],
}


def _sign_of(bits, elem):
    """Sign bit of raw narrowed bits."""
    return (bits >> 31) & 1 if elem == "F" else (bits >> 63) & 1


def _neg_bits(bits, elem):
    """Exact negation (sign flip; preserves NaN-ness and payload)."""
    return bits ^ (0x80000000 if elem == "F" else 0x8000000000000000)


def read_text(path):
    return Path(path).read_text(encoding="utf-8")


def strip_comments(text):
    """Remove -- line comments (the corpus uses no {- -} blocks)."""
    return "\n".join(line.split("--", 1)[0] for line in text.split("\n"))


ARM_RE = re.compile(r"^  (\d+)# -> (\w+) (\d+)# (\d+)#$", re.M)
DEFAULT_RE = re.compile(r"^  _ -> -1#$", re.M)
NOINLINE_RE = re.compile(r"^\{-# NOINLINE (\w+) #-\}$", re.M)
EDEF_RE = re.compile(r"^(e(?:Fmadd|Fmsub|Fnmadd|Fnmsub)"
                     r"(?:FloatX4|FloatX8|FloatX16|DoubleX2|DoubleX4|DoubleX8)"
                     r") c obs =$", re.M)
KDEF_RE = re.compile(r"^(k(?:Fmadd|Fmsub|Fnmadd|Fnmsub)"
                     r"(?:FloatX4|FloatX8|FloatX16|DoubleX2|DoubleX4|DoubleX8)"
                     r") c obs =", re.M)
BLD_RE = re.compile(r"^eBld([XYZ])"
                    r"(FloatX4|FloatX8|FloatX16|DoubleX2|DoubleX4|DoubleX8)"
                    r" c i = case c of$", re.M)


def builder_body(text, operand, shape):
    """Return the definition lines of one eBld builder (sig excluded)."""
    lines = text.split("\n")
    head = "eBld%s%s c i = case c of" % (operand, shape)
    i = lines.index(head)
    body = []
    for line in lines[i + 1:]:
        body.append(line)
        if line == "  _ -> 0##":
            break
    assert body and body[-1] == "  _ -> 0##", (operand, shape)
    return body


def class_arm(body, cls):
    prefix = "  %d# -> " % cls
    found = [line for line in body if line.startswith(prefix)]
    assert len(found) == 1, (cls, found)
    return found[0]


class CaseTableTest(unittest.TestCase):
    def test_twenty_four_ops(self):
        self.assertEqual(len(OPS), 24)

    def test_block_layout(self):
        shapes = [op["shape"] for op in OPS]
        self.assertEqual(shapes, ["FloatX4"] * 4 + ["FloatX8"] * 4 +
                         ["FloatX16"] * 4 + ["DoubleX2"] * 4 +
                         ["DoubleX4"] * 4 + ["DoubleX8"] * 4)
        kinds = [op["op"] for op in OPS]
        self.assertEqual(kinds, ["Fmadd", "Fmsub", "Fnmadd", "Fnmsub"] * 6)

    def test_names(self):
        shape_base = {"FloatX4": 0, "FloatX8": 32, "FloatX16": 64,
                      "DoubleX2": 96, "DoubleX4": 128, "DoubleX8": 160}
        op_offset = {"Fmadd": 0, "Fmsub": 8, "Fnmadd": 16, "Fnmsub": 24}
        for i, op in enumerate(OPS):
            self.assertEqual(op["e"], "e" + op["op"] + op["shape"])
            self.assertEqual(op["k"], "k" + op["op"] + op["shape"])
            self.assertEqual(i * 8, shape_base[op["shape"]] +
                             op_offset[op["op"]])

    def test_primop_inventory(self):
        vec = sorted(op["vector"] for op in OPS)
        self.assertEqual(len(set(vec)), 24)
        self.assertEqual(len([v for v in vec if "FloatX" in v]), 12)
        scal = sorted(set(op["scalar"] for op in OPS))
        self.assertEqual(scal, ["fmaddDouble#", "fmaddFloat#",
                                "fmsubDouble#", "fmsubFloat#",
                                "fnmaddDouble#", "fnmaddFloat#",
                                "fnmsubDouble#", "fnmsubFloat#"])


class FoldUnitTest(unittest.TestCase):
    def test_obs0_nan_mapping(self):
        self.assertEqual(fold_obs0([0x0, None, 0x1], "F"), 4286578691)

    def test_obs0_wraps_mod_2pow64(self):
        self.assertEqual(fold_obs0([0xFFFFFFFFFFFFFFFF, 0x1], "D"), 1)

    def test_obs0_signed(self):
        self.assertEqual(fold_obs0([0x8000000000000000], "D"),
                         -9223372036854775808)

    def test_obs1_count(self):
        self.assertEqual(fold_obs1([True, False, True]), 2)

    def test_weight_sums(self):
        self.assertEqual(tri(4), 10)
        self.assertEqual(tri(16), 136)
        self.assertEqual(even_weight_sum(8), 16)
        self.assertEqual(odd_weight_sum(8), 20)
        self.assertEqual(even_weight_sum(2), 1)
        self.assertEqual(odd_weight_sum(2), 2)


class PinTest(unittest.TestCase):
    def test_spots_agree_with_rules(self):
        for (key, literal, _why) in SPOTS:
            op_index, cls, obs = key
            if obs == 1:
                self.assertEqual(pin_obs1(op_index, cls), literal, key)
            else:
                self.assertEqual(pin_obs0(op_index, cls), literal, key)

    def test_obs1_fully_pinned(self):
        for i in range(24):
            for c in range(4):
                v = pin_obs1(i, c)
                self.assertGreaterEqual(v, 0)
                self.assertLessEqual(v, WIDTHS[OPS[i]["shape"]])

    def test_obs0_pinned_classes(self):
        for i in range(24):
            for c in (0, 1, 2, 3):
                v = pin_obs0(i, c)
                self.assertGreaterEqual(v, -(1 << 63))
                self.assertLess(v, 1 << 63)
        with self.assertRaises(KeyError):
            pin_obs0(0, 4)
        with self.assertRaises(KeyError):
            pin_obs1(0, 4)

    def test_full_table_pinned(self):
        pinned = 0
        for i in range(24):
            for c in range(4):
                for obs in (0, 1):
                    if obs == 1:
                        pin_obs1(i, c)
                    else:
                        pin_obs0(i, c)
                    pinned += 1
        self.assertEqual(pinned, 192)


class ExactModelAgreementTest(unittest.TestCase):
    """Closed-form rules vs the independent exact single-rounding lane model."""

    def test_lane_spots(self):
        for (op, elem, lane), literal, why in LANE_SPOTS:
            with self.subTest(op=op, elem=elem, lane=lane, why=why):
                mask = 0xFFFFFFFF if elem == "F" else M64
                xb = ebld(elem, "X", 2, lane) & mask
                yb = ebld(elem, "Y", 2, lane) & mask
                zb = ebld(elem, "Z", 2, lane) & mask
                self.assertEqual(fma_lane(op, elem, xb, yb, zb), literal)

    def _model_lanes(self, op_index, edge_class):
        op = OPS[op_index]
        w = WIDTHS[op["shape"]]
        elem = ELEMS[op["shape"]]
        mask = 0xFFFFFFFF if elem == "F" else M64
        lanes = []
        for j in range(w):
            xb = ebld(elem, "X", edge_class, j) & mask
            yb = ebld(elem, "Y", edge_class, j) & mask
            zb = ebld(elem, "Z", edge_class, j) & mask
            lanes.append(fma_lane(op["op"], elem, xb, yb, zb))
        return lanes, elem

    def test_closed_form_rules_match_exact_model(self):
        for i in range(24):
            for c in (0, 1, 3):
                with self.subTest(op=i, edge_class=c):
                    lanes, elem = self._model_lanes(i, c)
                    self.assertEqual(fold_obs0(lanes, elem), pin_obs0(i, c))
                    nan_flags = [bits is None for bits in lanes]
                    self.assertEqual(fold_obs1(nan_flags), pin_obs1(i, c))

    def test_class2_fully_finite(self):
        # The "bounded" claim behind pin_obs1(c2) == 0, checked lane by
        # lane: no NaN and no infinity on any class-2 lane of any op.
        checked = 0
        for i in range(24):
            op = OPS[i]
            elem = ELEMS[op["shape"]]
            lanes, _ = self._model_lanes(i, 2)
            for lane in lanes:
                self.assertIsNotNone(lane, (i, lane))
                self.assertNotIn(lane, (POSINF[elem], NEGINF[elem]), (i, lane))
                checked += 1
        self.assertEqual(checked, sum(WIDTHS[op["shape"]] for op in OPS))


class EdgeExtraTest(unittest.TestCase):
    """Extended FP edge tables vs the exact single-rounding lane model."""

    def test_extra_spots(self):
        for (op, elem, xb, yb, zb), literal, why in FMA_EDGE_EXTRA:
            with self.subTest(op=op, elem=elem, xb=xb, yb=yb, zb=zb,
                              why=why):
                self.assertEqual(fma_lane(op, elem, xb, yb, zb), literal)

    def test_zero_matrix(self):
        # IEEE-754 6.3: an exact zero total is -0 iff both addends are
        # negative (product sign and effective addend sign, zeros
        # included), else +0. All 8 sign combos x 4 ops x 2 elems.
        checked = 0
        for op in ("Fmadd", "Fmsub", "Fnmadd", "Fnmsub"):
            negp = op in ("Fnmadd", "Fnmsub")
            nega = op in ("Fmsub", "Fnmsub")
            for elem in ("F", "D"):
                zeros = [0x0, NEGZERO[elem]]
                for xb in zeros:
                    for yb in zeros:
                        for zb in zeros:
                            xs = 1 if xb else 0
                            ys = 1 if yb else 0
                            zs = 1 if zb else 0
                            both_neg = ((xs ^ ys ^ negp) == 1
                                        and (zs ^ nega) == 1)
                            want = NEGZERO[elem] if both_neg else 0x0
                            with self.subTest(op=op, elem=elem, xb=xb,
                                              yb=yb, zb=zb):
                                self.assertEqual(
                                    fma_lane(op, elem, xb, yb, zb), want)
                            checked += 1
        self.assertEqual(checked, 64)

    def test_nan_sweep(self):
        # Any-NaN propagates (payload/sign classification-only). Partners
        # (1.0, +inf) pin dominance: without the NaN the lane would be
        # +inf, not NaN.
        checked = 0
        one = {"F": 0x3F800000, "D": 0x3FF0000000000000}
        for op in ("Fmadd", "Fmsub", "Fnmadd", "Fnmsub"):
            for elem in ("F", "D"):
                for nan in EDGE_NAN_PATTERNS[elem]:
                    for xb, yb, zb in (
                            (nan, one[elem], POSINF[elem]),
                            (one[elem], nan, POSINF[elem]),
                            (one[elem], one[elem], nan)):
                        with self.subTest(op=op, elem=elem, nan=nan,
                                          xb=xb, yb=yb, zb=zb):
                            self.assertIsNone(
                                fma_lane(op, elem, xb, yb, zb))
                        checked += 1
        self.assertEqual(checked, 168)

    def test_inf_zero_product_sweep(self):
        # 0 * inf is invalid -> NaN in every sign/order/op/elem combo,
        # dominating +0 and both infinities as the addend.
        checked = 0
        for op in ("Fmadd", "Fmsub", "Fnmadd", "Fnmsub"):
            for elem in ("F", "D"):
                zeros = [0x0, NEGZERO[elem]]
                infs = [POSINF[elem], NEGINF[elem]]
                for zb in (0x0, POSINF[elem], NEGINF[elem]):
                    for a in zeros:
                        for b in infs:
                            for xb, yb in ((a, b), (b, a)):
                                with self.subTest(op=op, elem=elem,
                                                  xb=xb, yb=yb, zb=zb):
                                    self.assertIsNone(
                                        fma_lane(op, elem, xb, yb, zb))
                                checked += 1
        self.assertEqual(checked, 192)

    def test_inf_finite_sign_rule(self):
        # inf * finite-nonzero = inf with xor sign (op negation folded);
        # +0 addend never cancels an infinity.
        checked = 0
        for op in ("Fmadd", "Fmsub", "Fnmadd", "Fnmsub"):
            negp = op in ("Fnmadd", "Fnmsub")
            for elem in ("F", "D"):
                for xb in (POSINF[elem], NEGINF[elem]):
                    for yb in EDGE_FINITE_INF_PARTNERS[elem]:
                        want = _fp_inf_bits(
                            elem, (_sign_of(xb, elem)
                                   ^ _sign_of(yb, elem) ^ negp) == 1)
                        with self.subTest(op=op, elem=elem, xb=xb, yb=yb):
                            self.assertEqual(
                                fma_lane(op, elem, xb, yb, 0x0), want)
                        checked += 1
        self.assertEqual(checked, 96)

    def test_inf_addition_rule(self):
        # inf +/- inf: opposite effective signs are invalid -> NaN,
        # matching signs keep the infinity.
        one = {"F": 0x3F800000, "D": 0x3FF0000000000000}
        checked = 0
        for op in ("Fmadd", "Fmsub", "Fnmadd", "Fnmsub"):
            negp = op in ("Fnmadd", "Fnmsub")
            nega = op in ("Fmsub", "Fnmsub")
            for elem in ("F", "D"):
                for xb in (POSINF[elem], NEGINF[elem]):
                    for zb in (POSINF[elem], NEGINF[elem]):
                        ps = _sign_of(xb, elem) ^ negp
                        az = _sign_of(zb, elem) ^ nega
                        want = (None if ps != az
                                else _fp_inf_bits(elem, ps == 1))
                        with self.subTest(op=op, elem=elem, xb=xb, zb=zb):
                            self.assertEqual(
                                fma_lane(op, elem, xb, one[elem], zb),
                                want)
                        checked += 1
        self.assertEqual(checked, 32)

    def _identity_inputs(self):
        """Deduplicated (elem, xb, yb, zb) over extra spots + all lanes."""
        seen = set()
        for (_op, elem, xb, yb, zb), _exp, _why in FMA_EDGE_EXTRA:
            seen.add((elem, xb, yb, zb))
        for op in OPS:
            elem = ELEMS[op["shape"]]
            w = WIDTHS[op["shape"]]
            mask = 0xFFFFFFFF if elem == "F" else M64
            for c in range(4):
                for j in range(w):
                    seen.add((elem,
                              ebld(elem, "X", c, j) & mask,
                              ebld(elem, "Y", c, j) & mask,
                              ebld(elem, "Z", c, j) & mask))
        return sorted(seen)

    def test_negation_identities(self):
        # Negation is exact, so op/negation correspondence holds
        # bit-for-bit (None-space) regardless of rounding:
        # fmsub(x,y,z) = fmadd(x,y,-z), fnmadd(x,y,z) = fmadd(-x,y,z),
        # fnmsub(x,y,z) = fmsub(-x,y,z).
        for elem, xb, yb, zb in self._identity_inputs():
            with self.subTest(elem=elem, xb=xb, yb=yb, zb=zb):
                self.assertEqual(
                    fma_lane("Fmsub", elem, xb, yb, zb),
                    fma_lane("Fmadd", elem, xb, yb, _neg_bits(zb, elem)))
                self.assertEqual(
                    fma_lane("Fnmadd", elem, xb, yb, zb),
                    fma_lane("Fmadd", elem, _neg_bits(xb, elem), yb, zb))
                self.assertEqual(
                    fma_lane("Fnmsub", elem, xb, yb, zb),
                    fma_lane("Fmsub", elem, _neg_bits(xb, elem), yb, zb))

    def test_xy_commutativity(self):
        # Multiplication commutes, so X/Y commute bit-for-bit for
        # every op (None-space).
        for op in ("Fmadd", "Fmsub", "Fnmadd", "Fnmsub"):
            for elem, xb, yb, zb in self._identity_inputs():
                with self.subTest(op=op, elem=elem, xb=xb, yb=yb, zb=zb):
                    self.assertEqual(fma_lane(op, elem, xb, yb, zb),
                                     fma_lane(op, elem, yb, xb, zb))

    def test_coverage_census(self):
        self.assertEqual(len(FMA_EDGE_EXTRA), 74)
        for name, table in (("subnormal", SUBNORMAL_SPOTS),
                            ("nan", NAN_SPOTS),
                            ("overflow", OVERFLOW_SPOTS),
                            ("underflow", UNDERFLOW_SPOTS),
                            ("infprod", INFPROD_SPOTS),
                            ("zero", ZERO_SPOTS),
                            ("cancel", CANCEL_SPOTS)):
            with self.subTest(category=name):
                self.assertTrue(table)
                self.assertEqual({row[0][1] for row in table},
                                 {"F", "D"})
        self.assertEqual({row[0][0] for row in FMA_EDGE_EXTRA},
                         {"Fmadd", "Fmsub", "Fnmadd", "Fnmsub"})


class SliceStructureTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text = read_text(SLICE)
        cls.code = strip_comments(cls.text)
        cls.lines = cls.text.split("\n")

    def test_spdx_and_module(self):
        self.assertTrue(self.text.startswith(
            "-- SPDX-License-Identifier: Apache-2.0\n"))
        self.assertIn("module VecFmaEdgeSlice (entry, caseCount) where",
                      self.text)
        self.assertIn("caseCount = 192", self.text)
        nopragma = "\n".join(l for l in self.text.split("\n")
                               if not l.startswith("{-#"))
        self.assertNotIn("{-", nopragma)

    def test_entry_arms_exact(self):
        arms = ARM_RE.findall(self.text)
        self.assertEqual(len(arms), 192)
        self.assertEqual([int(n) for n, _, _, _ in arms], list(range(192)))
        for n, worker, c, obs in arms:
            n = int(n)
            self.assertEqual(worker, OPS[n // 8]["e"])
            self.assertEqual(int(c), (n % 8) // 2)
            self.assertEqual(int(obs), n % 2)
        self.assertEqual(len(DEFAULT_RE.findall(self.text)), 1)

    def test_workers(self):
        self.assertEqual(sorted(NOINLINE_RE.findall(self.text)),
                         sorted(op["e"] for op in OPS))
        self.assertEqual(sorted(EDEF_RE.findall(self.text)),
                         sorted(op["e"] for op in OPS))

    def test_worker_bodies(self):
        for i, op in enumerate(OPS):
            with self.subTest(worker=op["e"]):
                j = self.lines.index("%s c obs =" % op["e"])
                pack, obs = self.lines[j + 1], self.lines[j + 2]
                self.assertIn("(%s " % op["vector"], pack)
                self.assertEqual(pack.count(op["vector"]), 1)
                self.assertIn("unpack%s#" % op["shape"], pack)
                self.assertEqual(pack.count("(pack%s#" % op["shape"]), 3)
                self.assertIn("-> case obs of", obs)
                refs = re.findall(r"eBld[XYZ]\w+", pack)
                self.assertEqual(len(refs), 3 * WIDTHS[op["shape"]])
                for ref in refs:
                    self.assertTrue(ref.endswith(op["shape"]), ref)

    def test_builders_present(self):
        found = [m for m in BLD_RE.finditer(self.text)]
        self.assertEqual(len(found), 18)

    def test_builders_uniform_across_widths(self):
        # The exact lane model transliterates one input table per element
        # kind; pin here that same-kind shapes carry byte-identical bodies.
        for operand in "XYZ":
            floats = [builder_body(self.text, operand, shape)
                      for shape in ("FloatX4", "FloatX8", "FloatX16")]
            self.assertEqual(floats[0], floats[1], operand)
            self.assertEqual(floats[0], floats[2], operand)
            doubles = [builder_body(self.text, operand, shape)
                       for shape in ("DoubleX2", "DoubleX4", "DoubleX8")]
            self.assertEqual(doubles[0], doubles[1], operand)
            self.assertEqual(doubles[0], doubles[2], operand)

    def test_edge_class_constants(self):
        for shape in WIDTHS:
            elem = ELEMS[shape]
            bodies = {o: builder_body(self.text, o, shape)
                      for o in "XYZ"}
            for o in "XYZ":
                arms = [class_arm(bodies[o], c) for c in range(4)]
                self.assertEqual(len(arms), 4)
            canon = "0x7FC00000" if elem == "F" else "0x7FF8000000000000"
            negnan = "0xFFC00000" if elem == "F" else "0xFFF8000000000000"
            negzero = "0x80000000" if elem == "F" else "0x8000000000000000"
            # c0: NaN mix with payload variety; Z all-NaN.
            for o in "XYZ":
                self.assertIn(canon, class_arm(bodies[o], 0))
            self.assertTrue(negnan in class_arm(bodies["X"], 0) or
                            negnan in class_arm(bodies["Y"], 0))
            z0 = class_arm(bodies["Z"], 0)
            self.assertIn("plusWord# %s## (int2Word# i)" % canon, z0)
            # c1: signed-zero mix on every operand.
            for o in "XYZ":
                self.assertIn(negzero, class_arm(bodies[o], 1))
            # c2: subnormal mix (min/max-subnormal, min-normal).
            x2 = class_arm(bodies["X"], 2)
            self.assertIn("0x1##", x2)
            if elem == "F":
                self.assertIn("0x7FFFFF", x2)
                self.assertIn("0x800000##", x2)
            else:
                self.assertIn("0xFFFFFFFFFFFFF", x2)
                self.assertIn("0x10000000000000", x2)
            self.assertIn("0x1##", class_arm(bodies["Z"], 2))
            # c3: infinity mix on X, +0/1.0 on Y, +0/+inf on Z.
            x3 = class_arm(bodies["X"], 3)
            self.assertIn("0x7F800000" if elem == "F"
                          else "0x7FF0000000000000", x3)
            self.assertIn("0xFF800000" if elem == "F"
                          else "0xFFF0000000000000", x3)

    def test_no_composition(self):
        self.assertEqual(re.findall(r"\(\w+ \. \w+\)", self.code), [])

    def test_balanced_delimiters(self):
        for a, b in (("(", ")"), ("[", "]"), ("{", "}")):
            self.assertEqual(self.text.count(a), self.text.count(b), a)


class ModelStructureTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text = read_text(MODEL)
        cls.code = strip_comments(cls.text)
        cls.lines = cls.text.split("\n")

    def test_spdx_and_module(self):
        self.assertTrue(self.text.startswith(
            "-- SPDX-License-Identifier: Apache-2.0\n"))
        self.assertIn("module VecFmaEdgeModel (modelEntry, caseCount) where",
                      self.text)
        self.assertIn("caseCount = 192", self.text)
        nopragma = "\n".join(l for l in self.text.split("\n")
                               if not l.startswith("{-#"))
        self.assertNotIn("{-", nopragma)

    def test_model_entry_arms_exact(self):
        arms = ARM_RE.findall(self.text)
        self.assertEqual(len(arms), 192)
        self.assertEqual([int(n) for n, _, _, _ in arms], list(range(192)))
        for n, worker, c, obs in arms:
            n = int(n)
            self.assertEqual(worker, OPS[n // 8]["k"])
            self.assertEqual(int(c), (n % 8) // 2)
            self.assertEqual(int(obs), n % 2)
        self.assertEqual(len(DEFAULT_RE.findall(self.text)), 1)

    def test_workers_and_loops(self):
        self.assertEqual(sorted(KDEF_RE.findall(self.text)),
                         sorted(op["k"] for op in OPS))
        for op in OPS:
            with self.subTest(worker=op["k"]):
                head = "%s c obs =" % op["k"]
                j = next(i for i, l in enumerate(self.lines)
                         if l.startswith(head))
                go_sig = self.lines[j + 1]
                go_head = self.lines[j + 2]
                loop = self.lines[j + 4]
                self.assertEqual(go_sig,
                                 "%sGo :: Int# -> Int# -> Int# -> Word# -> "
                                 "Int# -> Int#" % op["k"])
                self.assertIn("==# %d#" % WIDTHS[op["shape"]], go_head)
                self.assertIn("case %s " % op["scalar"], loop)
                self.assertEqual(loop.count(op["scalar"]), 1)
                self.assertEqual(loop.count("%sGo" % op["k"]), 2)
                refs = re.findall(r"eBld[XYZ]\w+", loop)
                self.assertEqual(len(refs), 3)
                for ref in refs:
                    self.assertTrue(ref.endswith(op["shape"]), ref)

    def test_no_vector_primops(self):
        vec = re.findall(r"(?:pack|unpack|broadcast|insert)"
                         r"(?:Float|Double)X\d+#", self.code)
        vec += re.findall(r"(?:fmadd|fmsub|fnmadd|fnmsub)"
                          r"(?:Float|Double)X\d+#", self.code)
        self.assertEqual(vec, [])

    def test_no_noinline(self):
        self.assertNotIn("NOINLINE", self.text)

    def test_builders_shared_with_slice(self):
        slice_text = read_text(SLICE)
        for shape in WIDTHS:
            for o in "XYZ":
                self.assertEqual(builder_body(self.text, o, shape),
                                 builder_body(slice_text, o, shape),
                                 (o, shape))

    def test_no_composition(self):
        self.assertEqual(re.findall(r"\(\w+ \. \w+\)", self.code), [])

    def test_balanced_delimiters(self):
        for a, b in (("(", ")"), ("[", "]"), ("{", "}")):
            self.assertEqual(self.text.count(a), self.text.count(b), a)


ENTRY_ARM_RE = re.compile(r"^    (\d+)# -> entry n -- (\w+) / (\S+) / (\S+) / cases (\d+)-(\d+)$", re.M)


class SelectedEntryTest(unittest.TestCase):
    """Pins VecFmaEdgeEntry.selectedEntry (operator-reported :84 included).

    The entry is a flat 24-worker dispatcher over the committed Slice
    workers plus the default-arm probe at 192; it reimplements nothing.
    """

    @classmethod
    def setUpClass(cls):
        cls.text = read_text(ENTRY)
        cls.code = strip_comments(cls.text)

    def test_spdx_and_module(self):
        self.assertTrue(self.text.startswith(
            "-- SPDX-License-Identifier: Apache-2.0\n"))
        self.assertIn("module VecFmaEdgeEntry (selectedEntry) where",
                      self.text)
        self.assertIn("import VecFmaEdgeSlice (entry)", self.text)
        self.assertIn("{-# NOINLINE selectedEntry #-}", self.text)
        self.assertIn("selectedEntry :: Int# -> Int#", self.code)
        nopragma = "\n".join(l for l in self.text.split("\n")
                               if not l.startswith("{-#"))
        self.assertNotIn("{-", nopragma)

    def test_selector_split(self):
        self.assertIn("let n = andI# n0 0x7FFFFFFF#", self.code)
        self.assertIn("w = quotInt# n 8#", self.code)
        self.assertIn("in case w of", self.code)

    def test_twenty_four_arms_exact(self):
        arms = ENTRY_ARM_RE.findall(self.text)
        self.assertEqual(len(arms), 24)
        for w, worker, primop, shape, lo, hi in arms:
            op = OPS[int(w)]
            self.assertEqual(worker, op["e"])
            self.assertEqual(primop, op["vector"])
            self.assertEqual(shape, op["shape"])
            self.assertEqual((int(lo), int(hi)), (int(w) * 8, int(w) * 8 + 7))

    def test_default_arm_probe(self):
        # Regression pin for the operator-reported :84 parse error:
        # (==#) is infix-only, so the scrutinee must read `n ==# 192#`.
        # The prefix form `case ==# n 192#` does not parse.
        self.assertIn("    _ -> case n ==# 192# of", self.text)
        self.assertNotIn("case ==#", self.text)
        self.assertIn(
            "      1# -> entry 192#"
            " -- committed default-arm probe (Slice default: -1#)",
            self.text)
        self.assertIn(
            "      _ -> -1#"
            " -- out of contract: deterministic Slice-default mirror",
            self.text)

    def test_no_reimplementation(self):
        self.assertEqual(EDEF_RE.findall(self.text), [])
        self.assertEqual(KDEF_RE.findall(self.text), [])
        vec = re.findall(r"(?:pack|unpack|fmadd|fmsub|fnmadd|fnmsub)"
                         r"(?:Float|Double)X\d+#", self.code)
        self.assertEqual(vec, [])

    def test_balanced_delimiters(self):
        for a, b in (("(", ")"), ("[", "]"), ("{", "}")):
            self.assertEqual(self.text.count(a), self.text.count(b), a)


class NativeMainTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text = read_text(MAIN)

    def test_main(self):
        self.assertTrue(self.text.startswith(
            "-- SPDX-License-Identifier: Apache-2.0\n"))
        self.assertIn("module Main where", self.text)
        self.assertIn("import VecFmaEdgeSlice (entry)", self.text)
        self.assertIn("mapM_ observe [0 .. 192]", self.text)
        nopragma = "\n".join(l for l in self.text.split("\n")
                               if not l.startswith("{-#"))
        self.assertNotIn("{-", nopragma)


DELIVERED_RE = re.compile(r"\b(?:wFmadd|wFmsub|wFnmadd|wFnmsub|wMin|wMax|"
                          r"mFmadd|mFmsub|mFnmadd|mFnmsub|mMin|mMax|"
                          r"bFma[A-Z]|VecFmaMinMax|Vfmm)\w*")


class DisjointnessTest(unittest.TestCase):
    def test_exact_file_set(self):
        names = sorted(p.name for p in HERE.iterdir()
                       if p.is_file() and p.suffix in (".hs", ".py"))
        self.assertEqual(names, ["VecFmaEdgeEntry.hs",
                                 "VecFmaEdgeModel.hs",
                                 "VecFmaEdgeSlice.hs",
                                 "VecFmaEdgeSliceNativeMain.hs",
                                 "test_vecfmaedge_scalarmodel.py"])

    def test_no_delivered_identifiers(self):
        for path in (SLICE, MODEL, MAIN, ENTRY):
            code = strip_comments(read_text(path))
            self.assertEqual(DELIVERED_RE.findall(code), [], path.name)

    def test_namespaces_distinct(self):
        slice_text = read_text(SLICE)
        e_workers = set(EDEF_RE.findall(slice_text))
        model_text = read_text(MODEL)
        k_workers = set(KDEF_RE.findall(model_text))
        self.assertEqual(len(e_workers), 24)
        self.assertEqual(len(k_workers), 24)
        self.assertTrue(all(w.startswith("e") for w in e_workers))
        self.assertTrue(all(w.startswith("k") for w in k_workers))
        self.assertEqual(e_workers & k_workers, set())


STAGED = os.environ.get("VECFMAEDGE_STAGED", "")


# Pending-leg record for the coordinator-staged differential. The staged
# comparison needs GHC capture outputs the authoring lane cannot produce
# (no GHC/frontend builds or captures here; captures run in the
# integrator's leased window). Owner: integrator. This record is pinned by
# StagedDifferentialTest so the pending leg can neither silently skip nor
# silently rot: without staged data the suite asserts the record; with
# staged data it runs the full 192-arm differential with complete pins
# (the class-2 carve-out is closed: every class is pinned).
STAGED_BLOCKER = {
    "owner": "integrator",
    "artifact": "VECFMAEDGE_STAGED/expected.json",
    "schema": '{"count": 192, "arms": {"<n>": {"slice": int, "model": int}}}',
    "slice_recipe": ("ghc --make -O1 -mfma -itests/primops/fixtures/vecfmaedge "
                     "VecFmaEdgeSliceNativeMain.hs -o vecfmaedge-probe "
                     "(rows 0..191; row 192 is the default-arm probe)"),
    "model_recipe": ("scalar-model capture over VecFmaEdgeModel.modelEntry "
                     "rows 0..191 (driver plus run owned by the coordinator)"),
    "acceptance": ("every staged arm equals the pinned obs value; "
                   "class-2 obs-0 included, no carve-out"),
}


class StagedDifferentialTest(unittest.TestCase):
    def test_staged_differential_or_documented_blocker(self):
        if not STAGED:
            # No silent skip: pin the pending-leg record instead.
            self.assertEqual(STAGED_BLOCKER["owner"], "integrator")
            self.assertEqual(CASE_COUNT, 192)
            for key in ("artifact", "schema", "slice_recipe",
                        "model_recipe", "acceptance"):
                self.assertTrue(STAGED_BLOCKER[key], key)
            return
        doc = json.loads((Path(STAGED) / "expected.json").read_text(
            encoding="utf-8"))
        self.assertEqual(doc["count"], CASE_COUNT)
        arms = doc["arms"]
        self.assertEqual(set(arms), {str(n) for n in range(CASE_COUNT)})
        for n in range(CASE_COUNT):
            cell = arms[str(n)]
            op = OPS[n // 8]
            c = (n % 8) // 2
            obs = n % 2
            for leg in ("slice", "model"):
                v = cell[leg]
                self.assertIsInstance(v, int, (n, leg))
                self.assertGreaterEqual(v, -(1 << 63), (n, leg))
                self.assertLess(v, 1 << 63, (n, leg))
                if obs == 1:
                    self.assertGreaterEqual(v, 0, (n, leg))
                    self.assertLessEqual(v, WIDTHS[op["shape"]], (n, leg))
            if obs == 1:
                pin = pin_obs1(n // 8, c)
            else:
                pin = pin_obs0(n // 8, c)
            self.assertEqual(cell["slice"], pin, n)
            self.assertEqual(cell["model"], pin, n)


if __name__ == "__main__":
    unittest.main()


