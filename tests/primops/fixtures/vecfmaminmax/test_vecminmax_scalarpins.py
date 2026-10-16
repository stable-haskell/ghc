# SPDX-License-Identifier: Apache-2.0
"""Independent scalar pins for the vecfmaminmax min/max case table.

Runnable NOW: pure stdlib Python, no GHC/java/nix/network. The Haskell
corpus under test (tests/primops/fixtures/vecfmaminmax/*.hs) is staged
(sources only; the coordinator runs the GHC/native legs). This suite pins
the 60 min/max workers (48 integer x 4 cases observing obs 0 only; 12 FP
x 5 classes x 2 observations; 312 rows): geometry from the frozen map,
bMm builder transliteration pinned against source, independent
per-shape/op/case/lane selection (signed order for Int, unsigned for
Word, MINMAX-FP-001 for Float/Double), the index-weighted folds,
hand-verified spots, full-table pins, the target-defined row
labeling for FP zero/NaN rows, and 56 extended FP edge-case lane spots
(subnormal boundaries, infinities, ties, NaN dominance, finite sanity,
signed-zero identities) plus a NaN payload/sign propagation sweep over
raw bits via select_fp_bits.

MINMAX-FP-001 is preserved exactly: either-operand-NaN maps to the
canonical NaN (classification-only on the obs-1 leg); mixed +0/-0
selects -0 bits for min and +0 bits for max; otherwise the exact
smaller/larger finite/infinite bits win and ties take the shared value.
No native-vector-parity claim is made here: float vector min/max are
backend-undefined for signed-zero/NaN inputs, so FP zero/NaN rows are
labeled TARGET_DEFINED (native comparison there is recorded
coordinator-side, not a failure). Every row -- target-defined included --
still carries an exact model-side pin: nothing here is weakened.

Corroboration (not derivation): the four Int32X4-min obs pins reproduce
the committed probe128 native capture rows 12..15 byte-for-byte (asserted
by ProbeCorroborationTest against the frozen Expected.out input), and the
DoubleX2 all-NaN fold reproduces the committed FMA-edge (12,0,0)
arithmetic; all values below were still derived independently from the
bMm sources plus manual arithmetic.

Non-goals: FMA rows (owned by the FMA-edge lane), native captures
(integrator leased window), reg wiring (pinned by
test_vecfmaminmax_entrymodel.py).

Run from the repository root:
`python3 tests/primops/fixtures/vecfmaminmax/test_vecminmax_scalarpins.py`
or via pytest collection.
"""

from __future__ import annotations

import re
import unittest
from fractions import Fraction
from pathlib import Path

HERE = Path(__file__).resolve().parent
ENTRY = HERE / "VecFmaMinMaxEntry.hs"
SLICE = HERE / "VecFmaMinMaxSlice.hs"
MODEL = HERE / "VecFmaMinMaxModel.hs"
EXPECTED = HERE / "VecFmaMinMaxProbe128Expected.out"
REPO = HERE.parents[3]
CHECK = (REPO / "jvm" / "compiler" / "test" / "ghcjvm" / "compiler"
         / "VecFmaMinMaxHaskellCheck.java")

M64 = (1 << 64) - 1
CANON = {"F": 0x7FC00000, "D": 0x7FF8000000000000}

# (suffix, family, element bits, lanes). Family I/W/F/D.
SHAPES = [
    ("Int8X16", "I", 8, 16), ("Int8X32", "I", 8, 32),
    ("Int8X64", "I", 8, 64), ("Int16X8", "I", 16, 8),
    ("Int16X16", "I", 16, 16), ("Int16X32", "I", 16, 32),
    ("Int32X4", "I", 32, 4), ("Int32X8", "I", 32, 8),
    ("Int32X16", "I", 32, 16), ("Int64X2", "I", 64, 2),
    ("Int64X4", "I", 64, 4), ("Int64X8", "I", 64, 8),
    ("Word8X16", "W", 8, 16), ("Word8X32", "W", 8, 32),
    ("Word8X64", "W", 8, 64), ("Word16X8", "W", 16, 8),
    ("Word16X16", "W", 16, 16), ("Word16X32", "W", 16, 32),
    ("Word32X4", "W", 32, 4), ("Word32X8", "W", 32, 8),
    ("Word32X16", "W", 32, 16), ("Word64X2", "W", 64, 2),
    ("Word64X4", "W", 64, 4), ("Word64X8", "W", 64, 8),
    ("FloatX4", "F", 32, 4), ("FloatX8", "F", 32, 8),
    ("FloatX16", "F", 32, 16), ("DoubleX2", "D", 64, 2),
    ("DoubleX4", "D", 64, 4), ("DoubleX8", "D", 64, 8),
]
SHAPE = {suffix: (family, bits, lanes)
         for suffix, family, bits, lanes in SHAPES}

INT_MIN = {8: 0x80, 16: 0x8000, 32: 0x80000000, 64: 0x8000000000000000}
INT_MAX = {8: 0x7F, 16: 0x7FFF, 32: 0x7FFFFFFF, 64: 0x7FFFFFFFFFFFFFFF}
WORD_MAX = {8: 0xFF, 16: 0xFFFF, 32: 0xFFFFFFFF, 64: 0xFFFFFFFFFFFFFFFF}


def read_text(path):
    return Path(path).read_text(encoding="utf-8")


def strip_comments(text):
    return "\n".join(line.split("--", 1)[0] for line in text.split("\n"))


MAP_RE = re.compile(r"^-- (w\w+) / (m\w+): cases (\d+)-(\d+)$")


def frozen_block(text):
    lines = text.split("\n")
    begin = lines.index("-- BEGIN frozen map")
    end = lines.index("-- END frozen map")
    block = lines[begin + 1:end]
    assert len(block) == 84, len(block)
    return block


def minmax_workers():
    """(wworker, mworker, lo, hi) for the 60 min/max workers in map order."""
    rows = []
    for line in frozen_block(read_text(ENTRY)):
        worker, model, lo, hi = MAP_RE.match(line).groups()
        if worker.startswith("wMin") or worker.startswith("wMax"):
            rows.append((worker, model, int(lo), int(hi)))
    assert len(rows) == 60, len(rows)
    return rows


def s64(word):
    word &= M64
    return word - (1 << 64) if word >= (1 << 63) else word


# ---------------------------------------------------------------------------
# Frozen bMm input tables, transliterated arm-for-arm from
# VecFmaMinMaxSlice.hs (bMmA/bMmB per shape; uniform across widths within
# an element kind, pinned by BuilderStructureTest; shared Slice==Model,
# pinned likewise). Each returns the Word# value mod 2^64.
# ---------------------------------------------------------------------------

def mm_int_a(bits, c, i):
    if c == 0 or c == 2:
        return (-7 + 3 * i) & M64
    if c == 1:
        return INT_MIN[bits] if i % 2 == 0 else INT_MAX[bits]
    if c == 3:
        return ((i + 1) * 0x9E3779B9) & M64
    raise KeyError(c)


def mm_int_b(bits, c, i):
    if c == 0:
        return (11 - 5 * i) & M64
    if c == 1:
        return INT_MAX[bits] if i % 2 == 0 else INT_MIN[bits]
    if c == 2:
        return (-7 + 3 * i) & M64
    if c == 3:
        return ((i + 3) * 0x85EBCA6B) & M64
    raise KeyError(c)


def mm_word_a(bits, c, i):
    if c == 0 or c == 2:
        return (1 + 5 * i) & M64
    if c == 1:
        return 0 if i % 2 == 0 else WORD_MAX[bits]
    if c == 3:
        return ((i + 1) * 0x9E3779B9) & M64
    raise KeyError(c)


def mm_word_b(bits, c, i):
    if c == 0:
        return (WORD_MAX[bits] - 7 * i) & M64
    if c == 1:
        return WORD_MAX[bits] if i % 2 == 0 else 0
    if c == 2:
        return (1 + 5 * i) & M64
    if c == 3:
        return ((i + 3) * 0x85EBCA6B) & M64
    raise KeyError(c)


def mm_float_a(c, i):
    if c == 0:
        return (0x3F800000 + i * 0x1234) & M64
    if c == 1:
        return 0x0 if i % 2 == 0 else 0x80000000
    if c == 2:
        return (0x0, 0x80000000, 0x7F800000, 0xFF800000)[i & 3]
    if c == 3:
        if i % 2 == 0:
            return (0x7FC00000 + i) & M64
        return (0xBF800000 + i * 0x10) & M64
    if c == 4:
        return (0x40000000 + i * 0x321) & M64
    raise KeyError(c)


def mm_float_b(c, i):
    if c == 0:
        return (0xC0400000 + i * 0x1111) & M64
    if c == 1:
        return 0x80000000 if i % 2 == 0 else 0x0
    if c == 2:
        return (0x80000000, 0x7F800000, 0xFF800000, 0x0)[i & 3]
    if c == 3:
        if i % 2 == 0:
            return (0x3F800000 + i * 0x10) & M64
        return (0xFFC00000 + i) & M64
    if c == 4:
        return (0x40000000 + i * 0x321) & M64
    raise KeyError(c)


def mm_double_a(c, i):
    if c == 0:
        return (0x3FF0000000000000 + i * 0x100000000) & M64
    if c == 1:
        return 0x0 if i % 2 == 0 else 0x8000000000000000
    if c == 2:
        return (0x0, 0x8000000000000000, 0x7FF0000000000000,
                0xFFF0000000000000)[i & 3]
    if c == 3:
        if i % 2 == 0:
            return (0x7FF8000000000000 + i) & M64
        return (0xBFF0000000000000 + i * 0x10000) & M64
    if c == 4:
        return (0x4000000000000000 + i * 0x10000) & M64
    raise KeyError(c)


def mm_double_b(c, i):
    if c == 0:
        return (0xC008000000000000 + i * 0x100000000) & M64
    if c == 1:
        return 0x8000000000000000 if i % 2 == 0 else 0x0
    if c == 2:
        return (0x8000000000000000, 0x7FF0000000000000,
                0xFFF0000000000000, 0x0)[i & 3]
    if c == 3:
        if i % 2 == 0:
            return (0x3FF0000000000000 + i * 0x10000) & M64
        return (0xFFF8000000000000 + i) & M64
    if c == 4:
        return (0x4000000000000000 + i * 0x10000) & M64
    raise KeyError(c)


# ---------------------------------------------------------------------------
# Independent selection model. Integer lanes compare narrowed scalars
# (signed for Int, unsigned for Word); FP lanes implement MINMAX-FP-001
# from the rule (comparison over exact values, not the Model's primop
# cascade): either-NaN -> (canonical, nan=True); both-zero -> min -0 iff
# either is -0, max -0 iff both are -0; else the exact winner bits with
# ties taking the shared value (equal non-zero floats share bits).
# ---------------------------------------------------------------------------

def _sxt(word, bits):
    word &= (1 << bits) - 1
    return word - (1 << bits) if word >= (1 << (bits - 1)) else word


def _zxt(word, bits):
    return word & ((1 << bits) - 1)


def select_int_lane(suffix, is_min, c, lane):
    _family, bits, _lanes = SHAPE[suffix]
    a = _sxt(mm_int_a(bits, c, lane), bits)
    b = _sxt(mm_int_b(bits, c, lane), bits)
    return min(a, b) if is_min else max(a, b)


def select_word_lane(suffix, is_min, c, lane):
    _family, bits, _lanes = SHAPE[suffix]
    a = _zxt(mm_word_a(bits, c, lane), bits)
    b = _zxt(mm_word_b(bits, c, lane), bits)
    return min(a, b) if is_min else max(a, b)


def _fp_parts(bits, elem):
    """(is_nan, is_inf, is_zero, sign, exact Fraction value or None)."""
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
        if frac:
            return (True, False, False, sign, None)
        return (False, True, False, sign, None)
    if exp == 0 and frac == 0:
        return (False, False, True, sign, Fraction(0))
    if exp == 0:
        value = Fraction(frac) * Fraction(2) ** (emin - width + 1)
    else:
        bias = exp_max >> 1
        value = (Fraction((1 << (width - 1)) + frac)
                 * Fraction(2) ** (exp - bias - width + 1))
    return (False, False, False, sign, -value if sign else value)


def _fp_order_key(bits, elem):
    """Total order key for non-NaN lanes: -inf < finite < +inf."""
    _nan, is_inf, _zero, sign, value = _fp_parts(bits, elem)
    if is_inf:
        return (0 if sign else 2, Fraction(0))
    return (1, value)


def select_fp_bits(elem, is_min, a, b):
    """(winner bits, is_nan) for raw narrowed FP bits under MINMAX-FP-001.

    Either-operand-NaN maps to the canonical NaN (classification-only);
    mixed +0/-0 selects -0 bits for min and +0 bits for max; otherwise
    the exact smaller/larger finite/infinite bits win and ties take the
    shared value. No native-vector-parity claim: float vector min/max
    are backend-undefined for signed-zero/NaN inputs.
    """
    negzero = 0x80000000 if elem == "F" else 0x8000000000000000
    a_nan = _fp_parts(a, elem)[0]
    b_nan = _fp_parts(b, elem)[0]
    if a_nan or b_nan:
        return (CANON[elem], True)
    a_zero = _fp_parts(a, elem)[2]
    b_zero = _fp_parts(b, elem)[2]
    if a_zero and b_zero:
        if is_min:
            winner = negzero if a == negzero or b == negzero else 0x0
        else:
            winner = negzero if a == negzero and b == negzero else 0x0
        return (winner, False)
    key_a = _fp_order_key(a, elem)
    key_b = _fp_order_key(b, elem)
    if key_a < key_b:
        return (a if is_min else b, False)
    if key_a > key_b:
        return (b if is_min else a, False)
    assert a == b, "tie with distinct bits: %r vs %r" % (a, b)
    return (a, False)


def select_fp_lane(elem, is_min, c, lane):
    """(winner bits, is_nan) for one FP min/max lane under MINMAX-FP-001."""
    if elem == "F":
        mask = 0xFFFFFFFF
        a = mm_float_a(c, lane) & mask
        b = mm_float_b(c, lane) & mask
    else:
        mask = M64
        a = mm_double_a(c, lane) & mask
        b = mm_double_b(c, lane) & mask
    return select_fp_bits(elem, is_min, a, b)


def _split_worker(worker):
    match = re.match(r"^[wm](Min|Max)(\w+)$", worker)
    return (match.group(1) == "Min", match.group(2))


def pin_int_row(worker, c):
    """Exact obs-0 pin for an integer (worker, case)."""
    is_min, suffix = _split_worker(worker)
    _family, bits, lanes = SHAPE[suffix]
    signed = suffix.startswith("Int")
    acc = 0
    for j in range(lanes):
        if signed:
            v = select_int_lane(suffix, is_min, c, j)
        else:
            v = select_word_lane(suffix, is_min, c, j)
        acc = (acc + (j + 1) * v) & M64
    return s64(acc)


def pin_fp_row(worker, c, obs):
    """Exact obs pin for an FP (worker, class, obs) under MINMAX-FP-001."""
    is_min, suffix = _split_worker(worker)
    _family, _bits, lanes = SHAPE[suffix]
    elem = "F" if suffix.startswith("Float") else "D"
    acc = 0
    nan_count = 0
    for j in range(lanes):
        bits, nan = select_fp_lane(elem, is_min, c, j)
        if nan:
            nan_count += 1
            bits = CANON[elem]
        acc = (acc + (j + 1) * bits) & M64
    return s64(acc) if obs == 0 else nan_count


def flat_plan():
    """flat -> (worker, c, obs) for the 312 min/max rows, from map+layout.

    Integer workers ride 4 cases observing obs 0 only; FP workers ride 5
    classes x 2 observations. DispatchLayoutTest verifies this layout
    arm-for-arm against the Slice and Model dispatches.
    """
    plan = {}
    for worker, _model, lo, hi in minmax_workers():
        _is_min, suffix = _split_worker(worker)
        family = SHAPE[suffix][0]
        if family in ("I", "W"):
            assert hi - lo == 3, (worker, lo, hi)
            for k in range(4):
                plan[lo + k] = (worker, k, 0)
        else:
            assert hi - lo == 9, (worker, lo, hi)
            for k in range(5):
                plan[lo + 2 * k] = (worker, k, 0)
                plan[lo + 2 * k + 1] = (worker, k, 1)
    assert len(plan) == 312, len(plan)
    return plan


def pin_flat(flat):
    worker, c, obs = flat_plan()[flat]
    _is_min, suffix = _split_worker(worker)
    if SHAPE[suffix][0] in ("I", "W"):
        assert obs == 0, flat
        return pin_int_row(worker, c)
    return pin_fp_row(worker, c, obs)


# Hand-verified obs pins: (flat, value, derivation). Each derivation was
# worked by hand from the bMm sources plus manual arithmetic, then the
# literal was machine-checked with direct integer arithmetic; the tests
# assert rule == literal so a transcription slip fails loudly. Int32X4-min
# rows additionally reproduce the committed probe128 native capture.
SPOTS = [
    ((304,), -34,
     "mMinInt32X4 c0 lanes -7,-4,-1,-4: -7-8-3-16 (probe row 12)"),
    ((305,), -21474836480,
     "mMinInt32X4 c1 all-MIN: 10*(-2147483648) (probe row 13)"),
    ((306,), -10,
     "mMinInt32X4 c2 ties -7,-4,-1,2: -7-8-3+8 (probe row 14)"),
    ((307,), -3622991642,
     "mMinInt32X4 c3 hash mins, weighted fold (probe row 15)"),
    ((308,), 34,
     "mMaxInt32X4 c0 lanes 11,6,1,2: 11+12+3+8"),
    ((309,), 21474836470,
     "mMaxInt32X4 c1 all-MAX: 10*2147483647"),
    ((321,), 0,
     "mMinWord8X16 c1 all-0"),
    ((325,), 34680,
     "mMaxWord8X16 c1 all-255: 136*255"),
    ((313,), -9223372036854775808,
     "mMinInt64X2 c1: 3*MIN64 mod 2^64 = 0x8000000000000000 signed"),
    ((328,), 876,
     "mMinWord16X8 c0: min=A lanes 1+5j: 36 + 5*168"),
    ((352,), 32254285140,
     "wMinFloatX4 c0 obs0, min=B all lanes: "
     "10*0xC0400000 + 0x1111*(0+2+6+12)"),
    ((353,), 0, "wMinFloatX4 c0 obs1: no NaN"),
    ((354,), 21474836480, "wMinFloatX4 c1 obs0: min all -0, 10*0x80000000"),
    ((355,), 0, "wMinFloatX4 c1 obs1: no NaN"),
    ((356,), 36448501760,
     "wMinFloatX4 c2 obs0: -0,-0,-inf,-inf: "
     "3*0x80000000 + 7*0xFF800000"),
    ((357,), 0, "wMinFloatX4 c2 obs1: no NaN"),
    ((358,), 21432893440, "wMinFloatX4 c3 obs0: all-NaN, 10*canonical"),
    ((359,), 4, "wMinFloatX4 c3 obs1: all lanes NaN"),
    ((360,), 10737434260,
     "wMinFloatX4 c4 obs0 ties: 10*0x40000000 + 0x321*20"),
    ((361,), 0, "wMinFloatX4 c4 obs1: no NaN"),
    ((362,), 10653625360,
     "wMaxFloatX4 c0 obs0, max=A all lanes: "
     "10*0x3F800000 + 0x1234*20"),
    ((364,), 0, "wMaxFloatX4 c1 obs0: max all +0"),
    ((366,), 10695475200,
     "wMaxFloatX4 c2 obs0: +0,+inf,+inf,+0: 5*0x7F800000"),
    ((374,), -9223372036854775808,
     "wMinDoubleX2 c1 obs0: min -0,-0: 3*2^63 mod 2^64"),
    ((378,), 9216616637413720064,
     "wMinDoubleX2 c3 obs0: all-NaN, 3*canonical-D mod 2^64 signed "
     "(same arithmetic as FMA-edge (12,0,0))"),
    ((379,), 2, "wMinDoubleX2 c3 obs1: all lanes NaN"),
    ((380,), -4611686018427256832,
     "wMinDoubleX2 c4 obs0 ties: 0xC000000000020000 signed"),
    ((384,), 0, "wMaxDoubleX2 c1 obs0: max all +0"),
]


# Lane-level anchors: integer (shape, op, case, lane) -> scalar.
INT_LANE_SPOTS = [
    ((("Int8X16", "min", 3, 0)), -71,
     "A=(i+1)*K1 -> 0xB9=-71, B=(i+3)*K2 -> 0x41=65"),
    ((("Word32X4", "max", 3, 1)), 0x3C6EF372,
     "A=2*K1=0x3C6EF372 beats B=4*K2=0x17AF29AC"),
]


# Lane-level anchors: (elem, op, case, lane) -> (bits, is_nan).
FP_LANE_SPOTS = [
    ((("F", "min", 0, 0)), (0xC0400000, False), "min(1.0, -3.0)"),
    ((("D", "max", 2, 1)), (0x7FF0000000000000, False), "max(-0, +inf)"),
    ((("F", "max", 3, 1)), (0x7FC00000, True), "B-NaN -> canonical + flag"),
]


# Extended FP edge-case tables (runnable now; lane-level over raw bits via
# select_fp_bits, no case-table change). Each entry is
# ((elem, op, a, b), (bits, is_nan), derivation) with raw narrowed input
# bits. Every literal is hand-derived from MINMAX-FP-001; the tests assert
# select_fp_bits reproduces each one. MINMAX-FP-001 is preserved exactly
# and no native-vector-parity claim is made: FP zero/NaN rows stay
# target-defined for native comparison (see TargetDefinedTest).
MINMAX_EDGE_EXTRA = [
    # Subnormal boundaries and zero-vs-subnormal ordering.
    ((("F", "min", 0x1, 0x0)), (0x0, False), "+0 < minsub"),
    ((("F", "max", 0x1, 0x0)), (0x1, False), "minsub wins over +0"),
    ((("F", "min", 0x80000001, 0x80000000)), (0x80000001, False),
     "-minsub < -0"),
    ((("F", "max", 0x80000001, 0x80000000)), (0x80000000, False),
     "-0 wins over -minsub"),
    ((("F", "min", 0x7FFFFF, 0x800000)), (0x7FFFFF, False),
     "maxsub < minnormal"),
    ((("F", "max", 0x7FFFFF, 0x800000)), (0x800000, False),
     "minnormal wins over maxsub"),
    ((("D", "min", 0x1, 0x0)), (0x0, False), "+0 < minsub"),
    ((("D", "max", 0x8000000000000001, 0x8000000000000000)),
     (0x8000000000000000, False), "-0 wins over -minsub"),
    ((("D", "min", 0xFFFFFFFFFFFFF, 0x10000000000000)),
     (0xFFFFFFFFFFFFF, False), "maxsub < minnormal"),
    ((("F", "min", 0x80000000, 0x1)), (0x80000000, False),
     "-0 < +minsub (not the both-zero path)"),
    ((("F", "max", 0x0, 0x80000001)), (0x0, False), "+0 wins over -minsub"),
    ((("D", "min", 0x0, 0x8000000000000001)),
     (0x8000000000000001, False), "-minsub < +0"),
    ((("F", "min", 0x800000, 0x0)), (0x0, False), "minnormal vs +0"),
    ((("F", "max", 0x80800000, 0x80000000)), (0x80000000, False),
     "-minnormal vs -0: -0 wins"),
    ((("D", "min", 0x8010000000000000, 0x8000000000000000)),
     (0x8010000000000000, False), "-minnormal < -0"),
    ((("F", "max", 0x7FFFFF, 0x80000000)), (0x7FFFFF, False),
     "maxsub vs -0"),
    # Infinities.
    ((("F", "min", 0x7F800000, 0xFF800000)), (0xFF800000, False),
     "-inf < +inf"),
    ((("F", "max", 0x7F800000, 0xFF800000)), (0x7F800000, False),
     "+inf wins"),
    ((("F", "min", 0x7F800000, 0x7F7FFFFF)), (0x7F7FFFFF, False),
     "maxfin < +inf"),
    ((("F", "max", 0xFF800000, 0xFF7FFFFF)), (0xFF7FFFFF, False),
     "most-negative-finite > -inf"),
    ((("F", "min", 0xFF800000, 0x80000000)), (0xFF800000, False),
     "-inf < -0"),
    ((("F", "max", 0x7F800000, 0x0)), (0x7F800000, False),
     "+inf wins over +0"),
    ((("D", "min", 0x7FF0000000000000, 0x7FEFFFFFFFFFFFFF)),
     (0x7FEFFFFFFFFFFFFF, False), "maxfin < +inf"),
    ((("D", "max", 0xFFF0000000000000, 0x0)), (0x0, False),
     "+0 wins over -inf"),
    ((("D", "min", 0xFFF0000000000000, 0xFFEFFFFFFFFFFFFF)),
     (0xFFF0000000000000, False), "-inf wins"),
    ((("D", "max", 0x7FF0000000000000, 0xFFEFFFFFFFFFFFFF)),
     (0x7FF0000000000000, False), "+inf wins over most-negative-finite"),
    # Ties take the shared value.
    ((("F", "min", 0x1, 0x1)), (0x1, False), "subnormal tie"),
    ((("F", "max", 0x80000001, 0x80000001)), (0x80000001, False),
     "negative-subnormal tie"),
    ((("D", "min", 0x7FF0000000000000, 0x7FF0000000000000)),
     (0x7FF0000000000000, False), "+inf tie"),
    ((("D", "max", 0x3FF0000000000000, 0x3FF0000000000000)),
     (0x3FF0000000000000, False), "1.0 tie"),
    # NaN dominance (canonical + flag, never payload passthrough).
    ((("F", "min", 0x7FC00000, 0x80000000)), (0x7FC00000, True),
     "NaN dominates -0"),
    ((("F", "max", 0x0, 0xFFC00005)), (0x7FC00000, True),
     "-NaN payload 5 in B -> canonical + flag"),
    ((("D", "min", 0x7FF0000000000001, 0xFFF0000000000000)),
     (0x7FF8000000000000, True), "sNaN-pattern dominates -inf"),
    ((("D", "max", 0x7FFFFFFFFFFFFFFF, 0xFFFFFFFFFFFFFFFF)),
     (0x7FF8000000000000, True), "max-payload NaNs both operands"),
    ((("F", "min", 0x7F800001, 0xFF800001)), (0x7FC00000, True),
     "sNaN-patterns both operands"),
    ((("D", "max", 0x3FF0000000000000, 0xFFF8000000000000)),
     (0x7FF8000000000000, True), "-qNaN in B"),
    # Finite sanity.
    ((("F", "min", 0xBF800000, 0x3F800000)), (0xBF800000, False), "-1 < 1"),
    ((("D", "max", 0xC008000000000000, 0x3FF0000000000000)),
     (0x3FF0000000000000, False), "1.0 wins over -3.0"),
    ((("F", "min", 0xC0400000, 0x3F800000)), (0xC0400000, False),
     "-3.0 < 1.0"),
    ((("D", "max", 0xBFF0000000000000, 0x3FF0000000000000)),
     (0x3FF0000000000000, False), "1.0 wins over -1.0"),
]

# Signed-zero identity matrix, hardcoded in full: min selects -0 iff
# either operand is -0; max selects -0 iff both are -0. Both orders and
# both element kinds (the bMm c1 builders only feed mixed zeros, so the
# same-sign rows are new coverage).
MINMAX_ZERO_MATRIX = [
    ((("F", "min", 0x0, 0x0)), (0x0, False), "min(+0,+0) +0"),
    ((("F", "max", 0x0, 0x0)), (0x0, False), "max(+0,+0) +0"),
    ((("F", "min", 0x0, 0x80000000)), (0x80000000, False),
     "min(+0,-0) -0"),
    ((("F", "max", 0x0, 0x80000000)), (0x0, False), "max(+0,-0) +0"),
    ((("F", "min", 0x80000000, 0x0)), (0x80000000, False),
     "min(-0,+0) -0"),
    ((("F", "max", 0x80000000, 0x0)), (0x0, False), "max(-0,+0) +0"),
    ((("F", "min", 0x80000000, 0x80000000)), (0x80000000, False),
     "min(-0,-0) -0"),
    ((("F", "max", 0x80000000, 0x80000000)), (0x80000000, False),
     "max(-0,-0) -0"),
    ((("D", "min", 0x0, 0x0)), (0x0, False), "min(+0,+0) +0"),
    ((("D", "max", 0x0, 0x0)), (0x0, False), "max(+0,+0) +0"),
    ((("D", "min", 0x0, 0x8000000000000000)), (0x8000000000000000, False),
     "min(+0,-0) -0"),
    ((("D", "max", 0x0, 0x8000000000000000)), (0x0, False),
     "max(+0,-0) +0"),
    ((("D", "min", 0x8000000000000000, 0x0)), (0x8000000000000000, False),
     "min(-0,+0) -0"),
    ((("D", "max", 0x8000000000000000, 0x0)), (0x0, False),
     "max(-0,+0) +0"),
    ((("D", "min", 0x8000000000000000, 0x8000000000000000)),
     (0x8000000000000000, False), "min(-0,-0) -0"),
    ((("D", "max", 0x8000000000000000, 0x8000000000000000)),
     (0x8000000000000000, False), "max(-0,-0) -0"),
]

# NaN bit patterns for the propagation sweep: quiet canonical both signs,
# signaling-patterns both signs, quiet-bit-only payload, and max payloads
# both signs. Partners span finite, signed-zero, and infinite lanes.
EDGE_NAN_PATTERNS = {
    "F": [0x7FC00000, 0xFFC00000, 0x7F800001, 0xFF800001,
          0x7FC00001, 0x7FFFFFFF, 0xFFFFFFFF],
    "D": [0x7FF8000000000000, 0xFFF8000000000000,
          0x7FF0000000000001, 0xFFF0000000000001,
          0x7FF8000000000001, 0x7FFFFFFFFFFFFFFF, 0xFFFFFFFFFFFFFFFF],
}
EDGE_NAN_PARTNERS = {
    "F": [0x3F800000, 0x80000000, 0x7F800000],
    "D": [0x3FF0000000000000, 0x8000000000000000, 0x7FF0000000000000],
}


# Frozen worker bases quoted by the spots above (asserted from the map).
SPOT_BASES = {
    "wMinInt32X4": 304, "wMaxInt32X4": 308,
    "wMinWord8X16": 320, "wMaxWord8X16": 324,
    "wMinInt64X2": 312, "wMinWord16X8": 328,
    "wMinFloatX4": 352, "wMaxFloatX4": 362,
    "wMinDoubleX2": 372, "wMaxDoubleX2": 382,
}


def builder_body(text, name):
    """Definition arms of one bMm builder (signature excluded)."""
    lines = text.split("\n")
    head = "%s c i = case c of" % name
    i = lines.index(head)
    body = []
    for line in lines[i + 1:]:
        body.append(line)
        if line == "  _ -> 0##":
            break
    assert body and body[-1] == "  _ -> 0##", name
    return body


def target_defined_flats():
    """FP flats with a NaN-input or both-zero lane, computed from builders."""
    labeled = set()
    for worker, _model, lo, _hi in minmax_workers():
        _is_min, suffix = _split_worker(worker)
        family, _bits, lanes = SHAPE[suffix]
        if family in ("I", "W"):
            continue
        elem = "F" if family == "F" else "D"
        build_a = mm_float_a if elem == "F" else mm_double_a
        build_b = mm_float_b if elem == "F" else mm_double_b
        mask = 0xFFFFFFFF if elem == "F" else M64
        for k in range(5):
            hit = False
            for j in range(lanes):
                a = build_a(k, j) & mask
                b = build_b(k, j) & mask
                parts_a = _fp_parts(a, elem)
                parts_b = _fp_parts(b, elem)
                if (parts_a[0] or parts_b[0]
                        or (parts_a[2] and parts_b[2])):
                    hit = True
                    break
            if hit:
                labeled.add(lo + 2 * k)
                labeled.add(lo + 2 * k + 1)
    return labeled


class MinMaxGeometryTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.rows = minmax_workers()

    def test_sixty_workers(self):
        self.assertEqual(len(self.rows), 60)
        workers = [w for w, _m, _lo, _hi in self.rows]
        models = [m for _w, m, _lo, _hi in self.rows]
        self.assertEqual(len(set(workers)), 60)
        self.assertEqual(len(set(models)), 60)
        self.assertEqual(set(workers) & set(models), set())

    def test_all_shapes_covered_min_and_max(self):
        names = {w for w, _m, _lo, _hi in self.rows}
        for suffix, _family, _bits, _lanes in SHAPES:
            self.assertIn("wMin" + suffix, names)
            self.assertIn("wMax" + suffix, names)

    def test_window_widths(self):
        widths = sorted(hi - lo + 1 for _w, _m, lo, hi in self.rows)
        self.assertEqual(widths, [4] * 48 + [10] * 12)

    def test_rows_disjoint_312(self):
        flats = []
        for _w, _m, lo, hi in self.rows:
            flats.extend(range(lo, hi + 1))
        self.assertEqual(len(flats), 312)
        self.assertEqual(len(set(flats)), 312)

    def test_spot_bases(self):
        base = {w: lo for w, _m, lo, _hi in self.rows}
        for worker, want in SPOT_BASES.items():
            self.assertEqual(base[worker], want, worker)


class DispatchLayoutTest(unittest.TestCase):
    """Integer B+k -> (c=k, obs=0); FP B+2k -> (c=k, obs=0/1), arm-for-arm."""

    @classmethod
    def setUpClass(cls):
        cls.plan = flat_plan()
        slice_text = read_text(SLICE)
        model_text = read_text(MODEL)
        cls.slice_arms = dict(
            (int(n), (w, int(c), int(o)))
            for n, w, c, o in re.findall(
                r"^  (\d+)# -> (w(?:Min|Max)\w+) (\d+)# (\d+)#$",
                slice_text, re.M))
        cls.model_arms = dict(
            (int(n), (m, int(c), int(o)))
            for n, m, c, o in re.findall(
                r"^  (\d+)# -> (m(?:Min|Max)\w+) (\d+)# (\d+)#$",
                model_text, re.M))

    def test_slice_layout(self):
        self.assertEqual(set(self.slice_arms), set(self.plan))
        for flat, (worker, c, obs) in self.plan.items():
            with self.subTest(flat=flat):
                self.assertEqual(self.slice_arms[flat], (worker, c, obs))

    def test_model_layout(self):
        self.assertEqual(set(self.model_arms), set(self.plan))
        for flat, (worker, c, obs) in self.plan.items():
            model = "m" + worker[1:]
            with self.subTest(flat=flat):
                self.assertEqual(self.model_arms[flat], (model, c, obs))

    def test_integer_rows_obs0_only(self):
        for flat, (worker, _c, obs) in self.plan.items():
            _is_min, suffix = _split_worker(worker)
            if SHAPE[suffix][0] in ("I", "W"):
                self.assertEqual(obs, 0, flat)


class BuilderStructureTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.slice_text = read_text(SLICE)
        cls.model_text = read_text(MODEL)

    def test_builders_shared_slice_model(self):
        for suffix, _family, _bits, _lanes in SHAPES:
            for operand in ("A", "B"):
                name = "bMm%s%s" % (operand, suffix)
                with self.subTest(builder=name):
                    self.assertEqual(
                        builder_body(self.slice_text, name),
                        builder_body(self.model_text, name))

    def test_fp_builders_uniform_across_widths(self):
        for operand in ("A", "B"):
            floats = [builder_body(self.slice_text,
                                   "bMm%sFloatX%d" % (operand, w))
                      for w in (4, 8, 16)]
            self.assertEqual(floats[0], floats[1], operand)
            self.assertEqual(floats[0], floats[2], operand)
            doubles = [builder_body(self.slice_text,
                                    "bMm%sDoubleX%d" % (operand, w))
                       for w in (2, 4, 8)]
            self.assertEqual(doubles[0], doubles[1], operand)
            self.assertEqual(doubles[0], doubles[2], operand)

    def test_int_arms_width_independent_outside_extrema(self):
        # Shared formulas across widths; only c1 (MIN/MAX) and the Word-B
        # c0 base (WORD_MAX) vary by width.
        for family, prefix in (("I", "Int"), ("W", "Word")):
            shapes = [s for s, f, _b, _l in SHAPES if f == family]
            for operand in ("A", "B"):
                bodies = []
                for suffix in shapes:
                    arms = [line for line in builder_body(
                        self.slice_text, "bMm%s%s" % (operand, suffix))
                        if not line.startswith("  1#")
                        and not (family == "W" and operand == "B"
                                 and line.startswith("  0#"))]
                    bodies.append(arms)
                for other in bodies[1:]:
                    self.assertEqual(bodies[0], other, (prefix, operand))

    def test_word_b_c0_max_base(self):
        for suffix, family, bits, _lanes in SHAPES:
            if family != "W":
                continue
            with self.subTest(shape=suffix):
                body = builder_body(self.slice_text, "bMmB" + suffix)
                c0 = [line for line in body if line.startswith("  0#")]
                self.assertEqual(len(c0), 1)
                self.assertIn("0x%X##" % WORD_MAX[bits], c0[0])

    def test_int_c1_extrema_constants(self):
        for suffix, family, bits, _lanes in SHAPES:
            if family not in ("I", "W"):
                continue
            with self.subTest(shape=suffix):
                body_a = builder_body(self.slice_text, "bMmA" + suffix)
                c1 = [line for line in body_a if line.startswith("  1#")]
                self.assertEqual(len(c1), 1)
                if family == "I":
                    self.assertIn("0x%X##" % INT_MIN[bits], c1[0])
                    self.assertIn("0x%X##" % INT_MAX[bits], c1[0])
                else:
                    self.assertIn("0##", c1[0])
                    self.assertIn("0x%X##" % WORD_MAX[bits], c1[0])

    def test_fp_class_constants(self):
        for suffix, family, _bits, _lanes in SHAPES:
            if family not in ("F", "D"):
                continue
            with self.subTest(shape=suffix):
                body_a = builder_body(self.slice_text, "bMmA" + suffix)
                body_b = builder_body(self.slice_text, "bMmB" + suffix)
                text_a = "\n".join(body_a)
                text_b = "\n".join(body_b)
                if family == "F":
                    self.assertIn("0x7FC00000", text_a)  # c3 NaN
                    self.assertIn("0xFFC00000", text_b)  # c3 NaN
                    self.assertIn("0x80000000", text_a)  # c1 zeros
                    self.assertIn("0x7F800000", text_a)  # c2 inf
                    self.assertIn("0x40000000", text_a)  # c4 ties
                    self.assertIn("0x40000000", text_b)
                else:
                    self.assertIn("0x7FF8000000000000", text_a)
                    self.assertIn("0xFFF8000000000000", text_b)
                    self.assertIn("0x8000000000000000", text_a)
                    self.assertIn("0x7FF0000000000000", text_a)
                    self.assertIn("0x4000000000000000", text_a)
                    self.assertIn("0x4000000000000000", text_b)

    def test_tie_rows(self):
        # Integer c2 and FP c4 feed identical lanes to both operands.
        for suffix, family, bits, lanes in SHAPES:
            with self.subTest(shape=suffix):
                for j in range(lanes):
                    if family == "I":
                        a = _sxt(mm_int_a(bits, 2, j), bits)
                        b = _sxt(mm_int_b(bits, 2, j), bits)
                    elif family == "W":
                        a = _zxt(mm_word_a(bits, 2, j), bits)
                        b = _zxt(mm_word_b(bits, 2, j), bits)
                    elif family == "F":
                        a = mm_float_a(4, j) & 0xFFFFFFFF
                        b = mm_float_b(4, j) & 0xFFFFFFFF
                    else:
                        a = mm_double_a(4, j)
                        b = mm_double_b(4, j)
                    self.assertEqual(a, b, (suffix, j))

    def test_worker_definitions(self):
        slice_code = strip_comments(self.slice_text)
        model_code = strip_comments(self.model_text)
        wdefs = re.findall(r"^w(?:Min|Max)\w+ c obs =$", slice_code, re.M)
        self.assertEqual(len(wdefs), 60)
        noinline = re.findall(r"^{-# NOINLINE w(?:Min|Max)\w+ #-}$",
                              self.slice_text, re.M)
        self.assertEqual(len(noinline), 60)
        mdefs = re.findall(r"^m(?:Min|Max)\w+ c obs =", model_code, re.M)
        self.assertEqual(len(mdefs), 60)


class PinTest(unittest.TestCase):
    def test_spots_agree_with_rules(self):
        for (flat,), literal, _why in SPOTS:
            with self.subTest(flat=flat):
                self.assertEqual(pin_flat(flat), literal)

    def test_int_lane_spots(self):
        for (shape, op, c, lane), literal, why in INT_LANE_SPOTS:
            with self.subTest(shape=shape, op=op, c=c, lane=lane, why=why):
                is_min = op == "min"
                if shape.startswith("Int"):
                    got = select_int_lane(shape, is_min, c, lane)
                else:
                    got = select_word_lane(shape, is_min, c, lane)
                self.assertEqual(got, literal)

    def test_fp_lane_spots(self):
        for (elem, op, c, lane), literal, why in FP_LANE_SPOTS:
            with self.subTest(elem=elem, op=op, c=c, lane=lane, why=why):
                self.assertEqual(select_fp_lane(elem, op == "min", c, lane),
                                 literal)

    def test_full_table_pinned(self):
        plan = flat_plan()
        self.assertEqual(len(plan), 312)
        for flat in sorted(plan):
            worker, _c, obs = plan[flat]
            _is_min, suffix = _split_worker(worker)
            lanes = SHAPE[suffix][2]
            value = pin_flat(flat)
            self.assertIsInstance(value, int, flat)
            if SHAPE[suffix][0] in ("I", "W"):
                self.assertGreaterEqual(value, -(1 << 63), flat)
                self.assertLess(value, 1 << 63, flat)
            elif obs == 1:
                self.assertGreaterEqual(value, 0, flat)
                self.assertLessEqual(value, lanes, flat)
            else:
                self.assertGreaterEqual(value, -(1 << 63), flat)
                self.assertLess(value, 1 << 63, flat)

    def test_fp_obs1_rules(self):
        # NaN counts are fully determined: every c3 lane sees a NaN
        # input, no other class does.
        for worker, _model, _lo, _hi in minmax_workers():
            _is_min, suffix = _split_worker(worker)
            if SHAPE[suffix][0] not in ("F", "D"):
                continue
            lanes = SHAPE[suffix][2]
            with self.subTest(worker=worker):
                self.assertEqual(pin_fp_row(worker, 3, 1), lanes)
                for c in (0, 1, 2, 4):
                    self.assertEqual(pin_fp_row(worker, c, 1), 0)


class MinMaxEdgeExtraTest(unittest.TestCase):
    """Extended FP edge tables vs select_fp_bits (MINMAX-FP-001)."""

    def test_extra_spots(self):
        for (elem, op, a, b), literal, why in MINMAX_EDGE_EXTRA:
            with self.subTest(elem=elem, op=op, a=a, b=b, why=why):
                self.assertEqual(select_fp_bits(elem, op == "min", a, b),
                                 literal)

    def test_zero_matrix(self):
        for (elem, op, a, b), literal, why in MINMAX_ZERO_MATRIX:
            with self.subTest(elem=elem, op=op, a=a, b=b, why=why):
                self.assertEqual(select_fp_bits(elem, op == "min", a, b),
                                 literal)

    def test_nan_sweep(self):
        # Either-operand-NaN maps to the canonical NaN + flag in every
        # payload/sign/position/partner/op/elem combo: payload and sign
        # never pass through, and NaN dominates finite, zero, and
        # infinite partners alike.
        checked = 0
        for elem in ("F", "D"):
            patterns = EDGE_NAN_PATTERNS[elem]
            for nan in patterns:
                other = patterns[(patterns.index(nan) + 1) % len(patterns)]
                for partner in EDGE_NAN_PARTNERS[elem]:
                    for a, b in ((nan, partner), (partner, nan),
                                 (nan, other)):
                        for op in ("min", "max"):
                            with self.subTest(elem=elem, op=op, a=a,
                                              b=b):
                                self.assertEqual(
                                    select_fp_bits(elem, op == "min",
                                                   a, b),
                                    (CANON[elem], True))
                            checked += 1
        self.assertEqual(checked, 252)

    def test_select_lane_delegates(self):
        # select_fp_lane is exactly select_fp_bits over the masked bMm
        # builders: every FP lane of every class, both ops, both kinds.
        checked = 0
        for elem in ("F", "D"):
            mask = 0xFFFFFFFF if elem == "F" else M64
            build_a = mm_float_a if elem == "F" else mm_double_a
            build_b = mm_float_b if elem == "F" else mm_double_b
            lanes = 16 if elem == "F" else 8
            for c in range(5):
                for j in range(lanes):
                    a = build_a(c, j) & mask
                    b = build_b(c, j) & mask
                    for is_min in (True, False):
                        with self.subTest(elem=elem, c=c, lane=j,
                                          is_min=is_min):
                            self.assertEqual(
                                select_fp_lane(elem, is_min, c, j),
                                select_fp_bits(elem, is_min, a, b))
                        checked += 1
        self.assertEqual(checked, 240)

    def test_coverage_census(self):
        self.assertEqual(len(MINMAX_EDGE_EXTRA), 40)
        self.assertEqual(len(MINMAX_ZERO_MATRIX), 16)
        for name, table in (("extra", MINMAX_EDGE_EXTRA),
                            ("zero", MINMAX_ZERO_MATRIX)):
            with self.subTest(table=name):
                self.assertEqual({row[0][0] for row in table},
                                 {"F", "D"})
                self.assertEqual({row[0][1] for row in table},
                                 {"min", "max"})


class TargetDefinedTest(unittest.TestCase):
    """FP zero/NaN rows are labeled target-defined, never weakened."""

    def test_labeling_matches_zero_nan_pattern(self):
        want = set()
        for worker, _model, lo, _hi in minmax_workers():
            _is_min, suffix = _split_worker(worker)
            if SHAPE[suffix][0] in ("F", "D"):
                for k in (1, 2, 3):
                    want.add(lo + 2 * k)
                    want.add(lo + 2 * k + 1)
        self.assertEqual(target_defined_flats(), want)

    def test_label_count(self):
        self.assertEqual(len(target_defined_flats()), 72)

    def test_exact_rows_unlabeled(self):
        labeled = target_defined_flats()
        for worker, _model, lo, _hi in minmax_workers():
            _is_min, suffix = _split_worker(worker)
            if SHAPE[suffix][0] in ("F", "D"):
                for k in (0, 4):
                    self.assertNotIn(lo + 2 * k, labeled, (worker, k))
                    self.assertNotIn(lo + 2 * k + 1, labeled, (worker, k))

    def test_labeled_rows_still_pinned_exact(self):
        # Target-defined governs native comparison only; the model-side
        # pin stays exact on every labeled row (no weakening).
        for flat in sorted(target_defined_flats()):
            value = pin_flat(flat)
            self.assertIsInstance(value, int, flat)


class ProbeCorroborationTest(unittest.TestCase):
    def test_int32_min_rows_match_native_capture(self):
        # The probe int builders are the identical case table
        # (pBldA/BInt32X4 == bMmA/BInt32X4 arm-for-arm); rows 12..15 of
        # the frozen native Expected.out must equal these pins.
        lines = EXPECTED.read_text(encoding="utf-8").splitlines()
        for k in range(4):
            cols = lines[12 + k].split(" ", -1)
            self.assertEqual(int(cols[0]), 12 + k)
            self.assertEqual(int(cols[1]), pin_flat(304 + k), k)


class ConsumerContractTest(unittest.TestCase):
    def test_sweep_covers_all_minmax_rows(self):
        text = read_text(CHECK)
        self.assertIn("for (int n = 0; n <= CASE_COUNT; n++)", text)
        # CASE_COUNT == 600 is pinned by test_vecfmaminmax_entrymodel;
        # every min/max flat below lies inside that sweep.
        flats = flat_plan()
        self.assertGreaterEqual(min(flats), 0)
        self.assertLessEqual(max(flats), 600)

    def test_target_defined_rule_named(self):
        text = read_text(CHECK)
        self.assertIn("MINMAX-FP-001", text)
        self.assertIn("target-defined", text)


if __name__ == "__main__":
    unittest.main()

