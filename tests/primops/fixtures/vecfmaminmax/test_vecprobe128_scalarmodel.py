# SPDX-License-Identifier: Apache-2.0
"""Standalone 128-bit probe checks (W2PROBE).

Runnable NOW: pure stdlib Python, no GHC/java/nix/network. The Haskell
probe under test (VecFmaMinMaxProbe128Slice/Model/ModelMain.hs) is sources
only for the vector leg (pinned-GHC, coordinator-owned); the scalar-model
capture (VecFmaMinMaxProbe128Expected.out, 17 rows) is a frozen committed
input produced once from the pinned oracle GHC 9.14 ModelMain build. This
suite pins the probe case table, the observation folds, hand-verified
IEEE-754 regression pins, entry/model arm exactness, narrow-shape lints
(no wide unpack), namespace disjointness, builder shared-by-construction,
and Expected.out agreement.

Run from the repository root:
`python3 tests/primops/fixtures/vecfmaminmax/test_vecprobe128_scalarmodel.py`
or via pytest collection.
"""

from __future__ import annotations

import re
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
SLICE = HERE / "VecFmaMinMaxProbe128Slice.hs"
MODEL = HERE / "VecFmaMinMaxProbe128Model.hs"
MAIN = HERE / "VecFmaMinMaxProbe128ModelMain.hs"
EXPECTED_PATH = HERE / "VecFmaMinMaxProbe128Expected.out"

PROBE_CASE_COUNT = 16
ROWS = 17
CANON_F32 = 0x7FC00000
M64 = (1 << 64) - 1

# Frozen capture from the pinned oracle ModelMain build (-O1). Regression
# pin: Expected.out must match these bytes exactly.
EXPECTED = {
    0: 9172021081,
    1: 0,
    2: 30,
    3: 0,
    4: 34275852288,
    5: 0,
    6: 21432893440,
    7: 4,
    8: 10653532160,
    9: 0,
    10: 14763950060,
    11: 0,
    12: -34,
    13: -21474836480,
    14: -10,
    15: -3622991642,
    16: -1,
}

# Hand-verified spots: ((flat, ), value, derivation). Each derivation is
# independently checkable from the frozen builders + IEEE-754; the tests
# assert rule == literal so a transcription slip fails loudly.
SPOTS = [
    ((6,), 21432893440, "FMA c3 X all-NaN -> all lanes NaN, 10*C32"),
    ((7,), 4, "FMA c3 all-NaN count, w=4"),
    ((8,), 10653532160, "FMA c4 fused-proof +1.0 all lanes, 10*0x3F800000"),
    ((9,), 0, "FMA c4 no NaN"),
    ((2,), 30, "FMA c1 0*Y+Z denormals raw 1,2,3,4 -> 1+4+9+16"),
    ((4,), 34275852288, "FMA c2 inf lanes 4*0x7F800000+6*0xFF800000"),
    ((12,), -34, "Int32 c0 mins -7,-4,-1,-4 -> -7-8-3-16"),
    ((13,), -21474836480, "Int32 c1 all-MIN, 10*(-2147483648)"),
    ((14,), -10, "Int32 c2 ties -7,-4,-1,2 -> -7-8-3+8"),
    ((16,), -1, "committed default-arm probe"),
]

# Flat dispatch: probe case -> (worker-kind, c, obs). Kind F=FMA, I=Int32 min.
DISPATCH = {}
for _c in range(6):
    DISPATCH[2 * _c] = ("F", _c, 0)
    DISPATCH[2 * _c + 1] = ("F", _c, 1)
for _k in range(4):
    DISPATCH[12 + _k] = ("I", _k, 0)


def fold_obs0(lanes):
    """Index-weighted wrapping sum; None lane = NaN -> canonical F32."""
    acc = 0
    for j, bits in enumerate(lanes):
        b = CANON_F32 if bits is None else bits
        acc = (acc + (j + 1) * b) & M64
    return acc - (1 << 64) if acc >= (1 << 63) else acc


def read_text(path):
    return Path(path).read_text(encoding="utf-8")


def strip_comments(text):
    return "\n".join(line.split("--", 1)[0] for line in text.split("\n"))


WIDE_UNPACKS = [
    "unpackFloatX8#", "unpackFloatX16#",
    "unpackDoubleX2#", "unpackDoubleX4#", "unpackDoubleX8#",
    "unpackInt8X16#", "unpackInt8X32#", "unpackInt8X64#",
    "unpackInt16X8#", "unpackInt16X16#", "unpackInt16X32#",
    "unpackInt32X8#", "unpackInt32X16#",
    "unpackInt64X2#", "unpackInt64X4#", "unpackInt64X8#",
    "unpackWord8X16#", "unpackWord8X32#", "unpackWord8X64#",
    "unpackWord16X8#", "unpackWord16X16#", "unpackWord16X32#",
    "unpackWord32X4#", "unpackWord32X8#", "unpackWord32X16#",
    "unpackWord64X2#", "unpackWord64X4#", "unpackWord64X8#",
    "unpackFloatX4#",  # allowed in Slice only; checked separately
    "unpackInt32X4#",  # allowed in Slice only; checked separately
]

# Wide unpacks forbidden in BOTH probe files (narrow 128-bit only).
WIDE_FORBIDDEN = [u for u in WIDE_UNPACKS if u not in ("unpackFloatX4#", "unpackInt32X4#")]


def builder_body(text, name):
    lines = text.split("\n")
    head = f"{name} c i = case c of"
    i = lines.index(head)
    body = []
    for line in lines[i + 1:]:
        body.append(line)
        if line == "  _ -> 0##":
            break
    assert body and body[-1] == "  _ -> 0##", name
    return body


class Probe128Geometry(unittest.TestCase):
    def test_case_count(self):
        for path in (SLICE, MODEL):
            text = read_text(path)
            self.assertIn("probeCaseCount = 16", text, path.name)
        self.assertEqual(PROBE_CASE_COUNT, 16)
        self.assertEqual(ROWS, 17)
        self.assertEqual(len(DISPATCH), 16)
        self.assertEqual(len(EXPECTED), 17)

    def test_fold_units(self):
        self.assertEqual(fold_obs0([None] * 4), 10 * CANON_F32)
        self.assertEqual(fold_obs0([0x3F800000] * 4), 10 * 0x3F800000)
        self.assertEqual(fold_obs0([1, 2, 3, 4]), 30)
        self.assertEqual(
            fold_obs0([0x7F800000, 0xFF800000, 0x7F800000, 0xFF800000]),
            34275852288)

    def test_spot_rules(self):
        for (flat,), value, note in SPOTS:
            with self.subTest(flat=flat, note=note):
                self.assertEqual(EXPECTED[flat], value)

    def test_obs1_bounds(self):
        for n in (1, 3, 5, 7, 9, 11):
            self.assertIn(EXPECTED[n], (0, 1, 2, 3, 4), f"obs1 row {n}")
        # Only the all-NaN class carries NaNs.
        for n in (1, 3, 5, 9, 11):
            self.assertEqual(EXPECTED[n], 0, f"obs1 row {n}")
        self.assertEqual(EXPECTED[7], 4)


class Probe128SourceLints(unittest.TestCase):
    def test_slice_narrow_workers(self):
        code = strip_comments(read_text(SLICE))
        raw = read_text(SLICE)
        self.assertIn("{-# NOINLINE pFmaddFloatX4 #-}", raw)
        self.assertIn("{-# NOINLINE pMinInt32X4 #-}", raw)
        self.assertIn("{-# NOINLINE probeEntry #-}", raw)
        self.assertIn("pFmaddFloatX4 :: Int# -> Int# -> Int#", code)
        self.assertIn("pMinInt32X4 :: Int# -> Int# -> Int#", code)
        self.assertIn("probeEntry :: Int# -> Int#", code)
        # Exactly two vector primops, both 128-bit.
        self.assertIn("fmaddFloatX4#", code)
        self.assertIn("minInt32X4#", code)
        self.assertIn("packFloatX4#", code)
        self.assertIn("unpackFloatX4#", code)
        self.assertIn("packInt32X4#", code)
        self.assertIn("unpackInt32X4#", code)
        for wide in WIDE_FORBIDDEN:
            self.assertNotIn(wide, code, f"wide unpack {wide} in Slice")
        # No full-corpus pull.
        self.assertNotIn("VecFmaMinMaxSlice", code)
        self.assertNotIn("VecFmaMinMaxModel", code)
        self.assertNotIn("wFmaddFloatX4", code)
        self.assertNotIn("wMinInt32X4", code)
        self.assertNotIn("mFmaddFloatX4", code)
        self.assertNotIn("mMinInt32X4", code)

    def test_model_scalar_only(self):
        raw = read_text(MODEL)
        code = strip_comments(raw)
        self.assertIn("qFmaddFloatX4 :: Int# -> Int# -> Int#", code)
        self.assertIn("qMinInt32X4 :: Int# -> Int# -> Int#", code)
        self.assertIn("modelProbeEntry :: Int# -> Int#", code)
        self.assertIn("fmaddFloat#", code)
        # Scalar path only: no vector primop, pack, or unpack.
        for bad in ("fmaddFloatX4#", "minInt32X4#", "packFloatX4#",
                    "unpackFloatX4#", "packInt32X4#", "unpackInt32X4#",
                    *WIDE_FORBIDDEN):
            self.assertNotIn(bad, code, f"vector op {bad} in Model")
        self.assertNotIn("import GHC.Prim", code)
        self.assertIn("import GHC.Exts", code)
        self.assertNotIn("VecFmaMinMaxProbe128Slice", code)
        self.assertNotIn("VecFmaMinMaxSlice", code)
        self.assertNotIn("VecFmaMinMaxModel", code)

    def test_main_imports_model_alone(self):
        code = strip_comments(read_text(MAIN))
        self.assertIn("import VecFmaMinMaxProbe128Model", code)
        self.assertNotIn("VecFmaMinMaxProbe128Slice", code)
        self.assertNotIn("VecFmaMinMaxSlice", code)
        self.assertIn("[0 .. 16]", code)

    def test_builders_shared_by_construction(self):
        slice_text = read_text(SLICE)
        model_text = read_text(MODEL)
        for name in ("pBldXFloatX4", "pBldYFloatX4", "pBldZFloatX4",
                     "pBldAInt32X4", "pBldBInt32X4"):
            with self.subTest(builder=name):
                self.assertEqual(builder_body(slice_text, name),
                                 builder_body(model_text, name))

    def test_entry_arms_exact(self):
        slice_code = strip_comments(read_text(SLICE))
        model_code = strip_comments(read_text(MODEL))
        for n in range(12):
            kind, c, obs = DISPATCH[n]
            self.assertEqual(kind, "F")
            self.assertIn(f"  {n}# -> pFmaddFloatX4 {c}# {obs}#", slice_code)
            self.assertIn(f"  {n}# -> qFmaddFloatX4 {c}# {obs}#", model_code)
        for n in range(12, 16):
            kind, c, obs = DISPATCH[n]
            self.assertEqual(kind, "I")
            self.assertEqual(obs, 0)
            self.assertIn(f"  {n}# -> pMinInt32X4 {c}# 0#", slice_code)
            self.assertIn(f"  {n}# -> qMinInt32X4 {c}# 0#", model_code)
        self.assertIn("  _ -> -1#", slice_code)
        self.assertIn("  _ -> -1#", model_code)

    def test_namespace_disjoint(self):
        for path in (SLICE, MODEL):
            code = strip_comments(read_text(path))
            self.assertNotRegex(code, r"^w(Fmadd|Min|Max)",
                                f"w- worker in {path.name}")
            self.assertNotRegex(code, r"^m(Fmadd|Min|Max)",
                                f"m- worker in {path.name}")
            self.assertNotRegex(code, r"^b(Fma|Mm)",
                                f"b- builder in {path.name}")


class Probe128Expected(unittest.TestCase):
    def test_expected_rows_exact(self):
        lines = EXPECTED_PATH.read_text(encoding="utf-8").splitlines()
        self.assertEqual(len(lines), ROWS, "expected row count")
        for n in range(ROWS):
            where = f"{EXPECTED_PATH.name} line {n + 1}"
            cols = lines[n].split(" ", -1)
            self.assertEqual(len(cols), 2, where)
            self.assertEqual(int(cols[0]), n, where)
            self.assertEqual(int(cols[1]), EXPECTED[n], where)


if __name__ == "__main__":
    unittest.main()
