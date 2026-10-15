# SPDX-License-Identifier: Apache-2.0
"""Staged scalar-model driver for the FMA edge-case corpus (Goal 0024).

Runnable NOW: pure stdlib Python, no GHC/java/nix/network. The Haskell
corpus under test (tests/primops/fixtures/vecfmaedge/*.hs) is parked
unexecuted (sources only); the coordinator stages native/model outputs
later. This suite pins the case table, the observation folds, the
hand-verified IEEE-754 regression pins, and the parked-source lints.

Stage 1 (runs now): case-table geometry, fold unit checks, pin rules
cross-checked against hardcoded spot literals, entry/model arm exactness,
worker/builder structure, edge-class coverage, disjointness from the
delivered vecfmaminmax namespace, and the retained-repair lints.

Stage 2 (staged): differential agreement against coordinator-staged
outputs. Skipped unless VECFMAEDGE_STAGED points at a directory holding
expected.json of the form {"count": 192, "arms": {"0": {"slice": int,
"model": int}, ...}}. Slice/model values at pinned (op, class, obs)
triples must equal the pins below; obs-1 values must lie in [0, width].

Run: `python3 tests/primops/fixtures/vecfmaedge/test_vecfmaedge_scalarmodel.py`
from the repository root, or via pytest collection.
"""

from __future__ import annotations

import json
import os
import re
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
SLICE = HERE / "VecFmaEdgeSlice.hs"
MODEL = HERE / "VecFmaEdgeModel.hs"
MAIN = HERE / "VecFmaEdgeSliceNativeMain.hs"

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
]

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
            for c in (0, 1, 3):
                v = pin_obs0(i, c)
                self.assertGreaterEqual(v, -(1 << 63))
                self.assertLess(v, 1 << 63)
        with self.assertRaises(KeyError):
            pin_obs0(0, 2)
        with self.assertRaises(KeyError):
            pin_obs0(0, 4)
        with self.assertRaises(KeyError):
            pin_obs1(0, 4)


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
        self.assertEqual(names, ["VecFmaEdgeModel.hs",
                                 "VecFmaEdgeSlice.hs",
                                 "VecFmaEdgeSliceNativeMain.hs",
                                 "test_vecfmaedge_scalarmodel.py"])

    def test_no_delivered_identifiers(self):
        for path in (SLICE, MODEL, MAIN):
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


@unittest.skipUnless(STAGED, "stage-2 differential needs VECFMAEDGE_STAGED")
class StagedDifferentialTest(unittest.TestCase):
    def test_staged_schema_and_pins(self):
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
                self.assertEqual(cell["slice"], pin, n)
                self.assertEqual(cell["model"], pin, n)
            else:
                try:
                    pin = pin_obs0(n // 8, c)
                except KeyError:
                    continue
                self.assertEqual(cell["slice"], pin, n)
                self.assertEqual(cell["model"], pin, n)


if __name__ == "__main__":
    unittest.main()


