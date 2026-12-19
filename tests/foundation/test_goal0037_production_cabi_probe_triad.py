#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 cabi-probe triad: probe type tables follow the signature grammar.

Regression: before this slice the per-symbol probe selected its type
table from header presence (``stdintProbe = sig != "void->void" &&
entry.headers == []``), so a validator-accepted headerless legacy
``int64->void`` signature looked ``int64`` up in ``stdintTypes`` (no
such attribute: an opaque eval error, not the validation throw), and
a headerful value-returning signature looked its uint lanes up in the
legacy ``cTypes`` table.  Positive (+): every accepted grammar maps
to its correct table -- legacy (void result, incl. ``int64``) to
``cTypes``/``cSizes``, value lanes to ``stdintTypes``/widths -- for
both header states, and the eight pinned companions keep their exact
probe inputs.  Negative (-): signatures outside both grammars still
refuse in ``checkedSig``.  Pure Nix evaluation of the extracted logic
block only; no derivation build, no C compiler invocation.
"""
from __future__ import annotations
import json, re, shutil, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
NIX = ROOT / "nix/pixel-c-companions.nix"
PINNED = ["int64,int32,int16,int8->void", "void->void"] + [
    ",".join([t] * 10) + "->" + t
    for t in ("int8", "uint8", "int16", "uint16", "int32", "uint32")]
POSITIVE = PINNED + ["int64->void", "int8,int16,int32,int64->void",
                     ",".join(["int8"] * 8) + "->void",
                     "uint8->uint8", "uint32,uint16,int8->uint16", "int8->int8",
                     "int64->int64", "int64,uint32,int64,int64->int64"]
NEGATIVE = ["uint64->uint64", "uint8->void", "->void",
            "->int8", "void->int8", "int8,void->void", "int8 ->int8",
            "int8->uint64", "int8->int8->int8", "",
            ",".join(["int8"] * 9) + "->void",
            ",".join(["uint8"] * 11) + "->uint8"]

STUB_LIB = """
  lib = {
    splitString = sep: s: builtins.filter builtins.isString (builtins.split sep s);
    hasAttr = builtins.hasAttr;
    length = builtins.length;
    all = pred: list: builtins.foldl' (acc: x: acc && pred x) true list;
    optional = cond: v: if cond then [ v ] else [ ];
    unique = list: builtins.foldl' (acc: x: if builtins.elem x acc then acc else acc ++ [ x ]) [ ] list;
  };
"""


def table(nix: str, name: str) -> dict:
    seg = nix[nix.index(name + " = {"):nix.index("};", nix.index(name + " = {"))]
    pairs = re.findall(r"(\w+) = (?:\"([^\"]+)\"|(\d+))", seg)
    return {k: (s or int(n)) for k, s, n in pairs}


def logic_block(nix: str) -> str:
    start = nix.index("  cTypes = {")
    end = nix.index("  checkedSource")
    return nix[start:end]


def eval_logic(nix: str, positive=None, negative=None) -> dict:
    positive = POSITIVE if positive is None else positive
    negative = NEGATIVE if negative is None else negative
    expr = (
        "let\n" + STUB_LIB + logic_block(nix) + """
  probeFor = sig: let
      types = probeTypesFor sig;
      sizes = probeSizesFor sig;
      tokens = builtins.filter (t: t != "void") (probeTokensFor sig);
    in { checked = checkedSig sig; types = types; sizes = sizes;
         tokens = tokens;
         tokenTypes = builtins.map (t: types.${t}) tokens;
         tokenSizes = builtins.map (t: sizes.${t}) tokens;
         resultType = probeTypeOfFor sig (resultOf sig); };
in { positive = builtins.map probeFor [ %s ];
     negative = builtins.map (sig: builtins.tryEval sig) [ %s ]; }
""" % (" ".join(json.dumps(s) for s in positive),
       " ".join(json.dumps(s) for s in negative)))
    # tryEval needs the checked expression, not the bare string:
    expr = expr.replace("builtins.tryEval sig",
                        "builtins.tryEval (checkedSig sig)")
    with tempfile.TemporaryDirectory(prefix="cabi-probe-") as td:
        path = Path(td) / "probe.nix"
        path.write_text(expr)
        proc = subprocess.run(
            ["nix-instantiate", "--eval", "--strict", "--json", str(path)],
            capture_output=True, text=True, timeout=120)
    if proc.returncode != 0:
        raise AssertionError(f"nix-instantiate eval failed: {proc.stderr}")
    return json.loads(proc.stdout)


class RegressionTest(unittest.TestCase):
    def test_regression_probe_table_not_selected_by_headers(self):
        nix = NIX.read_text()
        self.assertNotIn(
            'stdintProbe = sig != "void->void" && entry.headers == [ ]', nix)
        self.assertNotIn("if stdintProbe then stdintTypeOf else cTypeOf", nix)
        for needle in ("probeTypesFor sig", "probeSizesFor sig",
                       "probeTypeOfFor sig", "probeTokensFor sig"):
            self.assertIn(needle, nix)
        self.assertEqual(nix.count("-std=c11"), 2)


class PositiveTest(unittest.TestCase):
    def test_every_accepted_grammar_maps_to_its_table(self):
        nix = NIX.read_text()
        c_types, c_sizes = table(nix, "cTypes"), table(nix, "cSizes")
        s_types = table(nix, "stdintTypes")
        s_sizes = table(nix, "stdintSizes")
        out = eval_logic(nix)
        self.assertEqual(len(out["positive"]), len(POSITIVE))
        for sig, got in zip(POSITIVE, out["positive"]):
            with self.subTest(sig=sig):
                params, result = sig.split("->")
                value = result in s_types
                types = s_types if value else c_types
                sizes = s_sizes if value else c_sizes
                tokens = list(dict.fromkeys(
                    params.split(",") + ([result] if value else [])))
                tokens = [t for t in tokens if t != "void"]
                self.assertEqual(got["checked"], sig)
                self.assertEqual(got["types"], types)
                self.assertEqual(got["sizes"], sizes)
                self.assertEqual(got["tokens"], tokens)
                self.assertEqual(got["tokenTypes"], [types[t] for t in tokens])
                self.assertEqual(got["tokenSizes"], [sizes[t] for t in tokens])
                self.assertEqual(got["resultType"],
                                   "void" if result == "void" else types[result])
        # Regression shape explicitly: headerless legacy int64->void is
        # accepted and resolves through the legacy signed-long lane.
        legacy64 = out["positive"][len(PINNED)]
        self.assertEqual(POSITIVE[len(PINNED)], "int64->void")
        self.assertEqual(legacy64["tokenTypes"], ["signed long"])
        self.assertEqual(legacy64["tokenSizes"], [8])
        self.assertEqual(legacy64["resultType"], "void")


class PinnedPointerConfinementTest(unittest.TestCase):
    """uint8* stays in its exact pinned lane, out of scalar tables.

    Regression: every value-returning shape's probe types/sizes used
    to carry ``uint8*`` (11 subtest failures), leaking the pointer
    token into ordinary scalar probes.  Positive (+): only the exact
    ``uint8*->uint8`` resolves the pointer entry.  Negative (-):
    ``uint8*`` at any other arity/position/result still refuses.
    """

    def test_regression_scalar_tables_carry_no_pointer_entry(self):
        nix = NIX.read_text()
        s_types, s_sizes = table(nix, "stdintTypes"), table(nix, "stdintSizes")
        sigs = ["uint8->uint8", "int8->int8", "int64->int64",
                "uint32,uint16,int8->uint16", "int64,uint32,int64,int64->int64"]
        out = eval_logic(nix, positive=sigs, negative=[])
        self.assertEqual(len(out["positive"]), len(sigs))
        for sig, got in zip(sigs, out["positive"]):
            with self.subTest(sig=sig):
                self.assertEqual(got["types"], s_types)
                self.assertEqual(got["sizes"], s_sizes)
                self.assertNotIn("uint8*", got["types"])
                self.assertNotIn("uint8*", got["sizes"])

    def test_positive_pinned_pointer_shape_resolves_pointer_entry(self):
        nix = NIX.read_text()
        s_types, s_sizes = table(nix, "stdintTypes"), table(nix, "stdintSizes")
        out = eval_logic(nix, positive=["uint8*->uint8"], negative=[])
        got = out["positive"][0]
        self.assertEqual(got["checked"], "uint8*->uint8")
        self.assertEqual(got["types"], {**s_types, "uint8*": "uint8_t *"})
        self.assertEqual(got["sizes"], {**s_sizes, "uint8*": 8})
        self.assertEqual(got["tokens"], ["uint8*", "uint8"])
        self.assertEqual(got["tokenTypes"], ["uint8_t *", "uint8_t"])
        self.assertEqual(got["tokenSizes"], [8, 1])
        self.assertEqual(got["resultType"], "uint8_t")

    def test_negative_pointer_mutants_refused(self):
        mutants = ["uint8*->void", "uint8*->uint16", "uint8*->uint8*",
                   "uint8*,uint8->uint8", "uint8,uint8*->uint8",
                   "uint8->uint8*", "uint16*->uint16", "uint8**->uint8"]
        out = eval_logic(NIX.read_text(), positive=[], negative=mutants)
        self.assertEqual(len(out["negative"]), len(mutants))
        for sig, got in zip(mutants, out["negative"]):
            with self.subTest(sig=sig):
                self.assertFalse(got["success"], sig)


class NegativeTest(unittest.TestCase):
    def test_out_of_grammar_signatures_refused(self):
        out = eval_logic(NIX.read_text())
        self.assertEqual(len(out["negative"]), len(NEGATIVE))
        for sig, got in zip(NEGATIVE, out["negative"]):
            with self.subTest(sig=sig):
                self.assertFalse(got["success"], sig)


if __name__ == "__main__":
    unittest.main()
