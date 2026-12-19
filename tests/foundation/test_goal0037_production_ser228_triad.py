#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 ser228: ghc-boot GHC.Serialized closure spec.

Regression: annrun01 refused "unknown import (ghc-boot-9.14,
GHC.Serialized, deserializeWithData) in precompiled archive" because
the ghc-boot in-tree batch carried only GHC.Utils.Encoding[.UTF8].
Positive (+): the real pinned GHC.Serialized module is spec'd under
unit ghc-boot-9.14, its pinned source declares the module and exports
deserializeWithData, and its imports are only base/deepseq modules
already provided.
Negative (-): malformed/duplicate/wrong-unit/wrong-filename specs and
bogus or traversal module names fail typed shape validation; no
spec is registered under any other unit.
Completeness/version evidence: the pinned ghc-boot.cabal.in exposed
list contains every spec'd module incl. GHC.Serialized (subset, no
exact-count pinning: further exposed modules may gain specs freely)
except the sole autogen/hidden PackageInfo_ghc_boot spec (GHC.Version's
Cabal-autogen dependency, in other-modules/autogen-modules), and the
pinned oracle's installed .hi files cover GHC.Serialized and
each of its base/deepseq imports.
Public APIs only; no builds.
"""
from __future__ import annotations
import re
import sys
import unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402
UNIT = "ghc-boot-9.14"
SRC = btc.PINNED_SOURCE / "libraries/ghc-boot"
MOD = "GHC.Serialized"
SPEC = ("ghc-boot-9.14_GHC.Serialized.jstg.json", UNIT,
        "libraries/ghc-boot", MOD)
VERSION_SPEC = ("ghc-boot-9.14_GHC.Version.jstg.json", UNIT,
                "libraries/ghc-boot", "GHC.Version")
PACKAGEINFO_SPEC = ("ghc-boot-9.14_PackageInfo_ghc_boot.jstg.json", UNIT,
                    "libraries/ghc-boot", "PackageInfo_ghc_boot")
MOD_RE = re.compile(r"^[A-Z][A-Za-z0-9_]*(\.[A-Z][A-Za-z0-9_]*)*$")
# Direct positive subset: spec'd ghc-boot modules this slice requires.
# Subset only (never an exact census): other exposed modules may gain
# specs when their real dependents need them.
REQUIRED = {"GHC.Utils.Encoding", "GHC.Utils.Encoding.UTF8", MOD,
            "GHC.Version", "PackageInfo_ghc_boot"}
# Pinned GHC.Serialized imports: base (Prelude/Data.*) + deepseq
# (Control.DeepSeq), each already provided by the pinned oracle.
IMPORTS = {"Prelude", "Data.Bits", "Data.Word", "Data.Data", "Control.DeepSeq"}
# Pinned GHC.Version imports: its same-batch autogen dependency
# PackageInfo_ghc_boot plus base Data.List/Data.Maybe/Data.Version.
VERSION_IMPORTS = {"PackageInfo_ghc_boot", "Data.List", "Data.Maybe",
                   "Data.Version", "Prelude"}
# Cabal-autogen PackageInfo_ghc_boot imports: base only.
PACKAGEINFO_IMPORTS = {"Data.Version", "Prelude"}


def shape_ok(spec):
    """Typed spec shape: 4-tuple of str, filename/unit/module coherent."""
    return (isinstance(spec, tuple) and len(spec) == 4
            and all(isinstance(x, str) and x for x in spec)
            and spec[0] == f"{spec[1]}_{spec[3]}.jstg.json"
            and spec[2] == "libraries/ghc-boot"
            and MOD_RE.match(spec[3]) is not None
            and ".." not in spec[3] and ".." not in spec[2])


def exposed_modules():
    lines = (SRC / "ghc-boot.cabal.in").read_text(
        encoding="utf-8").splitlines()
    start = next(i for i, l in enumerate(lines)
                 if l.strip() == "exposed-modules:")
    out = []
    for line in lines[start + 1:]:
        name = line.strip()
        if not name or name.startswith("--"):
            break
        out.append(name)
    return out


class Ser228Test(unittest.TestCase):
    def specs(self):
        return [s for s in btc.CLOSURE_SPECS if s[1] == UNIT]

    def test_regression_serialized_spec_present(self):
        # exact failing-first refusal key: (ghc-boot-9.14, GHC.Serialized)
        self.assertEqual(self.specs().count(SPEC), 1)
        self.assertIn(MOD, {s[3] for s in self.specs()})
        self.assertTrue(btc._is_batch_unit(UNIT))
        self.assertEqual(btc._plain_flags(UNIT), ["-XHaskell2010"])

    def test_positive_real_pinned_source(self):
        if not SRC.is_dir():
            self.skipTest("pinned GHC source absent on this host")
        src = btc._in_tree_module_source(UNIT, SRC, MOD)
        self.assertEqual(src, SRC / "GHC" / "Serialized.hs")
        self.assertTrue(src.is_file())
        text = src.read_text(encoding="utf-8")
        self.assertIn("module GHC.Serialized (", text)
        self.assertIn("deserializeWithData", text)
        imports = set()
        for line in text.splitlines():
            if line.startswith("import "):
                parts = line.split()
                imports.add(parts[2] if parts[1] == "qualified"
                            else parts[1])
        self.assertEqual(imports, IMPORTS)

    def test_positive_completeness_and_version_evidence(self):
        if not SRC.is_dir():
            self.skipTest("pinned GHC source absent on this host")
        exposed = set(exposed_modules())
        self.assertIn(MOD, exposed)
        speced = {s[3] for s in self.specs()}
        # Direct positive subset incl. the new spec; every spec'd module
        # is pinned-exposed in ghc-boot (full expose evidence, no exact
        # census: further exposed modules may become spec'd freely).
        self.assertTrue(REQUIRED <= speced, sorted(REQUIRED - speced))
        # The planned pair is spec'd exactly once, verbatim.
        self.assertEqual(self.specs().count(VERSION_SPEC), 1)
        self.assertEqual(self.specs().count(PACKAGEINFO_SPEC), 1)
        # Every spec'd module is pinned-exposed except the sole
        # autogen/hidden PackageInfo_ghc_boot; GHC.Version is exposed.
        self.assertIn("GHC.Version", exposed)
        self.assertNotIn("PackageInfo_ghc_boot", exposed)
        self.assertEqual(speced - exposed, {"PackageInfo_ghc_boot"})
        oracle = btc.PINNED_GHC.parent.parent
        if oracle.is_dir():
            want = (IMPORTS | {MOD, "GHC.Version", "PackageInfo_ghc_boot"}
                    | VERSION_IMPORTS | PACKAGEINFO_IMPORTS)
            missing = [m for m in sorted(want) if not list(oracle.glob(
                "lib/*/*/" + m.replace(".", "/") + ".hi"))]
            self.assertEqual(missing, [], "pinned oracle .hi absent")
        for spec in self.specs():
            self.assertTrue(shape_ok(spec), spec)

    def test_positive_version_packageinfo_deps_and_routing(self):
        # Regression: Panic.Plain's external GHC.Version.cProjectVersion
        # was refused as unknown; GHC.Version (pinned-tree) defines it
        # over PackageInfo_ghc_boot.version (Cabal-autogen, hidden).
        if not SRC.is_dir():
            self.skipTest("pinned GHC source absent on this host")
        def imports_of(text):
            out = set()
            for line in text.splitlines():
                if line.startswith("import "):
                    parts = line.split()
                    out.add(parts[2] if parts[1] == "qualified"
                            else parts[1])
            return out
        vsrc = btc._in_tree_module_source(UNIT, SRC, "GHC.Version")
        self.assertEqual(vsrc, SRC / "GHC" / "Version.hs")
        self.assertTrue(vsrc.is_file())
        vtext = vsrc.read_text(encoding="utf-8")
        self.assertIn("module GHC.Version", vtext)
        self.assertIn("cProjectVersion", vtext)
        self.assertEqual(imports_of(vtext), VERSION_IMPORTS)
        # Autogen/hidden in the pinned cabal: not exposed, listed
        # under autogen-modules/other-modules.
        cabal = (SRC / "ghc-boot.cabal.in").read_text(encoding="utf-8")
        self.assertIn("PackageInfo_ghc_boot",
                      cabal.split("autogen-modules:")[1])
        self.assertEqual(set(btc.GHC_BOOT_GENERATED_MODULES),
                         {"PackageInfo_ghc_boot"})
        # Derived PackageInfo resolves verbatim from the oracle
        # autogen dir when present, and fails closed (None + refusal)
        # when absent; no other unit gets the autogen source root.
        gen_hs = (btc._ghc_boot_generated_build_dir()
                  / "PackageInfo_ghc_boot.hs")
        psrc = btc._in_tree_module_source(UNIT, SRC,
                                          "PackageInfo_ghc_boot")
        if gen_hs.is_file():
            self.assertEqual(psrc, gen_hs)
            ptext = psrc.read_text(encoding="utf-8")
            self.assertIn("module PackageInfo_ghc_boot", ptext)
            self.assertIn("version :: Version", ptext)
            self.assertEqual(imports_of(ptext), PACKAGEINFO_IMPORTS)
            self.assertEqual(btc._ghc_boot_autogen_flags(UNIT),
                             [f"-i{gen_hs.parent}"])
        else:
            self.assertIsNone(psrc)
            with self.assertRaises(ValueError):
                btc._ghc_boot_autogen_flags(UNIT)
        for unit in ("ghc-9.14", "ghc-heap-9.14", "base-4.22.0.0"):
            self.assertEqual(btc._ghc_boot_autogen_flags(unit), [])

    def test_negative_shape_validation_refuses(self):
        bad = [
            SPEC[:3],                                            # short
            (SPEC[0], UNIT, SPEC[2], 42),                        # non-str
            ("GHC.Serialized.jstg.json", UNIT, SPEC[2], MOD),    # filename
            (SPEC[0], "ghc-9.14", SPEC[2], MOD),                 # wrong unit
            (SPEC[0], UNIT, "libraries/ghc", MOD),               # wrong src
            (SPEC[0], UNIT, SPEC[2], "ghc.serialized"),          # lowercase
            (SPEC[0], UNIT, "../ghc-boot", MOD),                 # traversal
            (SPEC[0], UNIT, SPEC[2], "../Serialized"),           # traversal
            ("x", UNIT, SPEC[2], "GHC.Nope"),                    # incoherent
        ]
        for spec in bad:
            self.assertFalse(shape_ok(spec), spec)
        self.assertEqual(len(self.specs()), len(set(self.specs())))

    def test_negative_bogus_and_wrong_unit_unregistered(self):
        all_mods = {(s[1], s[3]) for s in btc.CLOSURE_SPECS}
        self.assertNotIn((UNIT, "GHC.SerializedBogus"), all_mods)
        self.assertNotIn((UNIT, "ghc.serialized"), all_mods)
        self.assertNotIn(("ghc-9.14", MOD), all_mods)
        self.assertNotIn(("ghc-boot-th-9.14", MOD), all_mods)
        # other units never redirect to the ghc-boot source root
        other = btc._in_tree_module_source("ghc-boot-th-9.14", SRC, MOD)
        self.assertEqual(other, SRC / "GHC" / "Serialized.hs")
        if SRC.is_dir():
            self.assertFalse((SRC / "GHC" / "Nope.hs").is_file())
            self.assertNotIn("GHC.Nope", exposed_modules())


if __name__ == "__main__":
    unittest.main()
