# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (trans45): mtl-2.3.1 closure specs complete.

Regression: only the five mtl ``*Class`` modules were spec'd, so
``Control.Monad.RWS.Class`` (defining ``$p1MonadRWS``) and every other
mtl umbrella/concrete module refused rc=3 "not in the program".
Positive: every exposed module of the pinned transformers-0.6.1.2 and
mtl-2.3.1 tarballs has exactly one spec, same-unit imports of every
spec'd module are themselves spec'd (one self-consistent batch), and a
missing RWS.Class document routes the whole mtl unit to rebuild.
Negative: no spec for a non-tarball module, no duplicate specs, and the
tarball root holds no source for a bogus module.
"""
from __future__ import annotations

import re
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import build_testsuite_closure as btc  # noqa: E402

UNITS = ("transformers-0.6.1.2", "mtl-2.3.1")
RWS_CLASS_SPEC = (
    "mtl-2.3.1_Control.Monad.RWS.Class.jstg.json", "mtl-2.3.1",
    "libraries/mtl", "Control.Monad.RWS.Class")


def _specs(unit):
    return [s for s in btc.CLOSURE_SPECS if s[1] == unit]


def _tarball(unit):
    return btc.HACKAGE_TARBALL_DIR / btc.OOT_TARBALLS[unit]


def _exposed_modules(unit):
    with tarfile.open(_tarball(unit), "r:gz") as tf:
        cabal = next(n for n in tf.getnames() if n.endswith(".cabal"))
        text = tf.extractfile(cabal).read().decode()
    # transformers legacy conditionals expose base modules on GHC>=7.9;
    # the unconditional block is the last `exposed-modules:` stanza.
    stanza = text.rsplit("exposed-modules:", 1)[1]
    mods = []
    for line in stanza.splitlines()[1:]:
        stripped = line.strip()
        if not stripped:
            continue
        if not line[:1].isspace() or stripped.startswith(("if ", "build-")):
            break
        mods.append(stripped.split()[0])
    return [m for m in mods if re.fullmatch(r"[A-Z][\w.]*", m)]


def _same_unit_imports(unit):
    """Map module -> imported modules of the same unit, from the tarball."""
    own = set(_exposed_modules(unit))
    imports = {}
    with tarfile.open(_tarball(unit), "r:gz") as tf:
        for name in tf.getnames():
            if not name.endswith(".hs") or name.endswith("Setup.hs"):
                continue
            mod = name[:-3].split("/", 1)[1].replace("/", ".")
            found = set(re.findall(
                r"^\s*import\s+(?:qualified\s+)?([A-Z][\w.]*)",
                tf.extractfile(name).read().decode(), re.M))
            imports[mod] = found & own
    return imports


class Trans45RegressionTests(unittest.TestCase):
    def test_rws_class_spec_present_verbatim(self):
        self.assertIn(RWS_CLASS_SPEC, btc.CLOSURE_SPECS)


class Trans45PositiveTests(unittest.TestCase):
    def test_every_exposed_module_specd_exactly_once(self):
        for unit in UNITS:
            if not _tarball(unit).is_file():
                self.skipTest(f"pinned tarball absent for {unit}")
            specd = [s[3] for s in _specs(unit)]
            self.assertEqual(sorted(specd), sorted(set(specd)), unit)
            self.assertEqual(set(specd), set(_exposed_modules(unit)), unit)
            for spec in _specs(unit):
                self.assertEqual(
                    spec[0], f"{unit}_{spec[3]}.jstg.json", spec)

    def test_same_unit_imports_all_specd(self):
        for unit in UNITS:
            if not _tarball(unit).is_file():
                self.skipTest(f"pinned tarball absent for {unit}")
            specd = {s[3] for s in _specs(unit)}
            for mod, deps in _same_unit_imports(unit).items():
                if mod in specd:
                    self.assertLessEqual(deps, specd, f"{unit}:{mod}")

    def test_batch_units_rebuild_whole_on_missing_rws_class(self):
        for unit in UNITS:
            self.assertTrue(btc._is_batch_unit(unit), unit)
        self.assertEqual(
            btc._batch_rebuild_units([RWS_CLASS_SPEC], set()),
            {"mtl-2.3.1"})


class Trans45NegativeTests(unittest.TestCase):
    def test_no_spec_for_bogus_module(self):
        for unit in UNITS:
            self.assertNotIn(
                "Control.Monad.Bogus", {s[3] for s in _specs(unit)})

    def test_tarball_root_holds_no_bogus_source(self):
        if not _tarball("mtl-2.3.1").is_file():
            self.skipTest("pinned mtl tarball absent")
        with tempfile.TemporaryDirectory(prefix="trans45-") as tmp:
            root = btc._oot_tarball_root("mtl-2.3.1", Path(tmp))
            self.assertIsNotNone(root)
            self.assertTrue(btc._root_holds_module(
                root, "mtl-2.3.1", "Control.Monad.RWS.Class"))
            self.assertFalse(btc._root_holds_module(
                root, "mtl-2.3.1", "Control.Monad.Bogus"))


if __name__ == "__main__":
    unittest.main()
