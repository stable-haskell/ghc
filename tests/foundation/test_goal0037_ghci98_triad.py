#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal-0037 ghci closure triad (wave98).

Regression (-before/+after): the upstream ghci should-run program
importing GHCi.BinaryArray and GHCi.ResolvedBCO refused with
"unknown import (ghci-9.14, GHCi.ResolvedBCO) in precompiled archive"
(merged-junit pixel-temurin-normal-893009f10) because ghci-9.14 had
no closure specs at all on this branch (abf988f68 registered the
ResolvedBCO trio on another branch but never BinaryArray itself).

Positive (+): the transitive graph derived from the pinned sources
-- BinaryArray (binary/bytestring/array/base), ResolvedBCO ->
RemoteTypes + BreakArray (same-unit ghci) + GHC.Data.SizedSeq
(ghc-boot) -> deepseq/binary/base -- is spec'd exactly once under
its exact unit, batch-registered, profile-checked (9.14 and the
9.14.1 bump), expected by the unified route, and jar-identified.

Negative (-): wrong-unit/duplicate/phantom specs refuse; dropping
any graph spec breaks coverage; a 9.14-only registration refuses
under the 9.14.1 profile.
"""
from __future__ import annotations

import json
import re
import sys
import tempfile
import unittest
from collections import Counter
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402
import build_testsuite_closure_jar as jar  # noqa: E402

GHCI = "ghci-9.14"
GHCI_BOOT = "ghc-boot-9.14"
SEEDS = ("GHCi.BinaryArray", "GHCi.ResolvedBCO")
# library dirs (under PINNED_SOURCE/libraries) whose modules we walk
WALK_DIRS = ("ghci", "ghc-boot")
BOOT = [l.strip() for l in (ROOT / "scripts/production_boot_modules.txt")
        .read_text(encoding="utf-8").splitlines() if l.strip()]
IMPORT_RE = re.compile(r"^\s*import\s+(?:qualified\s+)?([A-Z][\w']*(?:\.[\w']+)*)",
                       re.MULTILINE)


def rows(unit, module):
    return [s for s in closure.CLOSURE_SPECS if s[1] == unit and s[3] == module]


def pinned_file(module):
    """Pinned source for `module` under the walked library dirs, or None."""
    stem = module.replace(".", "/")
    for lib in WALK_DIRS:
        for ext in (".hs", ".hsc"):
            cand = closure.PINNED_SOURCE / "libraries" / lib / (stem + ext)
            if cand.is_file():
                return cand
    return None


def imports_of(module):
    src = pinned_file(module)
    if src is None:
        return None
    return IMPORT_RE.findall(src.read_text(encoding="utf-8", errors="replace"))


def graph():
    """(walked modules, all imports) BFS from SEEDS over pinned sources."""
    walked, seen, queue = {}, set(), list(SEEDS)
    while queue:
        module = queue.pop(0)
        if module in seen:
            continue
        seen.add(module)
        deps = imports_of(module)
        assert deps is not None, f"{module}: no pinned source in {WALK_DIRS}"
        walked[module] = deps
        queue.extend(d for d in deps if pinned_file(d) is not None)
    all_imports = {d for deps in walked.values() for d in deps}
    return walked, all_imports


# External (tarball) units whose modules must carry their own spec;
# base/ghc-internal modules ship wholesale in the boot documents.
EXTERNAL_UNITS = {
    "binary-0.8.9.3": ("Data.Binary",),
    "bytestring-0.12.2.0": ("Data.ByteString",),
    "array-0.5.8.0": ("Data.Array",),
    "deepseq-1.5.1.0": ("Control.DeepSeq",),
}
BASE_DIRS = ("libraries/base/src", "libraries/ghc-internal/src",
             "libraries/ghc-prim")


def base_pinned(module):
    stem = module.replace(".", "/")
    return any((closure.PINNED_SOURCE / d / (stem + ext)).is_file()
               for d in BASE_DIRS for ext in (".hs", ".hsc"))


def missing_coverage(specs=None):
    """Graph modules/imports neither spec'd, boot-shipped, nor base."""
    specs = closure.CLOSURE_SPECS if specs is None else specs
    specced = {(s[1], s[3]) for s in specs}
    specced_mods = {m for _, m in specced}
    walked, all_imports = graph()
    missing = []
    for module in sorted(set(walked) | all_imports):
        ext_unit = next((u for u, prefs in EXTERNAL_UNITS.items()
                         if any(module == p or module.startswith(p + ".")
                                for p in prefs)), None)
        if ext_unit is not None:
            if (ext_unit, module) not in specced:
                missing.append(module)
        elif module in specced_mods or module in BOOT or base_pinned(module):
            continue
        else:
            missing.append(module)
    return missing


def shaped(path, unit, module):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(
        {"module": {"name": module, "unit": unit}, "bindings": [],
         "version": "2.3-draft"}), encoding="utf-8")
    return path


def conf_lib(td, version):
    pkgdb = Path(td) / "package.conf.d"
    pkgdb.mkdir(parents=True, exist_ok=True)
    (pkgdb / f"ghci-{version}.conf").write_text(
        f"name: ghci\nversion: {version}\nid: ghci-{version}\n",
        encoding="utf-8")
    return Path(td)


class Goal0037Ghci98Triad(unittest.TestCase):
    def test_regression_graph_fully_covered(self):
        # Failing-first: on the unfixed tree every ghci module and
        # GHC.Data.SizedSeq are missing (unknown-import refusal).
        self.assertEqual(missing_coverage(), [])
        for module in SEEDS:
            self.assertNotIn(module, BOOT)

    def test_positive_exact_units_batch_and_profile(self):
        walked, _ = graph()
        self.assertIn(GHCI, closure.IN_TREE_BATCH_UNITS)
        self.assertIn(GHCI_BOOT, closure.IN_TREE_BATCH_UNITS)
        self.assertIn("ghci", closure._GHC_VERSIONED_PACKAGES)
        expected = closure.expected_unified_docs(set(BOOT))
        for module in walked:
            unit = GHCI if module.startswith("GHCi.") else GHCI_BOOT
            found = rows(unit, module)
            self.assertEqual(len(found), 1, f"{module}: {found}")
            self.assertIn(found[0][0], expected, f"{module} not expected")
            src = closure.PINNED_SOURCE / found[0][2] / (
                module.replace(".", "/") + ".hs")
            alt = closure.PINNED_SOURCE / found[0][2] / (
                module.replace(".", "/") + ".hsc")
            self.assertTrue(src.is_file() or alt.is_file(),
                            f"{module}: no pinned source via spec")
        # ghci specs are exactly the walked GHCi modules: no phantoms.
        ghci_specs = {s[3] for s in closure.CLOSURE_SPECS if s[1] == GHCI}
        self.assertEqual(ghci_specs,
                         {m for m in walked if m.startswith("GHCi.")})
        counts = Counter((s[1], s[3]) for s in closure.CLOSURE_SPECS)
        self.assertFalse([k for k, v in counts.items()
                          if v > 1 and k[0] in (GHCI, GHCI_BOOT)])
        # Exact registration profile: 9.14 base profile accepts both
        # spellings; the 9.14.1 profile accepts only the bump.
        with tempfile.TemporaryDirectory(prefix="ghci98-conf-") as td:
            lib = conf_lib(td, "9.14.1")
            self.assertEqual(
                closure.exact_unit_map(lib, known_units=[GHCI],
                                       is_9141=False), {GHCI: "ghci-9.14.1"})
            self.assertEqual(
                closure.exact_unit_map(lib, known_units=[GHCI],
                                       is_9141=True), {GHCI: "ghci-9.14.1"})
            lib0 = conf_lib(str(Path(td) / "v0"), "9.14")
            with self.assertRaises(ValueError):
                closure.exact_unit_map(lib0, known_units=[GHCI], is_9141=True)

    def test_positive_jar_registered_identities(self):
        walked, _ = graph()
        want = {(GHCI if m.startswith("GHCi.") else GHCI_BOOT, m)
                for m in walked}
        with tempfile.TemporaryDirectory(prefix="ghci98-ident-") as td:
            docs = [shaped(Path(td) / f"{u}_{m}.jstg.json", u, m)
                    for (u, m) in sorted(want)]
            self.assertEqual(jar.doc_identities(docs), want)
            self.assertEqual(jar.doc_identity_problems(docs), [])

    def test_negative_wrong_unit_phantom_and_duplicates_refuse(self):
        self.assertEqual(rows("ghc-9.14", "GHCi.BinaryArray"), [])
        self.assertEqual(rows("ghc-9.14", "GHC.Data.SizedSeq"), [])
        self.assertEqual(rows("base-4.22.0.0", "GHCi.BinaryArray"), [])
        # Dropping any walked spec breaks coverage (checker discriminates).
        for module in graph()[0]:
            reduced = [s for s in closure.CLOSURE_SPECS if s[3] != module]
            self.assertIn(module, missing_coverage(reduced))
        with tempfile.TemporaryDirectory(prefix="ghci98-neg-") as td:
            docs = [shaped(Path(td) / "a" / "x.jstg.json", GHCI, "GHCi.BinaryArray"),
                    shaped(Path(td) / "b" / "x.jstg.json", GHCI, "GHCi.BinaryArray")]
            self.assertTrue(jar.doc_identity_problems(docs))
            fake = [shaped(Path(td) / "c" / "fake-9.9_GHCi.BinaryArray.jstg.json",
                           "fake-9.9", "GHCi.BinaryArray")]
            self.assertIsNone(jar.doc_identities(fake))


if __name__ == "__main__":
    unittest.main()
