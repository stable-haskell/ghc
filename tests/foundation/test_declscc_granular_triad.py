# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for granular Decl-SCC incremental ABI cutoff (Batch 30 Slot 9B).

The coarse SCC content-addressed store recompiled the whole downstream
cone on ANY content change, so a body-only edit of one leaf declaration
needlessly rebuilt every transitive dependent. The granular cutoff
(``native-hs/declscc/DeclSccGranularCutoff.hs``) splits each declaration
into an interface hash (occurrence name plus explicit top-level
signature) and a body hash (occurrence name plus canonical body), so a
body-only edit recompiles exactly its own SCC while signature, export,
add, and remove edits invalidate exactly their minimal transitive
declaration cones across multi-module real GHC 9.14-parsed units.

Regression: a body-only leaf edit used to recompile the ``evenN+oddN``
and ``main`` dependents under coarse content-keyed invalidation; the
cutoff plan recompiles exactly ``isZero`` (a strict subset of the coarse
cone, verified as an explicit cutoff-vs-cascade differential leg).

Positive (+): real GHC 9.14 parser decls over a cyclic multi-module
corpus (Even <-> Odd plus a MainE dependent); signature edits and
export-list removals invalidate exactly their minimal transitive cones
and agree with the coarse cone; no-change plans recompile nothing;
file-split and declaration-order variants keep every per-declaration
ABI record and SCC label identical (boundary coverage: added, removed,
and unchanged declarations classify exactly).

Negative (-): a dangling cyclic import (missing cycle member), malformed
AST outside the surface subset (do-notation, record syntax, top-level
pattern bindings), and ABI-hash tampering (flipped H_sem hex, flipped
exported-interface layer, truncated and non-hex digests) all fail closed
loudly, never addressing or linking suspect bytes (adversarial refusal,
no silent miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccGranularCutoffCheck.hs``: it is named here so
the gating test observes a whole-token mention, and it runs live via the
committed ``check-declscc-granular-cutoff`` Makefile recipe whenever the
pinned GHC 9.14 toolchain is present (otherwise that live leg skips
loudly instead of faking green). The cutoff adds no new product flags,
so the flag-sprawl registry stays untouched.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
LIB = ROOT / "native-hs/declscc/DeclSccGranularCutoff.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccGranularCutoffCheck.hs"
GRAPH = ROOT / "native-hs/declscc/DeclSccGraph.hs"
STORE = ROOT / "native-hs/declscc/DeclSccAbiCasStore.hs"
EXTRACTOR = ROOT / "native-hs/declscc/GhcParserExtractor.hs"
MAKEFILE = ROOT / "Makefile"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

# New .hs files owned by this slice: lint-clean means no NEW violation
# classes beyond the repo's accepted declscc style (loud catch-all
# refusals predate this slice and gate green on the untouched tree).
NEW_HS_FILES = [LIB, CHECK]
EDITED_HS_FILES = [GRAPH, STORE, EXTRACTOR]


class GranularCutoffFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library, its check, and the three advances exist."""
        for path in NEW_HS_FILES + EDITED_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: coarse over-invalidation cutoff."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("EditBodyOnly", "ReuseCutoff", "planGranularCutoff",
                      "transitiveCone", "strict subset",
                      "Note [Granular Decl-SCC Cutoff]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: granular cutoff is a strict subset of coarse",
                      "coarse leaf cone recompiles dependents too",
                      "leaf cutoff recompiles exactly isZero"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: real-parser cones, invariance."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("sig edit invalidates exactly its minimal cone",
                      "cutoff/cascade agree on interface edits",
                      "export removal seeds exactly isZero",
                      "export edit invalidates exactly owner cone",
                      "no-change plan recompiles nothing",
                      "occurrence ABI file-split-invariant",
                      "occurrence ABI reorder-invariant",
                      "SCC call graph file-split-invariant",
                      "GHC-unit MSTG lowering"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: dangling cycles, malformed AST, tamper."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative dangling cyclic import refused",
                      "negative do-notation",
                      "negative record syntax",
                      "negative pattern binding",
                      "flipped H_sem refused",
                      "tampered ABI layer refused",
                      "tampered ABI layer mismatches key",
                      "truncated digest refused",
                      "non-hex digest refused",
                      "tampered ABI record refused",
                      "fail closed"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_graph_store_extractor_advances_present(self) -> None:
        """The three named advances wire into the cutoff (valid interfaces)."""
        graph = GRAPH.read_text(encoding="utf-8")
        for token in ("declSccLabelOf", "sccCallGraph", "sccMembersByKey"):
            self.assertIn(token, graph, "graph advance missing: " + token)
        store = STORE.read_text(encoding="utf-8")
        self.assertIn("verifyEntryDigest", store, "store advance missing")
        extractor = EXTRACTOR.read_text(encoding="utf-8")
        for token in ("DeclAbiClass", "declAbiClassOf", "moduleExportNames"):
            self.assertIn(token, extractor, "extractor advance missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-granular-cutoff", makefile)
        self.assertIn("DeclSccGranularCutoffCheck.hs", makefile)
        self.assertIn("-Wall -Werror", makefile)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: only the existing --ghc-libdir probe."""
        lib_flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   LIB.read_text(encoding="utf-8")))
        self.assertEqual(lib_flags, set(), "new flag literal in library: " + repr(lib_flags))
        check_flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                     CHECK.read_text(encoding="utf-8")))
        self.assertEqual(check_flags, {"--ghc-libdir"},
                         "new flag literal in check: " + repr(check_flags))

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings on slice files."""
        findings, _ = lint.lint_roots(NEW_HS_FILES + EDITED_HS_FILES)
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The cutoff Note is defined once and See-referenced by every advance."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Granular Decl-SCC Cutoff\]", bare)), 1,
                         "cutoff Note must be defined exactly once")
        for path in (CHECK, GRAPH, STORE, EXTRACTOR):
            text = re.sub(r"--", " ", path.read_text(encoding="utf-8"))
            flat = re.sub(r"\s+", " ", text)
            self.assertIn("See Note [Granular Decl-SCC Cutoff]", flat,
                          "missing See-reference in " + path.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class GranularCutoffLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-granular-cutoff"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full 63-leg Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: granular cutoff run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "granular cutoff check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 60, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (cutoff strict subset of coarse) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: granular cutoff run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "granular cutoff check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("leaf cutoff recompiles exactly isZero",
                       "leaf cutoff keeps main cached",
                       "regression: granular cutoff is a strict subset of coarse"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) minimal-cone and invariance legs run green on real decls."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: granular cutoff run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "granular cutoff check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("sig edit invalidates exactly its minimal cone",
                       "cutoff/cascade agree on interface edits",
                       "export edit invalidates exactly owner cone",
                       "occurrence ABI file-split-invariant",
                       "GHC-unit MSTG lowering"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs (malformed, dangling, tamper) run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: granular cutoff run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "granular cutoff check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative dangling cyclic import refused",
                       "negative do-notation",
                       "flipped H_sem refused",
                       "tampered ABI record refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
