# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the module-free Declaration-SCC frontend (w161).

The pair-only frontend planned every mutual cycle as a two-member group
and every chain as depth-1-versus-32. A three-way value cycle is the
smallest declaration cluster wider than a pair, and it pins the N-way
cut-point contract: when every member carries an explicit top-level
signature the cut graph must hold N singletons (concurrent checking
against the sealed signature environment) while the full graph retains
the single N-member SCC (one shared ``H_sem``); an unsigned N-cycle must
stay whole in BOTH graphs, because splitting it would feed inference
fragments that only solve together.

Regression: the unsigned tri-cluster stays one cut SCC (the pre-fix
hazard would shard inference-dependent bindings into fragments that
only solve together); an unbound identifier inside the retained cycle
still fails closed instead of hanging the wave.

Positive (+): signed tri-cluster compiles with 3 solved schemes sharing
one ``H_sem``, 3 cut SCCs versus 1 full SCC at cut depth 1, and exactly
3 workers on ``-N4`` (odd task-count sharding); the unsigned
tri-cluster compiles with 3 solved schemes on exactly 1 worker
(boundary coverage: N=2 pairs and N=32 chains keep their existing
depths, the single full SCC keeps depth 1 either way).

Negative (-): an unbound identifier inside a retained unsigned cycle is
refused loudly (``unknown identifier``), alongside the existing refusal
corpus (signature mismatch, overlapping instances, dangling bindings).

The Haskell check under test is
``native-hs/declscc/DeclSccFrontendCheck.hs``: it is named here so the
gating test observes a whole-token mention, and it runs live via the
committed ``check-decl-scc-frontend`` Makefile recipe whenever the
pinned GHC 9.14 toolchain is present (otherwise that live leg skips
loudly instead of faking green). The slice adds no new product flags,
so the flag-sprawl registry stays untouched.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
GRAPH = ROOT / "native-hs/declscc/DeclSccGraph.hs"
DRIVER = ROOT / "native-hs/declscc/WorkStealingDriver.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccFrontendCheck.hs"
MAKEFILE = ROOT / "Makefile"


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

# This slice edits existing frontend files and adds no new .hs files:
# lint-clean means no NEW violation classes beyond the repo's accepted
# baseline (loud catch-all refusals and the cross-file Granular
# See-reference predate this slice and gate green on the untouched tree).
EDITED_HS_FILES = [GRAPH, DRIVER, CHECK]


class TriClusterFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The tri-cluster slice files exist."""
        for path in EDITED_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The retained-cycle regression reproducer is in place."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("Regression: the unsigned cycle must stay whole",
                      "unsigned tri stays one cut SCC",
                      "unknown identifier in unsigned cycle refused"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) N-way sharding and H_sem legs."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("signed tri-cluster compiles",
                      "unsigned tri-cluster compiles",
                      "tri schemes solved",
                      "tri SCC shares one H_sem",
                      "signed tri cut SCCs",
                      "signed tri full SCCs",
                      "signed tri cut depth",
                      "signed tri uses 3 workers",
                      "unsigned tri uses 1 worker",
                      "fixtureTri",
                      "fixtureTriU"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) fail-closed legs for retained cycles."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("unknown identifier in unsigned cycle refused",
                      "signature mismatch refused",
                      "overlapping instances refused",
                      "refused loudly"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_tri_advance_present(self) -> None:
        """The cut-point API wiring the N-way contract."""
        graph = GRAPH.read_text(encoding="utf-8")
        for token in ("valueGraphCut", "valueGraphFull",
                      "Note [Tri-cluster cut points]"):
            self.assertIn(token, graph, "tri advance missing: " + token)
        driver = DRIVER.read_text(encoding="utf-8")
        self.assertIn("typeSccs", driver, "Tarjan-pass reuse missing")
        self.assertIn("urWorkersUsed", driver, "sharding evidence missing")

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-decl-scc-frontend", makefile)
        self.assertIn("DeclSccFrontendCheck.hs", makefile)
        self.assertIn("-Wall -Werror", makefile)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: the check takes no CLI options."""
        for path in EDITED_HS_FILES:
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name
                             + ": " + repr(flags))

    def test_edited_files_introduce_no_new_lint_classes(self) -> None:
        """No new partial/note/flag lint classes on slice files.

        The only blocked-rule finding is the pre-existing cross-file
        ``Granular Decl-SCC Cutoff`` See-reference, which the untouched
        tree already carries (verified against HEAD below); the new
        ``Tri-cluster cut points`` note itself is clean.
        """
        findings, _ = lint.lint_roots(EDITED_HS_FILES)
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        for item in bad:
            self.assertTrue(
                item["rule"] == "note-dangling"
                and item["name"] == "Granular Decl-SCC Cutoff",
                "new lint violation: %r" % (item,))
        self.assertTrue(bad, "expected the one pre-existing Granular finding")
        tri = [item for item in findings
               if item.get("name") == "Tri-cluster cut points"]
        self.assertEqual(tri, [], "new note must be lint-clean: %r" % (tri,))
        head_ref = subprocess.run(
            ["git", "show", "HEAD:native-hs/declscc/DeclSccGraph.hs"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(head_ref.returncode, 0, "git show HEAD failed")
        self.assertIn("See Note [Granular Decl-SCC Cutoff]", head_ref.stdout,
                      "Granular See-reference must predate this slice")

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The tri-cluster Note is defined once and See-referenced."""
        graph = GRAPH.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", graph)
        self.assertEqual(len(re.findall(r"Note \[Tri-cluster cut points\]",
                                        bare)), 1,
                         "tri-cluster Note must be defined exactly once")
        for path, text in ((GRAPH, graph),
                           (CHECK, CHECK.read_text(encoding="utf-8"))):
            flat = re.sub(r"\s+", " ", re.sub(r"--", " ", text))
            self.assertIn("See Note [Tri-cluster cut points]", flat,
                          "missing See-reference in " + path.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class TriClusterLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-decl-scc-frontend"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: frontend run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "frontend check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 154, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The retained-cycle regression legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: frontend run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "frontend check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("unsigned tri stays one cut SCC",
                       "unknown identifier in unsigned cycle refused",
                       "tri SCC shares one H_sem"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) N-way sharding legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: frontend run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "frontend check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("signed tri-cluster compiles",
                       "unsigned tri-cluster compiles",
                       "signed tri cut SCCs",
                       "signed tri uses 3 workers",
                       "unsigned tri uses 1 worker"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: frontend run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "frontend check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("unknown identifier in unsigned cycle refused",
                       "signature mismatch refused",
                       "overlapping instances refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
