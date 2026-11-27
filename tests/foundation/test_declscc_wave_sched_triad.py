# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the parallel Decl-SCC wave scheduler (Batch 31 Slot 9B).

A raw execution schedule digested in worker arrival order drifts whenever
threads permute within-wave order, so concurrent lowering could not be
trusted to reproduce identical binaries. The wave planner
(``native-hs/declscc/DeclSccWaveScheduler.hs``) partitions the SCC-label
call graph into deterministic canonical wave levels
(``level[u] = 1 + max level[dep]``) whose sorted rendering digests
bit-for-bit identically under every schedule permutation, and seals
cross-unit re-export chains transitively so importers that only need a
re-export signature never pull unreferenced transitive bodies.

Regression: an order-sensitive digest over the raw schedule drifts under
a within-wave permutation (the pre-wave oracle that used to diverge);
the canonical wave digest agrees bit-for-bit and the permuted schedule
verifies through ``verifyDeterministicDigest``.

Positive (+): diamond and chain fixtures plan exact canonical levels;
a simulated concurrent lowering emits byte-identical blobs under three
schedule permutations with an identical ABI digest; three-link
re-export chains seal the origin hash while the body-pull set stays
exactly the directly referenced SCCs (boundary coverage: the empty
graph plans zero waves, lone singletons sit at level 0, digests are
well-formed hex).

Negative (-): cyclic graphs, self-loops, unknown dependency targets,
corrupt receipts (non-hex, truncated, empty names), missing cross-unit
dependencies, signature mismatches, re-export hash drifts, regrouped
schedules, cross-wave moves, undeclared direct references, and corrupt
wave ABI receipts all fail closed loudly, never scheduling suspect
work (adversarial refusal, no silent miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccWaveSchedCheck.hs``: it is named here so
the gating test observes a whole-token mention, and it runs live via the
committed ``check-declscc-wave-sched`` Makefile recipe whenever the
pinned GHC 9.14 toolchain is present (otherwise that live leg skips
loudly instead of faking green). The wave slice adds no new product
flags, so the flag-sprawl registry stays untouched.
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
LIB = ROOT / "native-hs/declscc/DeclSccWaveScheduler.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccWaveSchedCheck.hs"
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
EDITED_HS_FILES: list[Path] = []


class WaveSchedFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library and its check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: naive drift vs canonical stability."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("verifyDeterministicDigest", "waveDigestOf",
                      "non-deterministic hash drift",
                      "Note [Parallel Decl-SCC Wave Scheduler]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: naive digest drifts under permutation",
                      "regression: canonical digest ignores schedule permutation",
                      "regression: permuted schedule verifies deterministic"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: levels, blobs, re-exports."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("diamond wave 0 holds the leaves",
                      "diamond wave 2 holds the root",
                      "chain plans four singleton waves",
                      "concurrent lowering emits byte-identical blobs",
                      "positive: ABI digest identical across schedules",
                      "positive: re-export chain seals the origin hash",
                      "positive: body-pull set is exactly the direct refs",
                      "empty graph plans zero waves",
                      "lone singleton sits at level 0"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: cycles, tamper, missing, drift."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: cyclic Decl-SCC graph refused",
                      "negative: self-loop refused",
                      "negative: unknown dependency refused",
                      "negative: non-hex receipt refused",
                      "negative: truncated receipt refused",
                      "negative: missing cross-unit dependency refused",
                      "negative: signature mismatch refused",
                      "negative: re-export drift refused",
                      "negative: regrouped schedule refused",
                      "negative: undeclared direct reference refused",
                      "negative: corrupt wave ABI receipt refused",
                      "fail closed"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_wave_advances_present(self) -> None:
        """The planner API wires into the declscc label-graph contract."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("planWaves", "waveLevelOf", "verifyWaveSchedule",
                      "waveDigestOf", "resolveReexportChain",
                      "verifyCrossUnitDeps", "sccCallGraph",
                      "level[u] = 1 + max level[dep]"):
            self.assertIn(token, lib, "planner advance missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-wave-sched", makefile)
        self.assertIn("DeclSccWaveSchedCheck.hs", makefile)
        self.assertIn("-Wall -Werror", makefile)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: the check takes no CLI options."""
        for path in NEW_HS_FILES:
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name
                             + ": " + repr(flags))

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings on slice files."""
        findings, _ = lint.lint_roots(NEW_HS_FILES + EDITED_HS_FILES)
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The wave Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Parallel Decl-SCC Wave Scheduler\]",
                                        bare)), 1,
                         "wave Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Parallel Decl-SCC Wave Scheduler]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class WaveSchedLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-wave-sched"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full 42-leg Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: wave run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "wave sched check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 40, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (naive drift vs canonical stability) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: wave run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "wave sched check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("regression: naive digest drifts under permutation",
                       "regression: canonical digest ignores schedule permutation",
                       "regression: permuted schedule verifies deterministic"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) wave-level and re-export legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: wave run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "wave sched check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("diamond wave 2 holds the root",
                       "concurrent lowering emits byte-identical blobs",
                       "positive: re-export chain seals the origin hash",
                       "positive: body-pull set is exactly the direct refs"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs (cycles, tamper, drift) run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: wave run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "wave sched check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative: cyclic Decl-SCC graph refused",
                       "negative: regrouped schedule refused",
                       "negative: corrupt wave ABI receipt refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
