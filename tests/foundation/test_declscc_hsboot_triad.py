# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the .hs-boot interface SCC breaker (Batch 33 Slot 9B).

A mutually-recursive ``A <-> B`` module pair used to plan as one refused
dependency cycle, and an implementation-only ``.hs`` edit used to
invalidate the whole downstream cone under coarse content-keyed
invalidation. The breaker (``native-hs/declscc/DeclSccBootInterface.hs``)
represents ``{-# SOURCE #-}`` imports and their matching ``.hs-boot``
abstract interface nodes explicitly: SOURCE edges cut before wave
planning so the pair schedules two deterministic compilation waves
(``[B]`` then ``[A]``) sealed by the boot interface hash, the boot
interface must match the defining ``.hs`` at cutover, and a ``.hs``
edit whose boot hash is unchanged recompiles exactly the edited
module while a boot-hash move invalidates exactly the edited module
plus its minimal downstream cone.

Regression: the uncut pair is a refused cycle (the pre-breaker oracle
that used to diverge); the SOURCE breaker plans deterministic waves;
a body-only edit recompiles exactly the edited module (a strict subset
of the coarse downstream cone).

Positive (+): SOURCE edges cut while ordinary edges keep order;
matching boot signatures seal the boot hash independently of
declaration order; body-only edits cut off at the edited module while
boot-hash moves invalidate exactly the cone; the end-to-end cutover
seals both waves (boundary coverage: the empty graph plans zero
waves, lone singletons sit at level 0, a SOURCE self-edge breaks
cleanly, no-change plans recompile exactly the edited module).

Negative (-): ``.hs-boot`` signature mismatches against the defining
``.hs``, missing signatures and types, orphan ``.hs-boot`` files
without ``.hs``, un-broken SOURCE-less mutual cycles, self-loops,
unknown dependency targets, tampered ABI digests (non-hex and
truncated), empty module names, unknown boot modules, missing
implementation signatures, and inverted schedules all fail closed
loudly, never scheduling suspect work or sealing a suspect cutover
(adversarial refusal, no silent miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccBootInterfaceCheck.hs``: it is named here so
the gating test observes a whole-token mention, and it runs live via the
committed ``check-declscc-hsboot`` Makefile recipe whenever the
pinned GHC 9.14 toolchain is present (otherwise that live leg skips
loudly instead of faking green). The hs-boot slice adds no new product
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
LIB = ROOT / "native-hs/declscc/DeclSccBootInterface.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccBootInterfaceCheck.hs"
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


class HsbootFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library and its check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: refused cycle vs breaker waves."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("sourceEdgesOf", "cutSourceEdges",
                      "planBootModuleWaves", "planBootInvalidation",
                      "Note [Hs-Boot Interface Cutoff]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: uncut mutual pair is a refused cycle",
                      "regression: SOURCE breaker plans deterministic waves",
                      "regression: cut schedule verifies deterministic",
                      "regression: body-only edit recompiles exactly the leaf",
                      "regression: granular cutoff is a strict subset of coarse"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: waves, seals, cones, cutover."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("SOURCE edges listed exactly",
                      "SOURCE cut keeps only the ordinary edge",
                      "mutual pair plans two waves",
                      "boot module plans first",
                      "positive: matching boot signatures seal",
                      "positive: declaration order never moves the seal",
                      "positive: no-change plan recompiles exactly the edited module",
                      "positive: boot-hash move invalidates exactly the cone",
                      "positive: end-to-end cutover seals both waves",
                      "empty graph plans zero waves",
                      "lone singleton sits at level 0",
                      "SOURCE self-edge breaks cleanly"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: mismatch, orphan, cycles, tamper, inversion."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: boot signature mismatch refused",
                      "negative: boot signature without implementation refused",
                      "negative: boot data without implementation refused",
                      "negative: orphan .hs-boot without .hs refused",
                      "negative: un-broken SOURCE-less mutual cycle refused",
                      "negative: self-loop refused",
                      "negative: unknown dependency refused",
                      "negative: non-hex ABI digest refused",
                      "negative: truncated ABI digest refused",
                      "negative: tampered boot digest refused",
                      "negative: empty module name refused",
                      "negative: boot file for unknown module refused",
                      "negative: inverted schedule refused",
                      "fail closed"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_breaker_advances_present(self) -> None:
        """The breaker API wires the wave, hash, and cutoff contracts."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("ModuleDepGraph", "SourceEdge", "BootIfaceFile",
                      "BootSeal", "sourceEdgesOf", "cutSourceEdges",
                      "planBootModuleWaves", "verifyBootModuleSchedule",
                      "renderBootIface", "bootIfaceHash",
                      "verifyBootConsistency", "verifyBootOrphan",
                      "planBootInvalidation", "verifyBootCutover",
                      "checkSha256Hex",
                      "level[u] = 1 + max level[dep]"):
            self.assertIn(token, lib, "breaker advance missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-hsboot", makefile)
        self.assertIn("DeclSccBootInterfaceCheck.hs", makefile)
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
        """The cutoff Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Hs-Boot Interface Cutoff\]",
                                        bare)), 1,
                         "cutoff Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Hs-Boot Interface Cutoff]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class HsbootLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-hsboot"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full 39-leg Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: hs-boot run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "hs-boot check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 37, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (refused cycle vs breaker waves) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: hs-boot run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "hs-boot check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("regression: uncut mutual pair is a refused cycle",
                       "regression: SOURCE breaker plans deterministic waves",
                       "regression: granular cutoff is a strict subset of coarse"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) wave, seal, and cutoff legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: hs-boot run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "hs-boot check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("mutual pair plans two waves",
                       "positive: matching boot signatures seal",
                       "positive: boot-hash move invalidates exactly the cone",
                       "positive: end-to-end cutover seals both waves"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs (mismatch, orphan, cycles, tamper) run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: hs-boot run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "hs-boot check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative: boot signature mismatch refused",
                       "negative: orphan .hs-boot without .hs refused",
                       "negative: un-broken SOURCE-less mutual cycle refused",
                       "negative: tampered boot digest refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
