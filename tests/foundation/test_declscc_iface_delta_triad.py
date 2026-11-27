# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the incremental .hi interface delta-hash cutoff (Batch 41 Slot 9B).

A comment-only edit of the deep leaf ``Pkg00.d00`` used to re-lower the
whole 207-node corpus under coarse content-keyed lowering, and an
alpha-rename plus whitespace pass used to drift the interface digest, so
downstream SCC waves could never be pruned soundly. The delta layer
(``native-hs/declscc/DeclSccIfaceDelta.hs``) splits every Boot-207
declaration into a canonical export-ABI hash plus body, doc/fixity-only,
worker-wrapper arity, unfolding, and strictness digests bound over the
existing wave-bridge ABI records and ``.pkg-cas`` descriptors: non-ABI
edits keep the export ABI hash bit-identical and prune downstream
recompilation, while worker-wrapper / arity / unfolding / strictness /
signature edits invalidate exactly the minimal transitive reverse-dep
cone. Every accepted cutover seals a verifiable cutoff-proof receipt
(``witnessAbiInvariant`` plus ``verifyCutoffSoundness``) replayed
against the full Boot-207 graph, so zero unsound cutoff misses ever
authenticate (0 false hits).

Regression: a comment edit of the deep leaf keeps the export ABI
invariant and prunes every wave cleanly (all 207 wave slots reused);
alpha-rename and whitespace edits keep the ABI invariant; the
full Boot-207 graph replay reports zero unsound cutoff misses; a
worker-wrapper edit invalidates exactly the reverse-dep cone.

Positive (+): the 207-node corpus binds 207 descriptors, fresh
``.dyn_hi`` digests, thirteen sealed ``.hs-boot`` cycle digests, and
matching worker-wrapper arity tags over canonically planned waves with
the deep leaf at level 0 and topological cutoff order intact; doc,
rename, whitespace, and fixity-only edits prune downstream waves;
body-only edits recompile exactly their SCC; signature, unfolding,
strictness, arity, and deep-signature edits invalidate exactly their
minimal cones against the independent forward-cone oracle;
cutoff-proof receipts seal, verify, and parse round-trip
byte-identically (boundary coverage: the empty recompile set seals the
header digest, no-change cutovers reuse all 207, lone singletons sit at
level 0).

Negative (-): a stale ``.dyn_hi`` mismatch against the ``.hi`` hash, a
swapped module-graph SCC edge breaking topological cutoff order, a
tampered worker-wrapper arity tag bypassing invalidation, a truncated
interface delta receipt, a corrupt receipt seal, a bad-tag receipt, an
orphaned ``.hs-boot`` cycle digest, and a missing descriptor all fail
closed loudly, never pruning a suspect wave or reusing a suspect chunk
(adversarial refusal, no silent miscompilation, 0 false hits).

The Haskell check under test is
``native-hs/declscc/DeclSccIfaceDeltaCheck.hs``: it is named here so
the gating test observes a whole-token mention, and it runs live via the
committed ``check-declscc-iface-delta`` Makefile recipe whenever the
pinned GHC 9.14 toolchain is present (otherwise that live leg skips
loudly instead of faking green). The delta slice adds no new product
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
LIB = ROOT / "native-hs/declscc/DeclSccIfaceDelta.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccIfaceDeltaCheck.hs"
BRIDGE = ROOT / "native-hs/declscc/DeclSccBootWaveBridge.hs"
HANDOFF = ROOT / "native-hs/declscc/DeclSccPkgCasHandoff.hs"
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
# classes beyond the repo's accepted declscc style.
NEW_HS_FILES = [LIB, CHECK]
EDITED_HS_FILES: list = []


class IfaceDeltaFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library and its check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: non-ABI invariance plus cone replay."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("witnessAbiInvariant", "verifyCutoffSoundness",
                      "planIfaceCutoff", "forwardConeDelta",
                      "verifyDynHiFresh", "verifyTopoCutoffOrder",
                      "verifyWorkerArityMatch", "verifyBootCycleSealed",
                      "Note [Interface Delta Cutoff]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: comment edit keeps the export ABI invariant",
                      "regression: comment edit prunes downstream SCC recompilation waves",
                      "regression: comment edit reuses all 207 wave slots",
                      "regression: alpha-rename keeps the export ABI invariant",
                      "regression: whitespace edit keeps the export ABI invariant",
                      "regression: zero unsound cutoff misses on the full Boot-207 graph replay",
                      "regression: worker-wrapper edit invalidates the exact reverse-dep cone"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: digests, cones, receipts."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("delta corpus holds exactly 207 descriptors",
                      "delta seals thirteen boot cycle digests",
                      "positive: every .dyn_hi digest is fresh against its .hi hash",
                      "positive: every .hs-boot cycle digest is sealed",
                      "positive: worker-wrapper arity tags match the implementation map",
                      "positive: canonical waves respect topological cutoff order",
                      "positive: documentation fixity-only edit prunes downstream waves",
                      "positive: alpha-rename edit prunes downstream waves",
                      "positive: whitespace edit prunes downstream waves",
                      "positive: body-only edit recompiles exactly its SCC",
                      "positive: signature edit invalidates exactly its minimal cone",
                      "positive: unfolding edit invalidates exactly its minimal cone",
                      "positive: strictness edit invalidates exactly its minimal cone",
                      "positive: arity edit invalidates exactly its minimal cone",
                      "positive: deep signature edit invalidates exactly its cone",
                      "positive: cutoff-proof receipt seals and verifies",
                      "positive: cutoff-proof receipt parses round-trip byte-identically",
                      "positive: no-change cutover reuses all 207",
                      "positive: empty recompile set seals the header digest",
                      "positive: lone singleton sits at level 0"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: staleness, order, tamper, truncation, orphans."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: stale .dyn_hi mismatch against .hi hash refused",
                      "negative: swapped module-graph SCC edge breaking topological cutoff order refused",
                      "negative: tampered worker-wrapper arity tag bypassing invalidation refused",
                      "negative: truncated interface delta receipt refused",
                      "negative: corrupt interface delta receipt refused",
                      "negative: bad-tag interface delta receipt refused",
                      "negative: orphaned .hs-boot cycle digest refused",
                      "negative: missing descriptor refused",
                      "fail closed"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_delta_extends_existing_abstractions(self) -> None:
        """The delta layer builds on the wave bridge and handoff, not beside them."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("DeclSccBootWaveBridge", "DeclSccPkgCasHandoff",
                      "bootAbiRecords207", "bootPkgCasDescs207",
                      "bootPkgCasSeals207", "bootGraph207",
                      "MstgCasHasher",
                      "See Note [Interface Delta Cutoff]"):
            self.assertIn(token, lib, "abstraction wiring missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-iface-delta", makefile)
        self.assertIn("DeclSccIfaceDeltaCheck.hs", makefile)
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
        """The delta Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Interface Delta Cutoff\]",
                                        bare)), 1,
                         "delta Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Interface Delta Cutoff]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class IfaceDeltaLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-iface-delta"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: delta run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "delta check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 40, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (ABI invariance, cone replay) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: delta run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "delta check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("regression: comment edit keeps the export ABI invariant",
                       "regression: comment edit reuses all 207 wave slots",
                       "regression: zero unsound cutoff misses on the full Boot-207 graph replay",
                       "regression: worker-wrapper edit invalidates the exact reverse-dep cone"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) digest, cone, and receipt legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: delta run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "delta check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("delta corpus holds exactly 207 descriptors",
                       "positive: every .dyn_hi digest is fresh against its .hi hash",
                       "positive: deep signature edit invalidates exactly its cone",
                       "positive: cutoff-proof receipt parses round-trip byte-identically",
                       "positive: no-change cutover reuses all 207"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs (staleness, tamper, truncation) run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: delta run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "delta check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative: stale .dyn_hi mismatch against .hi hash refused",
                       "negative: tampered worker-wrapper arity tag bypassing invalidation refused",
                       "negative: truncated interface delta receipt refused",
                       "negative: orphaned .hs-boot cycle digest refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
