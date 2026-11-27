# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for package-level export/re-export closure fingerprinting (Batch 42 Slot 9B).

A private-module reshuffle used to be invisible to no layer and a
re-exported symbol, orphan-instance, or Backpack hole drift used to move
no pinned package hash, so downstream consumers could never reuse or
invalidate soundly; parallel worker schedules had no proof of
byte-identical artifacts. The closure layer
(``native-hs/declscc/DeclSccPkgClosure.hs``) binds every Boot-207 unit
into a canonical package export hash (exports, orphans, holes, pinned
version -- never the private module list), instantiates Backpack holes
only against matching required signatures over acyclic instantiation
edges, and canonicalizes every SCC wave level before workers observe
it, so ``1``/``2``/``4``/``8`` threads seal byte-identical build
graphs, ``.hi`` dep sets, and final ``.pkg-cas`` manifest digests. A
full Boot-207 plus Backpack multi-unit simulation replays with zero
cyclic deadlocks and 100% deterministic artifact ordering.

Regression: a private-module reshuffle (reorder plus rename) keeps the
export hash bit-identical; a re-exported symbol drift, a dropped
orphan-instance hash, and a Backpack hole-signature drift each move
their downstream hash; ``1``/``2``/``4``/``8`` workers seal identical
digests, ``.hi`` sets, and manifests.

Positive (+): the 207-node corpus binds one unit per owning module
with well-formed export hashes and an insertion-order-stable closure
digest; every hole instantiates; canonical waves cover all 207 labels
with the bridge wave count; ``.hi`` cones, manifest digests, and the
multi-unit replay seal with zero deadlocks and deterministic artifact
ordering; receipts and manifests round-trip byte-identically
(boundary coverage: the empty closure seals the header digest,
hole-free units instantiate cleanly, lone singletons sit in one wave).

Negative (-): a cyclic Backpack instantiation, a missing
orphan-instance propagation across re-exports, a nondeterministic
worker merge-order tamper, a duplicate unit-id collision, a truncated
or corrupt manifest, an unknown or missing hole assignment, a hole
signature mismatch, a zero-worker schedule, an unknown dependency
target, a missing replay descriptor, and stale/truncated receipts all
fail closed loudly, never sealing a suspect hash (adversarial refusal,
no silent miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccPkgClosureCheck.hs``: it is named here so
the gating test observes a whole-token mention, and it runs live via
the committed ``check-declscc-pkg-closure`` Makefile recipe whenever
the pinned GHC 9.14 toolchain is present (otherwise that live leg skips
loudly instead of faking green). The closure slice adds no new product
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
LIB = ROOT / "native-hs/declscc/DeclSccPkgClosure.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccPkgClosureCheck.hs"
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


class PkgClosureFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library and its check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: reshuffle invariance plus worker determinism."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("computePkgExportHash", "instantiateSigClosure",
                      "verifyScheduleDeterminism", "verifyPrivateReshuffleInvariant",
                      "scheduleSccParallel", "hiDepSetOf",
                      "Note [Package Closure Fingerprint]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: private module reshuffle keeps the package export hash invariant",
                      "regression: private reorder alone keeps the export hash bit-identical",
                      "regression: re-exported symbol drift moves the downstream export hash",
                      "regression: dropped orphan-instance hash moves the export hash",
                      "regression: Backpack hole signature drift moves the instantiation hash",
                      "regression: 1/2/4/8 workers seal byte-identical build graph digests",
                      "regression: workers seal byte-identical .hi dep sets and manifest digests"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: units, holes, waves, replay, receipts."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("positive: closure binds all 207 declarations across one unit per module",
                      "positive: every package export hash is well-formed hex",
                      "positive: closure digest is stable across insertion orders",
                      "positive: every Backpack hole instantiates to its required signature",
                      "positive: hole-free units instantiate cleanly",
                      "positive: canonical waves cover all 207 labels with the bridge wave count",
                      "positive: every .hi dep set is sealed and leaves carry empty cones",
                      "positive: manifest digest matches the handoff canonical manifest",
                      "positive: multi-unit replay seals with zero deadlocks",
                      "positive: replay seals 100% deterministic artifact ordering",
                      "positive: closure receipt seals and verifies",
                      "positive: closure receipt parses round-trip byte-identically",
                      "positive: closure manifest parses round-trip byte-identically",
                      "positive: empty closure seals the header digest",
                      "positive: lone singleton sits in one wave with an empty .hi cone",
                      "positive: canonical merge order holds on every worker schedule",
                      "closed loudly"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: cycles, orphans, tamper, truncation, collisions."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: cyclic Backpack signature instantiation refused",
                      "negative: missing orphan-instance hash propagation across re-exports refused",
                      "negative: nondeterministic worker merge order tampering refused",
                      "negative: duplicate unit-id collision refused",
                      "negative: truncated closure manifest refused",
                      "negative: bad-tag closure manifest refused",
                      "negative: corrupt closure manifest key refused",
                      "negative: unknown hole assignment refused",
                      "negative: missing hole assignment refused",
                      "negative: hole signature mismatch refused",
                      "negative: zero-worker schedule refused",
                      "negative: unknown dependency target refused",
                      "negative: stale receipt seal mismatch refused",
                      "negative: truncated closure receipt refused",
                      "closed loudly"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_closure_extends_existing_abstractions(self) -> None:
        """The closure layer builds on the wave bridge and handoff, not beside them."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("DeclSccBootWaveBridge", "DeclSccPkgCasHandoff",
                      "planWaves", "waveLevels",
                      "buildManifest", "manifestDigestOf",
                      "MstgCasHasher",
                      "See Note [Package Closure Fingerprint]"):
            self.assertIn(token, lib, "abstraction wiring missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-pkg-closure", makefile)
        self.assertIn("DeclSccPkgClosureCheck.hs", makefile)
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
        """The closure Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Package Closure Fingerprint\]",
                                        bare)), 1,
                         "closure Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Package Closure Fingerprint]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class PkgClosureLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-pkg-closure"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: closure run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "closure check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 40, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (reshuffle invariance, worker determinism) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: closure run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "closure check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("regression: private module reshuffle keeps the package export hash invariant",
                       "regression: Backpack hole signature drift moves the instantiation hash",
                       "regression: 1/2/4/8 workers seal byte-identical build graph digests",
                       "regression: workers seal byte-identical .hi dep sets and manifest digests"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) units, holes, replay, and receipt legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: closure run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "closure check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("positive: closure binds all 207 declarations across one unit per module",
                       "positive: every Backpack hole instantiates to its required signature",
                       "positive: multi-unit replay seals with zero deadlocks",
                       "positive: replay seals 100% deterministic artifact ordering",
                       "positive: closure receipt parses round-trip byte-identically"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs (cycles, orphans, tamper, truncation) run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: closure run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "closure check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative: cyclic Backpack signature instantiation refused",
                       "negative: missing orphan-instance hash propagation across re-exports refused",
                       "negative: nondeterministic worker merge order tampering refused",
                       "negative: duplicate unit-id collision refused",
                       "negative: truncated closure manifest refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
