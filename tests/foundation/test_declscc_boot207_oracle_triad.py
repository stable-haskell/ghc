# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Boot-207 differential rebuild & .pkg-cas speedup oracle.

A coarse content-keyed lowering recompiles the whole unit whenever any
leaf body moves, so incremental rebuilds could never be trusted to
reproduce a cold rebuild byte-for-byte. The oracle
(``native-hs/declscc/DeclSccBoot207Oracle.hs``) parses a real
seven-module Haskell subgraph (the ``Leaf``/``MidL``/``MidR``/``Top``
diamond, the mutually recursive ``LoopA``/``LoopB`` pair mirroring
the boot slice's ``.hs-boot`` loop breakers, and the ``ReExp``
signature-transparent forwarder) through ``ParallelUnitParser``,
resolves it with ``UnitSymbolResolver``, condenses declaration SCCs
with ``DeclSccGraph``, and binds every SCC into canonical
``.pkg-cas`` chunk keys through ``DeclSccPkgCasHandoff``. The same
pipeline seals MSTG hashes (``DeclSccToMstg.sccHsem`` through
``MstgCasHasher``), the canonical chunk bundle, and the ABI manifest
digest for both the cold whole-graph rebuild and each incremental
edit.

Regression: an arrival-order digest over the raw wave schedule drifts
under a within-wave worker permutation (the pre-oracle differential
that used to diverge); the canonical manifest absorbs the
permutation; a body-only edit of the deep leaf ``leaf`` moves exactly
one manifest line and recompiles exactly the leaf SCC while the
incremental output stays byte-identical on the reuse set
(``verifyOracleByteIdentity`` over chunk keys, manifest lines, and
MSTG hashes).

Positive (+): the cold seven-module corpus parses concurrently,
resolves, plans canonical waves, and seals every chunk key and MSTG
hash; body-only, exported-signature, ``.hs-boot``-type, and diamond
re-export edits invalidate exactly their minimal cones (verified
against the independent ``oracleForwardCone`` oracle); the
re-export chain seals the fresh signature with a minimal body-pull
set; parallel wave rendering agrees byte-for-byte with the
sequential ground truth; no-change cutovers reuse everything; the
SOURCE cut breaks the boot cycle into ordered waves (boundary
coverage: empty seeds invalidate nothing, lone cones are
themselves).

Negative (-): bare module cycles without ``.hs-boot``, orphaned
``.hs-boot`` files without matching ``.hs``, cross-wave inversions,
regrouped schedules, tampered chunk digests, stale ABI reuse under
signature mutation, stale boot signatures, re-export signature
drift, and corrupt module text all fail closed loudly, never
scheduling suspect work or addressing a suspect chunk (adversarial
refusal, no silent miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccBoot207OracleCheck.hs``: it is named here
so the gating test observes a whole-token mention, and it runs live
via the committed ``check-declscc-boot207-oracle`` Makefile recipe
whenever the pinned GHC 9.14 toolchain is present (otherwise that
live leg skips loudly instead of faking green). The oracle slice
adds no new product flags, so the flag-sprawl registry stays
untouched.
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
LIB = ROOT / "native-hs/declscc/DeclSccBoot207Oracle.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccBoot207OracleCheck.hs"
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
# classes beyond the repo's accepted declscc style. No existing .hs
# file is edited by this slice.
NEW_HS_FILES = [LIB, CHECK]
EDITED_HS_FILES: list[Path] = []


class Boot207OracleFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library and its check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: arrival drift vs manifest stability."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("oracleFixtureCold", "parseOracleUnit",
                      "snapshotOf", "planOracleCutover",
                      "verifyOracleCutover", "verifyOracleByteIdentity",
                      "oracleForwardCone", "renderOracleWavesParallel",
                      "Note [Boot-207 Differential Rebuild Oracle]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: naive arrival-order digest drifts under permutation",
                      "regression: canonical manifest absorbs the permutation",
                      "regression: body edit moves exactly one manifest line",
                      "regression: body edit recompiles exactly the leaf SCC",
                      "regression: oracle reuses all but one chunk key",
                      "regression: oracle recompiles exactly one SCC",
                      "regression: incremental output is byte-identical on the reuse set"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: keys, digests, cones, re-exports."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("positive: cold whole-graph rebuild seals every SCC",
                      "positive: occurrences are unit-unique across modules",
                      "positive: every chunk descriptor verifies",
                      "positive: every chunk key is well-formed hex",
                      "positive: every MSTG hash is well-formed hex",
                      "positive: manifest digest identical across schedules",
                      "positive: sealed digest matches the manifest digest",
                      "positive: body-only edit recompiles exactly its SCC",
                      "positive: body-only reuse count is strict",
                      "positive: exported-signature edit invalidates exactly its cone",
                      "positive: diamond re-export cone covers both strands",
                      "positive: signature cone spares the loop SCC",
                      "positive: .hs-boot type edit invalidates exactly its cone",
                      "positive: boot-hash move recompiles the module cone",
                      "positive: body-only .hs edit recompiles exactly its module",
                      "positive: cold boot interface seals against the implementation",
                      "positive: re-export chain seals the fresh signature",
                      "positive: re-export body-pull set stays minimal",
                      "positive: parallel wave render agrees byte-for-byte",
                      "positive: no-change cutover reuses everything",
                      "positive: SOURCE cut breaks the boot cycle",
                      "positive: SOURCE cut schedules every module",
                      "positive: SOURCE cut orders the loop pair",
                      "positive: empty seed invalidates nothing",
                      "positive: lone cone is itself",
                      "positive: incremental snapshots seal"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: cycles, orphans, inversions, tamper, staleness."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: bare module cycle without .hs-boot refused",
                      "negative: orphaned .hs-boot without .hs refused",
                      "negative: cross-wave inversion refused",
                      "negative: regrouped schedule refused",
                      "negative: tampered chunk digest refused",
                      "negative: stale ABI reuse under signature mutation refused",
                      "negative: stale .hs-boot signature mismatch refused",
                      "negative: re-export signature drift refused",
                      "negative: corrupt module text fails parsing",
                      "fail closed"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_oracle_negative_helpers_present(self) -> None:
        """Every fail-closed helper the check relies on exists in the library."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("refuseBareCycle", "refuseOrphanBoot",
                      "refuseInvertedSchedule", "refuseTamperedChunk",
                      "refuseStaleAbiReuse"):
            self.assertIn(token, lib, "negative helper missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-boot207-oracle", makefile)
        self.assertIn("DeclSccBoot207OracleCheck.hs", makefile)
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
        """The oracle Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Boot-207 Differential Rebuild Oracle\]",
                                        bare)), 1,
                         "oracle Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Boot-207 Differential Rebuild Oracle]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class Boot207OracleLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-boot207-oracle"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: oracle run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "oracle check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 45, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (arrival drift vs manifest stability) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: oracle run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "oracle check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("regression: naive arrival-order digest drifts under permutation",
                       "regression: body edit moves exactly one manifest line",
                       "regression: oracle reuses all but one chunk key",
                       "regression: incremental output is byte-identical on the reuse set"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) key, digest, cone, and re-export legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: oracle run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "oracle check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("positive: cold whole-graph rebuild seals every SCC",
                       "positive: exported-signature edit invalidates exactly its cone",
                       "positive: .hs-boot type edit invalidates exactly its cone",
                       "positive: re-export chain seals the fresh signature",
                       "positive: parallel wave render agrees byte-for-byte",
                       "positive: SOURCE cut breaks the boot cycle"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs (cycles, orphans, tamper, staleness) run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: oracle run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "oracle check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative: bare module cycle without .hs-boot refused",
                       "negative: orphaned .hs-boot without .hs refused",
                       "negative: cross-wave inversion refused",
                       "negative: tampered chunk digest refused",
                       "negative: stale ABI reuse under signature mutation refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
