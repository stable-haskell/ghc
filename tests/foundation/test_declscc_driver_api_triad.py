# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the deterministic driver query API (Batch 37 Slot 9B).

An order-sensitive digest over a raw manifest drifts whenever package
insertion order permutes, so concurrent drivers could not be trusted
to address the same chunks. The driver API
(``native-hs/declscc/DeclSccDriverApi.hs``) binds the multi-package
closure (``base``, ``ghc-prim``, ``boot-207``, user home) with pinned
per-package version hashes alongside ``.hs-boot`` cycle-breakers and
``.pkg-cas`` chunk receipts into one canonical query/replay surface:
``planIncrementalBuild`` seals a sorted plan with a manifest digest,
``replayBuildReceipt`` replays it bit-for-bit, and
``verifyUnitClosure`` seals the whole closure. Plans and receipts
serialize to canonical JSON with sorted keys, so two drivers sealing
the same closure emit byte-identical bytes while stale receipts,
drifted versions, and truncated envelopes fail closed.

Regression: a naive order-sensitive digest drifts under an insertion
permutation the canonical seal absorbs; the permuted insertion seals
the same ABI and the same plan JSON; a stale receipt replay after a
chunk edit is refused instead of addressing moved bytes; a body-only
edit of the deep leaf ``Pkg00.d00`` recompiles exactly its own SCC
instead of re-lowering the whole closure.

Positive (+): the four-package closure binds 207 descriptors with
51/51/102/3 splits, pinned versions, and unique modules; the plan
covers all 207 declarations over four sorted units; replay accepts
and the receipt verifies fresh with matching digests; plan and
receipt JSON round-trip byte-identically and deterministically;
mid-graph body edits recompile exactly their SCC while deep
``.hs-boot`` edits invalidate exactly their minimal transitive cone
(verified against an independent forward-reachability oracle);
no-change replay accepts (boundary coverage: the empty closure plans
an empty manifest that round-trips, lone singletons sit at level 0,
stamp zero seals).

Negative (-): cross-package version hash drift, missing/unknown/extra
version members, stale receipt timestamp/ABI/plan-digest mismatches,
stale replay after an edit, duplicate module names and declaration
labels across two units, duplicate package names, broken ``.hs-boot``
seals (arity, exported-type, missing, doubled), truncated plan and
receipt JSON, unknown envelope versions, unsorted manifests,
trailing bytes, non-hex digests, negative stamps, empty package
names, missing descriptors, un-broken cycles, and a cyclic scheduler
graph all fail closed loudly, never sealing a suspect plan or
replaying a suspect receipt (adversarial refusal, no silent
miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccDriverApiCheck.hs``: it is named here so
the gating test observes a whole-token mention, and it runs live via
the committed ``check-declscc-driver-api`` Makefile recipe whenever
the pinned GHC 9.14 toolchain is present (otherwise that live leg
skips loudly instead of faking green). The driver slice adds no new
product flags, so the flag-sprawl registry stays untouched.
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
LIB = ROOT / "native-hs/declscc/DeclSccDriverApi.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccDriverApiCheck.hs"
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


class DriverApiFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library and its check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: naive drift vs canonical seal."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("planIncrementalBuild", "replayBuildReceipt",
                      "verifyUnitClosure", "renderPlanJson",
                      "parsePlanJson", "closureAbiOf",
                      "Note [Driver Query API]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: naive digest drifts under permutation",
                      "regression: permuted insertion seals the same ABI",
                      "regression: canonical plan ignores insertion order",
                      "regression: stale replay after a chunk edit refused",
                      "regression: leaf body edit recompiles exactly the leaf"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: closure, plan, replay, JSON."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("driver closure seals four packages",
                      "driver closure names its units canonically",
                      "base owns 51 declarations",
                      "boot-207 owns 102 declarations",
                      "user home owns 3 declarations",
                      "pinned package versions verify",
                      "unit closure verifies against its boot seals",
                      "plan covers all 207 declarations",
                      "positive: replay accepts the sealed plan",
                      "positive: receipt verifies fresh",
                      "positive: receipt JSON round-trips",
                      "positive: plan JSON round-trips",
                      "positive: plan JSON is deterministic",
                      "positive: mid-graph body edit recompiles exactly its SCC",
                      "positive: deep boot edit invalidates exactly its cone",
                      "positive: no-change replay accepts",
                      "positive: empty closure plans an empty manifest",
                      "positive: empty manifest JSON round-trips",
                      "positive: lone singleton sits at level 0",
                      "positive: stamp zero seals"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: drift, staleness, duplicates, truncation."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: cross-package version hash drift refused",
                      "negative: missing version member refused",
                      "negative: unknown version member refused",
                      "negative: extra closure member refused",
                      "negative: stale receipt timestamp refused",
                      "negative: stale receipt ABI mismatch refused",
                      "negative: stale receipt plan-digest mismatch refused",
                      "negative: stale replay after edit refused",
                      "negative: duplicate module across units refused",
                      "negative: duplicate declaration label refused",
                      "negative: duplicate package name refused",
                      "negative: broken .hs-boot arity refused",
                      "negative: broken .hs-boot exported-type refused",
                      "negative: missing .hs-boot seal refused",
                      "negative: doubled .hs-boot seal refused",
                      "negative: truncated plan receipt JSON refused",
                      "negative: truncated receipt JSON refused",
                      "negative: unknown plan version refused",
                      "negative: unsorted plan manifest refused",
                      "negative: trailing plan bytes refused",
                      "negative: non-hex plan digest refused",
                      "negative: negative plan stamp refused",
                      "negative: empty package name refused",
                      "negative: missing descriptor refused",
                      "negative: cycle without .hs-boot refused",
                      "negative: scheduler refuses a cyclic graph",
                      "fail closed"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_driver_api_surface_present(self) -> None:
        """The query/replay surface binds packages, boots, and receipts."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("planIncrementalBuild", "replayBuildReceipt",
                      "verifyUnitClosure", "verifyPackageVersions",
                      "checkDuplicateUnitModules",
                      "renderReceiptJson", "parseReceiptJson",
                      "verifyReceiptFresh", "verifyBootImplMatch",
                      "splitModuleOcc", "planPkgCasReuse"):
            self.assertIn(token, lib, "driver surface missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-driver-api", makefile)
        self.assertIn("DeclSccDriverApiCheck.hs", makefile)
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
        findings, _ = lint.lint_roots(NEW_HS_FILES)
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The driver Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Driver Query API\]",
                                        bare)), 1,
                         "driver Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Driver Query API]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class DriverApiLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-driver-api"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: driver run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "driver check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 50, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (naive drift vs canonical seal) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: driver run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "driver check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("regression: naive digest drifts under permutation",
                       "regression: permuted insertion seals the same ABI",
                       "regression: stale replay after a chunk edit refused",
                       "regression: leaf body edit recompiles exactly the leaf"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) closure, replay, and JSON legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: driver run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "driver check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("driver closure seals four packages",
                       "unit closure verifies against its boot seals",
                       "positive: receipt verifies fresh",
                       "positive: plan JSON round-trips",
                       "positive: deep boot edit invalidates exactly its cone"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs (drift, staleness, truncation) run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: driver run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "driver check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative: cross-package version hash drift refused",
                       "negative: stale receipt timestamp refused",
                       "negative: duplicate module across units refused",
                       "negative: truncated plan receipt JSON refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
