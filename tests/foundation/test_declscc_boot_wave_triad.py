# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Boot-207 wave planner & parallel cut-over (Batch 32 Slot 9B).

A raw execution schedule digested in worker arrival order drifts whenever
threads permute within-wave order, so concurrent lowering could not be
trusted to reproduce the sequential ground truth. The cut-over bridge
(``native-hs/declscc/DeclSccBootWaveBridge.hs``) fixes a deterministic
207-node boot-style corpus (twelve layered packages plus three roots,
mirroring the ``CasBoot207`` 207-module scale), plans canonical wave
levels (``level[u] = 1 + max level[dep]``) through
``DeclSccWaveScheduler``, classifies declaration edits through
``DeclSccGranularCutoff``, and verifies that parallel wave lowering
agrees byte-for-byte with the sequential ground truth while deep
single-declaration body edits invalidate exactly their own SCC and
interface edits invalidate exactly their minimal transitive cone.

Regression: an order-sensitive digest over the raw schedule drifts under
a within-wave permutation (the pre-wave oracle that used to diverge);
the canonical parallel lowering agrees bit-for-bit and the permuted
schedule verifies through ``verifyDeterministicDigest``; a body-only
edit of the deep leaf ``Pkg00.d00`` used to recompile the whole 207-node
downstream cone under coarse content-keyed invalidation, while the
granular cutoff recompiles exactly the edited SCC (a strict subset).

Positive (+): the 207-node graph plans 111 canonical waves of width at
most two; parallel lowering emits byte-identical blobs covering all 207
declarations under three schedule permutations with an identical ABI
digest; deep and mid-graph interface edits invalidate exactly their
minimal transitive cones (verified against an independent
forward-reachability oracle); the three-link cross-package re-export
chain seals the origin hash while the body-pull set stays exactly the
directly referenced SCC (boundary coverage: the empty graph invalidates
nothing, lone singletons sit at level 0, no-change plans recompile
nothing).

Negative (-): missing lowering hashes, wave-order inversion, regrouped
schedules, cycle injection, self-loops, unknown dependency targets,
ABI checksum tamper (non-hex and digest drift), missing ABI records,
unknown edit targets, re-export signature drift, and an inverted
end-to-end cut-over all fail closed loudly, never scheduling suspect
work or sealing a suspect cut-over (adversarial refusal, no silent
miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccBootWaveBridgeCheck.hs``: it is named here so
the gating test observes a whole-token mention, and it runs live via the
committed ``check-declscc-boot-wave`` Makefile recipe whenever the
pinned GHC 9.14 toolchain is present (otherwise that live leg skips
loudly instead of faking green). The boot-wave slice adds no new product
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
LIB = ROOT / "native-hs/declscc/DeclSccBootWaveBridge.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccBootWaveBridgeCheck.hs"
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
# classes beyond the repo's accepted declscc style (loud catch-all
# refusals predate this slice and gate green on the untouched tree).
# HANDOFF defines Note [PkgCas Handoff], which the bridge's handoff
# section See-references across modules (same convention as the -jN
# triad scoping BUNDLE/CACHE alongside its check).
NEW_HS_FILES = [LIB, CHECK]
EDITED_HS_FILES: list[Path] = [HANDOFF]


class BootWaveFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library and its check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: naive drift vs parallel stability."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("requireCanonicalGrouping", "renderBootBlob",
                      "lowerWaveParallel", "planBootInvalidation",
                      "Note [Boot-207 Wave Cut-Over]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: naive digest drifts under permutation",
                      "regression: parallel lowering ignores schedule permutation",
                      "regression: permuted schedule verifies deterministic",
                      "regression: coarse leaf cone recompiles the whole corpus",
                      "regression: granular leaf cutoff recompiles exactly the leaf",
                      "regression: granular cutoff is a strict subset of coarse"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: waves, blobs, cones, re-exports."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("boot corpus plans 111 waves",
                      "lowering blob covers all 207 declarations",
                      "positive: parallel lowering identical across schedules",
                      "positive: ABI digest identical across schedules",
                      "positive: deep interface edit invalidates exactly its cone",
                      "positive: mid-graph interface edit invalidates exactly its cone",
                      "positive: mid-graph body edit recompiles exactly its SCC",
                      "positive: no-change plan recompiles nothing",
                      "positive: re-export chain seals the origin hash",
                      "positive: body-pull set is exactly the direct refs",
                      "positive: empty graph invalidates nothing",
                      "positive: lone singleton sits at level 0"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: inversion, regroup, cycles, tamper, drift."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: missing lowering hash refused",
                      "negative: wave-order inversion refused",
                      "negative: regrouped schedule refused",
                      "negative: cross-wave move refused",
                      "negative: cycle injection refused",
                      "negative: self-loop refused",
                      "negative: unknown dependency refused",
                      "negative: corrupt ABI checksum refused",
                      "negative: tampered digest drifts from ground truth",
                      "negative: missing ABI record refused",
                      "negative: unknown edit target refused",
                      "negative: re-export drift refused",
                      "negative: cut-over refuses an inverted schedule",
                      "fail closed"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_bridge_advances_present(self) -> None:
        """The bridge API wires the wave, cutoff, and planner contracts."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("bootGraph207", "bootAbiRecords207", "planBootWaves",
                      "applyBootEdit", "planBootInvalidation", "renderBootBlob",
                      "lowerWaveParallel", "verifyBootCutover",
                      "verifyBootReexports", "level[u] = 1 + max level[dep]"):
            self.assertIn(token, lib, "bridge advance missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-boot-wave", makefile)
        self.assertIn("DeclSccBootWaveBridgeCheck.hs", makefile)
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
        """The cut-over Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Boot-207 Wave Cut-Over\]",
                                        bare)), 1,
                         "cut-over Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Boot-207 Wave Cut-Over]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class BootWaveLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-boot-wave"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full 47-leg Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: boot wave run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "boot wave check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 45, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (naive drift vs parallel stability) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: boot wave run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "boot wave check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("regression: naive digest drifts under permutation",
                       "regression: parallel lowering ignores schedule permutation",
                       "regression: coarse leaf cone recompiles the whole corpus",
                       "regression: granular cutoff is a strict subset of coarse"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) wave-level, cone, and re-export legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: boot wave run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "boot wave check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("boot corpus plans 111 waves",
                       "positive: parallel lowering identical across schedules",
                       "positive: deep interface edit invalidates exactly its cone",
                       "positive: re-export chain seals the origin hash",
                       "positive: body-pull set is exactly the direct refs"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs (inversion, cycles, tamper, drift) run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: boot wave run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "boot wave check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative: wave-order inversion refused",
                       "negative: cycle injection refused",
                       "negative: corrupt ABI checksum refused",
                       "negative: re-export drift refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
