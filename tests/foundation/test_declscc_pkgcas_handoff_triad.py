# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Boot-207 .pkg-cas chunk/interface manifest handoff (Batch 34 Slot 9B).

A schedule-ordered manifest digest drifts whenever worker threads permute
within-wave order, so concurrent lowering could not be trusted to address
CAS chunks stably. The handoff (``native-hs/declscc/DeclSccPkgCasHandoff.hs``)
binds the Boot-207 wave outputs (``DeclSccBootInterface`` .hs-boot loop
breakers plus granular SCC digests) directly into canonical per-SCC chunk
keys and a sorted ``pkgcas-manifest:v1`` rendering, so unchanged SCCs and
re-exports hit CAS zero-copy reuse across clean and incremental waves
while body edits move exactly one manifest line and .hs-boot or
exported-type edits invalidate exactly their minimal transitive cones.

Regression: a schedule-ordered digest over the raw wave schedule drifts
under a within-wave permutation (the pre-handoff oracle that used to
diverge); the canonical sorted manifest seals a bit-identical digest and
the permuted schedule verifies through ``verifyStableKeysUnderSchedule``;
a body-only edit of the deep leaf ``Pkg00.d00`` used to re-lower the
whole 207-node corpus under coarse content-keyed lowering, while the
handoff recompiles exactly the edited SCC and reuses 206 of 207 chunk
keys bit-identically (CAS zero-copy).

Positive (+): the 207-node boot corpus binds 207 descriptors, thirteen
module seals, and unique export symbols; every chunk key is well-formed
hex and every chunk frame verifies; the manifest digest is identical
across three schedule permutations; deep body edits recompile exactly
their SCC while deep .hs-boot and mid-graph exported-type edits
invalidate exactly their minimal transitive cones (verified against an
independent forward-reachability oracle); the re-exported origin key
stays stable across an unrelated body edit and the intact cut-over is
accepted (boundary coverage: the empty manifest seals the header digest,
the empty graph reuses nothing and recompiles nothing, lone singletons
sit at level 0, no-change plans reuse everything).

Negative (-): corrupt interface digests (non-hex), truncated body
digests, tampered boot digests (digest drift), cycles without a .hs-boot
breaker, boot-impl arity and exported-type mismatches, doubled and
missing seals, truncated chunk headers, short keys, bad chunk tags,
duplicate symbol exports across SCCs, regrouped schedules, wave-order
inversion, missing descriptors, unknown edit targets, manifest label
drift, and an inverted end-to-end cut-over all fail closed loudly, never
scheduling suspect work or addressing a suspect chunk (adversarial
refusal, no silent miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccPkgCasHandoffCheck.hs``: it is named here so
the gating test observes a whole-token mention, and it runs live via the
committed ``check-declscc-pkgcas-handoff`` Makefile recipe whenever the
pinned GHC 9.14 toolchain is present (otherwise that live leg skips
loudly instead of faking green). The handoff slice adds no new product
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
LIB = ROOT / "native-hs/declscc/DeclSccPkgCasHandoff.hs"
BRIDGE = ROOT / "native-hs/declscc/DeclSccBootWaveBridge.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccPkgCasHandoffCheck.hs"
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
# classes beyond the repo's accepted declscc style. The bridge edit only
# adds the handoff wiring section.
NEW_HS_FILES = [LIB, CHECK]
EDITED_HS_FILES = [BRIDGE]


class PkgCasHandoffFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library and its check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: naive drift vs sorted-manifest stability."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("requireCanonicalGrouping", "buildManifest",
                      "renderManifest", "manifestDigestOf",
                      "verifyStableKeysUnderSchedule", "planPkgCasReuse",
                      "Note [PkgCas Handoff]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: naive digest drifts under permutation",
                      "regression: sorted manifest ignores schedule permutation",
                      "regression: permuted schedule seals the same digest",
                      "regression: body edit moves exactly one manifest line",
                      "regression: granular leaf handoff recompiles exactly the leaf",
                      "regression: handoff reuses 206 of 207 chunk keys"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: keys, digests, cones, re-exports."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("handoff corpus holds exactly 207 descriptors",
                      "handoff seals thirteen modules",
                      "all chunk keys are well-formed hex",
                      "every chunk frame verifies",
                      "positive: every schedule seals",
                      "positive: manifest digest identical across schedules",
                      "positive: mid-graph body edit recompiles exactly its SCC",
                      "positive: deep boot edit invalidates exactly its cone",
                      "positive: mid-graph exported-type edit invalidates exactly its cone",
                      "positive: no-change plan reuses everything",
                      "positive: re-exported origin key stays stable",
                      "positive: intact cut-over accepted",
                      "positive: empty manifest seals the header digest",
                      "positive: empty graph reuses nothing and recompiles nothing",
                      "positive: lone singleton sits at level 0"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: tamper, cycles, mismatches, truncation, duplicates."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: corrupt interface digest refused",
                      "negative: truncated body digest refused",
                      "negative: tampered boot digest drifts the key",
                      "negative: cycle without .hs-boot refused",
                      "negative: boot-impl arity mismatch refused",
                      "negative: boot-impl exported-type mismatch refused",
                      "negative: doubled boot seal refused",
                      "negative: missing boot seal refused",
                      "negative: truncated chunk header refused",
                      "negative: short chunk key refused",
                      "negative: bad chunk tag refused",
                      "negative: duplicate symbol export refused",
                      "negative: regrouped schedule refused",
                      "negative: wave-order inversion refused",
                      "negative: missing descriptor refused",
                      "negative: unknown edit target refused",
                      "negative: manifest label drift refused",
                      "negative: cut-over refuses an inverted schedule",
                      "fail closed"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_bridge_wiring_present(self) -> None:
        """The wave bridge binds its corpus into the handoff."""
        bridge = BRIDGE.read_text(encoding="utf-8")
        for token in ("bootPkgCasDescs207", "bootPkgCasExports207",
                      "bootPkgCasSeals207", "verifyBootPkgCasCutover",
                      "See Note [PkgCas Handoff] in 'DeclSccPkgCasHandoff'"):
            self.assertIn(token, bridge, "bridge wiring missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-pkgcas-handoff", makefile)
        self.assertIn("DeclSccPkgCasHandoffCheck.hs", makefile)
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
        """The handoff Note is defined once and See-referenced by bridge and check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[PkgCas Handoff\]",
                                        bare)), 1,
                         "handoff Note must be defined exactly once")
        for path in (CHECK, BRIDGE):
            text = re.sub(r"--", " ", path.read_text(encoding="utf-8"))
            flat = re.sub(r"\s+", " ", text)
            self.assertIn("See Note [PkgCas Handoff]", flat,
                          "missing See-reference in " + path.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class PkgCasHandoffLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-pkgcas-handoff"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: handoff run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "handoff check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 45, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (naive drift vs manifest stability) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: handoff run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "handoff check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("regression: naive digest drifts under permutation",
                       "regression: sorted manifest ignores schedule permutation",
                       "regression: body edit moves exactly one manifest line",
                       "regression: handoff reuses 206 of 207 chunk keys"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) key, digest, cone, and re-export legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: handoff run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "handoff check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("handoff corpus holds exactly 207 descriptors",
                       "positive: manifest digest identical across schedules",
                       "positive: deep boot edit invalidates exactly its cone",
                       "positive: re-exported origin key stays stable",
                       "positive: intact cut-over accepted"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs (tamper, cycles, truncation) run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: handoff run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "handoff check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative: cycle without .hs-boot refused",
                       "negative: boot-impl arity mismatch refused",
                       "negative: truncated chunk header refused",
                       "negative: duplicate symbol export refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
