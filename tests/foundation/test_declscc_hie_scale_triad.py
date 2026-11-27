# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the 1,000-module synthetic Stackage-scale SCC/backpack replay (Batch 43 Slot 9B).

A Stackage-scale incremental pipeline used to have no proof that a
single-module edit rebuilds only its affected cone, that ``.hie``
type-occurrence reads are freshness-gated, or that ``.pkg-cas``
artifact hashes survive an ABI-invariant edit bit-identically. The
scale cache (``native-hs/declscc/DeclSccHieScaleCache.hs``) builds a
deterministic 1,000-module layered DAG (40 layers of 25, ``.hs-boot``
SOURCE cut-points, three Backpack components), plans it with the
production wave planner, indexes every ``.hie`` type occurrence behind
mtime/source-hash/version gates (``lookupHieDef``/``lookupHieRefs``),
and seals every ``.pkg-cas`` artifact over its interface, body, and
dependency seals, so a leaf non-ABI edit rebuilds fewer than 15
modules with zero false hits, a leaf API edit moves only the leaf
seal, and every incremental seal equals the clean-rebuild seal.

Regression: corpus construction is deterministic; a leaf non-ABI
body edit keeps every outside-cone hash bit-identical with fewer than
15 modules rebuilt; a leaf API edit moves only the leaf seal while an
interface drift moves that seal; the 1-module incremental seal equals
the clean-rebuild seal; the cold plan seals 40 waves over all 1,000
modules.

Positive (+): the corpus holds exactly 1,000 modules in 40 layers of
25 with layer-strict known-target edges, ``.hs-boot`` cut-points,
325/350/325 Backpack components, and well-formed hole signatures;
waves are canonical and layer-aligned; the ``.hie`` index resolves
every ``go`` definition and its reverse references (leaf ``go``
carries none); the cold ``.pkg-cas`` map seals 1,000 well-formed
artifacts; cold-plan, index-build, and CAS-query latencies fit the
phase budget; the benchmark receipt seals, verifies, and round-trips
byte-identically (boundary coverage: singleton plans one wave, empty
plans zero waves).

Negative (-): a stale ``.hie`` mtime, a drifted ``.hie`` source hash,
a corrupt ``.hie`` version magic, a cyclic 1,000-node graph injection,
an unknown dependency target, a non-existent symbol/module/reference
query, an unknown edited module, tampered (inflated or shrunk)
invalidation counts, a tampered receipt seal, a truncated or bad-tag
receipt, and a missing dependency artifact all fail closed loudly,
never serving a suspect occurrence or sealing a suspect hash
(adversarial refusal, no silent miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccHieScaleCacheCheck.hs``: it is named here so
the gating test observes a whole-token mention, and it runs live via
the committed ``check-declscc-hie-scale`` Makefile recipe whenever
the pinned GHC 9.14 toolchain is present (otherwise that live leg skips
loudly instead of faking green). The scale slice adds no new product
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
LIB = ROOT / "native-hs/declscc/DeclSccHieScaleCache.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccHieScaleCacheCheck.hs"
SCHED = ROOT / "native-hs/declscc/DeclSccWaveScheduler.hs"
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


class HieScaleFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library and its check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: determinism, cone-exact invalidation, seal identity."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("mkScaleCorpus1000", "buildHieIndex",
                      "lookupHieDef", "lookupHieRefs",
                      "verifyConeCount", "planIncremental",
                      "simulateLeafBodyEdit", "simulateLeafApiEdit",
                      "verifyCleanRebuildIdentical",
                      "Note [Scale Hie Cache]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: corpus construction is deterministic across builds",
                      "regression: leaf non-ABI body edit keeps every outside-cone hash bit-identical",
                      "regression: leaf non-ABI body edit rebuilds fewer than 15 modules",
                      "regression: leaf API edit moves only the leaf seal",
                      "regression: 1-module edit incremental seal equals the clean-rebuild seal",
                      "regression: interface hash drift moves the leaf artifact seal",
                      "regression: cold plan seals 40 waves over all 1000 modules"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus, index, CAS, latency, and receipt legs: scale, soundness, boundaries."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("positive: corpus holds exactly 1000 modules",
                      "positive: corpus spans exactly 40 layers of 25 modules",
                      "positive: every dependency targets a known corpus module",
                      "positive: every dependency points strictly one layer down",
                      "positive: .hs-boot SOURCE cut-points sit only on non-root layers",
                      "positive: three Backpack components hold 325/350/325 modules",
                      "positive: every Backpack hole signature is well-formed hex",
                      "positive: canonical waves cover all 1000 labels exactly once",
                      "positive: every wave level is canonically sorted",
                      "positive: layer-l modules sit in wave l",
                      "positive: .hie index resolves every module go definition",
                      "positive: .hie reverse references resolve for a layer-0 root",
                      "positive: .hie def count equals the total occurrence count",
                      "positive: cold .pkg-cas map seals all 1000 modules",
                      "positive: every cold artifact is well-formed hex",
                      "positive: cold-plan latency fits the phase budget",
                      "positive: .hie index-build latency fits the phase budget",
                      "positive: .pkg-cas query latency fits the phase budget",
                      "positive: near-leaf API edit invalidates a small cone",
                      "positive: benchmark receipt seals and verifies",
                      "positive: receipt parses round-trip byte-identically",
                      "positive: receipt cone matches the planned invalidation count",
                      "positive: singleton graph plans exactly one wave",
                      "positive: empty graph plans zero waves",
                      "positive: leaf go carries no reverse references",
                      "closed loudly"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: staleness, corruption, cycles, tamper, truncation."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: stale .hie mtime mismatch refused",
                      "negative: stale .hie source-hash drift refused",
                      "negative: corrupt .hie version magic refused",
                      "negative: cyclic 1000-node dependency graph injection refused",
                      "negative: unknown dependency target refused",
                      "negative: non-existent symbol query refused",
                      "negative: non-existent module query refused",
                      "negative: non-existent reverse-reference query refused",
                      "negative: unknown edited module refused",
                      "negative: tampered inflated invalidation count refused",
                      "negative: tampered shrunk invalidation count refused",
                      "negative: tampered receipt seal mismatch refused",
                      "negative: truncated scale receipt refused",
                      "negative: bad-tag scale receipt refused",
                      "negative: missing dependency artifact refused",
                      "closed loudly"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_scale_extends_existing_abstractions(self) -> None:
        """The scale layer builds on the wave scheduler and CAS hasher, not beside them."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("DeclSccWaveScheduler", "planWaves", "waveLevels",
                      "MstgCasHasher",
                      "See Note [Scale Hie Cache]"):
            self.assertIn(token, lib, "abstraction wiring missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-hie-scale", makefile)
        self.assertIn("DeclSccHieScaleCacheCheck.hs", makefile)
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
        """The scale Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Scale Hie Cache\]",
                                        bare)), 1,
                         "scale Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Scale Hie Cache]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class HieScaleLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-hie-scale"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: scale run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "scale check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 40, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (cone-exact invalidation, seal identity) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: scale run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "scale check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("regression: leaf non-ABI body edit keeps every outside-cone hash bit-identical",
                       "regression: leaf non-ABI body edit rebuilds fewer than 15 modules",
                       "regression: leaf API edit moves only the leaf seal",
                       "regression: 1-module edit incremental seal equals the clean-rebuild seal"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) corpus, index, latency, and receipt legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: scale run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "scale check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("positive: corpus holds exactly 1000 modules",
                       "positive: .hie index resolves every module go definition",
                       "positive: cold .pkg-cas map seals all 1000 modules",
                       "positive: receipt parses round-trip byte-identically",
                       "positive: singleton graph plans exactly one wave"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) staleness, cycle, tamper, and truncation legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: scale run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "scale check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative: stale .hie mtime mismatch refused",
                       "negative: corrupt .hie version magic refused",
                       "negative: cyclic 1000-node dependency graph injection refused",
                       "negative: tampered inflated invalidation count refused",
                       "negative: truncated scale receipt refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
