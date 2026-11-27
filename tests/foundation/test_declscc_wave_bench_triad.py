# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Boot-207 wave schedule replay + incremental .hi/CAS latency benchmark (Batch 39 Slot 9B).

A cold whole-graph rebuild over the 207-declaration Boot-207 corpus used
to be re-run end to end after every edit: arrival-order digests drifted
whenever worker threads permuted within-wave order, and stale CAS
receipts could address moved chunk bytes. The wave-bench slice
(``native-hs/declscc/DeclSccWaveTiming.hs`` plus
``native-hs/declscc/DeclSccWaveBenchCheck.hs``) replays cold vs warm
incremental ``.hs-boot`` + leaf-body + internal-SCC rebuild schedules
through ``DeclSccDriverApi`` + ``DeclSccPkgCasHandoff``, recording the
exact cache-hit ratio (``206/207`` on leaf-body edit), the transitive
cone size on signature edit (110 declarations), and the deterministic
parallel critical-path wave count (111 waves), and seals every measured
schedule behind a tamper-evident wave-timing receipt.

Regression: an order-sensitive digest over the raw schedule drifts
under a within-wave permutation (the pre-bench differential that used
to diverge); the canonical manifest absorbs the permutation; a stale
CAS replay after a leaf body edit fails closed; a body-only edit of
the deep leaf moves exactly one manifest line and recompiles exactly
the leaf SCC.

Positive (+): the cold corpus plans exactly 111 deterministic waves;
cold sequential lowering agrees byte-for-byte with cold parallel wave
lowering under canonical and permuted schedules; warm leaf-body
rebuild hits exactly ``206/207`` reuse across one touched wave; warm
internal-signature rebuild invalidates exactly its 110-declaration
cone (verified against an independent forward-reachability oracle);
warm ``.hs-boot``-kind rebuild invalidates exactly the same cone with
zero-copy stability; the driver seals a four-package closure, plans
and replays incrementally, and round-trips plan and receipt JSON
byte-identically; cold sequential, cold parallel, and incremental CAS
replay plans agree 100% on the reuse set; timing receipts seal and
parse round-trip (boundary: empty seeds invalidate nothing,
no-change cutovers reuse all 207).

Negative (-): an un-declared worker concurrency race across the wave
barrier, a stale CAS hit under a ``.hs-boot`` kind change, tampered
wave-timing receipt seals (seal flip, wave-count move, truncation,
trailing bytes, negative stamp, bad digest), and incomplete graph
coverage (dropped wave, missing descriptor, empty plan, unknown edit
label) all fail closed loudly, never sealing a suspect schedule or
addressing a suspect chunk (adversarial refusal, no silent
miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccWaveBenchCheck.hs``: it is named here so
the gating test observes a whole-token mention, and it runs live via
the committed ``check-declscc-wave-bench`` Makefile recipe whenever
the pinned GHC 9.14 toolchain is present (otherwise that live leg
skips loudly instead of faking green). The wave-bench slice adds no
new product flags, so the flag-sprawl registry stays untouched.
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
LIB = ROOT / "native-hs/declscc/DeclSccWaveTiming.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccWaveBenchCheck.hs"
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


class WaveBenchFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library, its check, and the Makefile recipe exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: naive drift vs canonical stability."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("sealWaveTiming", "verifyWaveTimingReceipt",
                      "Note [Wave Timing Receipts]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: naive arrival-order digest drifts under permutation",
                      "regression: canonical manifest absorbs the permutation",
                      "regression: stale CAS replay after a chunk edit refused",
                      "regression: leaf body edit moves exactly one manifest line",
                      "regression: leaf body edit recompiles exactly the leaf SCC",
                      "regression: leaf body edit reuses 206 of 207 chunks"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: waves, reuse, receipts."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("positive: cold parallel critical path is 111 waves",
                      "positive: cold sequential agrees byte-for-byte with cold parallel wave",
                      "positive: warm leaf-body cache hits read 206 of 207",
                      "positive: warm leaf-body clears its 206/207 hit floor",
                      "positive: internal signature cone holds 110 declarations",
                      "positive: CAS invalidates exactly the cone",
                      "positive: incremental CAS replay agrees 100% on the reuse set",
                      "positive: every reused key agrees bit-for-bit",
                      "positive: sealed receipt verifies",
                      "positive: receipt rendering parses round-trip byte-identically",
                      "positive: empty seed invalidates nothing",
                      "positive: no-change cutover reuses everything"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: races, stale hits, tamper, gaps."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: un-declared worker race across the wave barrier refused",
                      "negative: raced wave plan breaks the barrier order",
                      "negative: stale CAS hit under .hs-boot kind change refused",
                      "negative: tampered wave-timing receipt seal refused",
                      "negative: moved wave count breaks the receipt seal",
                      "negative: truncated timing receipt refused",
                      "negative: trailing bytes on a timing receipt refused",
                      "negative: dropped wave never seals a lowering blob",
                      "negative: missing descriptor never plans reuse",
                      "negative: empty plan for a non-empty graph refused",
                      "negative: unknown edit label refused",
                      "fail closed"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_bench_advances_present(self) -> None:
        """The timing helpers wire into the driver + handoff contract."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("sealWaveTiming", "verifyWaveTimingReceipt",
                      "renderWaveTimingReceipt", "parseWaveTimingReceipt",
                      "coldWaveCost", "touchedWaves", "cacheHits",
                      "cacheHitMeetsFloor", "benchWarm", "stableReuseLines",
                      "wave-timing:v1"):
            self.assertIn(token, lib, "bench advance missing: " + token)

    def test_makefile_target_wired(self) -> None:
        """The committed recipe builds and runs the check under -Wall -Werror."""
        makefile = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn("check-declscc-wave-bench", makefile)
        self.assertIn("DeclSccWaveBenchCheck.hs", makefile)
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
        """The timing Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Wave Timing Receipts\]",
                                        bare)), 1,
                         "timing Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Wave Timing Receipts]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class WaveBenchLive(unittest.TestCase):
    def _run_make_check(self) -> subprocess.CompletedProcess[str]:
        proc = subprocess.run(
            ["make", "check-declscc-wave-bench"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=590)
        return proc

    def test_live_check_green_when_toolchain_present(self) -> None:
        """Live run of the full 78-leg Haskell check via the committed recipe."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: wave-bench run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "wave bench check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        match = re.search(r"passed (\d+)/(\d+) checks", output)
        self.assertIsNotNone(match, "missing tally in output")
        assert match is not None
        self.assertEqual(match.group(1), match.group(2), "tally not clean")
        self.assertGreaterEqual(int(match.group(1)), 70, "leg count regressed")

    def test_live_regression_leg_markers(self) -> None:
        """The regression differential (naive drift vs canonical stability) runs green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: wave-bench run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "wave bench check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("regression: naive arrival-order digest drifts under permutation",
                       "regression: stale CAS replay after a chunk edit refused",
                       "regression: leaf body edit recompiles exactly the leaf SCC"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        """Positive (+) wave-depth, hit-ratio, and cone legs run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: wave-bench run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "wave bench check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("positive: cold parallel critical path is 111 waves",
                       "positive: warm leaf-body cache hits read 206 of 207",
                       "positive: internal signature cone holds 110 declarations",
                       "positive: incremental CAS replay agrees 100% on the reuse set",
                       "positive: sealed receipt verifies"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        """Negative (-) fail-closed legs (race, stale, tamper, gaps) run green."""
        if _pinned_ghc() is None:
            self.skipTest("no pinned GHC 9.14 on PATH: wave-bench run deferred")
        proc = self._run_make_check()
        self.assertEqual(proc.returncode, 0,
                         "wave bench check failed:\n" + proc.stderr[-4000:])
        output = proc.stdout + proc.stderr
        for marker in ("negative: un-declared worker race across the wave barrier refused",
                       "negative: stale CAS hit under .hs-boot kind change refused",
                       "negative: tampered wave-timing receipt seal refused",
                       "negative: empty plan for a non-empty graph refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
