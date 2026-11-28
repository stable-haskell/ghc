# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for reproducible ``-jN`` DeclSCC builds (Slot 10).

The shipped ``--jobs N`` worker count was silently dropped:
``DeclSccToMstg.compileDeclUnit`` ignored its jobs parameter, so the
real ``.hs -> MSTG -> .pkg-cas`` pipeline had no parallel schedule at
all and reproducibility under thread scheduling was unproven there.
(Witness: a throwaway pre-fix probe showed ``-j1`` vs ``-j8``
agreeing trivially with no parallel lanes, while a completion-order
merge of per-SCC frames drifted across repeated threaded runs and the
canonical merge stayed fixed.)

The fix threads ``--jobs`` through a deterministic parallel
cut-point wave checker (``native-hs/declscc/DeclSccReproWaves.hs``):
waves run in order with a barrier between them, the SCCs inside one
wave check on a round-robin ``forkIO`` pool, tasks merge back in
canonical task order, and worker evidence stays reporting-only, never
feeding a digest. ``-j1`` keeps the exact sequential reference, so
every worker count seals bit-for-bit identical schemes,
``H_sem``/``H_mstg`` digests, lowered modules, and canonical
``.pkg-cas`` manifests regardless of thread scheduling order.

Regression: a reversed task-order merge drifts the digest (the
schedule-order hazard is real and now guarded); the canonical merge
stays fixed across schedule permutations and repeated threaded runs;
``-j8`` provably engages parallel lanes (the dropped-flag defect);
``-j1`` vs ``-jN`` seal identical schemes on diamond, wide-wave, and
chain corpora; shuffled input-file order keeps canonical digests.

Positive (+): diamond (one cross-file mutual-recursion SCC), wide
(48 independent declarations, cut depth 1, distinct ``H_mstg``),
deep unsigned chain (12 waves, barrier correctness), and
single-file versus two-file ``H_sem`` invariance all seal identical
work, scheme, and manifest digests on ``-j1``/``-j2``/``-j4``/``-j8``
plus repeated ``-j8`` runs; boundary coverage: the empty unit solves
nothing on zero lanes and ``-j1``-parallel equals sequential.

Negative (-): a body perturbation moves exactly one SCC and
classifies ``EditBodyOnly``; a signature perturbation moves exactly
one ``H_sem`` and classifies ``EditInterface``; ill-typed bodies,
unknown identifiers, duplicate occurrences, and empty sources are
refused loudly; a tampered manifest key fails closed while the intact
manifest seals (adversarial refusal, no silent miscompilation).

The Haskell check under test is
``native-hs/declscc/DeclSccReproJnCheck.hs``: it is named here so the
gating test observes a whole-token mention. It builds and runs live
via direct ``ghc --make -Wall -Werror`` (no new Makefile recipe, no
new product flags), with object files in a temporary directory so the
repository tree keeps zero build artefacts.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
LIB = ROOT / "native-hs/declscc/DeclSccReproWaves.hs"
EDITED = ROOT / "native-hs/declscc/DeclSccToMstg.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccReproJnCheck.hs"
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
# classes beyond the repo's accepted declscc style, and the edited
# library keeps its existing standing.
NEW_HS_FILES = [LIB, CHECK]


class ReproJnFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The library, the edited pipeline, and the check exist."""
        for path in NEW_HS_FILES + [EDITED]:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The regression reproducer is in place: drift oracle, lanes, jobs."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("checkCutWavesPar", "checkCutWavesSeq",
                      "Note [Reproducible -jN Waves]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        edited = EDITED.read_text(encoding="utf-8")
        for token in ("compileModulesIO", "checkCutWavesPar",
                      "max 1 jobs"):
            self.assertIn(token, edited, "jobs threading missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in ("regression: reversed merge order drifts the digest",
                      "regression: -j8 engages parallel lanes",
                      "regression: -j1 vs -j8 seal identical schemes",
                      "regression: shuffled inputs keep work digest",
                      "regression: canonical digest ignores schedule permutation"):
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs: diamond, wide, chain."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("positive: diamond is one cross-file SCC",
                      "positive: wide shards into 48 SCCs",
                      "positive: chain cut depth is 12",
                      "positive: file-split keeps H_sem",
                      "positive: repeated -j8 seals identical work",
                      "positive: empty parallel uses no lanes",
                      "positive: -j1 vs -j8 manifest digest"):
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs: perturbations, classification, tamper."""
        check = CHECK.read_text(encoding="utf-8")
        for token in ("negative: body edit moves exactly one SCC",
                      "negative: signature edit moves exactly one H_sem",
                      "negative: body edit classifies EditBodyOnly",
                      "negative: signature edit classifies EditInterface",
                      "negative: ill-typed body refused",
                      "negative: unknown identifier refused",
                      "negative: duplicate occurrence refused",
                      "negative: empty source refused",
                      "negative: tampered manifest key refused"):
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: no new CLI option literals."""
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
        """The repro Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[Reproducible -jN Waves\]",
                                        bare)), 1,
                         "repro Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [Reproducible -jN Waves]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class ReproJnLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _pinned_ghc() is None:
            raise unittest.SkipTest("no pinned GHC on PATH: repro run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="repro-jn-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "repro-jn-check"
        build = subprocess.run(
            [_pinned_ghc(), "--make", "-O1", "-Wall", "-Werror",
             "-Wcompat", "-Wincomplete-uni-patterns",
             "-Wincomplete-record-updates", "-Widentities",
             "-Wredundant-constraints", "-Wmissing-export-lists",
             "-threaded", "-rtsopts", "-hide-all-packages",
             "-package", "base", "-package", "bytestring",
             "-package", "containers",
             "-inative-hs/declscc", "-inative-hs/mstg", "-inative-hs/jstg",
             "-main-is", "Main", str(CHECK),
             "-outputdir", str(cls._obj), "-o", str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._exe.is_file()
        cls.outputs = {}
        for rts in ("-N8", "-N1"):
            proc = subprocess.run(
                [str(cls._exe), "+RTS", rts, "-RTS"],
                cwd=str(ROOT), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=590)
            assert proc.returncode == 0, (
                "check failed under %s:\n%s\n%s"
                % (rts, proc.stdout[-2000:], proc.stderr[-4000:]))
            cls.outputs[rts] = proc.stdout + proc.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [
            p for name in ("DeclSccReproWaves", "DeclSccReproJnCheck")
            for suffix in (".o", ".hi")
            for p in [ROOT / "native-hs" / "declscc" / (name + suffix)]
            if p.is_file()
        ]
        self.assertEqual(leftovers, [])

    def test_live_tally_clean_on_both_schedules(self) -> None:
        for rts, output in self.outputs.items():
            match = re.search(r"passed (\d+)/(\d+) checks", output)
            self.assertIsNotNone(match, "missing tally in output " + rts)
            assert match is not None
            self.assertEqual(match.group(1), match.group(2),
                             "tally not clean under " + rts)
            self.assertGreaterEqual(int(match.group(1)), 70,
                                    "leg count regressed under " + rts)

    def test_live_regression_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("regression: reversed merge order drifts the digest",
                       "regression: -j8 engages parallel lanes",
                       "regression: -j1 vs -j8 seal identical schemes",
                       "regression: shuffled inputs keep work digest",
                       "regression: canonical digest ignores schedule permutation"):
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("positive: diamond is one cross-file SCC",
                       "positive: wide shards into 48 SCCs",
                       "positive: chain cut depth is 12",
                       "positive: file-split keeps H_sem",
                       "positive: repeated -j8 seals identical work"):
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in ("negative: body edit moves exactly one SCC",
                       "negative: signature edit moves exactly one H_sem",
                       "negative: tampered manifest key refused",
                       "negative: duplicate occurrence refused"):
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
