# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for bit-for-bit reproducible parallel parses (w182).

``ParallelUnitParser.parseUnitParallel`` spawned one thread per file but
had no worker-count schedule: ``-j1`` vs ``-j4`` vs ``-j8`` could not be
exercised at the parse stage, results crossed threads as lazy thunks,
and no canonical merge/sort order existed, so a worker-completion-order
merge would drift byte identity under scheduling.

The fix threads an explicit worker count through
``parseUnitParallelN`` (``<= 1`` is the sequential reference, ``N > 1``
shards round-robin over canonical task position and merges back in
input order, forcing each parse to WHNF on its worker), and adds
``sortModulesCanonical`` / ``renderUnitCanonical`` as the only
digest-visible order. ``parseUnitParallel`` keeps its behavior through
the new schedule.

Regression: ``-j1`` vs ``-j4`` vs ``-j8`` seal byte-identical canonical
bytes on wide, diamond, and chain corpora; a reversed arrival-order
merge drifts naive bytes (the schedule-order hazard is real) while the
canonical merge ignores arrival order and shuffled input-file order;
repeated ``-j8`` runs seal identical bytes.

Positive (+): diamond, wide (24 modules), and chain corpora parse on
every worker count; ``-j1`` sequential equals ``-j8`` element-wise
(including the legacy entry point); the empty unit, non-positive job
counts (clamped to sequential), and real-corpus resolution are covered.

Negative (-): duplicate modules, conflicting constructors, empty
sources, and type contexts are refused fail-closed with byte-identical
errors on every worker count; canonical bytes never leak file paths
(inputs live under a temp-looking directory, outputs contain none).

The Haskell check under test is
``native-hs/declscc/DeclSccReproParallelCheck.hs``: it is named here so
the gating test observes a whole-token mention. It builds and runs live
via direct ``ghc --make -Wall -Werror`` (no new Makefile recipe, no new
product flags), with object files in a temporary directory so the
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
LIB = ROOT / "native-hs/declscc/ParallelUnitParser.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccReproParallelCheck.hs"
MAKEFILE = ROOT / "Makefile"

NOTE = "Deterministic -jN Parallel Parses"

REGRESSION_MARKERS = (
    "regression: -j1 vs -j4 vs -j8 seal byte-identical canonical bytes",
    "regression: repeated -j8 seals identical bytes",
    "regression: reversed arrival merge drifts naive bytes",
    "regression: canonical merge ignores arrival order",
    "regression: shuffled inputs keep canonical bytes",
)
POSITIVE_MARKERS = (
    "positive: diamond corpus parses on every worker count",
    "positive: wide corpus parses on every worker count",
    "positive: chain corpus parses on every worker count",
    "positive: -j1 sequential equals -j8 element-wise",
    "positive: empty unit parses to nothing on every worker count",
    "positive: non-positive jobs clamp to the sequential reference",
    "positive: real corpora resolve",
)
NEGATIVE_MARKERS = (
    "negative: duplicate modules refused identically on every worker count",
    "negative: conflicting constructors refused identically on every worker count",
    "negative: empty source fails closed on every worker count",
    "negative: type contexts refused identically on every worker count",
    "negative: canonical bytes never leak file paths",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

NEW_HS_FILES = [LIB, CHECK]


class ReproParallelFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The hardened library and the live check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The canonical -jN schedule and merge order are in place."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("parseUnitParallelN", "sortModulesCanonical",
                      "renderUnitCanonical",
                      "Note [" + NOTE + "]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in REGRESSION_MARKERS:
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs are in place."""
        check = CHECK.read_text(encoding="utf-8")
        for token in POSITIVE_MARKERS:
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs are in place."""
        check = CHECK.read_text(encoding="utf-8")
        for token in NEGATIVE_MARKERS:
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: no new CLI option literals."""
        for path in NEW_HS_FILES:
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name
                             + ": " + repr(flags))

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings across declscc."""
        findings, _ = lint.lint_roots([ROOT / "native-hs" / "declscc"])
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The parse Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[" + re.escape(NOTE) + r"\]",
                                        bare)), 1,
                         "parse Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [" + NOTE + "]", flat,
                      "missing See-reference in " + CHECK.name)


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class ReproParallelLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _pinned_ghc() is None:
            raise unittest.SkipTest("no pinned GHC on PATH: repro run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="repro-parallel-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "repro-parallel-check"
        build = subprocess.run(
            [_pinned_ghc(), "--make", "-O1", "-Wall", "-Werror",
             "-Wcompat", "-Wincomplete-uni-patterns",
             "-Wincomplete-record-updates", "-Widentities",
             "-Wredundant-constraints", "-Wmissing-export-lists",
             "-threaded", "-rtsopts", "-hide-all-packages",
             "-package", "base", "-package", "containers",
             "-inative-hs/declscc",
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
            p for name in ("ParallelUnitParser", "DeclSccReproParallelCheck")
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
            self.assertGreaterEqual(int(match.group(1)), 22,
                                    "leg count regressed under " + rts)

    def test_live_regression_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in REGRESSION_MARKERS:
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
