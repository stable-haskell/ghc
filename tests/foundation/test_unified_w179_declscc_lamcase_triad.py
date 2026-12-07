# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for LambdaCase (``\\case`` and ``\\cases``).

The toy ``ParallelUnitParser`` could not parse ``\\case`` and
``GhcParserExtractor`` refused ``\\cases``. Both front ends now build every
case-lambda through ``SurfaceSyntax.lowerLamCase``; ``Note [LambdaCase
Desugaring]`` records the shared lowering. Two latent defects ride along:
a zero-pattern binding ``f = \\case ...`` was refused by the lowerer
(an empty ``ELam []`` read as a nested lambda), and the fresh scrutinee
binder only avoided the first alternative's names.

Regression: ``f = \\case`` and ``g = \\cases`` evaluate and both front ends
extract the identical module.

Positive (+): later alternatives, semicolon-separated and wildcard
alternatives, and a free ``lamArg1`` in a later alternative that must not
be captured by the fresh binder.

Negative (-): mixed-arity ``\\cases``, ``\\cases`` without patterns and an
ill-typed alternative are refused.

The live witness is ``native-hs/declscc/DeclSccLamCaseCheck.hs``.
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
DIR = ROOT / "native-hs/declscc"
LOWER = DIR / "DeclSccToMstg.hs"
PARSER = DIR / "ParallelUnitParser.hs"
EXTRACTOR = DIR / "GhcParserExtractor.hs"
CHECK = DIR / "DeclSccLamCaseCheck.hs"
SURFACE = DIR / "SurfaceSyntax.hs"
MAKEFILE = ROOT / "Makefile"

NOTE = "LambdaCase Desugaring"

REGRESSION_MARKERS = (
    "regression: \\case evaluates",
    "regression: toy parser and GHC extractor agree on \\case",
    "regression: \\cases evaluates",
    "regression: toy parser and GHC extractor agree on \\cases",
)
POSITIVE_MARKERS = (
    "positive: \\case second alternative",
    "positive: \\cases second alternative",
    "positive: \\case with semicolon-separated alternatives",
    "positive: semicolon-separated alternatives agree across front ends",
    "positive: \\case with a wildcard alternative",
    "positive: free lamArg1 in a later alternative is not captured",
    "positive: capture-avoiding binder agrees across front ends",
)
NEGATIVE_MARKERS = (
    "negative: GHC extractor refuses mixed-arity \\cases",
    "negative: toy parser refuses mixed-arity \\cases",
    "negative: toy parser refuses \\cases with no patterns",
    "negative: ill-typed \\case alternative refused",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class LamCaseStatic(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        for path in (SURFACE, PARSER, EXTRACTOR, CHECK):
            self.assertTrue(path.is_file(), "missing " + str(path))

    def test_all_legs_named(self) -> None:
        check = CHECK.read_text(encoding="utf-8")
        for token in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            # The Haskell string literals spell a backslash as `\\`.
            self.assertIn(token.replace("\\", "\\\\"), check,
                          "leg missing: " + token)

    def test_both_front_ends_share_one_desugaring(self) -> None:
        self.assertIn("lowerLamCase ::", SURFACE.read_text(encoding="utf-8"))
        for path in (PARSER, EXTRACTOR):
            self.assertIn("lowerLamCase", path.read_text(encoding="utf-8"),
                          path.name)

    def test_note_defined_once_and_cross_referenced(self) -> None:
        text = SURFACE.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", text)
        self.assertEqual(
            len(re.findall(r"Note \[" + re.escape(NOTE) + r"\]", bare)), 1)
        for path in (PARSER, EXTRACTOR, CHECK):
            flat = re.sub(
                r"\s+", " ",
                re.sub(r"--", " ", path.read_text(encoding="utf-8")))
            self.assertIn("See Note [" + NOTE + "]", flat, path.name)

    def test_cases_no_longer_refused_by_extractor(self) -> None:
        text = EXTRACTOR.read_text(encoding="utf-8")
        self.assertNotIn("multi-scrutinee lambdas", text)
        self.assertIn("H.LamCases mg -> matchClauses mg >>= lowerLamCase", text)

    def test_zero_new_flags(self) -> None:
        for path in (SURFACE, PARSER, EXTRACTOR):
            flags = set(re.findall(
                r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), path.name)

    def test_declscc_lint_stays_clean(self) -> None:
        findings, note_stats = lint.lint_roots([DIR])
        bad = [
            item for item in findings
            if item["rule"] in (
                "partial", "note-dangling", "note-duplicate",
                "synthetic-kernel-emitter", "flags",
            )
        ]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))
        info = note_stats["per_title"].get(NOTE)
        self.assertIsNotNone(info, "LambdaCase Note missing from the audit")
        assert info is not None
        self.assertEqual(len(info["defs"]), 1, info)
        self.assertGreaterEqual(len(info.get("refs", [])), 1, info)


class LamCaseLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            raise unittest.SkipTest("no pinned GHC on PATH: live run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="declscc-w179-")
        tmp = Path(cls._tmp.name)
        exe = tmp / "lamcase-check"
        build = subprocess.run(
            [ghc, "--make", "-O1", "-Wall", "-Werror",
             "-Wcompat", "-Wincomplete-uni-patterns",
             "-Wincomplete-record-updates", "-Widentities",
             "-Wredundant-constraints", "-hide-all-packages",
             "-package", "base", "-package", "bytestring",
             "-package", "containers", "-package", "directory",
             "-package", "filepath", "-package", "process",
             "-package", "ghc", "-package", "ghc-boot",
             "-inative-hs/declscc", "-inative-hs/mstg", "-inative-hs/jstg",
             "-main-is", "Main", str(CHECK),
             "-outputdir", str(tmp / "obj"), "-o", str(exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        libdir = subprocess.run(
            [ghc, "--print-libdir"], stdout=subprocess.PIPE, text=True,
            check=True).stdout.strip()
        proc = subprocess.run(
            [str(exe), "--ghc-libdir", libdir], cwd=str(ROOT),
            stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert proc.returncode == 0, (
            "check failed:\n%s\n%s" % (proc.stdout[-2000:], proc.stderr[-4000:]))
        cls.output = proc.stdout + proc.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [
            p for name in ("SurfaceSyntax", "DeclSccLamCaseCheck")
            for suffix in (".o", ".hi")
            for p in [DIR / (name + suffix)] if p.is_file()
        ]
        self.assertEqual(leftovers, [])

    def test_live_tally_clean(self) -> None:
        match = re.search(r"passed (\d+)/(\d+) checks", self.output)
        self.assertIsNotNone(match)
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertGreaterEqual(int(match.group(1)), 11)

    def test_live_markers(self) -> None:
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok - " + marker, self.output, marker)


if __name__ == "__main__":
    unittest.main()
