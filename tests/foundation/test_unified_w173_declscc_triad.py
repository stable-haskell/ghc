# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for as-pattern (``x@p``) lowering in DeclSCC.

``ParallelUnitParser`` had no ``@`` pattern form and
``GhcParserExtractor`` refused ``AsPat``, so a clause could not name a
value it also destructures. The repair threads ``PAs`` / ``RPAs``
through the parser, extractor, resolver, typechecker, de Bruijn
encoder and lowerer; ``Note [As-Pattern Desugaring]`` in
``native-hs/declscc/DeclSccToMstg.hs`` records the lowering. An
as-pattern is a non-trivial field, so its case takes
``lowerNestedCase``; cases without one keep their ``H_mstg`` bytes.

Regression: ``f@(ConsF (Node n _) _) = n + size f`` parses and
evaluates (it was a parse error).

Positive (+): as-pattern over a constructor, a literal, a wildcard, a
nested field and a case alternative; a failed inner match falls to the
later clause.

Negative (-): an unknown constructor, an ill-typed use of the binder
and a qualified binder are refused at compile time; an inexhaustive
as-pattern match is refused at runtime and invents no integer.

The live witness is ``native-hs/declscc/DeclSccAsPatternCheck.hs``; it
builds under the strict warning set into a temporary object directory.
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
CHECK = DIR / "DeclSccAsPatternCheck.hs"
MAKEFILE = ROOT / "Makefile"

NOTE = "As-Pattern Desugaring"

REGRESSION_MARKERS = (
    "regression: as-pattern names a nested constructor field",
)
POSITIVE_MARKERS = (
    "positive: as-pattern on a variable-field constructor",
    "positive: as-pattern failure falls to the later clause",
    "positive: as-pattern over a literal",
    "positive: as-pattern inside a nested field",
    "positive: as-pattern in a case alternative",
    "positive: as-pattern over a wildcard binds the scrutinee",
)
NEGATIVE_MARKERS = (
    "negative: as-pattern over an unknown constructor refused",
    "negative: ill-typed as-binder use refused",
    "negative: qualified as-binder refused",
    "negative: inexhaustive as-pattern is refused at runtime",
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


class AsPatternStatic(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        for path in (LOWER, PARSER, EXTRACTOR, CHECK):
            self.assertTrue(path.is_file(), "missing " + str(path))

    def test_all_legs_named(self) -> None:
        check = CHECK.read_text(encoding="utf-8")
        for token in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(token, check, "leg missing: " + token)

    def test_pipeline_threads_the_constructor(self) -> None:
        """Every stage that matches on patterns handles the as-pattern."""
        for name, token in (
            ("SurfaceSyntax.hs", "PAs Name Pat"),
            ("UnitSymbolResolver.hs", "RPAs Name RPat"),
            ("UnitSymbolResolver.hs", "PAs v inner"),
            ("HindleyMilnerTc.hs", "RPAs v inner"),
            ("WorkStealingDriver.hs", "RPAs v inner"),
            ("ParallelUnitParser.hs", "PAs v <$> parseAtomPat"),
            ("GhcParserExtractor.hs", "H.AsPat _ n p'"),
            ("DeclSccToMstg.hs", "RPAs n inner"),
        ):
            text = (DIR / name).read_text(encoding="utf-8")
            self.assertIn(token, text, name + " lacks " + token)
        lower = LOWER.read_text(encoding="utf-8")
        self.assertIn("internal: as-pattern reached flat lowering", lower)
        self.assertIn("patternNeedsDesugar", lower)

    def test_note_defined_once_and_cross_referenced(self) -> None:
        lower = LOWER.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lower)
        self.assertEqual(
            len(re.findall(r"Note \[" + re.escape(NOTE) + r"\]", bare)), 1)
        for path in (LOWER, PARSER, CHECK):
            flat = re.sub(
                r"\s+", " ",
                re.sub(r"--", " ", path.read_text(encoding="utf-8")))
            self.assertIn("See Note [" + NOTE + "]", flat, path.name)

    def test_zero_new_flags(self) -> None:
        for path in (LOWER, PARSER, EXTRACTOR, CHECK):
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
        self.assertIsNotNone(info, "as-pattern Note missing from the audit")
        assert info is not None
        self.assertEqual(len(info["defs"]), 1, info)
        self.assertGreaterEqual(len(info.get("refs", [])), 1, info)


class AsPatternLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            raise unittest.SkipTest("no pinned GHC on PATH: live run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="declscc-w173-")
        tmp = Path(cls._tmp.name)
        exe = tmp / "as-pattern-check"
        build = subprocess.run(
            [ghc, "--make", "-O1", "-Wall", "-Werror",
             "-Wcompat", "-Wincomplete-uni-patterns",
             "-Wincomplete-record-updates", "-Widentities",
             "-Wredundant-constraints", "-hide-all-packages",
             "-package", "base", "-package", "bytestring",
             "-package", "containers",
             "-inative-hs/declscc", "-inative-hs/mstg", "-inative-hs/jstg",
             "-main-is", "Main", str(CHECK),
             "-outputdir", str(tmp / "obj"), "-o", str(exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        proc = subprocess.run(
            [str(exe)], cwd=str(ROOT), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=590)
        assert proc.returncode == 0, (
            "check failed:\n%s\n%s" % (proc.stdout[-2000:], proc.stderr[-4000:]))
        cls.output = proc.stdout + proc.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [
            p for name in ("DeclSccToMstg", "DeclSccAsPatternCheck")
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
