# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for nested constructor-pattern lowering.

``DeclSccToMstg`` claimed nested constructor patterns and then either
refused them or, for a literal or boolean field, bound a dummy and
never tested it. ``pick (Wrap 1) = 10; pick (Wrap n) = n`` therefore
returned 10 for ``Wrap 4``. A nullary constructor in an argument
pattern (``NilF`` inside ``ConsF r NilF``) was a parse error, so the
nested shape could not reach the lowerer.

The repair is ``Note [Nested Constructor Pattern Desugaring]`` in
``native-hs/declscc/DeclSccToMstg.hs``. Flat cases stay on
``lowerFlatCase``. A case that nests a constructor or tests a literal
or boolean field forces the scrutinee once and compiles alternatives
from the right, sharing one failure thunk. The parser accepts an
unqualified constructor name as a nullary atomic pattern and still
refuses a qualified name.

Regression: the literal-field program returns 4, and a nested
constructor miss takes the later clause.

Positive (+): a nested hit sums the inner node; an explicit ``case``,
a boolean field, a deep spine, and a wildcard under a constructor
evaluate; a flat constructor pattern still evaluates; ``-j1`` and
``-j4`` seal the same work digest and the same integer.

Negative (-): an unknown nested constructor, an arity mismatch, a
nested lambda, an ill-typed scrutinee, and a qualified constructor
name are refused at compile time. An inexhaustive nested match
compiles and evaluation refuses it; the evaluator invents no integer.

The live witness is ``native-hs/declscc/DeclSccReproJnCheck.hs``.
It builds with ``ghc --make`` under the strict warning set into a
temporary object directory, so the source tree gains no artefacts.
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
LOWER = ROOT / "native-hs/declscc/DeclSccToMstg.hs"
PARSER = ROOT / "native-hs/declscc/ParallelUnitParser.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccReproJnCheck.hs"
MAKEFILE = ROOT / "Makefile"

NOTE = "Nested Constructor Pattern Desugaring"

REGRESSION_MARKERS = (
    "regression: literal field falls through to the later clause",
    "regression: nested constructor miss takes the later clause",
)

POSITIVE_MARKERS = (
    "positive: nested constructor match sums the inner node",
    "positive: explicit case nested match sums both nodes",
    "positive: boolean field selects its own clause",
    "positive: deep nested spine sums every node",
    "positive: wildcard under a nested constructor keeps the outer field",
    "positive: flat constructor pattern still evaluates",
    "positive: nested -j1 and -j4 seal the same work digest",
    "positive: nested -j1 and -j4 evaluate equal",
)

NEGATIVE_MARKERS = (
    "negative: unknown nested constructor refused",
    "negative: nested constructor arity mismatch refused",
    "negative: nested lambda refused",
    "negative: ill-typed nested scrutinee refused",
    "negative: qualified nested constructor refused",
    "negative: inexhaustive nested match is refused at runtime",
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


class NestedPatternStatic(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The lowerer, the parser, and the live check exist."""
        for path in (LOWER, PARSER, CHECK):
            self.assertTrue(path.is_file(), "missing " + str(path))

    def test_regression_legs_present(self) -> None:
        """The two miscompile reproducers are named in the check."""
        check = CHECK.read_text(encoding="utf-8")
        for token in REGRESSION_MARKERS:
            self.assertIn(token, check, "regression leg missing: " + token)
        lower = LOWER.read_text(encoding="utf-8")
        self.assertIn("lowerNestedCase", lower)
        self.assertIn("lowerFlatCase", lower)
        self.assertIn("patternNeedsDesugar", lower)

    def test_positive_legs_present(self) -> None:
        """Positive (+) match, flat-path, and -jN legs are named."""
        check = CHECK.read_text(encoding="utf-8")
        for token in POSITIVE_MARKERS:
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) compile and runtime refusals are named."""
        check = CHECK.read_text(encoding="utf-8")
        for token in NEGATIVE_MARKERS:
            self.assertIn(token, check, "negative (-) leg missing: " + token)
        lower = LOWER.read_text(encoding="utf-8")
        self.assertIn(
            "internal: nested constructor pattern reached flat lowering",
            lower,
        )

    def test_note_defined_once_and_cross_referenced(self) -> None:
        """The desugaring Note has one definition and real See-references."""
        lower = LOWER.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lower)
        self.assertEqual(
            len(re.findall(r"Note \[" + re.escape(NOTE) + r"\]", bare)),
            1,
            "desugaring Note must be defined exactly once",
        )
        for path in (LOWER, PARSER, CHECK):
            text = re.sub(r"--", " ", path.read_text(encoding="utf-8"))
            flat = re.sub(r"\s+", " ", text)
            self.assertIn(
                "See Note [" + NOTE + "]",
                flat,
                "missing See-reference in " + path.name,
            )

    def test_nullary_constructor_atom_and_qualified_refusal(self) -> None:
        """Argument patterns accept a bare nullary constructor only."""
        parser = PARSER.read_text(encoding="utf-8")
        self.assertIn('return (PCon (snd (splitQual v)) [])', parser)
        check = CHECK.read_text(encoding="utf-8")
        self.assertIn("val (ConsF n M.NilF) = n", check)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags."""
        for path in (LOWER, PARSER, CHECK):
            flags = set(re.findall(
                r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                path.read_text(encoding="utf-8"),
            ))
            self.assertEqual(
                flags, set(),
                "new flag literal in " + path.name + ": " + repr(flags),
            )

    def test_declscc_lint_stays_clean(self) -> None:
        """Whole-directory lint: partials and Note linkage stay clean.

        A file-local lint reports cross-file ``See Note`` references as
        dangling, so the root is the directory that owns the definitions.
        """
        findings, note_stats = lint.lint_roots([ROOT / "native-hs/declscc"])
        bad = [
            item for item in findings
            if item["rule"] in (
                "partial", "note-dangling", "note-duplicate",
                "synthetic-kernel-emitter", "flags",
            )
        ]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))
        info = note_stats["per_title"].get(NOTE)
        self.assertIsNotNone(info, "desugaring Note missing from the audit")
        assert info is not None
        self.assertEqual(len(info["defs"]), 1, info)
        self.assertGreaterEqual(len(info.get("refs", [])), 1, info)


class NestedPatternLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            raise unittest.SkipTest("no pinned GHC on PATH: nested run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="declscc-w168-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "repro-jn-check"
        build = subprocess.run(
            [ghc, "--make", "-O1", "-Wall", "-Werror",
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
        for rts in ("-N1", "-N8"):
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
            p for name in (
                "DeclSccToMstg", "DeclSccReproJnCheck", "ParallelUnitParser",
            )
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
            self.assertEqual(
                match.group(1), match.group(2),
                "tally not clean under " + rts,
            )
            self.assertGreaterEqual(
                int(match.group(1)), 91,
                "leg count regressed under " + rts,
            )

    def test_live_regression_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in REGRESSION_MARKERS:
            self.assertIn(marker, output, "regression marker missing: " + marker)
            self.assertIn("ok - " + marker, output)

    def test_live_positive_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in POSITIVE_MARKERS:
            self.assertIn("ok - " + marker, output,
                          "positive (+) marker missing: " + marker)

    def test_live_negative_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in NEGATIVE_MARKERS:
            self.assertIn("ok - " + marker, output,
                          "negative (-) marker missing: " + marker)


if __name__ == "__main__":
    unittest.main()
