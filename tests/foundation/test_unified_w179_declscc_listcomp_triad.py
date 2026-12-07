# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for list comprehensions and arithmetic sequences.

``[e | q1, q2]``, ``[a .. b]`` and ``[a, b .. c]`` were refused by
``GhcParserExtractor`` and unparsable in ``ParallelUnitParser``.
``SurfaceSyntax`` now lowers them (``lowerListComp``, ``lowerEnumFromTo``,
``lowerEnumFromThenTo``) into a local recursive helper over the existing
``ELet`` / ``ECase`` / ``EIf`` constructs, so resolver and typechecker see
no new construct; ``Note [List Comprehension and Arithmetic Sequence
Desugaring]`` records the translation.

Regression: comprehensions and sequences evaluate; a list literal of
three elements is right-nested (the toy parser built left-nested
conses); and both front ends extract the identical module, including a
``let`` qualifier (the extractor built ``ELam [] rhs`` for an argument-
less local binding).

Positive (+): guards, nested generators, binders flowing to later
generators, refutable and view-pattern generators, ``let`` qualifiers,
ascending, descending, stepped, empty and singleton sequences, and user
names that collide with the helper stems.

Negative (-): open-ended sequences, parallel comprehensions, non-Bool
guards, non-list sources, non-Int bounds, ill-typed generator patterns,
an escaping generator binder and a wrong result type are refused.

The DeclSCC lowerer has no list representation yet, so evaluation uses an
independent reference evaluator over the desugared surface program, with
the resolver and typechecker as the gate. The live witness is
``native-hs/declscc/DeclSccListCompCheck.hs``.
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
CHECK = DIR / "DeclSccListCompCheck.hs"
SURFACE = DIR / "SurfaceSyntax.hs"
MAKEFILE = ROOT / "Makefile"

NOTE = "List Comprehension and Arithmetic Sequence Desugaring"

REGRESSION_MARKERS = (
    "regression: list comprehension evaluates",
    "regression: arithmetic sequence evaluates",
    "regression: list literal of three elements is right-nested",
    "regression: comprehension resolves and typechecks",
    "regression: toy parser and GHC extractor agree on comprehensions",
    "regression: toy parser and GHC extractor agree on sequences",
    "regression: multi-element list literals agree across front ends",
)
POSITIVE_MARKERS = (
    "positive: guard filters",
    "positive: nested generators",
    "positive: later generator sees earlier binder",
    "positive: refutable generator pattern skips",
    "positive: let qualifier",
    "positive: guard before generator",
    "positive: no qualifiers after a failing guard",
    "positive: descending sequence",
    "positive: ascending stepped sequence",
    "positive: stepped sequence stops at the bound",
    "positive: empty sequence",
    "positive: singleton sequence",
    "positive: sequence bounds are expressions",
    "positive: view pattern generator",
    "positive: user names shadowing helper stems",
    "positive: all qualifier kinds typecheck",
    "positive: guards, lets and patterns agree across front ends",
    "positive: stepped sequence agrees across front ends",
)
NEGATIVE_MARKERS = (
    "negative: toy parser refuses open-ended sequence",
    "negative: GHC extractor refuses open-ended sequence",
    "negative: GHC extractor refuses open-ended stepped sequence",
    "negative: toy parser refuses open-ended stepped sequence",
    "negative: parallel comprehension refused",
    "negative: non-Bool guard refused",
    "negative: non-list generator source refused",
    "negative: non-Int sequence bound refused",
    "negative: ill-typed generator pattern refused",
    "negative: generator binder does not escape its comprehension",
    "negative: result type mismatch refused",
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


class ListCompStatic(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        for path in (SURFACE, PARSER, EXTRACTOR, CHECK):
            self.assertTrue(path.is_file(), "missing " + str(path))

    def test_all_legs_named(self) -> None:
        check = CHECK.read_text(encoding="utf-8")
        for token in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(token, check, "leg missing: " + token)

    def test_both_front_ends_share_one_desugaring(self) -> None:
        self.assertIn("lowerViewCase ::", SURFACE.read_text(encoding="utf-8"))
        for path in (PARSER, EXTRACTOR):
            self.assertIn("PView", path.read_text(encoding="utf-8"), path.name)
        self.assertIn("lowerViewCase", EXTRACTOR.read_text(encoding="utf-8"))
        self.assertIn("lowerViewCase", PARSER.read_text(encoding="utf-8"))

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
        self.assertIsNotNone(info, "list-comprehension Note missing from the audit")
        assert info is not None
        self.assertEqual(len(info["defs"]), 1, info)
        self.assertGreaterEqual(len(info.get("refs", [])), 1, info)


class ListCompLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            raise unittest.SkipTest("no pinned GHC on PATH: live run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="declscc-w179-lc-")
        tmp = Path(cls._tmp.name)
        exe = tmp / "listcomp-check"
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
            p for name in ("SurfaceSyntax", "DeclSccListCompCheck")
            for suffix in (".o", ".hi")
            for p in [DIR / (name + suffix)] if p.is_file()
        ]
        self.assertEqual(leftovers, [])

    def test_live_tally_clean(self) -> None:
        match = re.search(r"passed (\d+)/(\d+) checks", self.output)
        self.assertIsNotNone(match)
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertGreaterEqual(int(match.group(1)), 36)

    def test_live_markers(self) -> None:
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok - " + marker, self.output, marker)


if __name__ == "__main__":
    unittest.main()
