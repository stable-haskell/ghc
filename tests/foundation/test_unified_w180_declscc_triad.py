# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for full record syntax in the DeclSCC frontend.

``GhcParserExtractor`` refused record construction, patterns and updates,
and ``ParallelUnitParser`` could not parse record declarations at all.
Both front ends now accept record declarations, construction, patterns
and updates — including ``NamedFieldPuns`` (``C {f}`` reads as
``C {f = f}``) and ``RecordWildCards`` (``C {..}`` fills the missing
fields from the variables in scope) — and lower them at parse time
through ``SurfaceRecords.lowerRecords`` to the existing positional
``SurfaceSyntax`` vocabulary, so resolver, typechecker and MSTG
lowering see no new construct; ``Note [Record Syntax Desugaring]``
records the translation. Markers start with ``$`` (unlexable by the
toy parser, unproducible as an occurrence name by the GHC extractor),
so a leaked marker fails closed downstream.

Regression: construction, patterns and updates evaluate, and both
front ends extract the identical surface module.

Positive (+): out-of-order fields, puns, wildcards in construction
and patterns, updates that keep the other fields and see the outer
scope on the right-hand side, grouped ``u, v :: Int`` declarations,
newtype records, record patterns in lambdas, case alternatives, list
comprehension qualifiers (via the surface oracle: the MSTG lowerer
has no list representation, the same boundary as
``DeclSccListCompCheck``) and local bindings.

Negative (-): unknown, duplicate and missing fields, empty updates,
``..`` in an update, qualified record constructors, ambiguous
updates across two constructors sharing a field, and an ill-typed
record program are refused.

The live witness is ``native-hs/declscc/DeclSccRecordsCheck.hs``.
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
CHECK = DIR / "DeclSccRecordsCheck.hs"
RECORDS = DIR / "SurfaceRecords.hs"
SURFACE = DIR / "SurfaceSyntax.hs"
MAKEFILE = ROOT / "Makefile"

NOTE = "Record Syntax Desugaring"

REGRESSION_MARKERS = (
    "regression: record construction evaluates",
    "regression: record pattern evaluates",
    "regression: record update evaluates",
    "regression: toy parser and GHC extractor agree on records",
)
POSITIVE_MARKERS = (
    "positive: out-of-order fields reorder to declaration order",
    "positive: reordered fields agree across front ends",
    "positive: record pun construction evaluates",
    "positive: record pun pattern evaluates",
    "positive: record wildcard construction fills from scope",
    "positive: record wildcard pattern binds missing fields",
    "positive: wildcards agree across front ends",
    "positive: record update keeps other fields",
    "positive: updated right-hand side sees the outer scope",
    "positive: grouped record declaration fields evaluate",
    "positive: newtype record pattern evaluates",
    "positive: record pattern in a lambda evaluates",
    "positive: record pattern in a case alternative evaluates",
    "positive: record pattern in a list comprehension evaluates",
    "positive: comprehension qualifier agrees across front ends",
    "positive: record construction in a let binding evaluates",
    "positive: record pattern in a local binding evaluates",
    "positive: local record match agrees across front ends",
)
NEGATIVE_MARKERS = (
    "negative: toy parser refuses an unknown record field",
    "negative: GHC extractor refuses an unknown record field",
    "negative: toy parser refuses a duplicate record field",
    "negative: GHC extractor refuses a duplicate record field",
    "negative: toy parser refuses a missing construction field",
    "negative: GHC extractor refuses a missing construction field",
    "negative: toy parser refuses an empty record update",
    "negative: GHC extractor refuses an empty record update",
    "negative: toy parser refuses `..` in a record update",
    "negative: GHC extractor refuses `..` in a record update",
    "negative: toy parser refuses a qualified record constructor",
    "negative: GHC extractor refuses a qualified record constructor",
    "negative: toy parser refuses an ambiguous record update",
    "negative: GHC extractor refuses an ambiguous record update",
    "negative: ill-typed record program refused",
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
    match = re.search(r"^PINNED_GHC\s*\?=\s*(\S+)", text, re.MULTILINE)
    if match is None:
        match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class RecordsStatic(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        for path in (SURFACE, RECORDS, PARSER, EXTRACTOR, CHECK):
            self.assertTrue(path.is_file(), "missing " + str(path))

    def test_all_legs_named(self) -> None:
        check = CHECK.read_text(encoding="utf-8")
        for token in REGRESSION_MARKERS + POSITIVE_MARKERS + NEGATIVE_MARKERS:
            self.assertIn(token, check, "leg missing: " + token)

    def test_both_front_ends_share_one_desugaring(self) -> None:
        self.assertIn("lowerRecords ::", RECORDS.read_text(encoding="utf-8"))
        for path in (PARSER, EXTRACTOR):
            self.assertIn("lowerRecords", path.read_text(encoding="utf-8"),
                          path.name)

    def test_note_defined_once_and_cross_referenced(self) -> None:
        text = RECORDS.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", text)
        self.assertEqual(
            len(re.findall(r"Note \[" + re.escape(NOTE) + r"\]", bare)), 1)
        for path in (PARSER, EXTRACTOR, CHECK):
            flat = re.sub(
                r"\s+", " ",
                re.sub(r"--", " ", path.read_text(encoding="utf-8")))
            self.assertIn("See Note [" + NOTE + "]", flat, path.name)

    def test_records_no_longer_refused_by_extractor(self) -> None:
        text = EXTRACTOR.read_text(encoding="utf-8")
        self.assertNotIn("record syntax is outside the DeclSCC subset", text)
        self.assertNotIn("record construction is outside the DeclSCC subset",
                         text)
        self.assertNotIn("record update is outside the DeclSCC subset", text)
        self.assertNotIn("record patterns are outside the DeclSCC subset",
                         text)
        self.assertIn("H.RecordCon{", text)
        self.assertIn("H.RecordUpd{", text)

    def test_zero_new_flags(self) -> None:
        for path in (RECORDS, PARSER, EXTRACTOR):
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
        self.assertIsNotNone(info, "record Note missing from the audit")
        assert info is not None
        self.assertEqual(len(info["defs"]), 1, info)
        self.assertGreaterEqual(len(info.get("refs", [])), 1, info)


class RecordsLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            raise unittest.SkipTest("no pinned GHC on PATH: live run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="declscc-w180-")
        tmp = Path(cls._tmp.name)
        exe = tmp / "records-check"
        build = subprocess.run(
            [ghc, "--make", "-O1", "-j4", "-Wall", "-Werror",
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
            p for name in ("SurfaceSyntax", "SurfaceRecords",
                           "DeclSccRecordsCheck")
            for suffix in (".o", ".hi")
            for p in [DIR / (name + suffix)] if p.is_file()
        ]
        self.assertEqual(leftovers, [])

    def test_live_tally_clean(self) -> None:
        match = re.search(r"passed (\d+)/(\d+) checks", self.output)
        self.assertIsNotNone(match)
        assert match is not None
        self.assertEqual(match.group(1), match.group(2))
        self.assertGreaterEqual(int(match.group(1)), 37)

    def test_live_markers(self) -> None:
        for marker in (REGRESSION_MARKERS + POSITIVE_MARKERS
                       + NEGATIVE_MARKERS):
            self.assertIn("ok - " + marker, self.output, marker)


if __name__ == "__main__":
    unittest.main()
