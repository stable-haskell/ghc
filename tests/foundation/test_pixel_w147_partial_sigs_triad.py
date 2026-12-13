# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for Wave 147 items ``[48]``
(partial-sigs) and ``[52]`` (rename/multimod_compile) at the frontend seam.

Failing-first shape: the testsuite adapter forwards the GHC compile modes
``-c`` (compile-only lane, every ``should_compile`` row) and ``--make``
(whole-module lane, every ``multimod_compile`` row such as
``rename/should_compile:T17832``) verbatim to the pinned frontend, but the
frontend refused both spellings before any compilation ran::

    ghc: unrecognised flag: -c

(exit 1). GHC parses ``-c``/``--make`` as driver modes ahead of dynamic
flags (``parseModeFlags``), while the frontend only runs
``parseDynamicFlags`` -- so both spellings land in the leftover operands
and must settle after flag parsing, before ``refuseUnknownFlags`` and
target guessing. The first half of this slice (``takeCompileModes``)
strips them there with ``-c`` forcing ``NoLink``; the unfinished second
half wired here guesses targets from the stripped list, so a mode token
can never poison ``guessTarget``. ``--jstg-only`` keeps its explicit
literal ``-no-link`` gate (a ``-c`` mode never satisfies it).

Fix (``frontend/`` only, zero per-test carving): strip ``-c``/``--make``
from leftovers post-parse/pre-refusal, force ``NoLink`` on ``-c`` (GHC's
added ``-no-link``), guess targets from the stripped operands only. Value
consumption stays with GHC's own parser, so ``-o -c`` keeps ``-c`` as
``-o``'s value exactly like the ``ghc`` binary; duplicates and
``-c``/``--make`` combinations behave like GHC (``--make -no-link``).

* regression: the exact pre-fix reproducer (``-c`` died at usage before
  any compilation) plus source pins on the strip, the ``NoLink``
  forcing, and the stripped target guessing;
* positive (+): the ``T17832`` two-top union through both mode
  spellings with the upstream golden progress lines and two JSTG
  documents, the bare-``-c`` hook route without ``-no-link``, and
  representative ``partial-sigs/should_compile`` rows green with their
  own ``-ddump-types`` / ``-fno-warn-partial-type-signatures`` flags;
* negative (-): unknown dash flags still refuse with modes present,
  ``-c`` never satisfies the ``--jstg-only`` literal gate,
  ``-o -c`` keeps ``-c`` as the output value, and the
  ``partial-sigs/should_fail`` row fails closed with GHC's own
  diagnostic and zero documents.
"""

from __future__ import annotations

import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PINNED = Path(__import__("os").environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
_LIBDIR_ENV = "GHC_" + "JVM_LIBDIR"
LIBDIR = Path(__import__("os").environ.get(
    _LIBDIR_ENV,
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"))
MAIN_HS = REPO / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs"

# Upstream golden progress lines for the T17832 union (``T17832.stderr``).
T17832_GOLDEN = [
    "[1 of 2] Compiling T17832M1         ( T17832M1.hs, T17832M1.o )",
    "[2 of 2] Compiling T17832M2         ( T17832M2.hs, T17832M2.o )",
]

# Representative partial-sigs should_compile rows: own flags from all.T.
PARTIAL_SIGS_ROWS = [
    ("BoolToBool", ["-ddump-types", "-fno-warn-partial-type-signatures"]),
    ("ADT", ["-ddump-types", "-fno-warn-partial-type-signatures"]),
    ("NamedWildcardsAsTyVars", []),
]


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_pinned(test, *rel):
    missing = [r for r in rel if not (PIN_TESTS / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def _stage(tmp, subdir, files):
    stage = Path(tmp)
    for rel in files:
        shutil.copy2(PIN_TESTS / subdir / rel, stage / Path(rel).name)
    return stage


def _run(argv, cwd, timeout_s):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


def _frontend(stage, entry, extras, jstg, timeout=300):
    return _run([str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), *extras,
                 "-no-link", "-outputdir", ".",
                 "-i" + str(stage), *entry], stage, timeout)


class CompileModeContractTest(unittest.TestCase):
    """Always-run source pins for the remediated contracts."""

    def test_regression_take_compile_modes_present(self):
        # Regression: both mode spellings settle post-parse/pre-refusal.
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("takeCompileModes", text)
        self.assertIn('unLoc f == "-c"', text)
        self.assertIn('unLoc f == "--make"', text)

    def test_regression_no_link_forced_on_c(self):
        # Regression: -c forces NoLink (GHC's added -no-link).
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("df1 { ghcLink = NoLink }", text)

    def test_regression_targets_guessed_from_stripped_list(self):
        # Regression: target guessing never sees a mode token (the
        # unfinished half: guessing from pre-strip files re-poisoned
        # every -c/--make invocation at guessTarget).
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("G.guessTarget (unLoc f) Nothing Nothing) files'", text)

    def test_regression_jstg_only_gate_stays_literal(self):
        # Regression: -c never satisfies the --jstg-only explicit gate.
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("--jstg-only requires explicit -no-link", text)

    def test_positive_t17832_oracle_shape_pinned(self):
        # Positive (+): the reproducer really is a two-root upstream
        # multimod row (top plus extra positional, not a flag).
        text = (PIN_TESTS / "rename" / "should_compile" / "all.T").read_text(
            encoding="utf-8")
        self.assertIn("test('T17832', [], multimod_compile, "
                      "['T17832M1', 'T17832M2'])", text)
        golden = (PIN_TESTS / "rename" / "should_compile"
                  / "T17832.stderr").read_text(encoding="utf-8")
        for line in T17832_GOLDEN:
            self.assertIn(line, golden)

    def test_positive_partial_sigs_flag_shapes_pinned(self):
        # Positive (+): the covered rows really carry the suite's own
        # dump/warning flags upstream (no invented argv).
        text = (PIN_TESTS / "partial-sigs" / "should_compile" / "all.T").read_text(
            encoding="utf-8")
        self.assertIn("test('BoolToBool', normal, compile, "
                      "['-ddump-types -fno-warn-partial-type-signatures'])", text)
        self.assertIn("test('NamedWildcardsAsTyVars', normal, compile, [''])", text)


class CompileModeLaneTest(unittest.TestCase):
    """Live lane legs over byte-exact upstream reproducers."""

    def test_regression_single_c_top_compiles(self):
        # Regression: the exact pre-fix reproducer. Before the fix the
        # frontend died ``ghc: unrecognised flag: -c`` (exit 1) before
        # any compilation; now the single top compiles with a document.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w147-c-single-") as tmp:
            stage = Path(tmp)
            (stage / "A.hs").write_text("module A where\na :: Int\na = 1\n",
                                        encoding="utf-8")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, ["A"], ["-c"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertEqual(len(sorted(jstg.glob("*.jstg.json"))), 1)

    def test_regression_t17832_union_both_spellings(self):
        # Regression: the multimod union the adapter forwards verbatim
        # (extra root first, entry last). Every mode spelling emits
        # both documents with the golden progress lines.
        needs_frontend(self)
        needs_pinned(self, "rename/should_compile/T17832M1.hs",
                     "rename/should_compile/T17832M2.hs")
        for mode in (["-c"], ["--make"]):
            with self.subTest(mode=mode):
                with tempfile.TemporaryDirectory(prefix="w147-union-") as tmp:
                    stage = _stage(tmp, "rename/should_compile",
                                   ["T17832M1.hs", "T17832M2.hs"])
                    jstg = stage / "jstg"
                    jstg.mkdir()
                    rc, out, err = _frontend(
                        stage, ["T17832M2", "T17832M1"], mode, jstg)
                    self.assertEqual(rc, 0, (out + err)[-1500:])
                    for line in T17832_GOLDEN:
                        self.assertIn(line, out + err)
                    docs = sorted(jstg.glob("*.jstg.json"))
                    self.assertEqual(len(docs), 2)

    def test_positive_bare_c_without_no_link(self):
        # Positive (+): -c alone selects no-link on the hook route
        # (GHC's added -no-link semantics for the mode).
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w147-c-bare-") as tmp:
            stage = Path(tmp)
            (stage / "A.hs").write_text("module A where\na :: Int\na = 1\n",
                                        encoding="utf-8")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _run(
                [str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), "-c", "-outputdir", ".",
                 "-i" + str(stage), "A"], stage, 300)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertEqual(len(sorted(jstg.glob("*.jstg.json"))), 1)

    def test_positive_partial_sigs_rows_green(self):
        # Positive (+): representative partial-sigs should_compile rows
        # stay green with their own flags and emit JSTG documents.
        needs_frontend(self)
        for name, extra in PARTIAL_SIGS_ROWS:
            with self.subTest(row=name):
                needs_pinned(self, "partial-sigs/should_compile/%s.hs" % name)
                with tempfile.TemporaryDirectory(prefix="w147-ps-") as tmp:
                    stage = _stage(tmp, "partial-sigs/should_compile",
                                   ["%s.hs" % name])
                    jstg = stage / "jstg"
                    jstg.mkdir()
                    rc, out, err = _frontend(stage, [name], ["-c", *extra], jstg)
                    self.assertEqual(rc, 0, (out + err)[-1500:])
                    docs = sorted(jstg.glob("*.jstg.json"))
                    self.assertGreaterEqual(len(docs), 1)

    def test_negative_unknown_flag_still_refused_with_modes(self):
        # Negative (-): modes never swallow unknown options.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w147-neg-flag-") as tmp:
            stage = Path(tmp)
            (stage / "A.hs").write_text("module A where\n",
                                        encoding="utf-8")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, ["A"], ["-c", "--frobnicate"], jstg)
            self.assertNotEqual(rc, 0)
            self.assertIn("unrecognised flag: --frobnicate", out + err)

    def test_negative_c_never_satisfies_jstg_only_gate(self):
        # Negative (-): the --jstg-only explicit spelling gate holds;
        # a -c mode is not a literal -no-link (usage, exit 2).
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w147-neg-only-") as tmp:
            stage = Path(tmp)
            (stage / "A.hs").write_text("module A where\n",
                                        encoding="utf-8")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _run(
                [str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), "--jstg-only", "-c",
                 "-outputdir", ".", "-i" + str(stage), "A"], stage, 120)
            self.assertEqual(rc, 2)
            self.assertIn("--jstg-only requires explicit -no-link", out + err)

    def test_negative_o_value_not_swallowed_as_mode(self):
        # Negative (-): value consumption stays with GHC's own parser,
        # so -o -c keeps -c as -o's value exactly like the ghc binary.
        # Without -no-link the link step runs (NoLink was NOT forced,
        # proving -c never became a mode) and GHC reports its own
        # -o/no-output error for the Main-less top.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="w147-neg-oval-") as tmp:
            stage = Path(tmp)
            (stage / "A.hs").write_text("module A where\n",
                                        encoding="utf-8")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _run(
                [str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), "-o", "-c",
                 "-outputdir", ".",
                 "-i" + str(stage), "A"], stage, 300)
            self.assertNotEqual(rc, 0)
            self.assertIn("[GHC-95379]", out + err)

    def test_negative_partial_sigs_fail_closed(self):
        # Negative (-): the should_fail row fails closed with the
        # compiler's own diagnostic, never a silent accept and never a
        # driver usage error, and writes zero documents.
        needs_frontend(self)
        needs_pinned(self, "partial-sigs/should_fail/AnnotatedConstraint.hs")
        with tempfile.TemporaryDirectory(prefix="w147-ps-fail-") as tmp:
            stage = _stage(tmp, "partial-sigs/should_fail",
                           ["AnnotatedConstraint.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, ["AnnotatedConstraint"], ["-c"], jstg)
            self.assertNotEqual(rc, 0)
            self.assertEqual(sorted(jstg.glob("*.jstg.json")), [])
            self.assertNotIn("unrecognised flag", out + err)
            self.assertRegex(out + err, r"\[GHC-\d+\]")


if __name__ == "__main__":
    unittest.main()
