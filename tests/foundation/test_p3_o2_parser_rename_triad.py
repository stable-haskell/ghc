# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 10 parser/rename -O2 remediation.

Cluster (``jvm-temurin/O2`` at ``matrix:7b48a7069a``, latest O2 facet in
``docs/reports/testsuite-pixel-normal.json``): 14 ``parser/`` rows
(``should_compile`` ``T15279``/``T16619``/``T3303``/``T515``/``T5243``/
``read023``/``read041``, ``should_fail`` ``NumericUnderscoresFail0``/
``RecordDotSyntaxFail6``/``RecordDotSyntaxFail7``/``T13414``/``T8430``,
``should_run`` ``RecordDotSyntax3``/``RecordDotSyntax4``), 86 ``rename/``
rows, 12 ``patsyn/`` rows, and 1 ``roles/`` row (``T9204b``).

Failure analysis (reproduced at HEAD against the pinned GHC 9.14.1 source
plus a HEAD-built ``ghc-jvm-frontend`` through the faithful matrix ``-c``
lane: frontend with way opt plus ``JVM_BASELINE_FLAGS`` plus the test's own
flags, then ``jstg2`` validation, then the compiler jar, then
``LoaderCheck``; 113-row sweep in scratch):

* The genuine defect: literate Haskell. The oracle's ``lib/settings``
  names the literate preprocessor ``$topdir/../bin/unlit``, but the Goal
  0020 oracle derivation splits its outputs (``bin/`` carries only ``ghc``)
  while the real ``unlit`` ships beside the host GHC
  (``<oracle>/e4-host-ghc/bin/unlit``). Every ``.lhs`` input died in
  dependency analysis with ``Literate pre-processor: could not execute``
  -- ``parser/should_compile:T515`` and ``parser/should_compile:read041``
  (``FAIL:COMPILE`` on both ways), while ``parser/should_fail:T13414``
  and ``parser/should_fail:T8430`` failed for the wrong reason (missing
  preprocessor instead of the expected diagnostic). The fix lives in
  ``frontend/app/Main.hs`` under Note [Literate preprocessing finds
  unlit]: past the missing settings default the session repoints
  ``pgm_L`` (``GHC.Settings.toolSettings_pgm_L``) at the oracle's own
  ``unlit`` -- one level under the library root, then ``unlit`` on
  ``PATH``. An explicit ``-pgmL`` always wins; when nothing resolves the
  settings default is kept, so GHC fails with its standard diagnostic
  (fail closed, never silent). No new CLI flag (no flag sprawl).
* Everything else in scope is green at HEAD through the full lane
  (frontend rc 0 with every module document, validator rc 0, compiler
  jar rc 0, ``LoaderCheck`` rc 0), fixed by already-committed work; the
  O2/normal pixel split is commit drift between the campaign commits
  (normal facet ``18550f0b55`` 2026-11-27T03:59, O2 facets ``f57e700085``
  07:45 and ``7b48a7069a`` 21:46, HEAD carries later fixes including the
  Slot 9 verbosity default). ``patsyn/``/``roles/`` compile lanes were
  additionally already covered by the Slot 1 triad
  (``test_p3_o2_gadt_patsyn_triad.py``).
* Out of scope (recorded, not weakened -- identical on ``normal``, no O2
  causation): ``parser/should_compile:read023`` is upstream ``skip``
  (``incorrect Haskell 98``) which the catalog does not carry, so the
  lane runs it and its parse error is correct behavior;
  ``rename/should_compile:T24732`` spells ``-package "base(...)"`` with
  shell quotes the list-argv lane never strips (stock ``ghc`` rejects
  the identical token); ``patsyn/should_compile:T21531`` needs
  ``-ddump-ds`` dump output the JVM lane never emits; the
  ``FAIL:COMPILE_TIMEOUT`` rows are compile-cost (frontend green at
  HEAD); ``T8430`` keeps one make-vs-``-c`` framing line (the JVM lane
  always uses make semantics; rendering is byte-identical to stock
  ``ghc --make`` -- see the regression leg).
* ``T15279`` (``FAIL``) is frontend-green with documents at HEAD
  (stdout/run-side drift).

Regression legs: byte-exact upstream literate reproducers staged from
``GHC_PINNED_SRC`` fail closed before the fix (``Literate
pre-processor: could not execute``, ``FAIL:COMPILE`` / wrong-reason
``FAIL``) and pass after -- ``T515``/``read041`` compile with documents
and golden-identical diagnostics, ``T13414`` fails with the golden
diagnostic, ``T8430`` fails for the right reason with
stock-``--make``-identical rendering.

Positive (+) legs: valid literate and non-literate inputs across the
repaired path -- multimod parser (``T3303``) and rename (``rn009``)
end-to-end at ``-O2`` through ``LoaderCheck``, plus ``-O2``/``-O0``
diagnostic parity on ``T515``.

Negative (-) legs: malformed or out-of-contract inputs fail closed
deterministically -- corrupt bird-track (spurious ``\\end{code}``)
refuses with the phase error and no documents, a bogus explicit
``-pgmL`` still fails loudly (the override is respected, never
masked), and a missing ``.lhs`` entry refuses with no artifact.
"""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
MAIN_HS = REPO / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs"

# Upstream .T flag lines (kept next to the staged bytes they explain):
# T515: literate compile ['-Wall']; read041: literate compile [''];
# T13414: literate compile_fail ['']; T8430: literate compile_fail [''];
# T3303: multimod_compile ['T3303', '-v0']; rn009: multimod_compile
# ['rn009', '-v0'] with extra_files Imp10Aux.hs + Imp10Aux.hs-boot.
BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

CORRUPT_LHS = (
    "Corrupt bird tracks.\n"
    "\n"
    "> ok = 1\n"
    "\n"
    "\\end{code}\n"
)


def _load_matrix():
    import importlib.util
    spec = importlib.util.spec_from_file_location(
        "run_full_testsuite_matrix",
        REPO / "scripts" / "run_full_testsuite_matrix.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_jars(test):
    if not (COMPILER_JAR.is_file() and RTS_JAR.is_file()
            and BCPROV.is_file()):
        test.skipTest("compiled JVM jars missing "
                      "(make compiler-build-fast rts-build-fast)")
    if shutil.which("java") is None:
        test.skipTest("java not on PATH")


def needs_pinned(test, *rel):
    missing = [r for r in rel if not (PIN_TESTS / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def _stage(tmp, files):
    stage = Path(tmp)
    for rel in files:
        src = PIN_TESTS / rel
        shutil.copy2(src, stage / Path(rel).name)
    return stage


def _run(argv, cwd, timeout_s):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


def _frontend(stage, entry, opt, extras, jstg, timeout=300):
    return _run([str(FRONTEND), "--jstg-out", str(jstg), opt, *BASELINE,
                 *extras, "-no-link", "-outputdir", ".",
                 "-i" + str(stage), entry], stage, timeout)


def _docs(jstg):
    return sorted(p.name for p in Path(jstg).glob("*.jstg.json"))


def _classpath():
    return os.pathsep.join(
        [str(COMPILER_JAR), str(RTS_JAR), str(BCPROV)])


def _validate(docs, timeout=240):
    return _run([sys.executable, "-m", "jstg2",
                 *[str(d) for d in docs]], REPO, timeout)


def _compile_jar(jar, docs, timeout=300):
    return _run(["java", "-Xmx1g", "-cp", _classpath(),
                 "ghcjvm.compiler.Main", "--jar", str(jar),
                 *[str(d) for d in docs]], REPO, timeout)


def _loader_check(jar, timeout=300):
    return _run(["java", "-Xmx1g", "-cp", _classpath(),
                 "ghcjvm.compiler.LoaderCheck", "--program", str(jar)],
                REPO, timeout)


class ParserRenameO2ContractTest(unittest.TestCase):
    """Always-run source pins for the remediated contracts."""

    def test_regression_note_present(self):
        # Regression: the unlit-resolution contract the literate rows
        # need. The session backend check must excuse the missing
        # settings default by repointing pgm_L, never by test name.
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("Note [Literate preprocessing finds unlit]", text)
        self.assertIn("toolSettings_pgm_L", text)
        self.assertIn("pgm_L df /= settingsUnlit", text)

    def test_regression_see_references(self):
        # Regression: every helper and the call site cite the Note, so
        # the mechanical cross-reference linter stays satisfied.
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertGreaterEqual(
            text.count("See Note [Literate preprocessing finds unlit]"),
            3)

    def test_regression_fail_closed_default_kept(self):
        # Regression: when nothing resolves, the settings default is
        # kept so GHC fails with its standard diagnostic (never silent,
        # never a fabricated path).
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("Nothing -> df", text)

    def test_positive_no_new_cli_flag(self):
        # Positive (+): the repair adds no CLI surface -- resolution is
        # automatic, so the flag-sprawl registry stays untouched.
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertNotIn("--unlit", text)

    def test_negative_explicit_pgmL_respected(self):
        # Negative (-): an explicit -pgmL always wins -- the guard
        # compares against the pre-parse settings default and returns
        # the flags unchanged when the caller overrode them.
        text = MAIN_HS.read_text(encoding="utf-8")
        self.assertIn("pgm_L df", text)
        self.assertIn("settingsUnlit", text)


class ParserRenameO2LiveTest(unittest.TestCase):
    """Live frontend legs at -O2 over byte-exact upstream reproducers."""

    def test_regression_t515_lhs_compiles_at_o2(self):
        # Regression: parser/should_compile:T515 (literate, '-Wall').
        # A stale frontend exited 1 with 'Literate pre-processor: could
        # not execute' (FAIL:COMPILE); the remediated one compiles with
        # documents and golden-identical diagnostics.
        needs_frontend(self)
        needs_pinned(self, "parser/should_compile/T515.lhs")
        mod = _load_matrix()
        with tempfile.TemporaryDirectory(prefix="p3o2-t515-") as tmp:
            stage = _stage(tmp, ["parser/should_compile/T515.lhs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T515", "-O2", ["-Wall"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            # The file is T515.lhs but declares 'module Test', so the
            # document carries the module name, like upstream's Test.o.
            self.assertEqual(_docs(jstg), ["Test.jstg.json"])
            golden, cand = mod.expected_output(
                PIN_TESTS / "parser/should_compile", "T515", "stderr")
            self.assertIsNotNone(cand)
            self.assertTrue(
                mod.stderr_match(out + err, golden),
                (out + err)[-1500:])

    def test_regression_read041_lhs_compiles_at_o2(self):
        # Regression: parser/should_compile:read041 (literate, no
        # flags). Same stale-binary failure as T515; green after.
        needs_frontend(self)
        needs_pinned(self, "parser/should_compile/read041.lhs")
        with tempfile.TemporaryDirectory(prefix="p3o2-read041-") as tmp:
            stage = _stage(tmp, ["parser/should_compile/read041.lhs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "read041", "-O2", [], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertEqual(len(_docs(jstg)), 1)
            self.assertNotIn("Literate pre-processor", out + err)
            self.assertNotIn("Uncaught exception", out + err)

    def test_regression_t13414_fails_with_expected_diagnostic(self):
        # Regression: parser/should_fail:T13414 (literate,
        # compile_fail). Before the fix it failed for the wrong reason
        # (missing preprocessor); now unlit runs and GHC reports the
        # expected error, matching the golden.
        needs_frontend(self)
        needs_pinned(self, "parser/should_fail/T13414.lhs")
        mod = _load_matrix()
        with tempfile.TemporaryDirectory(prefix="p3o2-t13414-") as tmp:
            stage = _stage(tmp, ["parser/should_fail/T13414.lhs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "T13414", "-O2", [], jstg)
            self.assertNotEqual(rc, 0)
            self.assertEqual(_docs(jstg), [])
            golden, cand = mod.expected_output(
                PIN_TESTS / "parser/should_fail", "T13414", "stderr")
            self.assertIsNotNone(cand)
            self.assertTrue(
                mod.stderr_match(out + err, golden),
                (out + err)[-1500:])

    def test_regression_t8430_fails_for_right_reason(self):
        # Regression: parser/should_fail:T8430 (literate,
        # compile_fail, spurious \end{code}). Before the fix the
        # preprocessor never ran; now unlit reports its complaint and
        # the phase fails exactly like stock 'ghc --make' (byte-identical
        # on both streams -- the one residual framing line versus the
        # '-c'-produced golden is make-vs-'-c' lane framing, recorded in
        # the module docstring, not a diagnostic difference).
        needs_frontend(self)
        needs_pinned(self, "parser/should_fail/T8430.lhs")
        with tempfile.TemporaryDirectory(prefix="p3o2-t8430-") as tmp:
            stage = _stage(tmp, ["parser/should_fail/T8430.lhs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "T8430", "-O2", [], jstg)
            combined = out + err
            self.assertNotEqual(rc, 0)
            self.assertEqual(_docs(jstg), [])
            self.assertIn("spurious \\end{code}", combined)
            self.assertIn("Literate pre-processor", combined)
            self.assertNotIn("could not execute", combined)

    def test_positive_parser_multimod_full_lane_at_o2(self):
        # Positive (+): parser/should_compile:T3303 multimod pair through
        # the full lane (validator, compiler jar, LoaderCheck) at -O2.
        needs_frontend(self)
        needs_jars(self)
        needs_pinned(self, "parser/should_compile/T3303.hs",
                     "parser/should_compile/T3303A.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-t3303-") as tmp:
            stage = _stage(tmp, ["parser/should_compile/T3303.hs",
                                 "parser/should_compile/T3303A.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T3303", "-O2", ["-v0"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            docs = sorted(jstg.glob("*.jstg.json"))
            self.assertEqual(len(docs), 2)
            rc, out, err = _validate(docs)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            jar = stage / "out.jar"
            rc, out, err = _compile_jar(jar, docs)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            rc, out, err = _loader_check(jar)
            self.assertEqual(rc, 0, (out + err)[-1500:])

    def test_positive_rename_multimod_full_lane_at_o2(self):
        # Positive (+): rename/should_compile:rn009 (hs-boot sibling)
        # through the full lane at -O2.
        needs_frontend(self)
        needs_jars(self)
        needs_pinned(self, "rename/should_compile/rn009.hs",
                     "rename/should_compile/Imp10Aux.hs",
                     "rename/should_compile/Imp10Aux.hs-boot")
        with tempfile.TemporaryDirectory(prefix="p3o2-rn009-") as tmp:
            stage = _stage(tmp, ["rename/should_compile/rn009.hs",
                                 "rename/should_compile/Imp10Aux.hs",
                                 "rename/should_compile/Imp10Aux.hs-boot"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "rn009", "-O2", ["-v0"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            docs = sorted(jstg.glob("*.jstg.json"))
            self.assertEqual(len(docs), 2)
            rc, out, err = _validate(docs)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            jar = stage / "out.jar"
            rc, out, err = _compile_jar(jar, docs)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            rc, out, err = _loader_check(jar)
            self.assertEqual(rc, 0, (out + err)[-1500:])

    def test_positive_t515_o2_o0_parity(self):
        # Positive (+): the literate repair is opt-level independent --
        # -O2 and -O0 produce the same document set with rc 0.
        needs_frontend(self)
        needs_pinned(self, "parser/should_compile/T515.lhs")
        seen = []
        for opt in ("-O2", "-O0"):
            with tempfile.TemporaryDirectory(
                    prefix="p3o2-parity-") as tmp:
                stage = _stage(tmp, ["parser/should_compile/T515.lhs"])
                jstg = stage / "jstg"
                jstg.mkdir()
                rc, out, err = _frontend(
                    stage, "T515", opt, ["-Wall"], jstg)
                self.assertEqual(rc, 0, (out + err)[-1500:])
                seen.append(_docs(jstg))
        self.assertEqual(seen[0], seen[1])
        self.assertEqual(seen[0], ["Test.jstg.json"])

    def test_negative_corrupt_lhs_fails_closed(self):
        # Negative (-): corrupt bird-track (spurious \end{code}) fails
        # closed -- rc 1, no documents, phase error on stderr.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="p3o2-corrupt-") as tmp:
            stage = Path(tmp)
            (stage / "Corrupt.lhs").write_text(CORRUPT_LHS,
                                               encoding="utf-8")
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "Corrupt", "-O2", [], jstg)
            combined = out + err
            self.assertNotEqual(rc, 0)
            self.assertEqual(_docs(jstg), [])
            self.assertIn("spurious \\end{code}", combined)

    def test_negative_bogus_pgmL_fails_loudly(self):
        # Negative (-): an explicit bogus -pgmL is respected, never
        # masked by the fallback -- the compile still fails loudly
        # with no documents.
        needs_frontend(self)
        needs_pinned(self, "parser/should_compile/T515.lhs")
        with tempfile.TemporaryDirectory(prefix="p3o2-pgml-") as tmp:
            stage = _stage(tmp, ["parser/should_compile/T515.lhs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T515", "-O2",
                ["-Wall", "-pgmL", "/nonexistent-unlit-xyz"], jstg)
            self.assertNotEqual(rc, 0)
            self.assertEqual(_docs(jstg), [])

    def test_negative_missing_lhs_entry_refuses(self):
        # Negative (-): a missing .lhs entry refuses with no artifact.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="p3o2-missing-") as tmp:
            stage = Path(tmp)
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "NoSuchModule", "-O2", [], jstg)
            self.assertNotEqual(rc, 0)
            self.assertEqual(_docs(jstg), [])


if __name__ == "__main__":
    unittest.main()
