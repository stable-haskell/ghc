# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the driver fixes.

Covers the ``jvm-unknown-java25-ghc`` compile-only (``-c`` /
``-fno-link``), quiet-by-default, and ``ghc-jvm-frontend``
``SourceError`` fixes at the driver contract level:

Regression leg: ``-c`` / ``-fno-link`` / ``-v`` reach the pipeline
instead of dying in argparse with ``unrecognized arguments``; the
``executable_step`` relay contract is unchanged for the link-path
steps; the frontend keeps its ``handleSourceError`` /
``printException`` / ``exitFailure`` handler.

Positive (+) leg: valid step output forwards byte-identically in
verbatim mode and stays silent on success in quiet mode; ``--help`` /
``--version`` keep working; a valid non-``Main`` module compiles
quietly (empty stderr) and chats only with ``-v``.

Negative (-) leg: malformed Haskell, non-``.hs`` / missing inputs,
unknown options, and ``-c`` combined with ``--prune-metadata`` all
fail closed deterministically (exit 2, or the frontend's own
diagnostic exit) with zero ``Uncaught exception`` / ``HasCallStack``
/ wrapper-framing text -- never a crash, never a faked PASS.
"""

import argparse
import contextlib
import importlib.util
import io
import os
import stat
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"


def _load_ghc_jvm():
    spec = importlib.util.spec_from_file_location("ghc_jvm",
                                                  SCRIPTS / "ghc_jvm.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


ghc_jvm = _load_ghc_jvm()


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


def _run_step(name, shell, **kwargs):
    """Run executable_step on a shell snippet, capturing our streams."""
    out, err = io.StringIO(), io.StringIO()
    with contextlib.redirect_stdout(out), contextlib.redirect_stderr(err):
        rc = ghc_jvm.executable_step(
            name, ["sh", "-c", shell], Path(tempfile.gettempdir()),
            30, env=None, **kwargs).returncode
    return rc, out.getvalue(), err.getvalue()


def _frontend_available():
    return FRONTEND.is_file() and os.access(FRONTEND, os.X_OK)


class ExecutableStepContractTest(unittest.TestCase):
    """``executable_step`` relay contract (positive + regression legs).

    Positive (+): verbatim mode forwards a valid step's stdout/stderr
    byte-identically, and quiet mode keeps a valid success silent like
    ``ghc -c``.  Regression: the historical relay-everything-to-stderr
    default is preserved for the link-path steps.  Negative (-): a
    failing step still relays even when quiet -- failures are never
    silenced.
    """

    def test_verbatim_forwards_valid_output_byte_identical(self):
        rc, out, err = _run_step("probe", "printf 'out-valid-1'; "
                                 "printf 'err-valid-2' >&2; exit 3",
                                 verbatim=True)
        self.assertEqual(rc, 3)
        self.assertEqual(out, "out-valid-1")
        self.assertEqual(err, "err-valid-2")

    def test_quiet_ok_silences_valid_success(self):
        rc, out, err = _run_step("probe", "printf 'out-valid'; "
                                 "printf 'err-valid' >&2; exit 0",
                                 quiet_ok=True)
        self.assertEqual(rc, 0)
        self.assertEqual(out, "")
        self.assertEqual(err, "")

    def test_default_still_relays_everything_to_stderr(self):
        rc, out, err = _run_step("probe", "printf 'out-relay'; "
                                 "printf 'err-relay' >&2; exit 0")
        self.assertEqual(rc, 0)
        self.assertEqual(out, "")
        self.assertEqual(err, "out-relayerr-relay")

    def test_quiet_ok_never_silences_a_failure(self):
        # Negative (-): corrupt/failing steps stay loud; quiet mode
        # only drops the output of genuine successes.
        rc, out, err = _run_step("probe", "printf 'out-fail'; "
                                 "printf 'err-fail' >&2; exit 4",
                                 quiet_ok=True)
        self.assertEqual(rc, 4)
        self.assertEqual(out, "")
        self.assertIn("out-fail", err)
        self.assertIn("err-fail", err)


class ExecutableCommandParsingTest(unittest.TestCase):
    """``executable_command`` subset parsing (regression + negative legs).

    Regression: the fixed documented subset (``-c`` / ``-fno-link`` /
    ``-v``) parses instead of dying with ``unrecognized arguments``
    (the darwin-3 red-campaign shape).  Negative (-): unknown options,
    missing or non-``.hs`` inputs, and ``-c`` with
    ``--prune-metadata`` fail closed with exit 2.
    """

    def _call(self, tmp, argv, ghc_jvm_home="/nonexistent-home"):
        with mock.patch.dict(os.environ, {"GHC_JVM_HOME": ghc_jvm_home}):
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                try:
                    rc = ghc_jvm.executable_command(argv)
                except SystemExit as e:
                    rc = e.code
        return rc, out.getvalue(), err.getvalue()

    def _hs(self, tmp, name="Foo.hs", text="module Foo where\nx = 1\n"):
        return _write(Path(tmp) / name, text)

    def test_c_reaches_discovery_not_argparse(self):
        # Regression: -c parses (no "unrecognized arguments"); without
        # an install tree the call then fails closed at discovery.
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, out, err = self._call(tmp, ["-c", str(src)])
            self.assertEqual(rc, 2)
            self.assertNotIn("unrecognized arguments", err)
            self.assertIn("is missing", err)

    def test_fno_link_and_v_reach_discovery_not_argparse(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for argv in (["-fno-link", str(src)],
                         ["-v", str(src)],
                         ["--verbose", str(src)],
                         ["-c", "-v", "-O0", str(src)]):
                with self.subTest(argv=argv):
                    rc, out, err = self._call(tmp, argv)
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err)

    def test_missing_source_fails_closed(self):
        # Negative (-): an invalid (missing) input is refused with a
        # clear usage diagnostic, never a crash or a faked success.
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err = self._call(
                tmp, ["-c", str(Path(tmp) / "Nope.hs")])
            self.assertEqual(rc, 2)
            self.assertIn("need one existing .hs file", err)

    def test_non_hs_source_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            other = _write(Path(tmp) / "Main.txt", "hello\n")
            rc, out, err = self._call(tmp, [str(other)])
            self.assertEqual(rc, 2)
            self.assertIn("need one existing .hs file", err)

    def test_c_with_prune_metadata_is_a_usage_error(self):
        # Negative (-): -c refuses the fat-JAR-only pruning lane
        # loudly instead of silently ignoring the flag combination.
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, out, err = self._call(
                tmp, ["-c", "--prune-metadata", str(src)])
            self.assertEqual(rc, 2)
            self.assertIn("cannot be combined", err)

    def test_unknown_option_is_a_usage_error(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, out, err = self._call(tmp, ["--frobnicate", str(src)])
            self.assertEqual(rc, 2)
            self.assertIn("unrecognized arguments", err)

    def test_version_reports_the_driver(self):
        # Positive (+): the valid --version entry point keeps working.
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err = self._call(tmp, ["--version"])
            self.assertEqual(rc, 0)
            self.assertIn("jvm-unknown-java25-ghc", out)


class FrontendSourceErrorTest(unittest.TestCase):
    """``ghc-jvm-frontend`` clean-``SourceError`` contract.

    Regression: the handler idiom stays wired in the frontend source.
    Positive (+) / Negative (-) live legs run against the real
    frontend binary when it exists (skipped otherwise): a valid
    non-``Main`` module compiles quietly, and malformed Haskell fails
    closed with a clean GHC diagnostic.
    """

    MAIN = REPO / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs"

    def test_handler_idiom_present_in_source(self):
        # Regression: the SourceError handler must stay wired --
        # handleSourceError catches, printException renders the
        # standard GHC diagnostics (via printMessages), and exitWith
        # (ExitFailure 1) exits 1 with zero uncaught-exception /
        # HasCallStack wrapper.
        text = self.MAIN.read_text(encoding="utf-8")
        self.assertIn("handleSourceError", text)
        self.assertIn("printException", text)
        self.assertIn("ExitFailure 1", text)
        self.assertIn("onSourceError", text)

    def test_verbose_gating_present_in_source(self):
        # Regression: the frontend emits zero wrapper chatter in every
        # mode (drivers pass -v0 when quiet; GHC's own progress keys off
        # an explicit -v / -v1+ never -v0), so verbose builds stay
        # byte-identical to stock ghc. The old "wrote N documents"
        # summary line is gone: it broke golden parity and nothing
        # consumed it (drivers discover documents by listing --jstg-out).
        text = self.MAIN.read_text(encoding="utf-8")
        self.assertIn("@-v0@", text)
        self.assertNotIn("ghc-jvm-frontend: wrote ", text)
        self.assertNotIn("frontendVerbose", text)

    def _run_frontend(self, tmp, name, text, extra=("-v0",)):
        src = _write(Path(tmp) / name, text)
        jstg = Path(tmp) / "jstg"
        feout = Path(tmp) / "fe"
        argv = [str(FRONTEND), "--jstg-out", str(jstg), "-O0",
                "-no-link", *extra, "-outputdir", str(feout), str(src)]
        proc = subprocess.run(argv, cwd=tmp, capture_output=True,
                              text=True, timeout=300)
        return proc, jstg

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend`")
    def test_malformed_module_fails_closed_with_clean_diagnostic(self):
        # Negative (-): corrupt Haskell (double comma in the export
        # list) is rejected with the standard GHC diagnostic and exit
        # 1 -- no Uncaught exception, no HasCallStack, no wrapper
        # framing on either stream.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = self._run_frontend(tmp, "Bad.hs",
                                         "module Bad (a,,b) where\n")
            self.assertNotEqual(proc.returncode, 0, proc)
            combined = proc.stdout + proc.stderr
            self.assertIn("error", proc.stderr)
            for marker in ("Uncaught exception", "HasCallStack",
                           "failed: frontend exited", "--- stderr ---",
                           "Wrote", "wrote"):
                self.assertNotIn(marker, combined, marker)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend`")
    def test_valid_non_main_module_compiles_quietly(self):
        # Positive (+): a valid non-Main module is the boundary the
        # -c lane exists for -- it compiles cleanly with empty
        # stdout/stderr by default, and its JSTG document is written.
        with tempfile.TemporaryDirectory() as tmp:
            proc, jstg = self._run_frontend(tmp, "Foo.hs",
                                            "module Foo where\nx = 1\n")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "")
            self.assertTrue((jstg / "Foo.jstg.json").is_file())

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend`")
    def test_valid_module_chats_only_with_v(self):
        # Positive (+): progress chatter is GHC's own (a "Compiling"
        # line under -v) and the old wrapper "wrote" receipt is gone in
        # every mode, keeping verbose builds byte-identical to ghc.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = self._run_frontend(tmp, "Foo.hs",
                                         "module Foo where\nx = 1\n",
                                         extra=("-v",))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            combined = proc.stdout + proc.stderr
            self.assertIn("Compiling", combined)
            self.assertNotIn("ghc-jvm-frontend: wrote", combined)


def _java_driver():
    """Path to the ``jvm-unknown-java25-ghc`` Java launcher, if set up.

    Live legs run only when ``GHC_JVM_JAVA_DRIVER`` names an
    executable launcher (a built install prefix); otherwise they
    skip, exactly like the frontend-binary legs above.
    """
    path = os.environ.get("GHC_JVM_JAVA_DRIVER", "")
    if path and Path(path).is_file() and os.access(path, os.X_OK):
        return path
    return ""


class JavaDriverCliLiveTest(unittest.TestCase):
    """INV-QUAL-007 triad for the Java-lane smoke defects (darwin-3).

    Regression leg: GHC-namespaced flags (``-d``/``-f``/``-W``/``-X``)
    reach the frontend instead of dying with ``unknown option`` (the
    50-test smoke shape: ``DumpParsedAst -dsuppress-uniques
    -ddump-parsed-ast`` refused with exit 2), and success-path
    diagnostics (warnings) forward verbatim instead of being
    swallowed by quiet mode (the ``ColumnPragma`` unrecognised-pragma
    warning vanished from stderr).

    Positive (+) leg: valid flag combinations compile; a warning-free
    module stays byte-silent; boundary ``-W``/``-X`` spellings pass
    through in order.

    Negative (-) leg: non-GHC-namespaced options (``--frobnicate``)
    still fail closed with exit 2, and a frontend failure still
    exits with the frontend's own code and zero wrapper framing.
    """

    def test_source_wires_passthrough_and_verbatim_forward(self):
        # Regression (source idiom, always runs): the passthrough
        # list stays wired from CLI parsing through the pipeline to
        # the frontend argv, and success-path forwarding stays in
        # place -- deleting either reopens the smoke defects.
        src = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
               / "compiler" / "SourceDriver.java").read_text(
                   encoding="utf-8")
        pipe = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "driver" / "DriverPipeline.java").read_text(
                    encoding="utf-8")
        compile = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                   / "compiler" / "driver" / "SourceCompile.java").read_text(
                       encoding="utf-8")
        self.assertIn("extraFrontendArgs", src)
        self.assertIn("forwardVerbatim", pipe)
        self.assertIn("extraFrontendArgs", compile)

    def _run_driver(self, tmp, argv):
        launcher = _java_driver()
        proc = subprocess.run([launcher, *argv], cwd=tmp,
                              capture_output=True, text=True,
                              timeout=600)
        return proc

    @unittest.skipUnless(_java_driver(), "java driver prefix missing; "
                         "set GHC_JVM_JAVA_DRIVER to the built launcher")
    def test_regression_d_flags_reach_frontend(self):
        # Regression: the exact smoke repro -- dump flags used to
        # die with exit 2 (``unknown option: -dsuppress-uniques``).
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Dump.hs",
                   "module Dump where\nx = 1\n")
            proc = self._run_driver(
                tmp, ["-O0", "-dsuppress-uniques", "-ddump-parsed-ast",
                      "-c", "Dump.hs", "-o", "Dump.jar"])
            self.assertNotIn("unknown option", proc.stderr)
            self.assertEqual(proc.returncode, 0, proc.stderr)

    @unittest.skipUnless(_java_driver(), "java driver prefix missing; "
                         "set GHC_JVM_JAVA_DRIVER to the built launcher")
    def test_positive_warning_forwarded_on_success(self):
        # Positive (+): a success carrying a warning is the
        # boundary quiet mode must not erase -- the warning
        # reaches stderr verbatim while stdout stays empty.
        text = ("main :: IO ()\nmain = do\n"
                "  {-# COLUMN 1000 #-}print \"Hello\"  "
                "{-# NONEXISTENTPRAGMA #-}\n  print \"world\"\n")
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Warn.hs", text)
            proc = self._run_driver(tmp, ["-O0", "-c", "Warn.hs",
                                          "-o", "Warn.jar"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertIn("warning", proc.stderr)

    @unittest.skipUnless(_java_driver(), "java driver prefix missing; "
                         "set GHC_JVM_JAVA_DRIVER to the built launcher")
    def test_positive_clean_compile_stays_silent(self):
        # Positive (+): a valid warning-free module compiles with
        # byte-empty streams by default -- forwarding adds no
        # chatter of its own.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Foo.hs",
                   "module Foo where\nx = 1\n")
            proc = self._run_driver(tmp, ["-O0", "-c", "Foo.hs",
                                          "-o", "Foo.jar"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "")
            self.assertTrue((Path(tmp) / "Foo.jar").is_file())

    @unittest.skipUnless(_java_driver(), "java driver prefix missing; "
                         "set GHC_JVM_JAVA_DRIVER to the built launcher")
    def test_negative_unknown_option_still_refused(self):
        # Negative (-): a non-GHC-namespaced option is not a
        # passthrough -- it fails closed with exit 2, never
        # reaching the frontend.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Foo.hs",
                   "module Foo where\nx = 1\n")
            proc = self._run_driver(tmp, ["-c", "--frobnicate",
                                          "Foo.hs", "-o", "Foo.jar"])
            self.assertEqual(proc.returncode, 2)
            self.assertIn("unknown option", proc.stderr)

    @unittest.skipUnless(_java_driver(), "java driver prefix missing; "
                         "set GHC_JVM_JAVA_DRIVER to the built launcher")
    def test_negative_failure_stays_verbatim(self):
        # Negative (-): corrupt Haskell through the driver exits
        # with the frontend's own code and zero wrapper framing.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Bad.hs", "module Bad (a,,b) where\n")
            proc = self._run_driver(tmp, ["-O0", "-c", "Bad.hs",
                                          "-o", "Bad.jar"])
            self.assertEqual(proc.returncode, 1, proc)
            self.assertEqual(proc.stdout, "")
            self.assertIn("error", proc.stderr)
            for marker in ("Uncaught exception", "HasCallStack",
                           "failed: frontend exited", "--- stderr ---"):
                self.assertNotIn(marker, proc.stderr, marker)


class CompileOnlyRefDocSeamTest(unittest.TestCase):
    """INV-QUAL-007 ``+`` / ``-`` / regression triad for FIX-CLI3-FAST-C.

    Defect: compile-only (``-c``) compiled all 207 boot-archive
    documents on every invocation (``DriverPipeline`` passed them as
    positional compiler inputs), so ``-c`` timed out at 30s on
    ``BlockArguments``.  The fix emits user-only output against
    reference boot docs: ``Main --ref-doc`` (loaded for symbol
    resolution / Admission / agree, never Codegen), fresh-only
    validation, and a user-only output JAR.

    Follow-up defect (FIX-CLI3-1SEC-C): the ``--ref-doc`` loader still
    ran ``JstgOpt`` over all 207 boot snapshots on every ``-c``
    invocation (``compiler`` stage: 18.9s, 98.1% of wall time), so 4
    parallel workers still exceeded the 30s test timeout.  The fix
    loads only the references the fresh user documents can observe
    (``referencedModules`` + filename-module filter, custom filenames
    always load) and parses them without ``JstgOpt`` -- exact because
    every pass preserves the cross-module surface Admission/agree
    read.  The ``compiler`` stage drops below 2s.

    Regression leg: the ``--ref-doc`` seam stays wired end to end --
    reference docs join the compiler program but never the emitted
    user set, the ``-c`` lane validates fresh-only, and both driver
    lanes pass boot docs as references instead of positional inputs.

    Positive (+) leg: ``compiler_argv`` places reference docs as
    ``--ref-doc`` flags and keeps user docs positional; a module
    importing boot-library code (live) resolves and emits exactly its
    own entries.

    Negative (-) leg: reference docs never leak into the positional
    section, duplicate/corrupt/missing references fail closed
    deterministically, and an unknown import still refuses (proving
    resolution was not skipped to fake the speedup).
    """

    MAIN = REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "Main.java"
    PIPE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
            / "compiler" / "driver" / "DriverPipeline.java")
    VALIDATION = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                  / "compiler" / "driver" / "Validation.java")

    def test_regression_ref_doc_seam_wired_in_compiler(self):
        # Regression: the --ref-doc flag stays parsed and reference
        # docs stay program-only (resolution without emission).
        # Deleting either reopens the 207-module -c timeout.
        text = self.MAIN.read_text(encoding="utf-8")
        self.assertIn('"--ref-doc"', text)
        self.assertIn("refDocs", text)
        self.assertIn("never join", text)
        self.assertIn("userProgram", text)

    def test_regression_ref_docs_parse_only_no_optimizer(self):
        # Regression (FIX-CLI3-1SEC-C): reference docs are parsed but
        # never optimized. Skipping JstgOpt here is exact, not a
        # shortcut: every pass preserves the cross-module surface
        # Admission/agree read, and a reference document is never
        # emitted, so running the passes over all 207 snapshots (~19s)
        # bought nothing. Deleting the Reader.read-only fast path
        # reopens the 18.9s -c timeout.
        text = self.MAIN.read_text(encoding="utf-8")
        self.assertIn("return Reader.read(Files.readAllBytes(rp));", text)
        self.assertIn("never optimized", text)
        self.assertNotIn("JstgOpt.run(read, opt.spec, new OptCtx(refLint, 4))", text)

    def test_positive_ref_filtering_keeps_observable_refs(self):
        # Positive (+): only references the fresh user documents can
        # observe are loaded -- interface imports plus every module
        # named anywhere in the fresh documents -- while the user
        # documents themselves keep the full JstgOpt treatment.
        text = self.MAIN.read_text(encoding="utf-8")
        self.assertIn("referencedModules", text)
        self.assertIn("needed.contains(module)", text)
        self.assertIn("doc.iface().imports().keySet()", text)
        self.assertIn("d = JstgOpt.run(d, opt.spec, ctx);", text)

    def test_negative_unreferenced_refs_skipped_custom_names_load(self):
        # Negative (-): boot snapshots no fresh document names are
        # skipped by filename-derived module, but a filename that is
        # not shaped like <Module>.jstg.json (custom test fixtures)
        # always loads so no resolution can be filtered away.
        text = self.MAIN.read_text(encoding="utf-8")
        self.assertIn("REF_MODULE_RE", text)
        self.assertIn("module == null || needed.contains(module)", text)
        self.assertIn("always load", text)

    def test_regression_c_lane_validates_fresh_and_refs_boot(self):
        # Regression: the -c lane validates fresh-only and passes the
        # boot snapshot as reference documents; the link lane keeps
        # full validation with no references (exact legacy behavior).
        text = self.PIPE.read_text(encoding="utf-8")
        self.assertIn("Validation.validateFresh", text)
        self.assertIn("Validation.validateAll", text)
        self.assertIn("compileArgv(resources, staged, userDocs, bootDocs, false,", text)
        self.assertIn("compileArgv(resources, programJar, allDocs, List.of(), true,", text)
        vtext = self.VALIDATION.read_text(encoding="utf-8")
        self.assertIn("public static List<Path> validateFresh(", vtext)
        self.assertIn("freshDocs.size() + \" fresh documents\"", vtext)

    def test_regression_python_lane_uses_ref_argv(self):
        # Regression: the Python -c lane routes boot docs through
        # --ref-doc instead of positional inputs.
        text = (REPO / "scripts" / "ghc_jvm.py").read_text(encoding="utf-8")
        self.assertIn("def compiler_argv(", text)
        self.assertIn('"--ref-doc"', text)
        self.assertIn("compiler_argv(\n                exe, cp, str(building), user_docs,", text)

    def test_positive_ref_argv_layout(self):
        # Positive (+): valid reference docs become --ref-doc pairs
        # before --jar; user docs stay positional after --jar.
        argv = ghc_jvm.compiler_argv("java", "cp", "out.jar",
                                     ["u/Foo.jstg.json"],
                                     ["b/GHC.jstg.json", "b/Data.jstg.json"])
        self.assertIn("ghcjvm.compiler.Main", argv)
        jar = argv.index("--jar")
        self.assertEqual(argv[jar + 1], "out.jar")
        self.assertEqual(argv[jar + 2:], ["u/Foo.jstg.json"])
        head = argv[:jar]
        self.assertEqual(head.count("--ref-doc"), 2)
        self.assertIn("b/GHC.jstg.json", head)
        self.assertIn("b/Data.jstg.json", head)
        # Boundary: flag order tracks input order exactly.
        self.assertLess(head.index("b/GHC.jstg.json"),
                        head.index("b/Data.jstg.json"))

    def test_positive_empty_refs_preserve_legacy_argv(self):
        # Positive (+): with no reference docs the argv is byte-equal
        # to the historical link-lane shape (no --ref-doc anywhere).
        argv = ghc_jvm.compiler_argv("java", "cp", "out.jar", ["u/Foo.jstg.json"])
        self.assertNotIn("--ref-doc", argv)
        self.assertEqual(argv[-3:], ["--jar", "out.jar", "u/Foo.jstg.json"])

    def test_negative_refs_never_leak_positional(self):
        # Negative (-): even adversarial inputs (empty user list,
        # ref-looking user names) keep boot docs out of the positional
        # section after --jar.
        argv = ghc_jvm.compiler_argv("java", "cp", "out.jar", [],
                                     ["b/GHC.jstg.json"])
        jar = argv.index("--jar")
        self.assertEqual(argv[jar + 2:], [])
        self.assertIn("b/GHC.jstg.json", argv[:jar])

    def test_negative_corrupt_and_duplicate_refs_refused(self):
        # Negative (-): corrupt reference bytes and duplicate modules
        # fail closed with an attributed refusal, never silent output.
        text = self.MAIN.read_text(encoding="utf-8")
        self.assertIn('": " + e.getMessage()', text)
        self.assertIn("given twice", text)
        self.assertIn('"--ref-doc") && i + 1 < argv.length', text)

    def _run_driver(self, tmp, argv):
        launcher = os.environ.get("GHC_JVM_JAVA_DRIVER", "")
        self.assertTrue(launcher and Path(launcher).is_file(),
                        "java driver prefix missing; set GHC_JVM_JAVA_DRIVER")
        proc = subprocess.run([launcher, *argv], cwd=tmp,
                              capture_output=True, text=True,
                              timeout=600)
        return proc

    @unittest.skipUnless(os.environ.get("GHC_JVM_JAVA_DRIVER", ""),
                         "java driver prefix missing; "
                         "set GHC_JVM_JAVA_DRIVER to the built launcher")
    def test_live_positive_user_only_jar(self):
        # Positive (+) live: a module importing boot-library code
        # resolves against the reference snapshot and the -c JAR holds
        # exactly its own entries (one .class + one .link.json), with
        # zero boot-archive .class entries.
        import zipfile
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Foo.hs",
                   "module Foo where\nimport Data.Maybe\n"
                   "x = fromMaybe 1 Nothing\n")
            proc = self._run_driver(tmp, ["-O0", "-c", "Foo.hs",
                                         "-o", "Foo.jar"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "")
            names = zipfile.ZipFile(Path(tmp) / "Foo.jar").namelist()
            classes = [n for n in names if n.endswith(".class")]
            self.assertEqual(len(classes), 1, names)
            self.assertIn("Foo", classes[0])
            for n in names:
                self.assertNotIn("GHC/Internal", n, names)
                self.assertNotIn("GHC.Internal", n, names)

    @unittest.skipUnless(os.environ.get("GHC_JVM_JAVA_DRIVER", ""),
                         "java driver prefix missing; "
                         "set GHC_JVM_JAVA_DRIVER to the built launcher")
    def test_live_negative_unknown_import_still_refused(self):
        # Negative (-) live: an import absent from the reference
        # snapshot refuses loudly -- resolution is intact, not skipped
        # to fake the speedup.
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Foo.hs",
                   "module Foo where\nimport Does.Not.Exist\nx = 1\n")
            proc = self._run_driver(tmp, ["-O0", "-c", "Foo.hs",
                                         "-o", "Foo.jar"])
            self.assertNotEqual(proc.returncode, 0, proc)
            combined = proc.stdout + proc.stderr
            for marker in ("Uncaught exception", "HasCallStack"):
                self.assertNotIn(marker, combined, marker)


def _load_wrapper():
    spec = importlib.util.spec_from_file_location("jvm_unknown_java25_ghc",
                                                  SCRIPTS / "jvm_unknown_java25_ghc.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


class BaselineFlagsForwardingTest(unittest.TestCase):
    """INV-QUAL-007 ``+`` / ``-`` / regression triad for the upstream
    ``TEST_HC_OPTS`` baseline forwarding (WO-PIXEL-STDERR-FLAGS).

    The ``jvm-temurin`` matrix row passes 10 upstream diagnostic/lint
    flags; every lane must accept and forward them verbatim to the
    pinned frontend (which validates them loudly), never reject them
    as unknown options.

    Regression: each baseline flag (and all 10 at once) parses past
    ``executable_command`` to tool discovery (never
    ``unrecognized arguments``); the Java ``SourceDriver`` CLI accepts
    every one through its GHC-namespaced rule; the thin wrapper passes
    them through verbatim.

    Positive (+): valid combinations (``-c``/``-O0`` plus baseline
    plus extra ``-X``/``-W`` test flags) parse, and
    ``executable_frontend_argv`` places the extras verbatim after the
    opt level (empty extras keep the legacy argv byte-identical).

    Negative (-): unknown non-GHC-namespaced options (``--frobnicate``,
    ``-Zbogus``, ``--make``) still fail closed with exit 2.
    """

    BASELINE = [
        "-fshow-warning-groups",
        "-fno-diagnostics-show-caret",
        "-fprint-error-index-links=never",
        "-fdiagnostics-color=never",
        "-fno-warn-missed-specialisations",
        "-fno-dump-with-ways",
        "-Werror=compat",
        "-dno-debug-output",
        "-dcore-lint",
        "-dstg-lint",
    ]

    def _call(self, tmp, argv, ghc_jvm_home="/nonexistent-home"):
        with mock.patch.dict(os.environ, {"GHC_JVM_HOME": ghc_jvm_home}):
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                try:
                    rc = ghc_jvm.executable_command(argv)
                except SystemExit as e:
                    rc = e.code
        return rc, out.getvalue(), err.getvalue()

    def _hs(self, tmp, name="Foo.hs", text="module Foo where\nx = 1\n"):
        return _write(Path(tmp) / name, text)

    def test_regression_each_baseline_flag_parses(self):
        # Regression: the exact WO-PIXEL-STDERR-FLAGS shape -- before
        # the fix argparse died on every -f/-W/-d flag with
        # "unrecognized arguments" (exit 2). Now each flag parses and
        # the call reaches tool discovery instead.
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for flag in self.BASELINE:
                with self.subTest(flag=flag):
                    rc, out, err = self._call(tmp, ["-c", flag, str(src)])
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err)
                    self.assertIn("is missing", err)

    def test_regression_all_baseline_flags_at_once(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, out, err = self._call(tmp, ["-c", "-O0", *self.BASELINE,
                                           str(src)])
            self.assertEqual(rc, 2)
            self.assertNotIn("unrecognized arguments", err)
            self.assertIn("is missing", err)

    def test_regression_java_driver_accepts_every_baseline_flag(self):
        # Regression (source idiom, always runs): the Java lane's
        # GHC-namespaced rule must cover every baseline flag, or the
        # matrix row goes red with "unknown option" at the Java CLI.
        text = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "SourceDriver.java").read_text(
                    encoding="utf-8")
        for prefix in ("-d", "-f", "-W", "-X"):
            self.assertIn('arg.startsWith("%s")' % prefix, text, prefix)
        for flag in self.BASELINE:
            self.assertTrue(flag.startswith(("-d", "-f", "-W", "-X")),
                            flag)

    def test_regression_wrapper_forwards_baseline_verbatim(self):
        # Regression: the thin wrapper passes the full rest vector
        # (baseline included) to the shared operation untouched.
        mod = _load_wrapper()
        seen = {}

        class FakeShared:
            def executable_command(self, rest):
                seen["rest"] = list(rest)
                return 0

        argv = ["-c", "-O0", *self.BASELINE, "Foo.hs", "-o", "Foo.jar"]
        with mock.patch.object(mod, "find_shared",
                               return_value=Path("/x")), \
                mock.patch.object(mod, "load_shared",
                                  return_value=FakeShared()):
            rc = mod.main(argv)
        self.assertEqual(rc, 0)
        self.assertEqual(seen["rest"], argv)

    def test_positive_combinations_parse_and_forward_in_order(self):
        # Positive (+): valid combinations of -c/-O0, the baseline,
        # and extra per-test -X/-W flags parse, and the frontend argv
        # carries them verbatim right after the opt level.
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            argv = ["-c", "-O0", *self.BASELINE, "-XBlockArguments",
                    "-Wunused-binds", str(src)]
            rc, out, err = self._call(tmp, argv)
            self.assertEqual(rc, 2)
            self.assertNotIn("unrecognized arguments", err)
        args = argparse.Namespace(
            opt="-O0", verbose=False,
            extra_frontend_args=[*self.BASELINE, "-XBlockArguments"])
        tools = {"frontend": Path("/fe/ghc-jvm-frontend")}
        src_p, tmp_p = Path("/w/Foo.hs"), Path("/w/tmp")
        argv = ghc_jvm.executable_frontend_argv(args, tools, src_p, tmp_p)
        self.assertEqual(argv[:3],
                         ["/fe/ghc-jvm-frontend", "--jstg-out", "/w/tmp/jstg"])
        self.assertEqual(argv[3], "-O0")
        self.assertEqual(argv[4:4 + len(self.BASELINE)], self.BASELINE)
        self.assertEqual(argv[4 + len(self.BASELINE)], "-XBlockArguments")
        self.assertIn("-no-link", argv)
        self.assertLess(argv.index("-XBlockArguments"), argv.index("-no-link"))
        self.assertEqual(argv[-3:], ["-i/w", "/w/Foo.hs", "-v0"])

    def test_positive_empty_extras_keep_legacy_argv(self):
        # Positive (+) boundary: with no extras the frontend argv is
        # byte-identical to the historical shape (forwarding adds no
        # chatter of its own).
        args = argparse.Namespace(opt="-O1", verbose=False)
        tools = {"frontend": Path("/fe/ghc-jvm-frontend")}
        argv = ghc_jvm.executable_frontend_argv(
            args, tools, Path("/w/Foo.hs"), Path("/w/tmp"))
        self.assertEqual(argv, ["/fe/ghc-jvm-frontend", "--jstg-out",
                                "/w/tmp/jstg", "-O1", "-no-link",
                                "-outputdir", "/w/tmp/ghc", "-i/w",
                                "/w/Foo.hs", "-v0"])

    def test_negative_unknown_options_still_refused(self):
        # Negative (-): non-GHC-namespaced options are not
        # passthrough -- they fail closed with exit 2, never reach
        # the frontend, and never ride the extra-args lane.
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for argv in (["--frobnicate", str(src)],
                         ["-c", "-Zbogus", str(src)],
                         ["-c", "--make", str(src)],
                         ["-c", "--target", str(src)]):
                with self.subTest(argv=argv):
                    rc, out, err = self._call(tmp, argv)
                    self.assertEqual(rc, 2)
                    self.assertIn("unrecognized arguments", err)


if __name__ == "__main__":
    unittest.main()
