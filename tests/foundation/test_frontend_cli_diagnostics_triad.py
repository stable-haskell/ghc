# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for WO-STDERR-FRONTEND-DIAGNOSTICS (2C).

Defect (frontend half of WO-STDERR-FRONTEND-GAP): ``frontend/app/Main.hs``
dropped GHC's command-line diagnostics. Dynamic flag warnings (e.g. the
testsuite ``driver:T11429a/c`` unrecognised-warning-flag golden) were
silently discarded instead of printed, and dash-led leftovers fell through
GHC's lenient ``parseDynamicFlags`` into ``guessTarget`` and died as
``Uncaught exception ... HasCallStack`` instead of GHC's ``unrecognised
flag`` error with ``did you mean`` suggestions (testsuite
``driver/should_fail:T11789a``, ``driver:T7130``, ``driver:json_dump``).

The fix replicates the ``ghc`` binary's command-line error pipeline with
GHC's own functions: ``printOrThrowDiagnostics`` (the same call
``ghc/Main.hs`` makes -- warnings print, ``-Werror``-valued warnings
throw ``SourceError`` for the existing handler, exactly like ``ghc``),
``refuseUnknownFlags`` (dash-led leftovers refused via ``UsageError``
with GHC's own ``flagSuggestions`` over ``allNonDeprecatedFlags``, so
suggestions can never drift from the flag table), and
``onGhcCommandError`` (``UsageError``/``CmdLineError`` throws render
through ``GHC.defaultErrorHandler``-compatible framing at GHC's
``ghc`` command-line-error location; exit status stays 1, like
``ghc``).

No oracle or normalizer is touched: expectations pin frontend behavior
against pinned-GHC ground truth (``ghc`` probes, testsuite ``.stderr``
goldens compare byte-identically after normalization).

Regression leg: the exact failing-first repro -- an unknown dash-led
flag -- no longer dies as ``Uncaught exception ... HasCallStack``; the
refusal runs before ``guessTarget``, and the diagnostics wiring stays
present in source.

Positive (+) leg: valid boundary inputs behave exactly -- a valid
module still compiles quietly with exit 0, and a flag warning prints
through the session logger (exit 0) instead of being dropped.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- unknown flags exit 1 with GHC's ``unrecognised
flag`` wording, ``-Werror`` turns the warning into exit 1, and a bare
``-I`` (like ``-j0``) keeps GHC's message and ``Usage`` trailer with
exit 1, located exactly like the ``ghc`` binary (``on the
commandline`` via the call-site span; WO-11-4A). Zero crashes, zero
``HasCallStack`` backtraces, zero faked passes.
"""

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"

MAIN = REPO / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs"

CRASH_MARKERS = ("Uncaught exception", "HasCallStack",
                 "failed: frontend exited", "--- stderr ---")


def _frontend():
    """The frontend binary under test (``GHC_JVM_FRONTEND`` override)."""
    return Path(os.environ.get("GHC_JVM_FRONTEND", str(FRONTEND)))


def _frontend_available():
    fe = _frontend()
    return fe.is_file() and os.access(fe, os.X_OK)


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


def _ghc_libdir_args():
    """``--ghc-libdir`` prefix for development-build frontends.

    Installed frontends wire their libdir via ``Paths``; a freshly
    compiled binary needs the explicit flag, supplied through
    ``GHC_JVM_GHC_LIBDIR`` (a pinned ``ghc --print-libdir``). Empty
    by default, so the argv stays byte-identical to the other
    frontend-binary legs when no dev libdir is configured.
    """
    libdir = os.environ.get("GHC_JVM_GHC_LIBDIR", "")
    if libdir:
        return ["--ghc-libdir", libdir]
    return []


def _run_frontend(tmp, name="Foo.hs",
                  text="module Foo where\nx = 1\n", extra=("-v0",)):
    src = _write(Path(tmp) / name, text)
    jstg = Path(tmp) / "jstg"
    feout = Path(tmp) / "fe"
    argv = [str(_frontend()), *_ghc_libdir_args(),
            "--jstg-out", str(jstg), "-O0",
            "-no-link", *extra, "-outputdir", str(feout), str(src)]
    proc = subprocess.run(argv, cwd=tmp, capture_output=True,
                          text=True, timeout=300)
    return proc, jstg


class FrontendDiagnosticsRegressionTest(unittest.TestCase):
    """Regression: the GHC diagnostics pipeline stays wired in source.

    The exact failing-first repro (an unknown dash-led flag dying as
    ``Uncaught exception ... HasCallStack`` out of ``guessTarget``)
    is replayed live in the negative leg below; these pins keep the
    repaired pipeline -- print, refuse, render -- from regressing to
    the silent lenient parse.
    """

    def test_regression_pipeline_wired_in_source(self):
        text = MAIN.read_text(encoding="utf-8")
        for marker in ("refuseUnknownFlags", "onGhcCommandError",
                       "printOrThrowDiagnostics", "flagSuggestions",
                       "allNonDeprecatedFlags", "initDiagOpts",
                       "initPrintConfig", "handleGhcException",
                       "throwGhcException",
                       "Note [Frontend GHC command-line diagnostics]",
                       "See Note [Frontend GHC command-line diagnostics]"):
            self.assertIn(marker, text, marker)

    def test_regression_refusal_precedes_target_guessing(self):
        # Regression: the refusal must run on the raw leftovers
        # before ``guessTarget`` turns an unknown flag into a
        # crash -- deleting or reordering it reopens the pre-fix
        # ``Uncaught exception`` exit.
        text = MAIN.read_text(encoding="utf-8")
        self.assertLess(text.index("refuseUnknownFlags (map unLoc files)"),
                        text.index("guessTarget"))

    def test_regression_exit_status_contract_documented(self):
        # Regression: the 0/1/2 contract (0 success, 1 compilation
        # failed, 2 usage error) stays documented at the top of the
        # frontend so a later refactor cannot silently renumber the
        # driver-visible exits.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("1 compilation failed; 2 usage error", text)
        self.assertIn("ExitFailure 2", text)


class FrontendDiagnosticsPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid inputs behave exactly like ``ghc``.

    Boundary: a valid module compiles quietly (the empty-warnings
    path prints nothing), and a dynamic flag warning prints through
    the session logger instead of being dropped.
    """

    def test_positive_render_locations_pinned_in_source(self):
        # Positive (+): GHC's own command-line-error locations are
        # pinned -- ``ProgramError`` carries no prefix,
        # ``CmdLineError`` is located at ``<command line>``, and
        # every other command-line condition at ``ghc`` -- so the
        # rendering can never drift from ``GHC.defaultErrorHandler``.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn('"ghc: "', text)
        self.assertIn('"<command line>: "', text)
        self.assertIn('"did you mean one of:\\n"', text)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_valid_module_compiles_quietly(self):
        # Positive (+): the valid boundary -- empty flag warnings
        # print nothing, exit 0, and the JSTG document is written.
        with tempfile.TemporaryDirectory() as tmp:
            proc, jstg = _run_frontend(tmp)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "")
            self.assertTrue((jstg / "Foo.jstg.json").is_file())

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_flag_warning_prints_like_ghc(self):
        # Positive (+): the dropped-warning fix -- testsuite
        # ``driver:T11429a/c`` shape: enabling
        # ``-Wunrecognised-warning-flags`` and passing an unknown
        # ``-Wfoobar`` prints the warning (exit 0), exactly like the
        # ``ghc`` binary whose ``printOrThrowDiagnostics`` call this
        # mirrors.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-Wunrecognised-warning-flags", "-Wfoobar"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("arning flag", proc.stderr)
            self.assertIn("on the commandline: warning", proc.stderr)
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, proc.stdout + proc.stderr,
                                 marker)


class FrontendDiagnosticsNegativeTest(unittest.TestCase):
    """Negative (-) leg: adversarial command lines fail closed.

    Unknown flags, error-valued warnings, and malformed flag shapes
    exit 1 with GHC's wording -- never a crash, never a faked pass.
    The unknown-flag leg replays the exact failing-first repro of
    this defect (pre-fix: ``Uncaught exception ... HasCallStack``).
    """

    def test_negative_usage_error_wired_in_source(self):
        # Negative (-): unknown dash-led leftovers throw
        # ``UsageError`` (exit 1 via ``onGhcCommandError``), never a
        # silent skip or a usage-exit-2 misreport.
        text = MAIN.read_text(encoding="utf-8")
        self.assertIn("throwGhcException (UsageError", text)
        self.assertIn('"unrecognised flag: "', text)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_unknown_flag_refused_with_ghc_wording(self):
        # Negative (-) + regression: the failing-first repro --
        # ``--frobnicate`` used to die as ``Uncaught exception ...
        # HasCallStack`` out of ``guessTarget``. Now it exits 1
        # with GHC's ``unrecognised flag`` wording.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(tmp, extra=("--frobnicate",))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn("unrecognised flag: --frobnicate", proc.stderr)
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, proc.stdout + proc.stderr,
                                 marker)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_werror_turns_warning_into_exit_1(self):
        # Negative (-): an error-valued warning throws
        # ``SourceError`` for the existing handler -- exit 1 with
        # the standard GHC diagnostic, exactly like ``ghc -Werror``.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-Werror", "-Wunrecognised-warning-flags",
                            "-Wfoobar"))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn("arning flag", proc.stderr)
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, proc.stdout + proc.stderr,
                                 marker)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_bare_include_flag_keeps_ghc_wording(self):
        # Negative (-): a bare ``-I`` is GHC's own missing-argument
        # condition (``Prefix`` never consumes): GHC logs the error
        # itself and aborts before compilation, so the message and
        # ``Usage`` trailer match the ``ghc`` binary with exit 1 --
        # the driver never invents wording for a condition GHC
        # defines. The location prefix is byte-identical too (``on
        # the commandline`` via the call-site span; WO-11-4A).
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(tmp, extra=("-I",))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn("ghc: on the commandline: "
                          "missing argument for flag: -I", proc.stderr)
            self.assertIn("Usage:", proc.stderr)
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, proc.stdout + proc.stderr,
                                 marker)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_j0_reports_ghc_syntax_error(self):
        # Negative (-): ``-j0`` is GHC's own malformed-integer
        # condition (``OptIntSuffix`` needs ``n > 0``): same
        # logged-error shape as the bare-``-I`` leg -- GHC's message
        # and ``Usage`` trailer with exit 1, location prefix
        # byte-identical (``on the commandline``; WO-11-4A).
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(tmp, extra=("-j0",))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn("ghc: on the commandline: "
                          "Syntax: -j[n] where n > 0", proc.stderr)
            self.assertIn("Usage:", proc.stderr)
            for marker in CRASH_MARKERS:
                self.assertNotIn(marker, proc.stdout + proc.stderr,
                                 marker)


if __name__ == "__main__":
    unittest.main()
