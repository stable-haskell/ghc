# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for WO-12-2C.

Defect: the JVM frontend printed dynamic flag warnings through the
pre-parse session logger instead of a post-parse logger, so two
testsuite pixel rows diverged from stock ``ghc`` while the warning
text itself stayed correct:

* ``rename:T17244A``: under ``-fshow-warning-groups`` the warn-group
  suffix (``(in -Wdefault)``) went missing -- the ``log_show_warn_groups``
  switch lives in the logger's ``LogFlags``, which only
  ``initLogFlags`` of the post-parse ``DynFlags`` sets.
* ``driver:json2``: under ``-ddump-json``/``-fdiagnostics-as-json``
  warnings stayed text -- the ``log_diagnostics_as_json`` switch
  lives in the same ``LogFlags``.

Root cause: ``frontend/app/Main.hs`` called
``printOrThrowDiagnostics (hsc_logger env0) ...`` with the session
logger captured before ``parseDynamicFlags``. The ``ghc`` binary
refreshes it first (``setLogFlags logger (initLogFlags dflags)``
before ``printOrThrowDiagnostics`` in ``ghc/Main.hs``); the frontend
now does exactly the same through the public ``GHC.Utils.Logger``
/ ``GHC.Driver.Config.Logger`` API. No diagnostic is rewritten, so
the rendering can never drift from the flag table.

Regression leg: the exact failing-first repro -- an unrecognized
warning flag under ``-fshow-warning-groups`` and under
``-fdiagnostics-as-json`` -- is replayed live and compared verbatim
(byte-identical stderr and exit code) against the pinned-GHC
oracle, and the post-parse logger wiring is pinned in source.

Positive (+) leg: valid boundary and real-corpus inputs behave
exactly -- a valid module compiles quietly with the group switch
armed, ``-Werror=unrecognised-warning-flags`` keeps the GHC error
prefix with exit 1, and ``-ddump-json`` emits valid GHC-aligned JSON
diagnostic lines.

Negative (-) leg: corrupt and adversarial inputs fail closed
deterministically -- a malformed JSON flag value
(``-fdiagnostics-as-json=yes``) and unknown flags (with ``-Werror``
armed) refuse with GHC's ``unrecognised flag`` wording plus the
``Usage`` trailer and exit 1, and an error-valued warning under
``-fdiagnostics-as-json`` falls back to GHC's text error shape with
exit 1. Zero crashes, zero ``HasCallStack`` backtraces, zero faked
passes.
"""

import json
import os
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
MAIN = REPO / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs"

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

CRASH_MARKERS = ("Uncaught exception", "HasCallStack",
                 "failed: frontend exited", "--- stderr ---")

WARNING_LINE = ("on the commandline: warning: [GHC-93741] "
                "[-Wunrecognised-warning-flags]")
WARNING_GROUP_LINE = ("on the commandline: warning: [GHC-93741] "
                      "[-Wunrecognised-warning-flags (in -Wdefault)]")
WARNING_BODY = "unrecognised warning flag: -Wfoobar"
WERROR_GROUP_LINE = ("on the commandline: error: [GHC-93741] "
                     "[-Wunrecognised-warning-flags, "
                     "Werror=unrecognised-warning-flags]")


def _frontend():
    """The frontend binary under test (``GHC_JVM_FRONTEND`` override)."""
    return Path(os.environ.get("GHC_JVM_FRONTEND", str(FRONTEND)))


def _frontend_available():
    fe = _frontend()
    return fe.is_file() and os.access(fe, os.X_OK)


def _oracle():
    """The pinned-GHC oracle (``PINNED_GHC`` override)."""
    return Path(os.environ.get("PINNED_GHC", str(DEFAULT_GHC)))


def _oracle_available():
    ghc = _oracle()
    return ghc.is_file() and os.access(ghc, os.X_OK)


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


def _run_oracle(tmp, src, extra):
    """Run the pinned-GHC oracle over the same flags (``-v0`` quiet)."""
    outdir = Path(tmp) / "ghcout"
    outdir.mkdir(parents=True, exist_ok=True)
    argv = [str(_oracle()), "-v0", "-no-link", *extra,
            "-outputdir", str(outdir), str(src)]
    return subprocess.run(argv, cwd=tmp, capture_output=True,
                          text=True, timeout=300)


def _assert_no_crash(test, proc):
    blob = proc.stdout + proc.stderr
    for marker in CRASH_MARKERS:
        test.assertNotIn(marker, blob, marker)


class FlagWarningPostParseLoggerRegressionTest(unittest.TestCase):
    """Regression: the post-parse logger stays wired and verbatim.

    The exact failing-first repro (the ``rename:T17244A`` group
    suffix and the ``driver:json2`` JSON shape going missing on an
    unrecognized warning flag) is replayed live below; these pins
    keep the repaired pipeline -- refresh the logger from the
    post-parse ``DynFlags``, then print -- from regressing to the
    pre-parse session logger.
    """

    def test_regression_post_parse_logger_pinned_in_source(self):
        text = MAIN.read_text(encoding="utf-8")
        for marker in ("setLogFlags (hsc_logger env0) (initLogFlags df1)",
                       "printOrThrowDiagnostics logger1",
                       "Note [Flag warnings use the post-parse logger]",
                       "import GHC.Driver.Config.Logger (initLogFlags)",
                       "import GHC.Utils.Logger (setLogFlags)"):
            self.assertIn(marker, text, marker)

    def test_regression_logger_refresh_precedes_print(self):
        # Regression: the refresh must feed the print -- printing
        # with the pre-parse session logger reopens the missing
        # group-suffix / missing-JSON divergence on every flag
        # warning.
        text = MAIN.read_text(encoding="utf-8")
        self.assertLess(text.index("setLogFlags (hsc_logger env0)"),
                        text.index("printOrThrowDiagnostics logger1"))

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_regression_warn_group_suffix_matches_ghc(self):
        # Regression (rename:T17244A): the failing-first repro --
        # ``-fshow-warning-groups`` must add the ``(in -Wdefault)``
        # suffix to the flag warning, verbatim like the ``ghc``
        # binary (pre-fix: the suffix went missing).
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-v0", "-Wunrecognised-warning-flags",
                            "-fshow-warning-groups", "-Wfoobar"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertIn(WARNING_GROUP_LINE, proc.stderr)
            self.assertIn(WARNING_BODY, proc.stderr)
            _assert_no_crash(self, proc)
            if _oracle_available():
                src = Path(tmp) / "Foo.hs"
                oracle = _run_oracle(
                    tmp, src, ("-v0", "-Wunrecognised-warning-flags",
                               "-fshow-warning-groups", "-Wfoobar"))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertEqual(oracle.stderr, proc.stderr)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_regression_json_warning_matches_ghc(self):
        # Regression (driver:json2): the failing-first repro --
        # ``-fdiagnostics-as-json`` must render the flag warning as
        # GHC's JSON diagnostic object, verbatim like the ``ghc``
        # binary (pre-fix: the warning stayed text).
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-v0", "-Wunrecognised-warning-flags",
                            "-fdiagnostics-as-json", "-Wfoobar"))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            payload = json.loads(proc.stderr)
            self.assertEqual(payload["severity"], "Warning")
            self.assertEqual(payload["code"], 93741)
            self.assertIn(WARNING_BODY, payload["message"][0])
            _assert_no_crash(self, proc)
            if _oracle_available():
                src = Path(tmp) / "Foo.hs"
                oracle = _run_oracle(
                    tmp, src, ("-v0", "-Wunrecognised-warning-flags",
                               "-fdiagnostics-as-json", "-Wfoobar"))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertEqual(oracle.stderr, proc.stderr)


class FlagWarningPostParseLoggerPositiveTest(unittest.TestCase):
    """Positive (+) leg: valid boundary and real-corpus inputs.

    Valid modules and valid flag values keep GHC-aligned
    groups/JSON rendering: quiet compilation with the group switch
    armed, the ``-Werror=``-valued error shape with its group-aware
    flag list, and ``-ddump-json`` diagnostic lines that parse as
    JSON.
    """

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_valid_module_compiles_quietly(self):
        # Positive (+): the valid boundary -- a plain module
        # compiles quietly with the group switch armed (the
        # empty-warnings path prints nothing), exit 0, and the JSTG
        # document is written.
        with tempfile.TemporaryDirectory() as tmp:
            proc, jstg = _run_frontend(
                tmp,
                text=("module Bar (answer) where\n"
                      "answer :: Int\n"
                      "answer = 42\n"),
                name="Bar.hs",
                extra=("-v0", "-fshow-warning-groups",))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout, "")
            self.assertEqual(proc.stderr, "")
            self.assertTrue((jstg / "Bar.jstg.json").is_file())

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_werror_equals_variant_keeps_ghc_shape(self):
        # Positive (+): the valid ``-Werror=`` boundary -- the
        # error-valued flag warning keeps GHC's error prefix and
        # group-aware flag list with exit 1, exactly like ``ghc``
        # (valid flag value, error severity).
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-v0", "-Werror=unrecognised-warning-flags",
                            "-fshow-warning-groups", "-Wfoobar"))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn(WERROR_GROUP_LINE, proc.stderr)
            self.assertIn(WARNING_BODY, proc.stderr)
            _assert_no_crash(self, proc)
            if _oracle_available():
                src = Path(tmp) / "Foo.hs"
                oracle = _run_oracle(
                    tmp, src, ("-v0", "-Werror=unrecognised-warning-flags",
                               "-fshow-warning-groups", "-Wfoobar"))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertEqual(oracle.stderr, proc.stderr)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_positive_ddump_json_lines_are_valid_json(self):
        # Positive (+): the valid ``-ddump-json`` boundary -- every
        # emitted line parses as JSON and the flag warning carries
        # its GHC diagnostic code, exactly like the ``ghc`` binary.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-v0", "-Wunrecognised-warning-flags",
                            "-ddump-json", "-Wfoobar"))
            # Note: ``-ddump-json`` streams its JSON dump objects to
            # stdout (like the ``ghc`` binary), not stderr.
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stderr, "")
            lines = [line for line in proc.stdout.splitlines() if line]
            self.assertTrue(lines, proc.stdout)
            payloads = [json.loads(line) for line in lines]
            self.assertTrue(any("GHC-93741" in str(payload)
                                for payload in payloads),
                            proc.stdout)
            _assert_no_crash(self, proc)
            if _oracle_available():
                src = Path(tmp) / "Foo.hs"
                oracle = _run_oracle(
                    tmp, src, ("-v0", "-Wunrecognised-warning-flags",
                               "-ddump-json", "-Wfoobar"))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertEqual(oracle.stderr, proc.stderr)
                self.assertEqual(oracle.stdout, proc.stdout)


class FlagWarningPostParseLoggerNegativeTest(unittest.TestCase):
    """Negative (-) leg: corrupt and adversarial inputs fail closed.

    Malformed flag values, unknown flags (including with ``-Werror``
    armed), and error-valued warnings under the JSON switch refuse
    or fall back with GHC's own wording -- exit 1, the ``Usage``
    trailer where GHC prints one, never a crash, never a faked
    pass, and never JSON where GHC itself emits text.
    """

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_malformed_json_flag_value_refused(self):
        # Negative (-): the malformed boundary -- a ``=value``
        # suffix on the boolean JSON switch is not a flag GHC
        # defines, so it refuses with GHC's ``unrecognised flag``
        # wording and the ``Usage`` trailer, exit 1.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-v0", "-fdiagnostics-as-json=yes",))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn("unrecognised flag: -fdiagnostics-as-json=yes",
                          proc.stderr)
            self.assertIn("Usage:", proc.stderr)
            self.assertNotIn("{", proc.stderr.splitlines()[0])
            _assert_no_crash(self, proc)
            if _oracle_available():
                src = Path(tmp) / "Foo.hs"
                oracle = _run_oracle(
                    tmp, src, ("-v0", "-fdiagnostics-as-json=yes",))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertIn("unrecognised flag: -fdiagnostics-as-json=yes",
                              oracle.stderr)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_unknown_flag_with_werror_refused(self):
        # Negative (-): the adversarial boundary -- an unknown
        # ``-f`` flag with ``-Werror`` armed still refuses through
        # the unknown-flag path (never reinterpreted as a warning),
        # exit 1 with GHC's wording.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-v0", "-Werror", "-fno-such-flag"))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn("unrecognised flag: -fno-such-flag",
                          proc.stderr)
            self.assertIn("Usage:", proc.stderr)
            _assert_no_crash(self, proc)
            if _oracle_available():
                src = Path(tmp) / "Foo.hs"
                oracle = _run_oracle(tmp, src, ("-v0", "-Werror",
                                                "-fno-such-flag"))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertEqual(oracle.stderr, proc.stderr)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_werror_under_json_falls_back_to_text(self):
        # Negative (-): an error-valued warning under
        # ``-fdiagnostics-as-json`` throws ``SourceError`` for the
        # existing handler, which renders GHC's text error shape
        # (exactly like ``ghc`` -- no JSON envelope survives the
        # error path), exit 1.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(
                tmp, extra=("-v0", "-Werror", "-Wunrecognised-warning-flags",
                            "-fdiagnostics-as-json", "-Wfoobar"))
            self.assertEqual(proc.returncode, 1, proc)
            self.assertIn("on the commandline: error: [GHC-93741]",
                          proc.stderr)
            self.assertIn(WARNING_BODY, proc.stderr)
            _assert_no_crash(self, proc)
            if _oracle_available():
                src = Path(tmp) / "Foo.hs"
                oracle = _run_oracle(
                    tmp, src, ("-v0", "-Werror", "-Wunrecognised-warning-flags",
                               "-fdiagnostics-as-json", "-Wfoobar"))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertEqual(oracle.stderr, proc.stderr)

    @unittest.skipUnless(_frontend_available(),
                         "frontend binary missing; run `make frontend` "
                         "or set GHC_JVM_FRONTEND")
    def test_negative_invalid_werror_group_stays_warning(self):
        # Negative (-): the invalid ``-Werror=`` group value is
        # itself an unrecognised warning flag -- GHC warns (exit 0)
        # rather than crashing or silently accepting it, and the
        # frontend renders that warning verbatim.
        with tempfile.TemporaryDirectory() as tmp:
            proc, _ = _run_frontend(tmp, extra=("-v0", "-Werror=foobar",))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("unrecognised warning flag: -Werror=foobar",
                          proc.stderr)
            _assert_no_crash(self, proc)
            if _oracle_available():
                src = Path(tmp) / "Foo.hs"
                oracle = _run_oracle(tmp, src, ("-v0", "-Werror=foobar",))
                self.assertEqual(oracle.returncode, proc.returncode)
                self.assertEqual(oracle.stderr, proc.stderr)


if __name__ == "__main__":
    unittest.main()

