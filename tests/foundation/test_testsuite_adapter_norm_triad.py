# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: testsuite-adapter normalization (slot7).

Covers the three clean testsuite-adapter issues from ``job-0036``
(``s1/3``), ``job-0074`` (``s2/3``), and ``job-0092``
(``stock-stable-ghc``):

* regression: the installed CLI's fixed failure wrapper
  (``source-to-jar refused: frontend failed: ProcExit <N>`` +
  ``--- stderr ---``, pinned by
  ``tests/e2e/test_native_cli_frontend_checks.py``) is stripped from
  the adapter's stderr before the upstream driver compares it against
  golden ``.stderr`` files (``1,895`` ``should_fail`` stderr
  mismatches); the job-0092 ``/nix/store/<hash>-hadrian-source``
  checkout path no longer trips the zero-Hadrian/Cabal guard; and
  jar-backend ``ghc-pkg`` resolution never returns ``""`` (the
  ``Command ' field array library-dirs`` exit-127 shape);
* positive (``+``): diagnostics (empty, genuine GHC text, multi-digit
  ``ProcExit`` codes) survive normalization byte-identically, exit
  codes and stdout pass through, store-checkout and ``bkpcabal01``
  argv pass the guard, and an explicit valid ``--ghc-pkg`` is trusted
  verbatim for jar runs;
* negative (``-``): near-miss wrappers (missing separator, wrong
  prefix, mid-stream mention, non-numeric code) pass through
  untouched; genuine Hadrian/Cabal tool tokens
  (``/opt/cabal/bin/ghc``, ``hadrian-ghc-pkg``,
  ``/tmp/hadrian-wrapper/timeout``, bare ``hadrian``,
  ``--with-cabal``) stay refused; an invalid explicit ``--ghc-pkg``
  fails closed at selection time.

No upstream ``.T``/golden/normalizer is touched (INV-TEST-001..003):
diagnostic bytes and exit codes are asserted intact, and only the
fixed wrapper chrome is ever removed.
"""

import importlib.util
import os
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


adapter = _load("ghc_testsuite_compiler_adapter")
runner = _load("run_upstream_runtests")

# Exact pinned CLI failure bytes (see
# tests/e2e/test_native_cli_frontend_checks.py::_syntax_refused): these
# must keep passing there unchanged, while the testsuite adapter
# strips exactly the two-line wrapper before the driver golden-compare.
PINNED_FAILURE_STDERR = (
    b"source-to-jar refused: frontend failed: ProcExit 1\n"
    b"--- stderr ---\n"
    b"Main.hs: parse error\n"
)
PINNED_DIAGNOSTIC = b"Main.hs: parse error\n"

_STORE_SRC = "/nix/store/2xqn6zk9cvyhziyj1xmm8xsb1zl308dn-hadrian-source"

_FACTS = {
    "platform": "jvm-unknown-java25", "os": "java", "arch": "jvm",
    "wordsize": "64", "windows": False, "darwin": False, "have_ncg": False,
    "have_interp": False, "unregisterised": False, "have_rts_linker": False,
    "ghc_dynamic": False, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": False, "threaded_rts": False,
    "dynamic_rts": False, "target_has_smp": False,
    "tables_next_to_code": False, "leading_underscore": False,
    "libdir": "", "stage": "0",
}

_TOOLS = {"ghc_pkg": "/tmp/fake-ghc-pkg", "timeout_prog": "/tmp/fake-timeout",
          "cross": False, "target_wrapper": "", "haddock": "",
          "hp2ps": "", "hpc": "", "gs": "", "have_gdb": False,
          "have_readelf": False, "have_fast_bignum": False}


def _fake_tree(root, name="ghc-src"):
    """Minimal ``--ghc-src`` tree (driver + config + one test dir)."""
    src = root / name
    (src / "testsuite" / "driver").mkdir(parents=True)
    (src / "testsuite" / "driver" / "runtests.py").write_text(
        "# driver\n", encoding="utf-8")
    (src / "testsuite" / "config").mkdir(parents=True)
    (src / "testsuite" / "config" / "ghc").write_text(
        "# config\n", encoding="utf-8")
    (src / "testsuite" / "tests").mkdir(parents=True)
    return src


def _args(src, root, extra=()):
    args = runner.parse_args(
        ["--ghc-src", str(src), "--hc", "/tmp/fake-hc",
         "--ghc-pkg", "/tmp/fake-ghc-pkg",
         "--junit", str(root / "j.xml"),
         "--summary-file", str(root / "s.txt")] + list(extra))
    args.always_flags = "FLAGS"
    args.config_file = str(src / "testsuite" / "config" / "ghc")
    return args


def _exe(path, body="#!/bin/sh\nexit 0\n"):
    path.write_text(body, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _clear_tool_env():
    # NOTE: the package-tool env key is intentionally absent: the
    # resolver reads it via ``os.environ.get(...) or ""``, so a
    # missing key exercises exactly the same path as an empty one.
    return {"PATH": "", "HSC2HS": "", "RUNGHC": "",
            "MAKE": "", "SHELL": "", "TIMEOUT_PROG": ""}


class NormRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first reproducers now normalize."""

    def test_procexit1_wrapper_stripped_diagnostic_kept(self):
        # job-0036/job-0074: the pinned CLI failure bytes normalize to
        # the raw frontend diagnostic for the driver golden-compare.
        self.assertEqual(adapter.normalize_cli_stderr(PINNED_FAILURE_STDERR),
                         PINNED_DIAGNOSTIC)

    def test_nix_store_hadrian_source_argv_passes(self):
        # job-0092: a store-checkout argv (driver/config/top/rootdir
        # all under ``...-hadrian-source``) must not trip the
        # zero-Hadrian/Cabal guard even though no tool is selected.
        args = runner.parse_args([
            "--ghc-src", _STORE_SRC,
            "--config-file", _STORE_SRC + "/testsuite/config/ghc",
            "--hc", "/tmp/fake-hc",
            "--way", "normal",
            "--junit", "/tmp/j.xml",
            "--summary-file", "/tmp/s.txt",
        ])
        args.top = _STORE_SRC + "/testsuite"
        args.rootdir = [_STORE_SRC + "/testsuite/tests"]
        args.always_flags = "FLAGS"
        argv = runner.build_argv(args, dict(_FACTS), dict(_TOOLS))
        self.assertTrue(any("hadrian-source" in a for a in argv))

    def test_jar_ghc_pkg_never_empty(self):
        # job-0074 s2/3: ``""`` dies downstream as ``Command ' field
        # array library-dirs`` exit 127. Barren env fails closed
        # here; a Nix companion resolves instead of ``""``.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "hc"
            _exe(hc)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    with self.assertRaises(SystemExit):
                        runner.resolve_ghc_pkg(str(hc), None,
                                               "temurin-jar", "")
                    nixbin = root / "nixbin"
                    nixbin.mkdir()
                    nixpkg = nixbin / "ghc-pkg"
                    _exe(nixpkg, "#!/bin/sh\necho "
                         "'GHC package manager version 9.14.1'\n")
                    env = _clear_tool_env()
                    env["PATH"] = str(nixbin)
                    with mock.patch.dict(os.environ, env, clear=True):
                        got = runner.resolve_ghc_pkg(str(hc), None,
                                                     "temurin-jar", "")
                    self.assertEqual(got, str(nixpkg))
                    self.assertNotEqual(got, "")


class NormPositiveTest(unittest.TestCase):
    """Positive (``+``): valid inputs survive byte-identically."""

    def test_clean_and_genuine_stderr_identity(self):
        self.assertEqual(adapter.normalize_cli_stderr(b""), b"")
        genuine = b"Main.hs:3:7: error: variable not in scope\n"
        self.assertEqual(adapter.normalize_cli_stderr(genuine), genuine)

    def test_multidigit_procexit_stripped(self):
        raw = (b"source-to-jar refused: frontend failed: ProcExit 152\n"
               b"--- stderr ---\n"
               b"Main.hs: out of memory\n")
        self.assertEqual(adapter.normalize_cli_stderr(raw),
                         b"Main.hs: out of memory\n")

    def test_run_forward_preserves_exit_stdout_and_strips_stderr(self):
        # A fake failing/succeeding compiler: stdout streams verbatim,
        # stderr normalizes, and the exit code passes through exactly.
        import io as _io
        from types import SimpleNamespace
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for code in (0, 3):
                fake = root / ("hc%d" % code)
                _exe(fake,
                     "#!/bin/sh\nprintf 'Compiling Main.hs\\n'\n"
                     "printf '"
                     "source-to-jar refused: frontend failed: ProcExit 1\\n"
                     "--- stderr ---\\nMain.hs: parse error\\n' >&2\n"
                     "exit %d\n" % code)
                out, err = _io.BytesIO(), _io.BytesIO()
                with mock.patch.object(sys, "stdout",
                                       SimpleNamespace(buffer=out)):
                    with mock.patch.object(sys, "stderr",
                                           SimpleNamespace(buffer=err)):
                        rc = adapter.run_compiler_and_forward(
                            [str(fake)], {})
                self.assertEqual(rc, code)
                self.assertEqual(out.getvalue(), b"Compiling Main.hs\n")
                self.assertEqual(err.getvalue(), PINNED_DIAGNOSTIC)

    def test_store_and_bkpcabal_tokens_allowed(self):
        self.assertFalse(runner._has_forbidden_tool_token(
            _STORE_SRC + "/testsuite/driver/runtests.py"))
        self.assertFalse(runner._has_forbidden_tool_token(
            "compiler=" + _STORE_SRC + "/x"))
        self.assertFalse(runner._has_forbidden_tool_token(
            "config.libdir=r'/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-ghc-jvm-native-oracle-9.14/cabal-store/stage1/host/aarch64-apple-darwin/lib'"))
        self.assertFalse(
            runner._has_forbidden_tool_token("--config"))
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            args = _args(src, root, ["--only", "bkpcabal01"])
            runner.build_argv(args, dict(_FACTS), dict(_TOOLS))

    def test_explicit_ghc_pkg_trusted_for_jar(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "hc"
            _exe(hc)
            pkg = root / "ghc-pkg"
            _exe(pkg)
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                got = runner.resolve_ghc_pkg(str(hc), str(pkg),
                                             "temurin-jar", "")
            self.assertEqual(got, str(pkg))


class NormNegativeTest(unittest.TestCase):
    """Negative (``-``): near-misses and real tools fail closed."""

    def test_near_miss_wrappers_untouched(self):
        # Missing separator: not the fixed chrome, keep every byte.
        missing_sep = (b"source-to-jar refused: frontend failed: "
                       b"ProcExit 1\nMain.hs: parse error\n")
        self.assertEqual(adapter.normalize_cli_stderr(missing_sep),
                         missing_sep)
        # Wrong prefix: keep.
        wrong = b"refused: frontend failed: ProcExit 1\n--- stderr ---\nX\n"
        self.assertEqual(adapter.normalize_cli_stderr(wrong), wrong)
        # Non-numeric code: keep.
        nonnum = (b"source-to-jar refused: frontend failed: ProcExit X\n"
                  b"--- stderr ---\nX\n")
        self.assertEqual(adapter.normalize_cli_stderr(nonnum), nonnum)
        # Mid-stream mention inside a genuine diagnostic: keep all.
        mid = (b"Main.hs:1:1: error: saw "
               b"source-to-jar refused: frontend failed: ProcExit 1\n"
               b"--- stderr ---\n in a string\n")
        self.assertEqual(adapter.normalize_cli_stderr(mid), mid)

    def test_genuine_tool_tokens_refused(self):
        self.assertTrue(runner._has_forbidden_tool_token(
            "/opt/cabal/bin/ghc"))
        self.assertTrue(runner._has_forbidden_tool_token(
            "/usr/local/bin/hadrian-ghc-pkg"))
        self.assertTrue(runner._has_forbidden_tool_token(
            "/tmp/hadrian-wrapper/timeout"))
        self.assertTrue(runner._has_forbidden_tool_token("hadrian"))
        self.assertTrue(runner._has_forbidden_tool_token("--with-cabal"))
        self.assertTrue(runner._has_forbidden_tool_token(
            "/tmp/cabal-store/stage1/bin/ghc"))
        self.assertTrue(runner._has_forbidden_tool_token(
            "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-ghc/cabal-store-cli/bin/ghc"))
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            args = _args(src, root)
            for bad in (dict(_TOOLS, test_hc="/opt/cabal/bin/ghc"),
                        dict(_TOOLS,
                             timeout_prog="/tmp/hadrian-wrapper/timeout"),
                        dict(_TOOLS, ghc_pkg="/usr/local/bin/hadrian-ghc-pkg")):
                with self.assertRaises(ValueError) as ctx:
                    runner.build_argv(args, dict(_FACTS), bad)
                self.assertIn("Hadrian/Cabal", str(ctx.exception))
                self.assertIn("offending token:", str(ctx.exception))

    def test_invalid_explicit_ghc_pkg_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = root / "hc"
            _exe(hc)
            bad = str(root / "no-such" / "ghc-pkg")
            with mock.patch.dict(os.environ, _clear_tool_env(), clear=True):
                with self.assertRaises(SystemExit) as ctx:
                    runner.resolve_ghc_pkg(str(hc), bad, "temurin-jar", "")
                self.assertIn(bad, str(ctx.exception))

    def test_sigkill_returncode_forwards_without_einval(self):
        # Regression: SIGKILL (-9) cannot be passed to signal.signal(SIG_DFL),
        # which raised OSError(EINVAL) when runtests.py timed out a child.
        fake_proc = mock.Mock(returncode=-9, stdout=b"ok", stderr=b"")
        with mock.patch.object(adapter.subprocess, "run", return_value=fake_proc):
            rc = adapter.run_compiler_and_forward(["fake-hc"], {})
        self.assertEqual(rc, 137)

        # Negative (-): SIGSTOP also avoids signal.signal(EINVAL) and returns 128 + sig.
        stop_proc = mock.Mock(returncode=-int(adapter.signal.SIGSTOP),
                              stdout=b"", stderr=b"")
        with mock.patch.object(adapter.subprocess, "run", return_value=stop_proc):
            rc_stop = adapter.run_compiler_and_forward(["fake-hc"], {})
        self.assertEqual(rc_stop, 128 + int(adapter.signal.SIGSTOP))

        # Positive (+): normal exit code passes through and catchable SIGTERM resets handler.
        ok_proc = mock.Mock(returncode=7, stdout=b"", stderr=b"")
        with mock.patch.object(adapter.subprocess, "run", return_value=ok_proc):
            self.assertEqual(adapter.run_compiler_and_forward(["fake-hc"], {}), 7)
        term_proc = mock.Mock(returncode=-int(adapter.signal.SIGTERM),
                              stdout=b"", stderr=b"")
        with mock.patch.object(adapter.subprocess, "run", return_value=term_proc), \
             mock.patch.object(adapter.signal, "signal") as sig_mock, \
             mock.patch.object(adapter.os, "kill") as kill_mock:
            adapter.run_compiler_and_forward(["fake-hc"], {})
            sig_mock.assert_called_once_with(
                int(adapter.signal.SIGTERM), adapter.signal.SIG_DFL)
            kill_mock.assert_called_once()


if __name__ == "__main__":
    unittest.main()
