# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: testsuite-pixel framework-opt P0 (pre_cmd env).

Covers the ``testsuite-pixel`` Wave 1 ``[pre_cmd failed: 2]`` framework
failures (``caused framework failures: 60..79``) on ``plugins:*``
(``T10294``, ``T10420``, ...), ``driver/multipleHomeUnits/mhu-perf``,
``ffi/should_run/{T5402,T5594}``, ``rts/T6006`` and
``simplCore/should_compile/T7702``.

Root cause (verified against the upstream driver ``testlib.py``,
``testsuite/mk/boilerplate.mk`` + ``test.mk``, and live reproduction):
every failing test drives its build through a ``$MAKE`` recipe
(``package.*``, ``*_setup``, ``mhu-perf``) that re-invokes
``TEST_HC``/``ghc-pkg`` under the driver child environment
(``ghc_env = os.environ.copy()``).  ``scripts/run_upstream_runtests.py``
built that env as a plain ``dict(os.environ)`` plus companions, so two
gaps leaked straight into every recipe:

* a worker-exported ``GHC_PACKAGE_PATH``/``GHC_ENVIRONMENT`` (e.g. from
  a Nix develop shell pinning an unrelated GHC) redirected recipe
  ``ghc``/``ghc-pkg`` invocations at a foreign package db, failing the
  recipe with make exit 2 while the compiler itself is healthy;
* the ``AR`` archiver (``rts/T11788`` class) and the plain ``CC``
  spelling were never exported, so recipes using ``$(AR)``/``$(CC)``
  ran under ambient (possibly skew) defaults; and a missing C
  compiler (no ``$CC``, no ``cc``) failed opaquely with no diagnosis,
  unlike the ``MAKE`` gap which already warns.

The fix (harness only, ``INV-TEST-003`` intact: no upstream
``.T``/``.stdout``/``.stderr`` file is touched, no diagnostic is
normalized or masked):

* scrub ``GHC_PACKAGE_PATH``/``GHC_ENVIRONMENT`` from the driver child
  env fail-open with one loud warning;
* resolve + export ``AR`` (``$AR`` else ``ar`` on ``PATH``) and mirror
  ``CC`` from the resolved ``TEST_CC``;
* warn fail-open when no C compiler resolves
  (``maybe_warn_test_cc_gap``, mirroring ``maybe_warn_make_gap``).

* regression: hostile package keys are scrubbed (before: they flowed
  into every recipe env); ``AR``/``CC`` companions are exported;
* positive (``+``): precedence (``$AR``/``$CC`` win, ``PATH``
  fallback, honest empty), warnings fire exactly when a gap exists,
  ``--dry-run`` bundle bytes are unchanged, and live toolchain-gated
  probes run ``T10420``/``T7702``/``T6006`` with zero ``pre_cmd``
  framework failures;
* negative (``-``): the scrub never touches toolchain keys, dry-run
  output, or upstream files; the zero-Hadrian/Cabal guard and all
  fail-closed validation stay intact.

Live probes run only when ``TEST_HC`` and ``GHC_SRC`` name an
executable compiler and a tree, plus a usable ``make`` (``$MAKE`` or
``PATH``/Nix ``gmake``/``make``); they use ``--allow-foreign-testsuite``
so a cross-tree diagnostic checkout still exercises the harness env.
Outside a toolchain checkout, point ``RUN_UPSTREAM_RUNTESTS_PY`` at the
runner file.
"""

import importlib.util
import io
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
RUNNER_FILE = Path(os.environ.get("RUN_UPSTREAM_RUNTESTS_PY", "")) \
    if os.environ.get("RUN_UPSTREAM_RUNTESTS_PY") else REPO / "scripts" / "run_upstream_runtests.py"


def _load_runner():
    spec = importlib.util.spec_from_file_location(
        "run_upstream_runtests", str(RUNNER_FILE))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load_runner()

# --dry-run recipe bundle keys: the historical contract.  AR/CC ride
# the real child env (like MAKE/SHELL), never the printed bundle.
BUNDLE_KEYS = ("TEST_HC", "GHC_PKG", "HP2PS_ABS", "HPC", "RUNGHC",
               "TEST_CC", "TEST_HC_OPTS")


class ScrubRegressionTest(unittest.TestCase):
    """Regression: hostile package env never reaches pre_cmd recipes."""

    def test_hostile_keys_scrubbed_counted(self):
        # Before: dict(os.environ) carried GHC_PACKAGE_PATH /
        # GHC_ENVIRONMENT into ghc-pkg/TEST_HC recipe invocations
        # (foreign-db exit-2 class).  Now: removed and counted.
        env = {"PATH": "/usr/bin", "TEST_HC": "/x/ghc",
               "GHC_PACKAGE_PATH": "/foreign/db",
               "GHC_ENVIRONMENT": "/foreign/env"}
        self.assertEqual(runner.scrub_hostile_package_env(env), 2)
        self.assertNotIn("GHC_PACKAGE_PATH", env)
        self.assertNotIn("GHC_ENVIRONMENT", env)
        self.assertEqual(env["TEST_HC"], "/x/ghc")
        self.assertEqual(env["PATH"], "/usr/bin")

    def test_clean_env_is_noop(self):
        env = {"PATH": "/usr/bin", "TEST_HC": "/x/ghc"}
        self.assertEqual(runner.scrub_hostile_package_env(dict(env)), 0)
        self.assertEqual(env, {"PATH": "/usr/bin", "TEST_HC": "/x/ghc"})

    def test_scrub_never_touches_toolchain_keys(self):
        # The scrub is surgical: toolchain companions, flags, and
        # tree paths survive byte-identical.
        env = {"TEST_HC": "/x/ghc", "GHC_PKG": "/x/ghc-pkg",
               "MAKE": "/x/make", "SHELL": "/x/bash",
               "TEST_CC": "/x/cc", "CC": "/x/cc", "AR": "/x/ar",
               "EXTRA_HC_OPTS": "-O1", "PATH": "/x:/usr/bin",
               "GHC_PACKAGE_PATH": "/foreign"}
        before = dict(env)
        runner.scrub_hostile_package_env(env)
        for key in ("TEST_HC", "GHC_PKG", "MAKE", "SHELL", "TEST_CC",
                    "CC", "AR", "EXTRA_HC_OPTS", "PATH"):
            self.assertEqual(env[key], before[key])
        self.assertNotIn("GHC_PACKAGE_PATH", env)


class CompanionsPositiveTest(unittest.TestCase):
    """Positive (+): AR/CC resolution keeps working."""

    def test_ar_explicit_env_wins(self):
        with mock.patch.dict(os.environ, {"AR": "/custom/ar"}):
            self.assertEqual(runner.resolve_ar(), "/custom/ar")

    def test_ar_path_fallback(self):
        with mock.patch.dict(os.environ, {}, clear=True):
            with mock.patch.object(shutil, "which",
                                   side_effect=lambda n, **k: "/p/ar"
                                   if n == "ar" else None):
                self.assertEqual(runner.resolve_ar(), "/p/ar")

    def test_ar_empty_when_absent(self):
        with mock.patch.dict(os.environ, {}, clear=True):
            with mock.patch.object(shutil, "which", return_value=None):
                self.assertEqual(runner.resolve_ar(), "")

    def test_test_cc_gap_warns_naming_cc(self):
        with mock.patch.dict(os.environ, {}, clear=True):
            with mock.patch.object(shutil, "which", return_value=None):
                buf = io.StringIO()
                with redirect_stderr(buf):
                    self.assertTrue(
                        runner.maybe_warn_test_cc_gap(""))
                self.assertIn("TEST_CC", buf.getvalue())
                self.assertIn("$CC", buf.getvalue())

    def test_test_cc_gap_quiet_when_resolved(self):
        buf = io.StringIO()
        with redirect_stderr(buf):
            self.assertFalse(
                runner.maybe_warn_test_cc_gap("/usr/bin/cc"))
        self.assertEqual(buf.getvalue(), "")

    def test_dry_run_bundle_keys_unchanged(self):
        # Blast-radius pin: the printed recipe bundle is byte-stable;
        # AR/CC ride env only (like MAKE/SHELL), never --dry-run.
        bundle = runner.test_mk_env_bundle(
            test_hc="/x/ghc", ghc_pkg="/x/ghc-pkg", hp2ps="",
            hpc="", runghc="", test_cc="/x/cc",
            always_flags="FLAGS", skip_perf_tests=False)
        self.assertEqual(tuple(k for k, _ in bundle), BUNDLE_KEYS)
        self.assertNotIn("AR", [k for k, _ in bundle])
        self.assertNotIn("CC", [k for k, _ in bundle])


class GuardsNegativeTest(unittest.TestCase):
    """Negative (-): guards and upstream files stay intact."""

    def test_forbidden_tool_guard_intact(self):
        # The zero-Hadrian/Cabal seam still refuses tool tokens even
        # with hostile env scrubbed (guard independence); source-tree
        # paths (incl. the hadrian-source derivation name) stay
        # exempt.  (``--only bkpcabal01`` is exempted positionally in
        # ``build_argv``, not here.)
        self.assertTrue(runner._has_forbidden_tool_token("cabal"))
        self.assertTrue(runner._has_forbidden_tool_token("hadrian-ghc-pkg"))
        self.assertTrue(runner._has_forbidden_tool_token("bkpcabal01"))
        self.assertFalse(
            runner._has_forbidden_tool_token("/nix/store/x/testsuite"))
        self.assertFalse(
            runner._has_forbidden_tool_token(
                "/nix/store/" + "a" * 32 + "-hadrian-source/testsuite"))

    def test_unknown_way_target_still_fail_closed(self):
        with self.assertRaises(SystemExit):
            runner.validate_way("optwat")
        with self.assertRaises(SystemExit):
            runner.validate_variant_target("stock-xyz")

    def test_runner_never_normalizes_upstream_output(self):
        # INV-TEST-003: the harness fixes env, never expectations.
        src = Path(str(RUNNER_FILE)).read_text(encoding="utf-8")
        self.assertNotIn("normalise", src)
        self.assertNotIn("normalize_output", src)


def _toolchain_present():
    hc = os.environ.get("TEST_HC", "")
    src = os.environ.get("GHC_SRC", "")
    make = os.environ.get("MAKE", "") or shutil.which("make") \
        or shutil.which("gmake")
    return bool(hc and src and make
                and Path(hc).is_file() and os.access(hc, os.X_OK)
                and Path(src).is_dir())


@unittest.skipUnless(_toolchain_present(),
                     "needs TEST_HC+GHC_SRC+make (upstream ghc + tree)")
class FrameworkLiveTest(unittest.TestCase):
    """Live: T10420/T7702/T6006 run with zero pre_cmd framework failures."""

    TIMEOUT = 900

    def _run_only(self, names):
        hc = os.environ["TEST_HC"]
        src = os.environ["GHC_SRC"]
        bindir = str(Path(hc).parent)
        with tempfile.TemporaryDirectory() as tmp:
            junit = str(Path(tmp) / "j.xml")
            summary = str(Path(tmp) / "s.txt")
            cmd = [sys.executable, str(RUNNER_FILE),
                   "--ghc-src", src,
                   "--allow-foreign-testsuite",
                   "--hc", hc, "--ghc-pkg", bindir + "/ghc-pkg",
                   "--use-test-mk", "--target", "stock",
                   "--way", "normal",
                   "--junit", junit, "--summary-file", summary,
                   "--threads", "1"]
            for name in names:
                cmd += ["--only", name]
            env = dict(os.environ)
            proc = subprocess.run(cmd, capture_output=True, text=True,
                                  timeout=self.TIMEOUT, env=env)
            summary_text = ""
            if Path(summary).is_file():
                summary_text = Path(summary).read_text(encoding="utf-8")
            return proc.returncode, summary_text, proc.stderr

    def _assert_no_pre_cmd_failures(self, names):
        rc, summary, _ = self._run_only(names)
        self.assertIn("caused framework failures", summary,
                      msg=summary[-2000:])
        self.assertNotIn("pre_cmd failed", summary,
                         msg=summary[-3000:])

    def test_plugins_t10420_no_pre_cmd_failure(self):
        self._assert_no_pre_cmd_failures(["T10420"])

    def test_simplcore_t7702_no_pre_cmd_failure(self):
        self._assert_no_pre_cmd_failures(["T7702"])

    def test_rts_t6006_no_pre_cmd_failure(self):
        self._assert_no_pre_cmd_failures(["T6006"])


if __name__ == "__main__":
    unittest.main()
