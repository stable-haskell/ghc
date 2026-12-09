# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Pixel w256 ``[pre_cmd failed: 2]`` recipe-env fix.

Covers the w256 ``[pre_cmd failed: 2]`` framework-failure cluster
(``T4198``, ``T2615``, ``process007``, ``process011``,
``multipleHomeUnits_o-files``, ``size_hello_obj`` with
``FileNotFoundError: .../size_hello_obj.o`` in stats,
``size_hello_artifact_gzip``, ``size_hello_unicode_gzip``).

Root cause (harness only, ``INV-TEST-001`` intact: zero upstream
``.T``/``.stdout``/``.stderr``/``mk`` edits): every
``pre_cmd``/``makefile_test`` recipe re-enters make, and upstream
``testsuite/mk/test.mk`` exports ``TEST_HC_OPTS`` for those
sub-makes, but the runner never set it -- the ``--dry-run`` bundle
advertised ``TEST_HC_OPTS=<validated always_flags>`` while the real
driver child env inherited the worker's ambient ``TEST_HC_OPTS``
verbatim (unvalidated: ``validate_always_flags_for_multimod`` only
sees the driver ``-e ghc_compiler_always_flags=`` channel).  A stale
worker value then compiles each recipe differently from the driver:
make exits 2 (``[pre_cmd failed: 2]``) or the ``.o`` lands outside
the test directory so stats dies with ``FileNotFoundError``.

The fix (see Note [TEST_HC_OPTS parity for makefile recipes
(w256-03)] in the runner): ``resolve_recipe_test_hc_opts`` exports
the composed, validated ``always_flags`` string (the same value the
driver channel and the ``--dry-run`` bundle already carry) into the
child env, warning once when a divergent inherited value is
replaced.

Triad map (INV-QUAL-007):

* regression: the exact failing-first reproducers -- a divergent
  inherited ``TEST_HC_OPTS`` (``-odir``-shaped, the
  ``size_hello_obj.o``-redirect shape) reaching the driver child env
  before the fix vs. replaced after, and the printed bundle value vs.
  the executed child-env value (divergent before, identical after);
* positive (``+``): the helper contract (identical/empty inherited
  values stay quiet), corrupting ``$EXTRA_HC_OPTS`` still fails
  closed before any driver spawn (the exported value is always
  validated), the ``--dry-run`` bundle line matches the executed
  env, and one toolchain-gated live stock run with a hostile
  ``TEST_HC_OPTS`` exported shows zero ``pre_cmd`` failures;
* negative (``-``): no upstream expectation file is touched, the new
  ``See Note`` cross-reference resolves, and the hostile value is
  replaced (never merged).

No upstream ``.T`` file, golden, threshold, or normalizer is
touched (INV-TEST-001..003) and no test name is special-cased: every
assertion is about recipe environments, flag plumbing, and output
paths in general.
"""

import importlib.util
import io
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")

_FACTS = {
    "platform": "aarch64-apple-darwin", "os": "darwin", "arch": "aarch64",
    "wordsize": "64", "windows": False, "darwin": True, "have_ncg": True,
    "have_interp": True, "unregisterised": False, "have_rts_linker": True,
    "ghc_dynamic": False, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": True, "threaded_rts": True,
    "dynamic_rts": False, "target_has_smp": True,
    "tables_next_to_code": True, "leading_underscore": True,
    "libdir": "/tmp/fake-lib", "stage": "2",
    "ghc_numeric_version": "9.14.1", "project_version": "9.14.1",
    "project_commit": "",
}

# The size_hello_obj.o-redirect shape: an output-dir flag in the
# recipe flag channel moves the ``.o`` out of the test directory, so
# the stats phase dies with ``FileNotFoundError`` on the expected
# artifact (while the driver channel, validated by
# ``validate_always_flags_for_multimod``, would have refused it).
_HOSTILE_TEST_HC_OPTS = "-odir /tmp/w256-evil-objdir"


def _w256_tree(root, name="w256-ghc-src"):
    """Minimal ``--ghc-src`` satisfying the foreign-tree guard (9.14.1)."""
    src = Path(root) / name
    (src / "testsuite" / "tests").mkdir(parents=True)
    (src / "testsuite" / "driver").mkdir(parents=True)
    (src / "testsuite" / "driver" / "runtests.py").write_text(
        "# driver\n", encoding="utf-8")
    (src / "testsuite" / "config").mkdir(parents=True)
    (src / "testsuite" / "config" / "ghc").write_text(
        "# config\n", encoding="utf-8")
    (src / "testsuite" / "tests" / "all.T").write_text(
        "test('arr001', [], compile, [''])\n", encoding="utf-8")
    (src / "testsuite" / "tests" / "arr001.hs").write_text(
        "main = print 1\n", encoding="utf-8")
    (src / "configure.ac").write_text(
        "AC_INIT([The Glorious Glasgow Haskell Compilation System], "
        "[9.14.1], [glasgow-haskell-bugs@haskell.org], [ghc])\n",
        encoding="utf-8")
    (src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
    return src


def _mock_probes():
    """Dry-run probe mocks (same seam as the w150/w147 staging triads)."""
    old = (runner.probe_compiler_for_target, runner.resolve_timeout_prog,
           runner.resolve_ghc_pkg, runner.have_fast_bignum,
           runner.have_gdb_readelf)
    runner.probe_compiler_for_target = (
        lambda hc, target, python: dict(_FACTS))
    runner.resolve_ghc_pkg = (
        lambda hc, explicit, target=None, libdir="": "/tmp/fake-ghc-pkg")
    runner.resolve_timeout_prog = (
        lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
    runner.have_fast_bignum = lambda ghc_pkg, libdir: False
    runner.have_gdb_readelf = lambda: (False, False)
    return old


def _restore_probes(old):
    (runner.probe_compiler_for_target, runner.resolve_timeout_prog,
     runner.resolve_ghc_pkg, runner.have_fast_bignum,
     runner.have_gdb_readelf) = old


class _FakeCompleted:
    returncode = 0


def _run_main_capture_env(extra_environ=None):
    """Run ``main`` end to end with the driver spawn stubbed; capture env.

    Returns ``(rc, calls)``: the ``main`` return code and the stubbed
    ``subprocess.run`` calls (``(args, kwargs)`` pairs).  Usable
    ``junit.xml``/``summary.txt`` stand-ins are pre-created so
    ``ensure_driver_outputs`` keeps the driver's exit.  Probe
    functions are mocked; the caller patches ``os.environ`` for the
    hostile/clean shape under test.
    """
    with tempfile.TemporaryDirectory(
            prefix="jvm-ghc-triad-w256-") as tmp:
        root = Path(tmp)
        src = _w256_tree(root)
        junit = str(root / "j.xml")
        summary = str(root / "s.txt")
        Path(junit).write_text(
            '<?xml version="1.0"?>\n<testsuite name="t" tests="0" '
            'failures="0" errors="0" skipped="0"/>\n', encoding="utf-8")
        Path(summary).write_text("upstream driver run ok\n", encoding="utf-8")
        old = _mock_probes()
        calls = []

        def fake_run(cmd, **kwargs):
            calls.append((cmd, kwargs))
            return _FakeCompleted()

        try:
            with mock.patch.object(runner.subprocess, "run", fake_run):
                rc = runner.main([
                    "--ghc-src", str(src),
                    "--hc", "/tmp/fake-hc",
                    "--ghc-pkg", "/tmp/fake-ghc-pkg",
                    "--target", "stock",
                    "--way", "normal",
                    "--only", "arr001",
                    "--junit", junit,
                    "--summary-file", summary])
        finally:
            _restore_probes(old)
        return rc, calls


class RecipeEnvRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first recipe-env shapes."""

    def test_regression_divergent_test_hc_opts_replaced(self):
        # Before: the driver child env inherited the worker's ambient
        # ``TEST_HC_OPTS`` verbatim, so a stale ``-odir`` value
        # redirected recipe ``.o`` files out of the test directory
        # (the ``size_hello_obj.o`` ``FileNotFoundError`` shape) or
        # broke the recipe compile (``[pre_cmd failed: 2]``) while
        # the driver channel stayed clean.  After: the exported
        # value is the composed, validated ``always_flags`` string.
        with mock.patch.dict(os.environ,
                             {"TEST_HC_OPTS": _HOSTILE_TEST_HC_OPTS}):
            rc, calls = _run_main_capture_env()
        self.assertEqual(rc, 0)
        self.assertTrue(calls, "the stubbed driver spawn must run")
        child_env = calls[-1][1]["env"]
        self.assertEqual(child_env["TEST_HC_OPTS"],
                         runner.DEFAULT_COMPILER_ALWAYS_FLAGS)
        self.assertNotIn("-odir", child_env["TEST_HC_OPTS"])

    def test_regression_printed_recipe_is_executed_recipe(self):
        # Before: ``--dry-run`` advertised
        # ``TEST_HC_OPTS=<always_flags>`` while the real child env
        # never set the key at all (clean worker) -- the printed
        # recipe was not the executed recipe.  After: identical.
        with mock.patch.dict(os.environ, {}, clear=False):
            os.environ.pop("TEST_HC_OPTS", None)
            rc, calls = _run_main_capture_env()
        self.assertEqual(rc, 0)
        child_env = calls[-1][1]["env"]
        bundle = runner.test_mk_env_bundle(
            test_hc="/tmp/fake-hc", ghc_pkg="/tmp/fake-ghc-pkg",
            hp2ps="", hpc="", runghc="", test_cc="",
            always_flags=runner.DEFAULT_COMPILER_ALWAYS_FLAGS,
            skip_perf_tests=False)
        bundled_opts = dict(bundle)["TEST_HC_OPTS"]
        self.assertIn("TEST_HC_OPTS", sorted(child_env))
        self.assertEqual(child_env["TEST_HC_OPTS"], bundled_opts)


class RecipeEnvPositiveTest(unittest.TestCase):
    """Positive (``+``): the helper contract and validation boundary."""

    def test_positive_helper_contract(self):
        # Identical and empty inherited values stay quiet and return
        # the composed flags; a divergent value warns (naming it) and
        # is replaced -- never merged.
        flags = runner.DEFAULT_COMPILER_ALWAYS_FLAGS
        with mock.patch.object(runner, "_warn") as warned:
            self.assertEqual(
                runner.resolve_recipe_test_hc_opts(flags, flags), flags)
            self.assertEqual(
                runner.resolve_recipe_test_hc_opts(flags, ""), flags)
            self.assertFalse(
                [c for c in warned.call_args_list
                 if "TEST_HC_OPTS" in str(c)])
        with mock.patch.object(runner, "_warn") as warned:
            self.assertEqual(
                runner.resolve_recipe_test_hc_opts(
                    flags, _HOSTILE_TEST_HC_OPTS), flags)
            self.assertTrue(warned.called)
            self.assertIn(_HOSTILE_TEST_HC_OPTS,
                          str(warned.call_args_list))

    def test_positive_corrupting_extra_hc_opts_still_refused(self):
        # The exported value is always validated: a corrupting
        # ``$EXTRA_HC_OPTS`` fails closed through the driver-channel
        # gate before any driver spawn (no unvalidated recipe copy).
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w256-") as tmp:
            root = Path(tmp)
            src = _w256_tree(root)
            old = _mock_probes()
            try:
                with mock.patch.dict(os.environ,
                                     {"EXTRA_HC_OPTS": "-odir /tmp/evil"}):
                    with mock.patch.object(
                            runner.subprocess, "run") as spy_run:
                        with self.assertRaises(SystemExit) as raised:
                            runner.main([
                                "--ghc-src", str(src),
                                "--hc", "/tmp/fake-hc",
                                "--ghc-pkg", "/tmp/fake-ghc-pkg",
                                "--target", "stock",
                                "--way", "normal",
                                "--only", "arr001",
                                "--junit", str(root / "j.xml"),
                                "--summary-file", str(root / "s.txt")])
                    self.assertIn("multimod", str(raised.exception))
                    self.assertFalse(spy_run.called)
            finally:
                _restore_probes(old)

    def test_positive_dry_run_bundle_carries_validated_opts(self):
        # The advertised bundle line is the validated string the
        # child env now executes (parity both directions).
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w256-") as tmp:
            root = Path(tmp)
            src = _w256_tree(root)
            old = _mock_probes()
            try:
                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = runner.main([
                        "--ghc-src", str(src),
                        "--hc", "/tmp/fake-hc",
                        "--ghc-pkg", "/tmp/fake-ghc-pkg",
                        "--target", "stock",
                        "--way", "normal",
                        "--only", "arr001",
                        "--junit", str(root / "j.xml"),
                        "--summary-file", str(root / "s.txt"),
                        "--dry-run"])
                self.assertEqual(rc, 0)
            finally:
                _restore_probes(old)
            line = [entry for entry in buf.getvalue().splitlines()
                    if entry.startswith("TEST_HC_OPTS=")]
            self.assertEqual(len(line), 1)
            self.assertIn(runner.DEFAULT_COMPILER_ALWAYS_FLAGS, line[0])


class RecipeEnvNegativeTest(unittest.TestCase):
    """Negative (``-``): contracts hold, nothing upstream is touched."""

    def test_negative_hostile_value_replaced_never_merged(self):
        # Refusal: the hostile value must not leak into the exported
        # string even as a substring (no concatenation fallback).
        with mock.patch.dict(os.environ,
                             {"TEST_HC_OPTS": _HOSTILE_TEST_HC_OPTS}):
            rc, calls = _run_main_capture_env()
        self.assertEqual(rc, 0)
        exported = calls[-1][1]["env"]["TEST_HC_OPTS"]
        self.assertNotIn("/tmp/w256-evil-objdir", exported)
        self.assertNotIn("evil", exported)

    def test_negative_note_cross_reference_resolves(self):
        # INV-QUAL-004: every ``See Note [Title]`` in the runner has a
        # matching ``Note [Title]`` definition.
        src = (SCRIPTS / "run_upstream_runtests.py").read_text(
            encoding="utf-8")
        notes = set(re.findall(r"(?<!See )Note \[([^\]]+)\]", src))
        sees = set(re.findall(r"See Note \[([^\]]+)\]", src))
        self.assertIn("TEST_HC_OPTS parity for makefile recipes (w256-03)",
                      notes)
        single = {see for see in sees if "\n" not in see}
        self.assertTrue(single.issubset(notes), single - notes)

    def test_negative_no_upstream_expectation_touch(self):
        # INV-TEST-001: the fix owns recipe plumbing only -- no
        # ``.T``/golden/normalizer surface is referenced, let alone
        # written, and no test name is special-cased.
        src = (SCRIPTS / "run_upstream_runtests.py").read_text(
            encoding="utf-8")
        for token in ("normalize_output", "normalise_output"):
            self.assertNotIn(token, src)
        helper_src = getattr(
            runner.resolve_recipe_test_hc_opts, "__doc__", "") or ""
        self.assertNotIn("all.T", helper_src)
        self.assertNotIn(".stderr", helper_src)
        for name in ("T4198", "T2615", "process007", "process011",
                     "size_hello"):
            self.assertNotIn(name, helper_src)


def _toolchain_present():
    hc = os.environ.get("TEST_HC", "")
    src = os.environ.get("GHC_SRC", "")
    make = (os.environ.get("MAKE", "") or shutil.which("make")
            or shutil.which("gmake"))
    return bool(hc and src and make
                and Path(hc).is_file() and os.access(hc, os.X_OK)
                and Path(src).is_dir())


@unittest.skipUnless(_toolchain_present(),
                     "needs TEST_HC+GHC_SRC+make (upstream ghc + tree)")
class RecipeEnvLiveTest(unittest.TestCase):
    """Live: hostile ``TEST_HC_OPTS`` no longer breaks makefile recipes."""

    TIMEOUT = 1500

    def test_live_hostile_test_hc_opts_has_no_pre_cmd_failures(self):
        # End to end through the real driver on the native lane with a
        # hostile worker ``TEST_HC_OPTS`` exported: one ``TEST_HC``
        # recipe (``ffi002_setup``) plus one ``TEST_CC`` recipe
        # (``exec_signals-prep``).  Before the fix the recipes ran
        # under the hostile ``-odir`` value (``[pre_cmd failed: 2]``
        # class); after, they run under the validated channel like
        # every other compile.
        hc = os.environ["TEST_HC"]
        src = os.environ["GHC_SRC"]
        bindir = str(Path(hc).parent)
        pkg = os.path.join(bindir, "ghc-pkg")
        with tempfile.TemporaryDirectory() as tmp:
            junit = str(Path(tmp) / "j.xml")
            summary = str(Path(tmp) / "s.txt")
            cmd = [sys.executable, str(SCRIPTS / "run_upstream_runtests.py"),
                   "--ghc-src", src,
                   "--allow-foreign-testsuite",
                   "--hc", hc,
                   "--target", "stock",
                   "--way", "normal",
                   "--junit", junit, "--summary-file", summary,
                   "--threads", "2",
                   "--only", "ffi002", "--only", "exec_signals"]
            if os.path.isfile(pkg) and os.access(pkg, os.X_OK):
                cmd += ["--ghc-pkg", pkg]
            child = dict(os.environ)
            child["TEST_HC_OPTS"] = (
                "-odir /tmp/w256-evil-objdir-%d" % os.getpid())
            proc = subprocess.run(cmd, capture_output=True, text=True,
                                  timeout=self.TIMEOUT, env=child)
            summary_text = ""
            if Path(summary).is_file():
                summary_text = Path(summary).read_text(encoding="utf-8")
            self.assertIn("caused framework failures", summary_text,
                          msg=summary_text[-2000:])
            self.assertNotIn("pre_cmd failed", summary_text,
                             msg=summary_text[-3000:])


if __name__ == "__main__":
    unittest.main()
