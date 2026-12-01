# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: upstream-native ``--use-test-mk`` standalone mode.

Covers Lane 95B in ``scripts/run_upstream_runtests.py`` (standalone
``stock`` / ``stock-stable-ghc`` runs matching ``stable-ghc-9.14``
``nix-ci.yml`` + ``testsuite/mk/test.mk`` out of the box):

* regression: ``TEST_MK_CANONICAL_FLAGS`` is byte-identical to the
  ``nix-ci.yml`` ``TEST_HC_OPTS`` recipe (and the same multiset as the
  pre-existing default, which only differs in order), full
  ``--ghc-src`` validation accepts the complete pinned tree
  (driver + config + ``testsuite/tests`` + ``utils/``), and
  ``test_mk_env_bundle`` generates the ``nix-ci`` child-env recipe
  (``TEST_HC``/``GHC_PKG``/``HP2PS_ABS``/``HPC``/``RUNGHC``/
  ``TEST_CC``/``TEST_HC_OPTS``/``SKIP_PERF_TESTS``);
* positive (``+``): ``--dry-run`` emits the exact upstreamable
  argv/env with ``TEST_HC``, ``GHC_PKG``, ``RUNGHC``, ``HPC``,
  ``HP2PS_ABS``, ``TEST_HC_OPTS``; ``--skip-perf-tests`` /
  ``--metrics-file`` forward to the driver argv;
* negative (``-``): a missing/nonexistent ``--ghc-src``, an invalid
  ``--hc``, or ``--use-test-mk`` over a testsuite-only tree (no
  ``utils/`` for ``extra_files`` such as
  ``utils/check-exact/ExactPrint.hs``) fails closed with non-zero
  exit, never by running a misconfigured sweep.

No upstream ``.T``/golden/normalizer is touched (INV-TEST-001..003):
every run here is ``--dry-run`` with a mocked probe, so nothing
executes the real driver.
"""

import importlib.util
import io
import os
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

# Byte-exact ``TEST_HC_OPTS`` recipe from ``nix-ci.yml`` (standalone
# testsuite step): the oracle this lane reproduces.
NIX_CI_TEST_HC_OPTS = (
    "-dcore-lint -dstg-lint -dcmm-lint -no-user-package-db "
    "-fno-dump-with-ways -fprint-error-index-links=never -rtsopts "
    "-fno-warn-missed-specialisations -fshow-warning-groups "
    "-fdiagnostics-color=never -fno-diagnostics-show-caret "
    "-Werror=compat -dno-debug-output"
)

_FACTS = {
    "platform": "aarch64-apple-darwin", "os": "darwin", "arch": "aarch64",
    "wordsize": "64", "windows": False, "darwin": True, "have_ncg": True,
    "have_interp": True, "unregisterised": False, "have_rts_linker": True,
    "ghc_dynamic": False, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": True, "threaded_rts": True,
    "dynamic_rts": False, "target_has_smp": True,
    "tables_next_to_code": True, "leading_underscore": True,
    "libdir": "/tmp/fake-lib", "stage": "2",
}

# Tool-affecting env keys blanked so the suite is hermetic: every
# resolution under test then comes from explicit flags or mocks.
# NOTE: ``CONFIG`` is deliberately absent here: ``--config-file``
# defaults via ``is None``, so blanking ``CONFIG=""`` would defeat the
# default (callers pop any ambient ``CONFIG`` instead).
_HERMETIC_ENV = {
    "GHC_SRC": "", "TEST_HC": "", "GHC_PKG": "", "TOP": "",
    "PYTHON": "", "CC": "", "HSC2HS": "", "RUNGHC": "", "TIMEOUT_PROG": "",
    "MAKE": "", "SHELL": "", "EXTRA_HC_OPTS": "", "SKIP_PERF_TESTS": "",
}


def _fake_tree(root, name="ghc-src", with_utils=True):
    """Full-tree ``--ghc-src`` (driver + config + tests [+ utils/])."""
    src = root / name
    (src / "testsuite" / "driver").mkdir(parents=True)
    (src / "testsuite" / "driver" / "runtests.py").write_text(
        "# driver\n", encoding="utf-8")
    (src / "testsuite" / "config").mkdir(parents=True)
    (src / "testsuite" / "config" / "ghc").write_text(
        "# config\n", encoding="utf-8")
    (src / "testsuite" / "tests").mkdir(parents=True)
    if with_utils:
        (src / "utils" / "check-exact").mkdir(parents=True)
        (src / "utils" / "check-exact" / "ExactPrint.hs").write_text(
            "-- fake\n", encoding="utf-8")
    return src


def _dry_run(argv, src, extra_env=None):
    """Run ``main --dry-run`` with a mocked probe; return stdout."""
    old = (runner.probe_compiler, runner.resolve_ghc_pkg,
           runner.resolve_timeout_prog, runner.have_fast_bignum,
           runner.have_gdb_readelf)
    runner.probe_compiler = lambda hc: dict(_FACTS)
    runner.resolve_ghc_pkg = (
        lambda hc, explicit, target=None, libdir="": "/tmp/fake-ghc-pkg")
    runner.resolve_timeout_prog = (
        lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
    runner.have_fast_bignum = lambda ghc_pkg, libdir: False
    runner.have_gdb_readelf = lambda: (False, False)
    env = dict(_HERMETIC_ENV)
    env.update(extra_env or {})
    try:
        buf = io.StringIO()
        with mock.patch.dict(os.environ, env):
            # ``--config-file`` defaults via ``is None``: a blanked
            # ``CONFIG=""`` would defeat the default, so drop it (as
            # well as any ambient ``CONFIG``) instead of blanking it.
            os.environ.pop("CONFIG", None)
            with redirect_stdout(buf):
                rc = runner.main(argv)
    finally:
        (runner.probe_compiler, runner.resolve_ghc_pkg,
         runner.resolve_timeout_prog, runner.have_fast_bignum,
         runner.have_gdb_readelf) = old
    assert rc == 0, "dry-run rc=%r" % (rc,)
    return buf.getvalue()


class CanonicalFlagsRegressionTest(unittest.TestCase):
    """Regression: the canonical recipe matches ``nix-ci.yml`` exactly."""

    def test_canonical_flags_byte_identical_to_nix_ci(self):
        self.assertEqual(runner.TEST_MK_CANONICAL_FLAGS,
                         NIX_CI_TEST_HC_OPTS)

    def test_default_flags_same_multiset_as_canonical(self):
        # The pre-existing default already carried the nix-ci recipe
        # (order only); the canonical form fixes the order so the
        # recipe is byte-traceable to nix-ci.yml.
        self.assertEqual(sorted(runner.DEFAULT_COMPILER_ALWAYS_FLAGS.split()),
                         sorted(runner.TEST_MK_CANONICAL_FLAGS.split()))

    def test_validate_full_tree_passes(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _fake_tree(Path(tmp))
            self.assertEqual(runner.validate_ghc_src(str(src)), src)
            # Full --ghc-src resolution under --use-test-mk.
            self.assertEqual(
                runner.validate_ghc_src(str(src), require_utils=True), src)

    def test_validate_default_config_checked(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _fake_tree(Path(tmp))
            (src / "testsuite" / "config" / "ghc").unlink()
            with self.assertRaises(SystemExit):
                runner.validate_ghc_src(str(src))

    def test_test_mk_bundle_keys_and_values(self):
        bundle = runner.test_mk_env_bundle(
            test_hc="/t/hc", ghc_pkg="/t/ghc-pkg", hp2ps="/t/hp2ps",
            hpc="/t/hpc", runghc="/t/runghc", test_cc="/t/cc",
            always_flags="FLAGS", skip_perf_tests=True)
        self.assertEqual(dict(bundle), {
            "TEST_HC": "/t/hc", "GHC_PKG": "/t/ghc-pkg",
            "HP2PS_ABS": "/t/hp2ps", "HPC": "/t/hpc",
            "RUNGHC": "/t/runghc", "TEST_CC": "/t/cc",
            "TEST_HC_OPTS": "FLAGS", "SKIP_PERF_TESTS": "YES"})

    def test_test_mk_bundle_skips_perf_absent_by_default(self):
        bundle = runner.test_mk_env_bundle(
            test_hc="/t/hc", ghc_pkg="/t/g", hp2ps="", hpc="",
            runghc="", test_cc="", always_flags="F",
            skip_perf_tests=False)
        self.assertNotIn("SKIP_PERF_TESTS", dict(bundle))
        self.assertEqual(dict(bundle)["HP2PS_ABS"], "")


class DryRunPositiveTest(unittest.TestCase):
    """Positive (``+``): ``--dry-run`` emits the upstreamable recipe."""

    def _base_argv(self, root, src, extra=()):
        return (["--ghc-src", str(src), "--hc", "/tmp/fake-hc",
                 "--ghc-pkg", "/tmp/fake-ghc-pkg",
                 "--hp2ps", "/tmp/fake-hp2ps", "--hpc", "/tmp/fake-hpc",
                 "--runghc", "/tmp/fake-runghc", "--test-cc", "/tmp/fake-cc",
                 "--way", "normal",
                 "--junit", str(root / "j.xml"),
                 "--summary-file", str(root / "s.txt"),
                 "--dry-run"] + list(extra))

    def test_dry_run_emits_recipe_env(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            out = _dry_run(self._base_argv(root, _fake_tree(root)), root)
            for key, value in (("TEST_HC", "/tmp/fake-hc"),
                               ("GHC_PKG", "/tmp/fake-ghc-pkg"),
                               ("RUNGHC", "/tmp/fake-runghc"),
                               ("HPC", "/tmp/fake-hpc"),
                               ("HP2PS_ABS", "/tmp/fake-hp2ps"),
                               ("TEST_CC", "/tmp/fake-cc")):
                self.assertIn("%s=%s" % (key, value), out)
            self.assertIn("TEST_HC_OPTS=", out)
            self.assertIn("--config", out)
            self.assertIn("compiler=/tmp/fake-hc", out)

    def test_use_test_mk_bundle(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            out = _dry_run(
                self._base_argv(root, _fake_tree(root),
                                ["--use-test-mk",
                                 "--metrics-file", "m.csv"]),
                root)
            # Canonical nix-ci flags travel via the -e channel.
            self.assertIn(NIX_CI_TEST_HC_OPTS, out)
            # Perf tests are skipped exactly like SKIP_PERF_TESTS=YES.
            self.assertIn("--skip-perf-tests", out)
            self.assertIn("SKIP_PERF_TESTS=YES", out)
            # test.mk defaults to in-tree runs.
            self.assertIn("config.local=True", out)
            # test.mk METRICS_FILE passes through to the driver.
            self.assertIn("--metrics-file", out)

    def test_skip_perf_tests_flag_forwarded(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            out = _dry_run(
                self._base_argv(root, _fake_tree(root),
                                ["--skip-perf-tests"]),
                root)
            self.assertIn("--skip-perf-tests", out)
            self.assertIn("SKIP_PERF_TESTS=YES", out)

    def test_skip_perf_tests_env_honored(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            out = _dry_run(self._base_argv(root, _fake_tree(root)),
                           root, {"SKIP_PERF_TESTS": "YES"})
            self.assertIn("--skip-perf-tests", out)
            self.assertIn("SKIP_PERF_TESTS=YES", out)


class FailClosedNegativeTest(unittest.TestCase):
    """Negative (``-``): misconfiguration fails closed, never runs."""

    def test_missing_ghc_src_fails_closed(self):
        with mock.patch.dict(os.environ, _HERMETIC_ENV):
            with self.assertRaises(SystemExit):
                runner.main(["--hc", "/tmp/fake-hc"])

    def test_nonexistent_ghc_src_fails_closed(self):
        with mock.patch.dict(os.environ, _HERMETIC_ENV):
            with self.assertRaises(SystemExit):
                runner.main(["--hc", "/tmp/fake-hc",
                             "--ghc-src", "/nonexistent-ghc-src-95b"])

    def test_invalid_hc_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            with mock.patch.dict(os.environ, _HERMETIC_ENV):
                os.environ.pop("CONFIG", None)
                with self.assertRaises(SystemExit) as ctx:
                    runner.main(["--hc", "/nonexistent-hc-95b",
                                 "--ghc-src", str(src),
                                 "--way", "normal",
                                 "--junit", str(root / "j.xml"),
                                 "--summary-file", str(root / "s.txt")])
            # The probe (not the config default) refuses the bad
            # compiler.
            self.assertIn("cannot probe compiler", str(ctx.exception))

    def test_use_test_mk_testsuite_only_src_fails_closed(self):
        # No utils/: T23103-style extra_files
        # (utils/check-exact/ExactPrint.hs) would framework-fail with
        # 'extra_file does not exist' — refuse up front instead.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root, with_utils=False)
            with mock.patch.dict(os.environ, _HERMETIC_ENV):
                with self.assertRaises(SystemExit) as ctx:
                    runner.main(["--hc", "/tmp/fake-hc",
                                 "--ghc-src", str(src),
                                 "--use-test-mk", "--dry-run",
                                 "--junit", str(root / "j.xml"),
                                 "--summary-file", str(root / "s.txt")])
            self.assertIn("utils", str(ctx.exception))

    def test_nix_store_hadrian_source_path_allowed_while_real_hadrian_flag_refused(self):
        # Regression (job-0092): Nix GHC source checkouts named
        # /nix/store/<32char>-hadrian-source must not trip the
        # zero-Hadrian/Cabal tool guard, while genuine hadrian/cabal
        # tool tokens anywhere in argv must still fail closed.
        args = runner.parse_args([
            "--ghc-src", "/nix/store/2xqn6zk9cvyhziyj1xmm8xsb1zl308dn-hadrian-source",
            "--config-file", "/nix/store/2xqn6zk9cvyhziyj1xmm8xsb1zl308dn-hadrian-source/testsuite/config/ghc",
            "--hc", "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-9.14/bin/ghc",
            "--way", "normal",
            "--junit", "/tmp/j.xml",
            "--summary-file", "/tmp/s.txt",
        ])
        facts = dict(_FACTS)
        tools = {
            "ghc_pkg": "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-9.14/bin/ghc-pkg",
            "haddock": "",
            "hpc": "",
            "hp2ps": "",
            "gs": "",
            "unlit": "",
            "timeout_prog": "/tmp/timeout",
            "have_fast_bignum": "True",
            "have_gdb": "False",
            "have_readelf": "False",
            "runtests": "/nix/store/2xqn6zk9cvyhziyj1xmm8xsb1zl308dn-hadrian-source/testsuite/driver/runtests.py",
            "config_file": "/nix/store/2xqn6zk9cvyhziyj1xmm8xsb1zl308dn-hadrian-source/testsuite/config/ghc",
            "rootdirs": ["/nix/store/2xqn6zk9cvyhziyj1xmm8xsb1zl308dn-hadrian-source/testsuite/tests"],
        }
        # Positive + regression: Nix store -hadrian-source checkout passes
        argv = runner.build_argv(args, facts, tools)
        self.assertTrue(any("2xqn6zk9cvyhziyj1xmm8xsb1zl308dn-hadrian-source" in a for a in argv))
        # Negative: genuine hadrian tool invocation still fails closed
        bad_tools = dict(tools, ghc_pkg="/usr/local/bin/hadrian-ghc-pkg")
        with self.assertRaises(ValueError):
            runner.build_argv(args, facts, bad_tools)


if __name__ == "__main__":
    unittest.main()
