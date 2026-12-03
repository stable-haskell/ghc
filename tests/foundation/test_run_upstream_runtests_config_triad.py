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
import signal
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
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
    # Compiler version identity for the Lane 113 foreign-testsuite
    # guard (stock 9.14.1, matching the configure.ac below).
    "ghc_numeric_version": "9.14.1", "project_version": "9.14.1",
    "project_commit": "",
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
    # Release identity for the Lane 113 foreign-testsuite guard
    # (stock 9.14.1, matching _FACTS above).
    (src / "configure.ac").parent.mkdir(parents=True, exist_ok=True)
    (src / "configure.ac").write_text(
        "AC_INIT([The Glorious Haskell Compilation System], [9.14.1],\n"
        "        [glasgow-haskell-bugs@haskell.org], [ghc])\n",
        encoding="utf-8")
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


# Lane 102 (``stock`` / ``stock-stable-ghc`` 100% baselines): four
# harness/packaging gaps from job-0185 (8,526 PASS / 9 FAIL).  Every
# run here is a unit probe or a ``--dry-run``/fully mocked ``main``;
# nothing executes the real driver (INV-TEST-001..003).
_POSIX_SIGHUP = os.name == "posix" and hasattr(signal, "SIGHUP")


def _make_exe(path):
    path.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _strip_write_bits(tree):
    """Store-like read-only tree (``0755`` -> ``0555``, exec bits kept)."""
    for dirpath, dirnames, filenames in os.walk(tree):
        for name in filenames:
            p = os.path.join(dirpath, name)
            if not os.path.islink(p):
                os.chmod(p, os.stat(p).st_mode & ~0o222)
        for name in dirnames:
            p = os.path.join(dirpath, name)
            if not os.path.islink(p):
                os.chmod(p, os.stat(p).st_mode & ~0o222)
    os.chmod(tree, os.stat(tree).st_mode & ~0o222)


def _restore_write_bits(tree):
    """Owner-write back so ``TemporaryDirectory`` cleanup can remove."""
    if not os.path.lexists(tree):
        return
    for dirpath, dirnames, filenames in os.walk(tree):
        for name in filenames:
            p = os.path.join(dirpath, name)
            if not os.path.islink(p):
                os.chmod(p, os.stat(p).st_mode | 0o200)
        for name in dirnames:
            p = os.path.join(dirpath, name)
            if not os.path.islink(p):
                os.chmod(p, os.stat(p).st_mode | 0o700)
    os.chmod(tree, os.stat(tree).st_mode | 0o700)


class SighupPreexecRegressionTest(unittest.TestCase):
    """Regression: the driver child resets nohup-inherited ``SIG_IGN``.

    Queue runners launch remote commands under ``nohup``
    (``SIGHUP`` = ``SIG_IGN``); the ignore disposition is inherited
    into the driver child, where upstream ``process009`` then observes
    ``ExitSuccess`` instead of ``ExitFailure (-1)``.  The driver spawn
    carries a POSIX ``preexec_fn`` resetting ``SIGHUP`` to
    ``SIG_DFL`` so the test observes standard delivery.
    """

    @unittest.skipUnless(_POSIX_SIGHUP, "POSIX SIGHUP only")
    def test_child_reset_restores_sig_dfl_despite_parent_sig_ign(self):
        previous = signal.getsignal(signal.SIGHUP)
        signal.signal(signal.SIGHUP, signal.SIG_IGN)
        try:
            runner._restore_sighup_dfl()
            self.assertEqual(signal.getsignal(signal.SIGHUP),
                             signal.SIG_DFL)
        finally:
            signal.signal(signal.SIGHUP, previous)

    @unittest.skipUnless(_POSIX_SIGHUP, "POSIX SIGHUP only")
    def test_driver_preexec_fn_installed_on_posix(self):
        self.assertIs(runner._driver_preexec_fn(),
                      runner._restore_sighup_dfl)

    @unittest.skipUnless(_POSIX_SIGHUP, "POSIX SIGHUP only")
    def test_main_driver_spawn_carries_sighup_reset(self):
        # End to end through the widened ``subprocess.run`` call shape:
        # ``main`` passes the resetting ``preexec_fn`` to the driver
        # spawn, and invoking it flips a nohup-style ``SIG_IGN`` back
        # to ``SIG_DFL``.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            hc = root / "hc"
            _make_exe(hc)
            junit = root / "j.xml"
            junit.write_text('<testsuite name="fake" tests="0">'
                             "</testsuite>", encoding="utf-8")
            summary = root / "s.txt"
            summary.write_text("fake summary\n", encoding="utf-8")
            old = (runner.probe_compiler, runner.resolve_ghc_pkg,
                   runner.resolve_timeout_prog, runner.have_fast_bignum,
                   runner.have_gdb_readelf, runner.subprocess.run)
            runner.probe_compiler = lambda h: dict(_FACTS)
            runner.resolve_ghc_pkg = (
                lambda hc, explicit, target=None, libdir="":
                "/tmp/fake-ghc-pkg")
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            seen = {}

            def _fake_spawn(argv, env=None, check=False, preexec_fn=None,
                            cwd=None, capture_output=False, text=False,
                            timeout=None):
                seen["preexec_fn"] = preexec_fn

                class _Proc:
                    returncode = 0
                    stdout = ""
                    stderr = ""
                return _Proc()
            runner.subprocess.run = _fake_spawn
            env = dict(_HERMETIC_ENV)
            env["PATH"] = ""
            try:
                with mock.patch.dict(os.environ, env):
                    os.environ.pop("CONFIG", None)
                    with redirect_stdout(io.StringIO()), redirect_stderr(
                            io.StringIO()):
                        rc = runner.main(
                            ["--ghc-src", str(src), "--hc", str(hc),
                             "--way", "normal",
                             "--junit", str(junit),
                             "--summary-file", str(summary)])
            finally:
                (runner.probe_compiler, runner.resolve_ghc_pkg,
                 runner.resolve_timeout_prog, runner.have_fast_bignum,
                 runner.have_gdb_readelf, runner.subprocess.run) = old
            self.assertEqual(rc, 0)
            reset = seen.get("preexec_fn")
            self.assertIs(reset, runner._restore_sighup_dfl)
            previous = signal.getsignal(signal.SIGHUP)
            signal.signal(signal.SIGHUP, signal.SIG_IGN)
            try:
                reset()
                self.assertEqual(signal.getsignal(signal.SIGHUP),
                                 signal.SIG_DFL)
            finally:
                signal.signal(signal.SIGHUP, previous)


class SighupPreexecNegativeTest(unittest.TestCase):
    """Negative (``-``): safe no-op when ``SIGHUP`` cannot be reset."""

    def test_restore_noop_without_sighup(self):
        # A platform without ``SIGHUP`` never reaches for ``signal``:
        # best-effort return, never a crash in the child setup.
        with mock.patch.object(signal, "SIGHUP", None, create=True):
            runner._restore_sighup_dfl()

    def test_preexec_none_without_sighup(self):
        with mock.patch.object(signal, "SIGHUP", None, create=True):
            self.assertIsNone(runner._driver_preexec_fn())

    def test_preexec_none_off_posix(self):
        # ``preexec_fn`` is POSIX-only (passing it on Windows raises
        # ``ValueError``), so non-POSIX platforms install nothing.
        with mock.patch.object(os, "name", "nt"):
            self.assertIsNone(runner._driver_preexec_fn())


class StagedSiblingsRegressionTest(unittest.TestCase):
    """Regression: ``uniques`` sees ``../../compiler`` + ``../../linters``.

    Staging a read-only ``--ghc-src`` copies only ``testsuite/``; the
    ``uniques`` linter test resolves tree-root-relative siblings and
    otherwise fails with ``check-uniques: run from wrong
    directory?``.  ``compiler/`` and ``linters/`` are therefore
    symlinked (read-only, never copied) beside the staged copy.
    """

    def test_staged_top_links_compiler_and_linters(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            (src / "compiler").mkdir()
            (src / "compiler" / "GHC.hs").write_text(
                "-- fake\n", encoding="utf-8")
            (src / "linters").mkdir()
            (src / "linters" / "check-uniques.sh").write_text(
                "#!/bin/sh\n", encoding="utf-8")
            _strip_write_bits(src / "testsuite")
            try:
                staged = runner.stage_writable_top(str(src), None)
            finally:
                _restore_write_bits(src / "testsuite")
            self.assertIsNotNone(staged)
            dest_root = Path(staged).parent
            for name in ("compiler", "linters"):
                link = dest_root / name
                self.assertTrue(link.is_symlink(), name)
                self.assertEqual(os.path.realpath(link),
                                 os.path.realpath(src / name))
            # The uniques expectation, resolved from the staged tests
            # dir exactly as a tree-root-relative test would: up two
            # from ``testsuite/tests`` lands on the checkout root.
            self.assertEqual(
                os.path.realpath(
                    os.path.join(staged, "tests", "..", "..", "compiler")),
                os.path.realpath(src / "compiler"))
            self.assertEqual(
                os.path.realpath(
                    os.path.join(staged, "tests", "..", "..", "linters")),
                os.path.realpath(src / "linters"))
            # Siblings are links into the store original, not copies.
            self.assertFalse((dest_root / "compiler" / "GHC.hs").is_file()
                             and not (dest_root / "compiler").is_symlink())


class StagedSiblingsNegativeTest(unittest.TestCase):
    """Negative (``-``): testsuite-only checkouts stage without siblings."""

    def test_staged_top_skips_absent_siblings(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            _strip_write_bits(src / "testsuite")
            try:
                staged = runner.stage_writable_top(str(src), None)
            finally:
                _restore_write_bits(src / "testsuite")
            self.assertIsNotNone(staged)
            dest_root = Path(staged).parent
            self.assertFalse(
                os.path.lexists(str(dest_root / "compiler")))
            self.assertFalse(
                os.path.lexists(str(dest_root / "linters")))

    def test_writable_top_needs_no_staging(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _fake_tree(root)
            self.assertIsNone(runner.stage_writable_top(str(src), None))


class RunghcSiblingPositiveTest(unittest.TestCase):
    """Positive (``+``): ``$hc_dir/runghc`` wins over stage2 (T17171a/b).

    The packaged oracle ``bin/runghc`` wrapper (see
    ``nix/native-ghc.nix``) resolves as the compiler sibling, ahead of
    the inplace stage2 ``runghc`` whose ``ghc-stage2`` target does not
    exist in the installed tree.
    """

    def _oracle(self, root, with_bin_runghc):
        oroot = root / "oracle"
        obin = oroot / "bin"
        obin.mkdir(parents=True)
        hc = _make_exe(obin / "ghc")
        if with_bin_runghc:
            _make_exe(obin / "runghc")
        stage2 = (oroot / "stage2" / "build" / "host" / "fake-arch"
                  / "runghc-9.14-runghc" / "build" / "runghc")
        stage2.mkdir(parents=True)
        _make_exe(stage2 / "runghc")
        return hc

    def test_hc_dir_runghc_preferred_over_stage2(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = self._oracle(root, with_bin_runghc=True)
            with mock.patch.dict(os.environ, dict(_HERMETIC_ENV)):
                os.environ.pop("CONFIG", None)
                with redirect_stderr(io.StringIO()):
                    got = runner.resolve_runghc(hc, "", None)
            self.assertEqual(got, str(root / "oracle" / "bin" / "runghc"))

    def test_oracle_packaging_ships_runghc_wrapper_and_iserv(self):
        # ``nix/native-ghc.nix`` (wired into ``flake.nix`` via
        # ``native-ghc``) installs the relocatable ``bin/runghc``
        # wrapper plus each built ``ghc-iserv`` flavor (T17171/T14028).
        text = (REPO / "nix" / "native-ghc.nix").read_text(
            encoding="utf-8")
        self.assertIn("$out/bin/runghc", text)
        self.assertIn("--run", text)
        self.assertIn('bindir', text)
        for prog in ("ghc-iserv", "ghc-iserv-dyn", "ghc-iserv-prof"):
            self.assertIn(prog, text)
        self.assertIn("_build/dist/bin/$prog", text)


if __name__ == "__main__":
    unittest.main()
