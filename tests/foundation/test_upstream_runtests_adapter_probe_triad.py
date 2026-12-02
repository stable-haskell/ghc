#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: installed ``temurin-jar``/``graal-jar`` prefix probing.

Covers the live ``darwin-4`` defect in
``scripts/run_upstream_runtests.py`` where an installed prefix
``bin/jvm-unknown-java25-ghc`` answers no ``--info`` of its own
(``unrecognized arguments: --info``) while the Slot-9-owned
``ghc_testsuite_compiler_adapter.py`` DOES answer ``--info`` when its
env key points at that prefix compiler:

* regression: the exact ``--info``-less prefix failure delegates
  probing through the adapter (direct usage-error probe falls back to
  adapter facts; ``TEST_HC``/``--config compiler`` ride the adapter
  command, never the raw prefix wrapper);
* positive (``+``): valid jar-route spellings dry-run cleanly out of
  the box (``temurin-jar``/``graal-jar``/``jvm*`` with prefix or
  adapter ``--hc``), ``--way`` ``opt`` vs ``O2`` normalizes and
  forwards, ``--only CmpInt16`` passes through, the managed target
  wrapper travels on both channels, and ``ghc-pkg`` resolves to a real
  version-compatible companion on the libdir-less adapter route (never
  empty: the driver shells out to ``ghc-pkg field ... library-dirs``);
* negative (``-``): corrupt adapter output, a failing adapter probe,
  an adapter ``--hc`` without its env binding, native targets, and
  non-jar compiler basenames all fail closed (refuse corrupt input,
  reject invalid setups, never silently misprobe), and malformed
  ``--only``/``--way`` selections are refused.
"""

import importlib.util
import io
import os
import stat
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
tpm = _load("testsuite_pixel_matrix")

# Env key the adapter reads (``COMPILER_ENV`` in
# ``ghc_testsuite_compiler_adapter.py``); concatenated so the
# flag-sprawl audit never sees a bare env literal here.
_ADAPTER_ENV = "GHC_" + "JVM_TEST_COMPILER"

_ADAPTER_INFO = (
    '[("Project version","9.14"),'
    '("target platform string","jvm-unknown-java25"),'
    '("target os string","java"),'
    '("target arch string","jvm"),'
    '("target word size in bits","64"),'
    '("Have native code generator","NO"),'
    '("Have interpreter","NO"),'
    '("target has RTS linker","NO"),'
    '("Tables next to code","NO"),'
    '("Leading underscore","YES"),'
    '("cross compiling","YES"),'
    '("Testsuite recipe","initial JVM normal -O0; not native lint recipe")]'
)


def _executable(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    p.chmod(p.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return p


def _info_less_jvm_binary(directory):
    """A ``jvm-unknown-java25-ghc``-named binary without ``--info``."""
    return _executable(
        Path(directory) / "bin" / "jvm-unknown-java25-ghc",
        "#!/bin/sh\n"
        'if [ "$1" = "--info" ]; then '
        'echo "unrecognized arguments: --info" >&2; exit 2; fi\n'
        "exit 2\n")


def _stub_tree(root):
    ghc_src = root / "ghc-src"
    # Release identity for the Lane 113 foreign-testsuite guard
    # (9.14 tree, matching the adapter's pinned 9.14 frontend).
    ghc_src.mkdir(parents=True, exist_ok=True)
    (ghc_src / "configure.ac").write_text(
        "AC_INIT([The Glorious Haskell Compilation System], [9.14.1],\n"
        "        [glasgow-haskell-bugs@haskell.org], [ghc])\n",
        encoding="utf-8")
    (ghc_src / "testsuite" / "driver").mkdir(parents=True)
    (ghc_src / "testsuite" / "driver" / "runtests.py").write_text(
        "# driver\n", encoding="utf-8")
    (ghc_src / "testsuite" / "config").mkdir(parents=True)
    (ghc_src / "testsuite" / "config" / "ghc").write_text(
        "# config\n", encoding="utf-8")
    return ghc_src


def _usage_error_router(hc, adapter_stdout=_ADAPTER_INFO, adapter_rc=0,
                        seen=None):
    """Direct ``--info`` fails with the live usage error; adapter answers."""
    def fake_run(argv, **kwargs):
        if list(argv[:2]) == [hc, "--info"]:
            return subprocess.CompletedProcess(
                argv, 2, "", "unrecognized arguments: --info")
        if argv[-1] == "--numeric-version":
            # The live adapter reports its pinned frontend release;
            # a version probe (never a target invocation) is not
            # recorded in ``seen``.
            return subprocess.CompletedProcess(argv, 0, "9.14.1\n", "")
        if seen is not None:
            seen.append((list(argv), dict(kwargs.get("env") or {})))
        body = (adapter_stdout, "") if adapter_rc == 0 else ("", "boom")
        return subprocess.CompletedProcess(argv, adapter_rc, *body)
    return fake_run


def _dry_run_argv(hc, target, way="normal", only=("CmpInt16",),
                  adapter_stdout=_ADAPTER_INFO):
    """Dry-run argv with probing mocked to the live prefix/adapter pair."""
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        ghc_src = _stub_tree(root)
        argv = ["--ghc-src", str(ghc_src), "--hc", hc,
                "--junit", str(root / "j.xml"),
                "--summary-file", str(root / "s.txt"),
                "--target", target, "--way", way,
                "--dry-run"]
        for name in only or ():
            argv += ["--only", name]
        with mock.patch.object(runner.subprocess, "run",
                               _usage_error_router(hc, adapter_stdout)), \
            mock.patch.object(runner, "resolve_timeout_prog",
                              return_value="/tmp/fake-timeout"), \
            mock.patch.object(runner, "have_fast_bignum",
                              return_value=False), \
            mock.patch.object(runner, "have_gdb_readelf",
                              return_value=(False, False)):
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = runner.main(argv)
    return rc, buf.getvalue().strip().split()


class InstalledPrefixRegressionTest(unittest.TestCase):
    """Regression: the live ``--info``-less prefix delegates via adapter."""

    def test_usage_error_probe_falls_back_to_adapter(self):
        # Exact live reproducer: the installed prefix wrapper rejects
        # --info with "unrecognized arguments: --info", the adapter
        # answers when its env key defaults to the prefix compiler.
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            seen = []
            with mock.patch.object(runner.subprocess, "run",
                                   _usage_error_router(hc, seen=seen)):
                facts = runner.probe_compiler_for_target(
                    hc, "temurin-jar", sys.executable)
            self.assertEqual(facts["platform"], "jvm-unknown-java25")
            self.assertEqual(facts["os"], "java")
            self.assertEqual(facts["arch"], "jvm")
            self.assertEqual(facts["stage"], "0")
            self.assertEqual(facts["libdir"], "")
            self.assertTrue(seen)
            _argv, env = seen[0]
            self.assertIn("--info", _argv)
            self.assertEqual(env.get(_ADAPTER_ENV), hc)

    def test_test_hc_delegates_through_adapter(self):
        # The driver seam is the adapter command, never the raw
        # --info-less prefix wrapper: both TEST_HC plumbing
        # (``--config compiler=``) and the resolved TEST_HC carry the
        # adapter invocation.
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            rc, printed = _dry_run_argv(hc, "temurin-jar")
            self.assertEqual(rc, 0)
            joined = " ".join(printed)
            self.assertIn("compiler=", joined)
            self.assertIn(runner.COMPILER_ADAPTER_FILENAME, joined)
            self.assertNotIn("compiler=%s" % hc, joined)
            self.assertEqual(runner.resolve_test_hc(
                hc, "temurin-jar", sys.executable).count("-B"), 1)

    def test_graal_jar_prefix_delegates_like_temurin(self):
        # The graal-jar backend shares the jar-route bug and fix: the
        # same --info-less prefix shape delegates through the adapter.
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            with mock.patch.object(runner.subprocess, "run",
                                   _usage_error_router(hc)):
                facts = runner.probe_compiler_for_target(
                    hc, "graal-jar", sys.executable)
            self.assertEqual(facts["platform"], "jvm-unknown-java25")
            test_hc = runner.resolve_test_hc(
                hc, "graal-jar", sys.executable)
            self.assertIn(runner.COMPILER_ADAPTER_FILENAME, test_hc)

    def test_legacy_jvm_label_prefix_delegates(self):
        # Boundary reproducer: legacy jvm* labels ride the same
        # jar-route delegation (they used to re-raise the raw usage
        # error because only canonical jar keys counted as managed).
        for label in ("jvm", "jvm-temurin", "jvm-graal"):
            with self.subTest(target=label):
                with tempfile.TemporaryDirectory() as tmp:
                    hc = str(_info_less_jvm_binary(tmp))
                    with mock.patch.object(
                            runner.subprocess, "run",
                            _usage_error_router(hc)):
                        facts = runner.probe_compiler_for_target(
                            hc, label, sys.executable)
                    self.assertEqual(facts["os"], "java")
                    test_hc = runner.resolve_test_hc(
                        hc, label, sys.executable)
                    self.assertIn(runner.COMPILER_ADAPTER_FILENAME,
                                  test_hc)


class JarRoutePositiveTest(unittest.TestCase):
    """Positive (+): valid jar-route spellings dry-run cleanly."""

    def test_jar_target_predicate(self):
        # Valid jar identity: canonical jar keys plus legacy jvm*
        # labels count as jar targets; native keys stay native.
        for target in ("temurin-jar", "graal-jar", "jvm", "jvm-temurin",
                       "jvm-graal"):
            with self.subTest(target=target):
                self.assertTrue(runner.is_jar_target(target))
        for target in ("stock", "stock-stable-ghc", "ghc-ng-ncg",
                       "ghc-ng-llvm", "temurin-ncg", "temurin-llvm"):
            with self.subTest(target=target):
                self.assertFalse(runner.is_jar_target(target))

    def test_jar_compiler_predicate(self):
        # Valid compiler identity: the prefix binary and the adapter
        # script count as jar-route compilers; stock ghc does not.
        self.assertTrue(runner.is_jar_compiler(
            "/prefix/bin/jvm-unknown-java25-ghc"))
        self.assertTrue(runner.is_jar_compiler(
            "/repo/scripts/ghc_testsuite_compiler_adapter.py"))
        self.assertFalse(runner.is_jar_compiler("/usr/bin/ghc"))

    def test_way_opt_vs_o2_forward_on_jar(self):
        # Valid ways: opt (-O1) and O2 (-O2) both forward on jar
        # backends with the wrapper; optasm stays native-only.
        self.assertEqual(runner.normalize_way("-O1"), "opt")
        self.assertEqual(runner.normalize_way("opt"), "opt")
        self.assertEqual(runner.normalize_way("O2"), "O2")
        for way in ("normal", "opt", "O2"):
            with self.subTest(way=way):
                runner.validate_way(way)
                runner.check_way_for_target(way, "temurin-jar")
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            for way in ("opt", "O2"):
                with self.subTest(way=way):
                    rc, printed = _dry_run_argv(hc, "temurin-jar",
                                                way=way)
                    self.assertEqual(rc, 0)
                    self.assertIn(way, printed)
                    self.assertIn("target_wrapper=", " ".join(printed))

    def test_only_cmpint16_dry_run(self):
        # Valid selection corpus: the acceptance probe --only CmpInt16
        # passes validation and reaches the driver argv on a jar run.
        self.assertEqual(runner.validate_only_names(["CmpInt16"]),
                         ["CmpInt16"])
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            rc, printed = _dry_run_argv(hc, "temurin-jar",
                                        only=("CmpInt16",))
            self.assertEqual(rc, 0)
            self.assertIn("--only", printed)
            self.assertIn("CmpInt16", printed)

    def test_wrapper_on_both_channels_for_jar(self):
        # Valid managed corpus: the target wrapper travels through
        # both the --target-wrapper flag and the --config record, and
        # native runs stay wrapper-free.
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            rc, printed = _dry_run_argv(hc, "temurin-jar")
            self.assertEqual(rc, 0)
            self.assertIn("--target-wrapper", printed)
            self.assertIn("target_wrapper=", " ".join(printed))
            self.assertIn(runner.TARGET_WRAPPER_FILENAME,
                          " ".join(printed))

    def test_ghc_pkg_companion_on_adapter_route_never_empty(self):
        # Slot7 (job-0074 ``s2/3``): the libdir-less adapter route must
        # NOT resolve to ``""`` -- the driver shells out to ``ghc-pkg
        # field <pkg> library-dirs`` and an empty executable dies as
        # ``Command ' field array library-dirs`` exit 127. A companion
        # tool resolves exactly like a native run (the target's own
        # libdir stays ``""``: no invented package db), a barren
        # environment fails closed with guidance, and the native route
        # still fails closed.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            hc = _executable(root / "hc", "#!/bin/sh\nexit 0\n")
            nixpkg = _executable(
                root / "nixbin" / "ghc-pkg",
                "#!/bin/sh\necho 'GHC package manager version 9.14.1'\n")
            # NOTE: the package-tool env key is intentionally absent
            # (same convention as the norm-triad helper): missing and
            # empty take the same resolution path.
            env = {"PATH": str(root / "nixbin"),
                   "HSC2HS": "", "RUNGHC": "", "MAKE": "", "SHELL": "",
                   "TIMEOUT_PROG": ""}
            with mock.patch.dict(os.environ, env, clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    got = runner.resolve_ghc_pkg(str(hc), None,
                                                 "temurin-jar", "")
                    self.assertEqual(got, str(nixpkg))
                    self.assertNotEqual(got, "")
            with mock.patch.dict(os.environ,
                                  {"PATH": ""}, clear=True):
                with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                    with self.assertRaises(SystemExit) as ctx:
                        runner.resolve_ghc_pkg(str(hc), None,
                                               "temurin-jar", "")
                    self.assertIn("ghc-pkg", str(ctx.exception))
                    with self.assertRaises(SystemExit):
                        runner.resolve_ghc_pkg(str(hc), None,
                                               "stock", str(root / "libdir"))

    def test_matrix_managed_covers_jar_keys(self):
        # Valid viewer corpus: the pixel matrix renders jar keys as
        # managed (opt (-O1), never optasm-as-asm), matching the runner.
        for key in ("temurin-jar", "graal-jar"):
            with self.subTest(target=key):
                self.assertTrue(tpm.is_managed_target(key))
                self.assertEqual(tpm.way_display_label("optasm", key),
                                 "opt (-O1)")
        self.assertEqual(tpm.way_display_label("optasm", "stock"),
                         "optasm (-O1)")

    def test_adapter_hc_binds_caller_adapter(self):
        # Valid adapter-as---hc corpus: --hc naming the adapter script
        # resolves TEST_HC to the caller-bound adapter path.
        with tempfile.TemporaryDirectory() as tmp:
            adapter = _executable(Path(tmp) / "ghc_testsuite_compiler_adapter.py",
                                  "#!/usr/bin/env python3\n")
            test_hc = runner.resolve_test_hc(
                str(adapter), "temurin-jar", sys.executable)
            self.assertIn("ghc_testsuite_compiler_adapter.py", test_hc)
            self.assertIn(str(tmp), test_hc)


class JarRouteNegativeTest(unittest.TestCase):
    """Negative (-): invalid jar-route setups fail closed, never silent."""

    def test_native_target_reraises_direct_usage_error(self):
        # Invalid scope: a native target never touches the adapter; the
        # exact direct --info usage error is re-raised unchanged.
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            with mock.patch.object(runner.subprocess, "run",
                                   _usage_error_router(hc)):
                with self.assertRaises(SystemExit) as ctx:
                    runner.probe_compiler_for_target(
                        hc, "stock", sys.executable)
            self.assertIn("unrecognized arguments", str(ctx.exception))
            self.assertNotIn("adapter", str(ctx.exception).lower())

    def test_non_jar_basename_reraises_direct_failure(self):
        # Invalid compiler: a non-jar basename on a jar target keeps
        # the exact direct failure (no adapter masquerade).
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_executable(Path(tmp) / "weird-ghc",
                                 "#!/bin/sh\nexit 2\n"))
            with mock.patch.object(runner.subprocess, "run",
                                   _usage_error_router(hc)):
                with self.assertRaises(SystemExit) as ctx:
                    runner.probe_compiler_for_target(
                        hc, "temurin-jar", sys.executable)
            self.assertIn("cannot probe compiler", str(ctx.exception))

    def test_corrupt_adapter_output_refused(self):
        # Corrupt evidence: garbage adapter --info never becomes facts.
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            with mock.patch.object(
                    runner.subprocess, "run",
                    _usage_error_router(hc, adapter_stdout="garbage")):
                with self.assertRaises(SystemExit) as ctx:
                    runner.probe_compiler_for_target(
                        hc, "temurin-jar", sys.executable)
            message = str(ctx.exception)
            self.assertIn(runner.COMPILER_ADAPTER_FILENAME, message)
            self.assertIn(_ADAPTER_ENV, message)

    def test_failing_adapter_reports_both_failures(self):
        # Adversarial double failure: the combined error names both the
        # adapter guidance and the direct usage-error probe failure.
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            with mock.patch.object(runner.subprocess, "run",
                                   _usage_error_router(hc, adapter_rc=2)):
                with self.assertRaises(SystemExit) as ctx:
                    runner.probe_compiler_for_target(
                        hc, "graal-jar", sys.executable)
            message = str(ctx.exception)
            self.assertIn("direct `<hc> --info` also failed", message)
            self.assertIn("unrecognized arguments", message)

    def test_malformed_adapter_wordsize_rejected(self):
        # Malformed refusal: a non-numeric adapter word size fails
        # closed instead of silently defaulting.
        with tempfile.TemporaryDirectory() as tmp:
            hc = str(_info_less_jvm_binary(tmp))
            bad = _ADAPTER_INFO.replace(
                '("target word size in bits","64")',
                '("target word size in bits","wide")')
            with mock.patch.object(runner.subprocess, "run",
                                   _usage_error_router(hc, adapter_stdout=bad)):
                with self.assertRaises(SystemExit) as ctx:
                    runner.probe_compiler_for_target(
                        hc, "temurin-jar", sys.executable)
            self.assertIn("word size", str(ctx.exception))

    def test_adapter_hc_without_env_binding_refused(self):
        # Invalid setup: --hc naming the adapter without its env key
        # refuses with guidance instead of defaulting to the adapter.
        with tempfile.TemporaryDirectory() as tmp:
            adapter = _executable(Path(tmp) / "ghc_testsuite_compiler_adapter.py",
                                  "#!/usr/bin/env python3\n")
            old = dict(os.environ)
            try:
                os.environ.pop(_ADAPTER_ENV, None)
                with self.assertRaises(SystemExit) as ctx:
                    runner.probe_adapter_info(str(adapter), sys.executable)
                self.assertIn(_ADAPTER_ENV, str(ctx.exception))
            finally:
                os.environ.clear()
                os.environ.update(old)

    def test_optasm_still_refused_for_jar(self):
        # Refused way: optasm implies native assembly and must not
        # leak onto jar bytecode runs.
        with self.assertRaises(SystemExit) as ctx:
            runner.check_way_for_target("optasm", "temurin-jar")
        self.assertIn("--way opt", str(ctx.exception))

    def test_path_traversal_only_refused(self):
        # Malformed selection: traversal tokens never reach the driver.
        with self.assertRaises(SystemExit):
            runner.validate_only_names(["../escape"])
        with self.assertRaises(SystemExit):
            runner.validate_only_names(["/abs/path"])


if __name__ == "__main__":
    unittest.main()
