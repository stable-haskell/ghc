# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: multi-module ``-odir`` /
``-hidir`` / ``-outputdir`` and ``-X`` flag fidelity (Batch 40 Slot 7A).

Audits the real GHC flags in ``docs/testing/testsuite-catalog.json``
(``driver/``, ``module/``, ``rename/``, ``typecheck/``) against
``scripts/ghc_jvm.py`` CLI parsing: ``-odir``, ``-hidir``, ``-stubdir``,
``-outputdir``, ``-package-env``, ``-package-id``, ``-XNoImplicitPrelude``,
``-Werror=...``, ``-Wwarn=...``, ``-optc`` / ``-optP``.

Regression leg: ``-package-env FILE`` / ``-package-env=FILE``
(``ghci/scripts:T19650``, ``-package-env my_package_env``) died in
argparse with ``unrecognized arguments`` -- the flag stayed in the
cleaned argv and its value leaked into the positionals -- even though
it is a benign GHC package-flag the pinned frontend validates
itself. It now forwards with its value, exactly like ``-package-db``.

Positive (+) leg: the audited shapes that already forwarded keep
forwarding (``-odir`` / ``-hidir`` / ``-stubdir`` / ``-outputdir`` with
separate and ``=``-joined values, ``driver:T9050`` ``-outputdir=.``;
``-package-id``; ``-XNoImplicitPrelude`` via ``ghci/scripts:T2182ghci2``;
``-Werror=`` via ``driver:T21682`` and ``-Wwarn=``; glued and bare
``-optc`` / ``-optP`` via ``cmm/should_compile:T24474*``), and caller
output-dir shapes stay ahead of the driver's own ``-outputdir .`` so
multi-module artifacts (``driver/T20030``, ``multipleHomeUnits``)
never escape the invocation directory.

Negative (-) leg: genuinely unsupported profiles (``-this-unit-id`` /
``-unit`` multi-unit identity, ``-SOMETHING_INVALID``), the ``-o*``
clustering trap (``-outputdirX``), and malformed ``-O`` spellings fail
closed with exit 2 ``unrecognized arguments`` -- never silently
accepted, never weakened.
"""

import argparse
import contextlib
import importlib.util
import io
import os
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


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


def _passthrough(argv):
    cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(argv)
    assert err is None, err
    return cleaned, extra


class PackageEnvRegressionTest(unittest.TestCase):
    """Regression: ``-package-env`` forwards instead of dying in argparse.

    Failing-first shape: ``executable_command(["-package-env",
    "my_package_env", src])`` exited 2 with ``unrecognized arguments:
    -package-env`` before the fix (the catalog witness is
    ``ghci/scripts:T19650``); it now parses and fails closed only at
    install-tree discovery, exactly like ``-package-db``.
    """

    def _call(self, argv, home="/nonexistent-home"):
        with mock.patch.dict(os.environ, {"GHC_JVM_HOME": home}):
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                try:
                    rc = ghc_jvm.executable_command(argv)
                except SystemExit as e:
                    rc = e.code
        return rc, out.getvalue(), err.getvalue()

    def _hs(self, tmp, name="Main.hs"):
        return _write(Path(tmp) / name, "module Main where\nmain = 1\n")

    def test_package_env_separate_value_forwards_with_value(self):
        cleaned, extra = _passthrough(
            ["-package-env", "my_package_env", "Foo.hs"])
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-package-env", "my_package_env"])

    def test_package_env_joined_spelling_rides_whole(self):
        cleaned, extra = _passthrough(
            ["-package-env=my_package_env", "Foo.hs"])
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-package-env=my_package_env"])

    def test_package_env_reaches_discovery_not_argparse(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for argv in (["-package-env", "my_package_env", str(src)],
                         ["-package-env=my_package_env", str(src)]):
                with self.subTest(argv=argv):
                    rc, out, err = self._call(argv)
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err)
                    self.assertIn("is missing", err)


class AuditedFlagsPositiveTest(unittest.TestCase):
    """Positive (+): every audited benign shape forwards verbatim."""

    def _call(self, argv, home="/nonexistent-home"):
        with mock.patch.dict(os.environ, {"GHC_JVM_HOME": home}):
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                try:
                    rc = ghc_jvm.executable_command(argv)
                except SystemExit as e:
                    rc = e.code
        return rc, out.getvalue(), err.getvalue()

    def _hs(self, tmp, name="Main.hs"):
        return _write(Path(tmp) / name, "module Main where\nmain = 1\n")

    def test_dir_flags_forward_with_values(self):
        # Separate-value and =-joined spellings (driver:T9050 rides
        # -outputdir=.) travel verbatim, in order, with the value.
        cases = [
            (["-odir", "od"], ["-odir", "od"]),
            (["-hidir", "hd"], ["-hidir", "hd"]),
            (["-stubdir", "sd"], ["-stubdir", "sd"]),
            (["-outputdir", "od"], ["-outputdir", "od"]),
            (["-outputdir=."], ["-outputdir=."]),
            (["-odir=od"], ["-odir=od"]),
        ]
        for argv, want in cases:
            with self.subTest(argv=argv):
                cleaned, extra = _passthrough([*argv, "Foo.hs"])
                self.assertEqual(cleaned, ["Foo.hs"])
                self.assertEqual(extra, want)

    def test_package_id_forwards_both_spellings(self):
        for argv, want in ((["-package-id", "base-1"],
                            ["-package-id", "base-1"]),
                           (["-package-id=base-1"],
                            ["-package-id=base-1"])):
            with self.subTest(argv=argv):
                cleaned, extra = _passthrough([*argv, "Foo.hs"])
                self.assertEqual(cleaned, ["Foo.hs"])
                self.assertEqual(extra, want)

    def test_package_env_disable_spelling_forwards_literally(self):
        # GHC's ``-package-env -`` (empty environment) rides literally;
        # the pinned frontend owns its meaning.
        cleaned, extra = _passthrough(["-package-env", "-", "Foo.hs"])
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-package-env", "-"])

    def test_x_no_implicit_prelude_reaches_discovery(self):
        # ghci/scripts:T2182ghci2: the -X single-token lane.
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for flag in ("-XNoImplicitPrelude", "-XOverlappingInstances",
                         "-XCPP"):
                with self.subTest(flag=flag):
                    rc, out, err = self._call([flag, str(src)])
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err)
                    self.assertIn("is missing", err)

    def test_w_error_warn_eq_reach_discovery(self):
        # driver:T21682 (-Werror=) and the WarningCategory -Wwarn= rows.
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for flag in ("-Werror=unrecognised-warning-flags",
                         "-Werror", "-Wwarn=extended-warnings",
                         "-Wall"):
                with self.subTest(flag=flag):
                    rc, out, err = self._call([flag, str(src)])
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err)
                    self.assertIn("is missing", err)

    def test_optc_optP_forward_glued_and_bare(self):
        # cmm:T24474 glued shapes plus the bare HasArg spellings.
        cases = [
            (["-optc-DFOO"], ["-optc-DFOO"]),
            (["-optc", "-O2"], ["-optc", "-O2"]),
            (["-optP", "-DFOO"], ["-optP", "-DFOO"]),
            (["-optP=-DFOO"], ["-optP=-DFOO"]),
        ]
        for argv, want in cases:
            with self.subTest(argv=argv):
                cleaned, extra = _passthrough([*argv, "Foo.hs"])
                self.assertEqual(cleaned, ["Foo.hs"])
                self.assertEqual(extra, want)

    def test_caller_output_dirs_stay_ahead_of_driver_outputdir(self):
        # Multi-module confinement: caller -odir/-hidir/-outputdir ride
        # before the driver's own ``-outputdir .``, so artifacts never
        # escape to the source tree (driver/T20030, multipleHomeUnits).
        args = argparse.Namespace(
            opt="-O1",
            extra_frontend_args=["-odir", "od", "-hidir", "hd",
                                 "-outputdir", "caller"],
            source="Main.hs", extra_source_spellings=[])
        tools = {"frontend": Path("/bin/ghcejvm-frontend")}
        argv = ghc_jvm.executable_frontend_argv(
            args, tools, Path("/w/Main.hs"), Path("/w/tmp"))
        tail = argv[argv.index("-no-link"):]
        self.assertEqual(tail[:2], ["-no-link", "-outputdir"])
        driver_at = len(argv) - 1 - argv[::-1].index("-outputdir")
        self.assertEqual(argv[driver_at + 1], ".")
        for flag in ("-odir", "-hidir"):
            self.assertLess(argv.index(flag), argv.index("-no-link"))
        caller_at = argv.index("-outputdir")
        self.assertEqual(argv[caller_at + 1], "caller")
        self.assertLess(caller_at, driver_at)


class UnsupportedFlagsNegativeTest(unittest.TestCase):
    """Negative (-): unsupported profiles refuse loudly, never silently."""

    def _call(self, argv, home="/nonexistent-home"):
        with mock.patch.dict(os.environ, {"GHC_JVM_HOME": home}):
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                try:
                    rc = ghc_jvm.executable_command(argv)
                except SystemExit as e:
                    rc = e.code
        return rc, out.getvalue(), err.getvalue()

    def _hs(self, tmp, name="Main.hs"):
        return _write(Path(tmp) / name, "module Main where\nmain = 1\n")

    def test_unsupported_profiles_refuse_with_usage_error(self):
        # Multi-unit identity (-unit/-this-unit-id) and unknown shapes
        # are out of contract: exit 2, named loudly, never forwarded.
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for argv in (["-this-unit-id", "foo", str(src)],
                         ["-unit", "foo-1.0", str(src)],
                         ["-SOMETHING_INVALID", str(src)],
                         ["-Zfoo", str(src)]):
                with self.subTest(argv=argv):
                    rc, out, err = self._call(argv)
                    self.assertEqual(rc, 2)
                    self.assertIn("unrecognized arguments", err)

    def test_o_clustering_trap_refuses(self):
        # -outputdirX must not cluster into the driver's -o output
        # option (the historical ``utputdir`` jar-name trap).
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, out, err = self._call(["-outputdirX", str(src)])
            self.assertEqual(rc, 2)
            self.assertIn("unrecognized arguments", err)

    def test_malformed_opt_level_refuses(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, out, err = self._call(["-Ofoo", str(src)])
            self.assertEqual(rc, 2)
            self.assertIn("unrecognized arguments", err)


if __name__ == "__main__":
    unittest.main()
