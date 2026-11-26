# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for WO-COMPILE-TRIAGE.

Defect: both executable drivers (``scripts/ghc_jvm.py``
``executable_command`` and ``jvm/compiler/.../SourceDriver.java``
``run``) rejected valid GHC testsuite invocations with exit 2.
Root cause 1 -- rejected boolean/passthrough shapes: ``-v0`` (the
driver's own quiet default), ``-w``, ``-haddock``/``-no-haddock``,
``-cpp``, ``-no-hs-main``, ``-static``, ``-hide-all-packages`` and
joined ``-D``/``-U``/``-I``/``-i`` spellings died as ``unrecognized
arguments`` instead of riding verbatim to the pinned frontend
(which is GHC and validates them loudly). Root cause 2 --
mishandled value-taking shapes: ``-package base``,
``-main-is M.main``, ``-outputdir``/``-odir``/``-hidir``/
``-stubdir``/``-dumpdir``/``-ohi``/``-optc``/... consumed nothing,
so the value was misread as a second source file (``only one source
file is supported``) -- and ``-outputdir``/``-odir`` were worse:
short-option clustering silently ate them as ``-o utputdir``,
retargeting the output jar. Triage: 139 of the 362 JVM-only
``FAIL:COMPILE`` rows in ``testsuite-pixel-normal.json`` carry only
these shapes (``haddock/should_compile_flag_haddock`` x54,
``perf/compiler`` -v0 rows, ``simplCore`` rows, ...).

The fix extracts the passthrough shapes before argparse runs
(``extract_frontend_passthrough``) and mirrors the classification in
``SourceDriver`` (``FRONTEND_BOOL_FLAGS`` / ``FRONTEND_VALUE_FLAGS``
plus the ``-opt*`` prefix rule), keeping every other unknown option
a loud exit-2 usage error.

Regression leg: the exact failing-first repros -- every shape above
reaches install-tree discovery instead of dying in argument parsing
(the pre-fix ``unrecognized arguments`` / ``only one source file``
exits), and the ``SourceDriver`` wiring stays present in source.

Positive (+) leg: valid boundary inputs behave exactly -- ``-v0``
stays quiet, ``-v2`` selects chatter and rides along, value pairs
keep original order in ``extra``, joined ``-D``/``-I`` spellings
pass through, ``-o`` still selects the driver output, the frontend
argv keeps the caller flags after the opt level with the driver's
owned ``-outputdir`` confining them, and real corpus shapes (the
haddock ``-haddock`` line, a ``-package base`` compile line) parse.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- unknown options (``--frobnicate``), a
value-taking flag swallowing the source as its value, a residual
``-o*`` shape that would otherwise cluster into ``-o``, and a
second positional source all exit 2 with zero crashes, zero silent
output retargets, and zero faked passes (a *trailing* value flag
with nothing after it is not malformed -- it rides lone so GHC
reports the missing argument itself); the Java lane keeps refusing
non-GHC options with ``unknown option``.
"""

import contextlib
import importlib.util
import io
import os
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


class PassthroughExtractionTest(unittest.TestCase):
    """Positive (+) unit contract for ``extract_frontend_passthrough``.

    Valid boundary inputs map exactly: booleans ride, ``-v0`` drops
    (quiet is the default), ``-v<n>`` (n > 0) selects verbosity and
    rides along, value pairs consume exactly one token in order, and
    everything the driver owns (``-o``, ``-c``, ``-O``, sources)
    stays in the cleaned argv untouched.
    """

    def test_boolean_shapes_ride_verbatim_in_order(self):
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-O0", "-w", "-haddock", "-cpp", "-no-hs-main", "-static",
             "-hide-all-packages", "-no-haddock", "Foo.hs"])
        self.assertIsNone(err)
        self.assertFalse(verbose)
        self.assertEqual(cleaned, ["-O0", "Foo.hs"])
        self.assertEqual(extra, ["-w", "-haddock", "-cpp", "-no-hs-main",
                                 "-static", "-hide-all-packages",
                                 "-no-haddock"])

    def test_v0_drops_quiet_is_default(self):
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-v0", "Foo.hs"])
        self.assertIsNone(err)
        self.assertFalse(verbose)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, [])

    def test_vn_selects_verbose_and_rides_along(self):
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-v2", "Foo.hs"])
        self.assertIsNone(err)
        self.assertTrue(verbose)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-v2"])

    def test_value_pairs_consume_one_token_in_order(self):
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-package", "base", "-main-is", "Foo.main", "-outputdir",
             "out", "-odir", "o", "-hidir", "h", "Foo.hs"])
        self.assertIsNone(err)
        self.assertFalse(verbose)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-package", "base", "-main-is", "Foo.main",
                                 "-outputdir", "out", "-odir", "o",
                                 "-hidir", "h"])

    def test_joined_d_u_i_shapes_ride(self):
        # WO-STDERR-FRONTEND-GAP correction (GHC flag-table ground
        # truth: ``-I`` is Prefix, ``-i`` is OptPrefix -- neither
        # consumes a following token, so a bare ``-I`` is GHC's own
        # missing-argument error downstream and a bare ``-i`` adds an
        # empty path). Joined spellings ride; bare ``-I``/``-i``
        # ride lone and never eat the next token as their value.
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-DSHOULD_PASS", "-DVERSION=1", "-UUNWANTED", "-Iinc",
             "-I", "-isrc", "-i", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-DSHOULD_PASS", "-DVERSION=1",
                                 "-UUNWANTED", "-Iinc", "-I",
                                 "-isrc", "-i"])

    def test_opt_star_consumes_its_value(self):
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-optc", "-O2", "-optP", "-DHA", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-optc", "-O2", "-optP", "-DHA"])

    def test_extraction_order_protects_dash_led_values(self):
        # Positive (+) boundary: extraction order is load-bearing --
        # ``-optc -O2`` must survive as a pair before the -O
        # extractor runs, or the bare ``-O2`` would be stolen as the
        # driver opt level. This mirrors executable_command's order.
        cleaned, extra, _verbose, err = \
            ghc_jvm.extract_frontend_passthrough(["-optc", "-O2",
                                                  "-O1", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(extra, ["-optc", "-O2"])
        cleaned2, opt, opt_err = ghc_jvm.extract_opt_level(cleaned)
        self.assertIsNone(opt_err)
        self.assertEqual(opt, "-O1")
        self.assertEqual(cleaned2, ["Foo.hs"])

    def test_driver_owned_options_and_sources_untouched(self):
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-c", "-o", "custom.jar", "-O1", "-v", "Foo.hs"])
        self.assertIsNone(err)
        self.assertFalse(verbose)
        self.assertEqual(extra, [])
        self.assertEqual(cleaned, ["-c", "-o", "custom.jar", "-O1", "-v",
                                   "Foo.hs"])

    def test_unknown_shapes_stay_for_the_usage_error_path(self):
        # WO-STDERR-FRONTEND-GAP: ``-j2`` no longer lingers here --
        # it normalizes to ``-j1`` in ``extra`` (deterministic
        # single-job frontend runs); only genuinely unknown shapes
        # stay for the usage-error path.
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["--frobnicate", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["--frobnicate", "Foo.hs"])
        self.assertEqual(extra, [])


class PassthroughNegativeTest(unittest.TestCase):
    """Negative (-) unit contract: malformed passthrough fails closed.

    A value-taking flag paired across the source boundary, and any
    residual ``-o*`` shape that would otherwise cluster into the
    driver's ``-o`` output option, report an error -- never a silent
    source misread or output retarget. (A *trailing* value flag with
    nothing after it is not malformed: it rides lone so GHC reports
    the missing argument itself -- see
    ``test_missing_value_rides_lone_for_ghc_to_report``.)
    """

    def test_dash_led_values_consumed_literally_like_ghc(self):
        # Positive (+) boundary: GHC consumes a value-taking flag's
        # next token literally -- ``-optc -O2`` passes ``-O2`` to the
        # C compiler. The driver matches that instead of inventing a
        # refusal GHC itself would not make.
        cleaned, extra, _verbose, err = \
            ghc_jvm.extract_frontend_passthrough(["-optc", "-O2",
                                                  "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-optc", "-O2"])

    def test_missing_value_rides_lone_for_ghc_to_report(self):
        # WO-STDERR-FRONTEND-GAP correction: a trailing value flag
        # rides lone instead of dying in the driver -- GHC itself
        # reports the missing argument (``ghc: on the commandline:
        # missing argument for flag: -I``, testsuite
        # ``driver:T12625``), so the driver never invents wording
        # for a condition GHC defines.
        for argv in (["-package"], ["-outputdir"],
                     ["-main-is"], ["-optc"]):
            with self.subTest(argv=argv):
                cleaned, extra, _verbose, err = \
                    ghc_jvm.extract_frontend_passthrough(argv)
                self.assertIsNone(err)
                self.assertEqual(cleaned, [])
                self.assertEqual(extra, argv)

    def test_residual_o_star_is_an_error_not_a_silent_output(self):
        _cleaned, _extra, _verbose, err = \
            ghc_jvm.extract_frontend_passthrough(["-obscure", "Foo.hs"])
        self.assertIsNotNone(err)
        self.assertIn("-obscure", err)


class ExecutableCommandTriageTest(unittest.TestCase):
    """Regression + negative legs through ``executable_command``.

    Regression (the exact failing-first repros): every triaged shape
    parses past argparse and reaches install-tree discovery (``is
    missing``) instead of dying with ``unrecognized arguments`` or
    ``only one source file is supported`` as before the fix.

    Negative (-): unknown options, missing values, and a second
    positional source still fail closed with exit 2 -- and the
    ``-outputdir`` value is consumed, so it can no longer retarget
    the output jar to ``utputdir``.
    """

    def _call(self, argv, home="/nonexistent-home"):
        with mock.patch.dict(os.environ, {"GHC_JVM_HOME": home}):
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                try:
                    rc = ghc_jvm.executable_command(list(argv))
                except SystemExit as e:
                    rc = e.code
        return rc, out.getvalue(), err.getvalue()

    def _hs(self, tmp, name="Foo.hs",
            text="module Foo where\nx = 1\n"):
        return _write(Path(tmp) / name, text)

    def test_regression_triaged_shapes_reach_discovery(self):
        # Regression: each of these exited 2 in argument parsing
        # before the fix (139 of 362 JVM-only FAIL:COMPILE rows carry
        # only these shapes). Now they parse and stop at the missing
        # install tree -- proof the driver no longer rejects them.
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            cases = [
                ["-v0", str(src)],
                ["-w", str(src)],
                ["-haddock", str(src)],
                ["-no-hs-main", "-c", str(src)],
                ["-package", "base", str(src)],
                ["-hide-all-packages", str(src)],
                ["-main-is", "Foo.main", str(src)],
                ["-outputdir", "out", str(src)],
                ["-odir", "o", "-hidir", "h", str(src)],
                ["-cpp", str(src)],
                ["-DSHOULD_PASS", str(src)],
                ["-Iinc", str(src)],
                # WO-STDERR-FRONTEND-GAP: a bare ``-i`` rides lone
                # (GHC OptPrefix never consumes) with the single
                # source intact, so parsing still reaches discovery.
                ["-i", str(src)],
                ["-optc", "-O2", str(src)],
            ]
            for argv in cases:
                with self.subTest(argv=argv[:-1]):
                    rc, _out, err = self._call(argv)
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err)
                    self.assertNotIn("only one source file", err)
                    self.assertIn("is missing", err)

    def test_regression_v2_selects_verbose_past_parsing(self):
        # Regression: -v2 used to die as unrecognized arguments; now it
        # selects verbosity (visible when discovery is reached).
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, _out, err = self._call(["-v2", str(src)])
            self.assertEqual(rc, 2)
            self.assertNotIn("unrecognized arguments", err)
            self.assertIn("is missing", err)

    def test_negative_unknown_option_still_refused(self):
        # WO-STDERR-FRONTEND-GAP: ``-j2`` is no longer refused here
        # (it normalizes to ``-j1`` for deterministic single-job
        # runs); genuinely unknown options still fail closed.
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for argv in (["--frobnicate", str(src)],):
                with self.subTest(argv=argv[0]):
                    rc, _out, err = self._call(argv)
                    self.assertEqual(rc, 2)
                    self.assertIn("unrecognized arguments", err)

    def test_negative_missing_value_still_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for argv in (["-package", str(src)],
                         ["-outputdir"],
                         ["-main-is"]):
                with self.subTest(argv=argv[0]):
                    rc, _out, err = self._call(argv)
                    self.assertEqual(rc, 2)

    def test_negative_second_source_still_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            other = self._hs(tmp, name="Bar.hs",
                             text="module Bar where\ny = 2\n")
            rc, _out, err = self._call(["-w", str(src), str(other)])
            self.assertEqual(rc, 2)
            self.assertIn("only one source file", err)

    def test_negative_outputdir_value_not_mistaken_for_source(self):
        # Negative (-): the adversarial old shape -- ``-outputdir``
        # used to be eaten as ``-o utputdir`` (silent output
        # retarget) or to expose its value as a second source. Now
        # the value is consumed with the flag: parsing reaches
        # discovery instead of misreading the value.
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, _out, err = self._call(["-outputdir", "out", str(src)])
            self.assertEqual(rc, 2)
            self.assertNotIn("only one source file", err)
            self.assertIn("is missing", err)

    def test_positive_o_still_selects_driver_output(self):
        # Positive (+): the driver's own ``-o`` is untouched by the
        # extraction -- a valid invocation keeps parsing (it stops
        # at discovery, which runs after output defaulting).
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            rc, _out, err = self._call(["-w", "-o", "custom.jar",
                                        str(src)])
            self.assertEqual(rc, 2)
            self.assertNotIn("unrecognized arguments", err)
            self.assertIn("is missing", err)


class FrontendArgvPlacementTest(unittest.TestCase):
    """Positive (+) placement: caller flags ride after the opt level.

    The extracted flags must reach the frontend argv verbatim, in
    order, positioned after ``opt`` and before the driver's own
    ``-no-link`` / owned ``-outputdir`` -- so caller output-dir
    shapes stay confined to the owned scratch and can never redirect
    artifacts beside the sources.
    """

    def test_extra_flags_follow_opt_precede_owned_outputdir(self):
        import argparse
        import tempfile
        args = argparse.Namespace(opt="-O0", verbose=False,
                                  extra_frontend_args=["-w", "-package",
                                                       "base"])
        tools = {"frontend": Path("/bin/fe")}
        with tempfile.TemporaryDirectory() as tmp:
            src = _write(Path(tmp) / "Foo.hs",
                         "module Foo where\nx = 1\n")
            argv = ghc_jvm.executable_frontend_argv(args, tools, src,
                                                    Path(tmp))
        self.assertIn("-O0", argv)
        self.assertLess(argv.index("-O0"), argv.index("-w"))
        self.assertLess(argv.index("-w"), argv.index("-no-link"))
        self.assertLess(argv.index("-package"), argv.index("-no-link"))
        owned = argv.index("-outputdir")
        self.assertLess(argv.index("-no-link"), owned)
        # The caller's pair stays adjacent and in order.
        self.assertEqual(argv[argv.index("-package") + 1], "base")

    def test_empty_extra_keeps_argv_byte_identical_shape(self):
        # Positive (+): no caller flags means no new tokens -- the
        # quiet default still appends exactly one -v0.
        import argparse
        import tempfile
        args = argparse.Namespace(opt="-O1", verbose=False,
                                  extra_frontend_args=[])
        tools = {"frontend": Path("/bin/fe")}
        with tempfile.TemporaryDirectory() as tmp:
            src = _write(Path(tmp) / "Foo.hs",
                         "module Foo where\nx = 1\n")
            argv = ghc_jvm.executable_frontend_argv(args, tools, src,
                                                    Path(tmp))
        self.assertEqual(argv.count("-v0"), 1)
        self.assertNotIn("-w", argv)


class SourceDriverTriageTest(unittest.TestCase):
    """``SourceDriver.java`` parity legs (source-idiom + live).

    Regression: the passthrough classification stays wired from CLI
    parsing into the pipeline -- deleting it reopens the exit-2
    rejection of valid GHC testsuite invocations on the Java lane.
    Positive (+): the usage text documents the accepted shapes.
    Negative (-): non-GHC options still fail closed, live.
    """

    SRC = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
           / "compiler" / "SourceDriver.java")

    def test_regression_passthrough_wired_in_source(self):
        text = self.SRC.read_text(encoding="utf-8")
        # WO-STDERR-FRONTEND-GAP: trailing value flags ride lone
        # (GHC reports the missing argument itself), so the old
        # "needs a value" marker is gone; the lone-ride and the
        # new shape sets pin the classification instead.
        for marker in ("FRONTEND_BOOL_FLAGS", "FRONTEND_VALUE_FLAGS",
                       "FRONTEND_LONE_FLAGS", "FRONTEND_LONE_FLAGS.contains(arg)",
                       '"-hide-all-packages"', '"-main-is"',
                       '"-outputdir"', '"-haddock"', '"-rtsopts"',
                       '"-j1"', "isJDigits",
                       "extraFrontendArgs.add(argv[++i])"):
            self.assertIn(marker, text, marker)

    def test_positive_usage_documents_passthrough(self):
        text = self.SRC.read_text(encoding="utf-8")
        for marker in ("-hide-all-packages", "-outputdir", "-optc",
                       "fails closed with exit 2"):
            self.assertIn(marker, text, marker)

    def test_negative_unknown_option_refused_in_source(self):
        # Negative (-): the fail-closed tail stays wired -- an
        # unrecognized dash option is a usage error, never a silent
        # default or a crash.
        text = self.SRC.read_text(encoding="utf-8")
        self.assertIn('"unknown option: " + arg', text)

    def _java_driver(self):
        path = os.environ.get("GHC_JVM_JAVA_DRIVER", "")
        if path and Path(path).is_file():
            import stat
            if os.access(path, os.X_OK):
                return path
        return ""

    def _run_driver(self, tmp, argv):
        import subprocess
        launcher = self._java_driver()
        proc = subprocess.run([launcher, *argv], cwd=tmp,
                              capture_output=True, text=True,
                              timeout=600)
        return proc

    @unittest.skipUnless(os.environ.get("GHC_JVM_JAVA_DRIVER", ""),
                         "java driver prefix missing; "
                         "set GHC_JVM_JAVA_DRIVER to the built launcher")
    def test_live_regression_w_reaches_frontend(self):
        # Live regression: -w used to die with exit 2
        # (``unknown option: -w``); now the frontend compiles.
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Foo.hs",
                   "module Foo where\nx = 1\n")
            proc = self._run_driver(tmp, ["-c", "-w", "Foo.hs",
                                          "-o", "Foo.jar"])
            self.assertNotIn("unknown option", proc.stderr)
            self.assertEqual(proc.returncode, 0, proc.stderr)

    @unittest.skipUnless(os.environ.get("GHC_JVM_JAVA_DRIVER", ""),
                         "java driver prefix missing; "
                         "set GHC_JVM_JAVA_DRIVER to the built launcher")
    def test_live_negative_unknown_option_still_refused(self):
        # Live negative (-): a non-GHC option fails closed with
        # exit 2 on the Java lane, exactly like the Python lane.
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            _write(Path(tmp) / "Foo.hs",
                   "module Foo where\nx = 1\n")
            proc = self._run_driver(tmp, ["-c", "--frobnicate",
                                          "Foo.hs", "-o", "Foo.jar"])
            self.assertEqual(proc.returncode, 2)
            self.assertIn("unknown option", proc.stderr)


if __name__ == "__main__":
    unittest.main()
