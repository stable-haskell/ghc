# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for WO-STDERR-FRONTEND-GAP.

Defect: both executable drivers (``scripts/ghc_jvm.py``
``executable_command`` and ``jvm/compiler/.../SourceDriver.java``
``run``) still rejected valid GHC testsuite invocations with exit 2
-- not for the WO-COMPILE-TRIAGE shapes, but for the further
stderr/CLI-format gap the testsuite matrix carries: ``-rtsopts`` /
``-rtsopts=`` (``driver/should_fail:T11789b``), ``+RTS ... -RTS``
(``pmcheck:T11303``, ``rts:T25198``), ``-j``/``-j<n>``
(``driver:T12062``, ``typecheck/should_fail:T12035j``),
``-m`` machine flags (``llvm:T25019``), ``-g``/``-g<n>``
(``codeGen:T10667``, ``corelint:T21152``), ``-prof``
(``profiling:proffail001``), ``-fplugin*`` value-taking
(``plugins:plugins04``: the plugin name leaked as a second source),
``-dinline-check``/``-drule-check`` value-taking
(``driver:inline-check``: the phase leaked as a second source),
``-package=`` joined spellings (``warnings:T23212``), and bare
``-I`` (``driver:T12625``: the source file was eaten as the include
dir because GHC's ``Prefix`` ``-I`` never consumes a following
token). The same release also fixes a WO-COMPILE-TRIAGE ordering
defect both drivers shared: the joined ``-i`` prefix rule shadowed
the exact ``-ignore-package`` value flag (``package:T4806/T4806a``:
``containers``/``deepseq`` leaked as second sources).

The matching frontend gap lives in ``frontend/app/Main.hs``: unknown
dash-led flags fell through GHC's lenient ``parseDynamicFlags`` into
``guessTarget`` and died as ``Uncaught exception ... HasCallStack``
instead of GHC's ``unrecognised flag`` diagnostics, and dynamic flag
warnings (e.g. ``-Wunrecognised-warning-flags -Wfoobar``,
``driver:T11429a/c``) were dropped instead of printed. The frontend
now replicates the ``ghc`` binary's command-line error pipeline with
GHC's own functions (``flagSuggestions`` over
``allNonDeprecatedFlags``, ``printOrThrowDiagnostics``,
``defaultErrorHandler``-compatible rendering at GHC's ``ghc``
command-line-error location), so testsuite ``.stderr`` goldens
compare byte-identically after normalization.

No oracle or normalizer is touched: every expectation below pins
driver/frontend behavior against pinned-GHC ground truth (flag
table ``compiler/GHC/Driver/Session.hs``, oracle ``ghc`` probes).

Regression leg: every newly-fixed shape parses past argument
classification and reaches install-tree discovery (the pre-fix
``unrecognized arguments`` / ``only one source file is supported``
exits), and the ``SourceDriver`` / frontend wiring stays present in
source.

Positive (+) leg: valid boundary inputs behave exactly -- ``-j1``
stays ``-j1``, invalid ``-j0`` and malformed ``-jx`` ride verbatim
for GHC's own errors, ``-package=`` keeps order in ``extra``,
bare ``-I``/``-i``/``-D``/``-U``/``-RTS`` ride lone, ``+RTS``
brackets (terminated or degenerate) ride whole, the ``-ignore-package``
value pairs with its flag, and the frontend argv keeps caller flags
after the opt level with the driver's owned ``-outputdir``
confining them.

Negative (-) leg: corrupt/adversarial inputs fail closed
deterministically -- unknown options (``--frobnicate``), a residual
``-o*`` shape that would otherwise cluster into ``-o``, a genuinely
second positional source, and a missing ``-o`` value all exit 2
with zero crashes, zero silent output retargets, and zero faked
passes; the Java lane keeps refusing non-GHC options with
``unknown option``.
"""

import contextlib
import importlib.util
import io
import os
import unittest
from pathlib import Path
from types import SimpleNamespace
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


class PassthroughGapRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first repros reach discovery.

    Every shape below died in driver argument parsing before the
    fix (exit 2 ``unrecognized arguments`` or ``only one source
    file is supported``); each is a real testsuite-matrix flag
    combination. Now parsing stops at install-tree discovery
    (``is missing``) -- proof the driver no longer rejects them.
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

    def _hs(self, tmp, text="module Foo where\nx = 1\n"):
        return _write(Path(tmp) / "Foo.hs", text)

    def test_regression_gap_shapes_reach_discovery(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            cases = [
                # -rtsopts=bad-value: GHC rejects it, not the driver.
                ["-rtsopts=somw", str(src)],
                ["-rtsopts", str(src)],
                # +RTS bracket (terminated and lone -RTS).
                ["+RTS", "-M1G", "-RTS", str(src)],
                ["-RTS", str(src)],
                # -j shapes: valid ones normalize, invalid ride.
                ["-j2", str(src)],
                ["-j", str(src)],
                ["-j0", str(src)],
                # Machine flags, debug info, profiling boundary.
                ["-msse4.2", str(src)],
                ["-g", str(src)],
                ["-g3", str(src)],
                ["-prof", str(src)],
                # Value-taking plugin/inline-check flags.
                ["-fplugin", "HomePackagePlugin", str(src)],
                ["-fplugin-opt", "P:opt", str(src)],
                ["-dinline-check", "foo", str(src)],
                # Joined =-spellings.
                ["-package=ghc-prim", str(src)],
                ["-optc=-O2", str(src)],
                # Bare -I rides lone (never eats the source).
                ["-I", str(src)],
                ["-i", str(src)],
                # The -ignore-package shadowing fix: the package name
                # pairs with its flag instead of leaking as a source.
                ["-ignore-package", "containers", str(src)],
                ["-distrust", "base", str(src)],
            ]
            for argv in cases:
                with self.subTest(argv=argv[:-1]):
                    rc, _out, err = self._call(argv)
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err)
                    self.assertNotIn("only one source file", err)
                    self.assertIn("is missing", err)

    def test_regression_trailing_value_flag_reaches_discovery(self):
        # A trailing value flag with nothing after it rides lone for
        # GHC's own missing-argument report -- the source check
        # (not the extractor) still stops the driver here.
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = self._hs(tmp)
            for argv in (["-package", str(src)],
                         ["-fplugin", str(src)],
                         ["-dinline-check", str(src)]):
                with self.subTest(argv=argv[:-1]):
                    rc, _out, err = self._call(argv)
                    self.assertEqual(rc, 2)
                    self.assertNotIn("unrecognized arguments", err)

    def test_regression_wired_in_source(self):
        # Regression: the classification stays wired in both
        # drivers and the frontend -- deleting it reopens the
        # exit-2 rejection of valid GHC testsuite invocations.
        java = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "SourceDriver.java").read_text(
                    encoding="utf-8")
        for marker in ("FRONTEND_LONE_FLAGS", '"-rtsopts"',
                       '"-j1"', "isJDigits", '"+RTS"', '"-m"',
                       '"-ignore-package"'):
            self.assertIn(marker, java, marker)
        fe = (REPO / "frontend" / "app" / "GhcJvm" / "Frontend" / "Driver.hs").read_text(
            encoding="utf-8")
        for marker in ("refuseUnknownFlags", "onGhcCommandError",
                       "printOrThrowDiagnostics", "flagSuggestions",
                       "allNonDeprecatedFlags",
                       "Note [Frontend GHC command-line diagnostics]",
                       "See Note [Frontend GHC command-line diagnostics]"):
            self.assertIn(marker, fe, marker)


class PassthroughGapPositiveTest(unittest.TestCase):
    """Positive (+) unit contract for the new extraction rules.

    Valid boundary inputs map exactly: ``-j``/``-j<n>`` normalize
    to ``-j1`` while invalid ``-j0`` and malformed ``-jx`` ride
    verbatim for GHC's own errors, ``=``-joined values keep order in
    ``extra``, bare ``-I``/``-i`` ride lone without consuming, and
    the frontend argv keeps caller flags after the opt level with
    the driver's owned ``-outputdir`` confining them.
    """

    def test_j_normalizes_valid_and_rides_invalid(self):
        cleaned, extra, _v, err = ghc_jvm.extract_frontend_passthrough(
            ["-j2", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual((cleaned, extra), (["Foo.hs"], ["-j1"]))
        cleaned, extra, _v, err = ghc_jvm.extract_frontend_passthrough(
            ["-j", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(extra, ["-j1"])
        for ride in (["-j0", "Foo.hs"], ["-jx", "Foo.hs"]):
            with self.subTest(argv=ride):
                cleaned, extra, _v, err = \
                    ghc_jvm.extract_frontend_passthrough(ride)
                self.assertIsNone(err)
                self.assertEqual(cleaned, ["Foo.hs"])
                self.assertEqual(extra, [ride[0]])

    def test_joined_equals_values_keep_order(self):
        # Single-token ``-W`` flags stay in ``cleaned`` for the
        # caller's verbatim-forward loop; only the ``=``-joined
        # *value*-flag spellings move to ``extra``.
        cleaned, extra, _v, err = ghc_jvm.extract_frontend_passthrough(
            ["-package=ghc-prim", "-Werror", "-optc=-O2", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["-Werror", "Foo.hs"])
        self.assertEqual(extra, ["-package=ghc-prim", "-optc=-O2"])

    def test_bare_lone_shapes_ride_without_consuming(self):
        for tok in ("-I", "-i", "-D", "-U", "-RTS", "-m", "-rtsopts"):
            with self.subTest(tok=tok):
                cleaned, extra, _v, err = \
                    ghc_jvm.extract_frontend_passthrough([tok, "Foo.hs"])
                self.assertIsNone(err)
                self.assertEqual(cleaned, ["Foo.hs"])
                self.assertEqual(extra, [tok])

    def test_rts_bracket_terminated_and_degenerate(self):
        cleaned, extra, _v, err = ghc_jvm.extract_frontend_passthrough(
            ["+RTS", "-M1G", "-RTS", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual((cleaned, extra),
                         (["Foo.hs"], ["+RTS", "-M1G", "-RTS"]))
        # Degenerate (unterminated): GHC consumes to the end of the
        # command line, so the driver forwards the same span and lets
        # the frontend report GHC's own error.
        cleaned, extra, _v, err = ghc_jvm.extract_frontend_passthrough(
            ["+RTS", "-M1G", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual((cleaned, extra),
                         ([], ["+RTS", "-M1G", "Foo.hs"]))

    def test_ignore_package_pairs_before_i_prefix(self):
        # Positive (+) boundary for the shadowing fix: the exact
        # value flag wins over the joined ``-i`` prefix rule, so the
        # package name never leaks into the sources.
        cleaned, extra, _v, err = ghc_jvm.extract_frontend_passthrough(
            ["-ignore-package", "containers", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-ignore-package", "containers"])
        cleaned, extra, _v, err = ghc_jvm.extract_frontend_passthrough(
            ["-main-is", "Main.main", "-msse4.2", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-main-is", "Main.main", "-msse4.2"])

    def test_frontend_argv_confines_outputdir_after_extras(self):
        # Positive (+): caller flags ride right after the opt level
        # and the driver's owned ``-outputdir`` follows them, so
        # caller output-dir shapes can never redirect artifacts.
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Foo.hs"
            src.write_text("module Foo where\n", encoding="utf-8")
            args = SimpleNamespace(opt="-O0",
                                   extra_frontend_args=[
                                       "-j1", "-package=ghc-prim",
                                       "-outputdir", "evil"],
                                   verbose=False)
            tools = {"frontend": Path("/nonexistent-frontend")}
            argv = ghc_jvm.executable_frontend_argv(
                args, tools, src, Path(tmp))
            self.assertEqual(argv[:4],
                             ["/nonexistent-frontend", "--jstg-out",
                              str(Path(tmp) / "jstg"), "-O0"])
            self.assertEqual(argv[4:8],
                             ["-j1", "-package=ghc-prim",
                              "-outputdir", "evil"])
            self.assertIn("-no-link", argv[8:])
            owned = argv.index("-outputdir", 8)
            self.assertEqual(argv[owned + 1], str(Path(tmp) / "ghc"))


class PassthroughGapNegativeTest(unittest.TestCase):
    """Negative (-) unit contract: adversarial inputs fail closed.

    Unknown options, residual ``-o*`` shapes, a genuinely second
    positional source, and a missing ``-o`` value exit 2 with zero
    crashes, zero silent output retargets, and zero faked passes.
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

    def test_negative_unknown_and_o_shapes_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Foo.hs"
            src.write_text("module Foo where\n", encoding="utf-8")
            for argv in (["--frobnicate", str(src)],
                         ["-obscure", str(src)],
                         ["-o"],):
                with self.subTest(argv=argv):
                    rc, _out, err = self._call(argv)
                    self.assertEqual(rc, 2)
                    self.assertNotIn("is missing", err)

    def test_negative_second_source_still_refused(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Foo.hs"
            src.write_text("module Foo where\n", encoding="utf-8")
            other = Path(tmp) / "Bar.hs"
            other.write_text("module Bar where\n", encoding="utf-8")
            # ``-dinline-check`` consumed its phase, so these are two
            # real sources -- still refused, never compiled as one.
            rc, _out, err = self._call(["-dinline-check", "foo",
                                        str(src), str(other)])
            self.assertEqual(rc, 2)
            self.assertIn("only one source file", err)

    def test_negative_java_lane_refuses_unknown_option(self):
        # Negative (-): the Java lane keeps failing closed on
        # non-GHC options with ``unknown option`` (source-level
        # pin; the live lane needs a JDK and stays covered by the
        # java-driver-gated tests in the triage file).
        text = (REPO / "jvm" / "compiler" / "src" / "ghcjvm"
                / "compiler" / "SourceDriver.java").read_text(
                    encoding="utf-8")
        self.assertIn('"unknown option: " + arg', text)


if __name__ == "__main__":
    unittest.main()
