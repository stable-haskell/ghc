# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel/temurin ``-G1`` wrapper refusal + C-companion inputs.

Failing-first shape (live ``temurin-jar@78788f1d9`` ``normal``
``job-1164`` on ``darwin-4``):

* ``codeGen/should_run:T15892`` (``normal``) dies in
  ``scripts/ghc_testsuite_target_wrapper.py`` with
  ``UNSUPPORTED: effective -G1 control is unsupported by the packaged
  runtime``: the row carries ``extra_run_opts('+RTS -G1 -A32k -RTS')``.
* ``codeGen/should_run:T23034`` (``normal``, plus the other
  C-companion rows) dies in
  ``scripts/ghc_testsuite_compiler_adapter.py`` with the generic
  ``unsupported source/input 'T23034_c.c'; initial .hs link profile
  only``.

Contract findings (INV-TEST-001..003 -- no genuine refusal weakened):

* ``-G1``/``-A32k`` are GC *tuning* hints, not asserted semantics.
  T15892 is a GC-pressure stress test with ignored stdout; upstream
  itself omits nonmoving ways there because ``-G1`` is unsupported by
  that collector, i.e. the flag is flavor-dependent tuning. This
  target has no GHC C-RTS heap generations/allocation area (HotSpot
  owns collection, as SMP is inherent for the already-riding
  ``-N2``), so both shapes are acknowledged and dropped exactly like
  ``-N2``. Everything a test could observe -- RTS statistics,
  heap census, caps, chunk requests (``-k``) -- stays refused, so the
  dropped tuning is unobservable and no stats-asserting test can
  silently change meaning (those need ``-T``, which still refuses).
  The one observable stack control, ``-K<size>``, is honored instead
  (w182 maps it to ``-Dghcjvm.rts.stackLimit``).
* C companions (``T23034_c.c``: ``foreign import ccall`` against a
  natively compiled companion) have no lane on this JVM target --
  there is no C toolchain here and the packaged JAR cannot link a
  native companion -- so the adapter keeps failing closed and now
  names the C lane instead of the generic link profile.

* regression: the exact T15892 RTS bracket drops to no JVM options
  with program args intact, and T23034-style argv refuses naming
  the C companion file;
* positive (+): the full ``-G<n>`` / ``-A<size>`` grammars ride
  (dropped), mixed with the already-riding ``-p``/``-xc``/``-po``/
  ``-N2`` shapes, ``--`` markers still pass through, and the
  adapter still forwards ``-no-hs-main`` / ``-optc`` warnings
  beside a refused companion;
* negative (-): malformed ``-G``/``-A`` spellings, every observable
  RTS control, unterminated brackets, nonempty ``GHCRTS``, non-``.c``
  inputs (generic message kept), and every ``.c`` spelling refuse;
  no test-name special-casing (INV-QUAL-006) in either script.
"""

from __future__ import annotations

import re
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter
import ghc_testsuite_target_wrapper as wrapper


def _refused_rts(args: list[str]) -> str:
    with unittest.TestCase().assertRaises(wrapper.Refused) as ctx:
        wrapper.translate_rts_args(args)
    return str(ctx.exception)


def _refused_compile(argv: list[str]) -> str:
    with unittest.TestCase().assertRaises(adapter.AdapterError) as ctx:
        adapter.compile_arguments(list(argv))
    return str(ctx.exception)


class GcTuningRegressionTest(unittest.TestCase):
    """Regression (demand side): the exact live-failure shapes now ride/refuse."""

    def test_regression_t15892_bracket_drops_to_nothing(self):
        # The exact live row: GC pressure only, no program args.
        opts, rest = wrapper.translate_rts_args(["+RTS", "-G1", "-A32k", "-RTS"])
        self.assertEqual((opts, rest), ([], []))

    def test_regression_t15892_bracket_keeps_program_shape(self):
        # Alongside real program args and the already-riding -N2: the
        # tuning drops, everything else holds (getArgs parity: the
        # consumed bracket never reaches the program).
        opts, rest = wrapper.translate_rts_args(
            ["prog", "+RTS", "-p", "-G1", "-A32k", "-N2", "-RTS", "tail"])
        self.assertEqual(opts, ["-Dghcjvm.rts.prof=true"])
        self.assertEqual(rest, ["prog", "tail"])

    def test_regression_t23034_companion_refusal_names_c_lane(self):
        # Upstream compiles T23034.hs with its C companion on the
        # command line; the refusal now names the C lane and the file.
        detail = _refused_compile(["-O2", "T23034.hs", "T23034_c.c", "-o", "t"])
        self.assertIn("T23034_c.c", detail)
        self.assertIn("C companion", detail)


class GcTuningPositiveTest(unittest.TestCase):
    """Positive (+): the full tuning grammars ride (dropped)."""

    def test_positive_generations_grammar_drops(self):
        for flag in ("-G0", "-G1", "-G2", "-G16"):
            with self.subTest(flag=flag):
                self.assertEqual(
                    wrapper.translate_rts_args(["+RTS", flag, "-RTS"]), ([], []))

    def test_positive_alloc_area_grammar_drops(self):
        # Pinned decodeSize suffix class (rts/RtsFlags.c): bare digits
        # plus one optional tT/gG/mM/kK/wW/bB unit.
        for flag in ("-A512", "-A32k", "-A1m", "-A4M", "-A1G",
                     "-A2t", "-A8w", "-A64b"):
            with self.subTest(flag=flag):
                self.assertEqual(
                    wrapper.translate_rts_args(["+RTS", flag, "-RTS"]), ([], []))

    def test_positive_tuning_mixes_with_profiling_lane(self):
        opts, rest = wrapper.translate_rts_args(
            ["+RTS", "-G1", "-A32k", "-xc", "-po", "t.prof", "-RTS"])
        self.assertEqual(opts, ["-Dghcjvm.rts.xc=true",
                               "-Dghcjvm.rts.profOutput=t.prof"])
        self.assertEqual(rest, [])

    def test_positive_rts_markers_after_dashdash_pass_through(self):
        # Markers after '--' are ordinary arguments in pinned
        # rts/RtsFlags.c and pass through unchanged.
        self.assertEqual(
            wrapper.translate_rts_args(["--", "+RTS", "-G1", "-A32k", "-RTS"]),
            ([], ["--", "+RTS", "-G1", "-A32k", "-RTS"]))


class GcTuningNegativeTest(unittest.TestCase):
    """Negative (-): malformed tuning and observable controls refuse."""

    def test_negative_malformed_tuning_refused(self):
        for args in (["+RTS", "-G", "-RTS"], ["+RTS", "-Gx", "-RTS"],
                     ["+RTS", "-G-1", "-RTS"], ["+RTS", "-G1.5", "-RTS"],
                     ["+RTS", "-G1k", "-RTS"],
                     ["+RTS", "-A", "-RTS"], ["+RTS", "-Axx", "-RTS"],
                     ["+RTS", "-A32x", "-RTS"], ["+RTS", "-A-1k", "-RTS"],
                     ["+RTS", "-A32kk", "-RTS"]):
            with self.subTest(args=args):
                _refused_rts(list(args))

    def test_negative_observable_controls_still_refused(self):
        # Statistics, caps, heaps, chunk requests: a test asserting
        # any of these could observe the tuning, so all stay refused.
        # ``-K<size>`` is the one honored stack control (w182 maps it
        # to ``-Dghcjvm.rts.stackLimit``); ``-k`` stays refused.
        for args in (["+RTS", "-T", "-RTS"], ["+RTS", "-t", "-RTS"],
                     ["+RTS", "-s", "-RTS"], ["+RTS", "-S", "-RTS"],
                     ["+RTS", "-M10m", "-RTS"], ["+RTS", "-M1m", "-RTS"],
                     ["+RTS", "-H", "-RTS"],
                     ["+RTS", "-k8", "-RTS"], ["+RTS", "-N4", "-RTS"],
                     ["+RTS", "-N1", "-RTS"], ["+RTS", "-N", "-RTS"],
                     ["+RTS", "-c", "-RTS"], ["+RTS", "-hb", "-RTS"],
                     ["+RTS", "-hy", "-RTS"], ["+RTS", "-G1"],
                     ["-RTS"], ["+RTS", "-G1", "-RTS", "-RTS"]):
            with self.subTest(args=args):
                _refused_rts(list(args))

    def test_negative_ghcrts_and_bracket_shape_still_refused(self):
        with self.assertRaises(wrapper.Refused):
            wrapper.check_arguments(["+RTS", "-G1", "-A32k", "-RTS"],
                                    {"GHCRTS": "-G1"})
        _refused_rts(["+RTS", "-G1"])


class CCompanionNegativeTest(unittest.TestCase):
    """Negative (-): C companions fail closed with the lane named."""

    def test_negative_c_spellings_name_lane_and_file(self):
        for name in ("T23034_c.c", "cc001.c", "T18527FFI.c",
                     "T19149_c.c", "sub/T20735_c.c"):
            with self.subTest(name=name):
                detail = _refused_compile(["-O2", "T.hs", name, "-o", "t"])
                self.assertIn(name, detail)
                self.assertIn("C companion", detail)
                self.assertIn("no C toolchain", detail)

    def test_negative_c_refusal_in_every_profile(self):
        # Link, compile-only, and multimod lanes all refuse the file
        # itself; only the message is new, the failure is not.
        for argv in (["T.hs", "T_c.c", "-o", "t"],
                     ["-c", "T.hs", "T_c.c"],
                     ["--make", "T.hs", "T_c.c", "-o", "t"]):
            with self.subTest(argv=argv):
                detail = _refused_compile(list(argv))
                self.assertIn("C companion", detail)

    def test_negative_non_c_inputs_keep_generic_refusal(self):
        # Unevidenced native inputs keep the generic link-profile
        # message: only '.c' names the C lane. ('T.C' is a
        # grammar-valid module name, so it takes the module lane and
        # fails on the two-source profile instead -- still never the
        # C message.)
        for argv in (["T.hs", "T.o", "-o", "t"],
                     ["T.hs", "T.cmm", "-o", "t"],
                     ["T.hs", "T.s", "-o", "t"],
                     ["T.hs", "T.cpp", "-o", "t"],
                     ["T.hs", "T.hi", "-o", "t"]):
            with self.subTest(argv=argv):
                detail = _refused_compile(list(argv))
                self.assertIn("initial .hs link profile only", detail)
                self.assertNotIn("C companion", detail)
        detail = _refused_compile(["T.hs", "T.C", "-o", "t"])
        self.assertNotIn("C companion", detail)


class CCompanionPositiveTest(unittest.TestCase):
    """Positive (+): the neighboring lanes still ride beside a refusal."""

    def test_positive_no_hs_main_still_rides(self):
        # The testlib-appended C-source lane marker rides the
        # compilable lanes; only the companion file refuses.
        forwarded = adapter.compile_arguments(
            ["--make", "-no-hs-main", "-o", "t", "T.hs"])
        self.assertIn("-no-hs-main", forwarded)

    def test_positive_optc_warnings_still_ride(self):
        forwarded = adapter.compile_arguments(
            ["-c", "-optc-Wno-implicit", "T.hs"])
        self.assertIn("-optc-Wno-implicit", forwarded)


def _code_without_prose(source: str) -> str:
    """Blank docstrings and full-line comments before matching."""
    lines = []
    for line in source.splitlines(keepends=True):
        if line.lstrip().startswith(("--", "#")):
            lines.append("\n" if line.endswith("\n") else "")
            continue
        lines.append(line)
    return re.sub(r'"""[\s\S]*?"""', '""', "".join(lines))


class NoTestNameSpecialCasingTest(unittest.TestCase):
    """Negative (-): INV-QUAL-006 -- the lanes are unconditional."""

    def test_negative_no_test_stems_in_executable_code(self):
        for script in ("ghc_testsuite_target_wrapper.py",
                       "ghc_testsuite_compiler_adapter.py"):
            code = _code_without_prose(
                (SCRIPTS / script).read_text(encoding="utf-8"))
            for stem in ("T15892", "T23034", "T18527FFI", "T19149",
                         "A32k", "cc001"):
                with self.subTest(script=script, stem=stem):
                    self.assertIsNone(
                        re.search(r"\b%s\b" % re.escape(stem), code),
                        "%s names test %s outside prose" % (script, stem))


if __name__ == "__main__":
    unittest.main()
