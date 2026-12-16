#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Pinned GHC diagnostics for T12062 and T9776, including operand boundaries."""
from __future__ import annotations
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402
import pixel_pkg_and_banner_compat as pkg_compat  # noqa: E402

TRAILER = "Usage: For basic information, try the `--help' option.\n"
JOBS_BANNER = ("ghc: on the commandline: Syntax: -j[n] where n > 0\n"
               + TRAILER)


def render(argv):
    """(exit, stderr) through the adapter's genuine CLI-error door."""
    try:
        ad.compile_arguments(list(argv))
    except ad.AdapterError as exc:
        return ad.render_cli_error(exc)
    raise AssertionError(f"expected refusal for {argv!r}")


class CliJobsCheck226Triad(unittest.TestCase):
    # -- regression -----------------------------------------------------
    def test_regression_jobs_nonpositive_banner(self):
        # Zero runs (either sign spelling of zero parses to 0) and
        # in-range negatives, minBound included, banner; ``=``-joined
        # and leading-zero spellings parse too.
        for flag in ("-j0", "-j00", "-j-1", "-j=0", "-j=-2", "-j-0",
                     "-j=-0", "-j-9223372036854775808",
                     "-j=-9223372036854775808",
                     "-j-0009223372036854775808"):
            with self.subTest(flag=flag):
                self.assertEqual(
                    render(["--make", "-v0", flag, "Main.hs"]),
                    (1, JOBS_BANNER))
        # The huge all-zero payload banners without int conversion.
        self.assertEqual(
            render(["--make", "-j" + "0" * 5000, "Main.hs"]),
            (1, JOBS_BANNER))

    def test_regression_jobs_plus_and_overflow_not_banner(self):
        # Haskell ``reads`` rejects a leading ``+`` (pinned GHC:
        # ``malformed integer argument in -j+0``), and negatives
        # below minBound can wrap to a positive ``Int`` natively
        # (``-j-9223372036854775809`` -> maxBound, ``-j-...615`` -> 1).
        # Neither spelling earns this banner, and neither rides:
        # both keep the exit-2 unsupported refusal.
        for flag in ("-j+0", "-j=+0", "-j+1",
                     "-j-9223372036854775809",
                     "-j=-9223372036854775809",
                     "-j-18446744073709551615",
                     "-j-18446744073709551616",
                     "-j-" + "9" * 5000):
            with self.subTest(flag=flag):
                with self.assertRaises(ad.AdapterError) as cm:
                    ad.compile_arguments(["--make", flag, "Main.hs"])
                self.assertNotIsInstance(cm.exception, ad.GhcCliError)
                self.assertIn("unsupported", str(cm.exception))

    def test_regression_chained_check_flag_consumption(self):
        # The first check flag consumes the second as its SepArg
        # operand, so the third token is a fresh option position:
        # ``-j0`` banners instead of riding the operand lane.
        self.assertEqual(
            render(["-c", "Main.hs", "-drule-check", "-drule-check",
                    "-j0"]),
            (1, JOBS_BANNER))
        self.assertEqual(
            render(["-c", "Main.hs", "-dinline-check", "-drule-check",
                    "-j-1"]),
            (1, JOBS_BANNER))
        # A third bare check flag is trailing in its own right and
        # earns the missing-argument banner.
        self.assertEqual(
            render(["-c", "Main.hs", "-drule-check", "-drule-check",
                    "-drule-check"]),
            (1, "ghc: on the commandline: missing argument for flag: -drule-check\n"
             + TRAILER))

    def test_regression_jobs_banner_renderer_parity(self):
        self.assertEqual(pkg_compat.jobs_syntax_banner() + "\n",
                         JOBS_BANNER)

    def test_regression_trailing_bare_sep_arg_missing(self):
        for flag in ("-drule-check", "-dinline-check"):
            with self.subTest(flag=flag):
                self.assertEqual(
                    render(["-c", "Main.hs", flag]),
                    (1, f"ghc: on the commandline: missing argument for flag: {flag}\n"
                     + TRAILER))

    # -- positive (+) ---------------------------------------------------
    def test_positive_valid_forms_ride_verbatim(self):
        for argv in (["--make", "-j", "Main.hs"],
                     ["--make", "-j2", "Main.hs"],
                     ["--make", "-j8", "-v1", "Main.hs"],
                     ["-c", "-drule-check", "CheckMe", "Main.hs"],
                     ["-c", "-dinline-check", "foo", "Main.hs"],
                     ["-c", "Main.hs", "-drule-check", "m"]):
            with self.subTest(argv=argv):
                out = ad.compile_arguments(list(argv))
                for tok in argv:
                    if tok != "--make":  # consumed by the scan
                        self.assertIn(tok, out)

    def test_positive_operand_positions_unchanged(self):
        # Consumed as another flag's operand: never bannered.
        out = ad.compile_arguments(
            ["-c", "Main.hs", "-with-rtsopts", "-j0"])
        self.assertEqual(out[-2:], ["-with-rtsopts", "-j0"])
        out = ad.compile_arguments(
            ["-c", "Main.hs", "-with-rtsopts", "-drule-check"])
        self.assertEqual(out[-2:], ["-with-rtsopts", "-drule-check"])
        with self.assertRaisesRegex(ad.AdapterError, r"unsupported -package"):
            ad.compile_arguments(["-c", "Main.hs", "-package", "-j0"])
        # In a check flag's operand position (kept lane refusal).
        with self.assertRaises(ad.AdapterError) as cm:
            ad.compile_arguments(["-c", "-drule-check", "-j0", "Main.hs"])
        self.assertNotIsInstance(cm.exception, ad.GhcCliError)
        self.assertIn("unsupported compiler flag '-j0'", str(cm.exception))
        # A second bare check flag in operand position rides as before.
        out = ad.compile_arguments(
            ["-c", "Main.hs", "-drule-check", "-drule-check"])
        self.assertEqual(out[-2:], ["-drule-check", "-drule-check"])
        # ...and claims no operand of its own: the following source
        # token is a fresh position and rides as a source.
        out = ad.compile_arguments(
            ["-c", "-drule-check", "-drule-check", "Main.hs"])
        self.assertEqual(out[-3:], ["-drule-check", "-drule-check",
                                    "Main.hs"])
        # Inside a +RTS bracket: verbatim, never classified.
        out = ad.compile_arguments(
            ["-c", "Main.hs", "+RTS", "-j0", "-RTS"])
        self.assertEqual(out[-3:], ["+RTS", "-j0", "-RTS"])

    # -- negative (-) ---------------------------------------------------
    def test_negative_malformed_and_offlane_stay_lane_refusals(self):
        for argv in (["--make", "-jx", "Main.hs"],
                     ["--make", "-j1.5", "Main.hs"],
                     ["--make", "-j=", "Main.hs"],
                     ["--make", "-j2x", "Main.hs"],
                     ["-o", "prog", "Main.hs", "-j"],
                     ["-o", "prog", "Main.hs", "-j2"],
                     ["-c", "Main.hs", "-drule-check=foo"],
                     ["-c", "Main.hs", "-drule-checkfoo"]):
            with self.subTest(argv=argv):
                with self.assertRaises(ad.AdapterError) as cm:
                    ad.compile_arguments(list(argv))
                self.assertNotIsInstance(cm.exception, ad.GhcCliError)
                self.assertIn("unsupported", str(cm.exception))

    def test_negative_separator_forms_unchanged(self):
        for argv in (["-c", "Main.hs", "--", "-j0"],
                     ["-c", "Main.hs", "--", "-drule-check"],
                     ["-c", "Main.hs", "-drule-check", "--"]):
            with self.subTest(argv=argv):
                with self.assertRaises(ad.AdapterError) as cm:
                    ad.compile_arguments(list(argv))
                self.assertNotIsInstance(cm.exception, ad.GhcCliError)
                self.assertIn("unsupported compiler flag '--'",
                              str(cm.exception))


if __name__ == "__main__":
    unittest.main()
