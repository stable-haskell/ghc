#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""GHC ``-main-is`` banner only for two-word printable-ASCII rejects."""
from __future__ import annotations
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402
import pixel_pkg_and_banner_compat as pkg_compat  # noqa: E402

TRAILER = "Usage: For basic information, try the `--help' option.\n"


def banner(value):
    return (f"ghc: on the commandline: Can't parse -main-is "
            f"\"{value}\" as an identifier or module.\n" + TRAILER)


def render(argv):
    """(exit, stderr) through the adapter's genuine CLI-error door."""
    try:
        ad.compile_arguments(list(argv))
    except ad.AdapterError as exc:
        return ad.render_cli_error(exc)
    raise AssertionError(f"expected refusal for {argv!r}")


def mainis(value):
    return ["-o", "prog", "Main.hs", "-main-is", value]


class CliMainIs238Triad(unittest.TestCase):
    # -- regression -----------------------------------------------------
    def test_regression_upstream_sentence_banner(self):
        value = "This could never fail, could it?"
        self.assertEqual(render(mainis(value)), (1, banner(value)))

    def test_regression_banner_renderer_parity(self):
        value = "This could never fail, could it?"
        self.assertEqual(pkg_compat.main_is_banner(value) + "\n",
                         banner(value))
        raw = 'say "hi" \\there ok'
        self.assertEqual(pkg_compat.main_is_banner(raw) + "\n",
                         banner(raw))

    def test_regression_whitespace_probe_is_cli_error(self):
        with self.assertRaises(ad.GhcCliError) as cm:
            ad.compile_arguments(mainis("This could never fail, could it?"))
        self.assertIs(type(cm.exception), ad.GhcCliError)

    # -- positive (+): two ordinary words at the start earn the banner --
    def test_positive_two_word_prefix_banner(self):
        for value in ("alpha beta", "foo bar", "Foo Bar", "A b",
                      "x1 y2", "it's a test", "Foo Bar.baz",
                      "alpha beta gamma", "alpha beta ",
                      "alpha beta-gamma"):
            with self.subTest(value=value):
                self.assertEqual(render(mainis(value)), (1, banner(value)))

    def test_positive_valid_values_still_ride(self):
        for value in ("Main.main", "foo", "AltMain.alt_main", "Main",
                      "T13704b2.program", "foo'"):
            with self.subTest(value=value):
                argv = ["-o", "prog", "Main.hs", "-O0", "-main-is", value]
                self.assertEqual(ad.compile_arguments(list(argv)), argv)

    # -- negative (-): every other shape keeps the generic refusal -----
    def assert_generic(self, argv, needle):
        with self.assertRaises(ad.AdapterError) as cm:
            ad.compile_arguments(list(argv))
        self.assertNotIsInstance(cm.exception, ad.GhcCliError)
        self.assertIn(needle, str(cm.exception))

    def test_negative_outside_two_word_prefix_stays_generic(self):
        for value in (" alpha beta", "alpha ", "alpha 1beta",
                      "alpha _beta", "alpha .beta", "alpha -beta",
                      "1alpha beta", "_alpha beta", "+ alpha beta",
                      ":: alpha beta", "-- alpha beta",
                      "{- alpha beta -}", "x {- c -} y",
                      "see -- comment", "Foo. bar", "Foo .bar",
                      "Foo.Bar ", '"hi there"', 'say "hi there"',
                      "`foo` bar", "(+ ) x"):
            with self.subTest(value=value):
                self.assert_generic(mainis(value),
                                    "needs one nonempty value")

    def test_negative_flags_blanks_controls_stay_generic(self):
        for argv in (["-o", "prog", "Main.hs", "-main-is"],
                     mainis("-O0"), mainis("-foo bar"), mainis(""),
                     mainis("   "), mainis("alpha\tbeta"),
                     mainis("Main\nmain"), mainis("alpha beta\tgamma"),
                     mainis("a\0b"), mainis("alpha beta\x7f"),
                     mainis("alpha béta")):
            with self.subTest(argv=argv):
                self.assert_generic(argv, "needs one nonempty value")

    def test_negative_check_flag_operand_is_not_an_entry_option(self):
        for flag in ("-drule-check", "-dinline-check"):
            with self.subTest(flag=flag):
                self.assert_generic(["-c", "Main.hs", flag, "-main-is",
                                     "alpha beta"], "needs one nonempty value")

    def test_negative_no_space_misses_and_unit_lane_unchanged(self):
        for value in ("9lives", "Main..main", "a\x7fb"):
            with self.subTest(value=value):
                self.assert_generic(mainis(value), "unsupported -main-is")
        for argv in (["-o", "prog", "Main.hs", "-unit", "a b"],
                     ["-o", "prog", "Main.hs", "-unit", "alpha beta"]):
            with self.subTest(argv=argv):
                self.assert_generic(argv, "-unit needs one nonempty value")


if __name__ == "__main__":
    unittest.main()
