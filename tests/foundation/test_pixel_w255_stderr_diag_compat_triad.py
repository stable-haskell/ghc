#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: stderr/diagnostic compat (w255-04).

Failing-first: top Pixel ``should_fail`` rows fail on stderr/diagnostic
format mismatches across three real-GHC shapes -- ``-Wmissing-home-modules``
warnings, usage/CLI banners, and module-resolution errors (``Could not find
module`` / ``Could not load module`` / ``Failed to load interface for``).
The fix lives in ``scripts/pixel_pkg_and_banner_compat.py`` only (this lane
owns that file): pure classifiers plus one byte-identical identity
(``is_real_ghc_diagnostic`` / ``passthrough_stderr``) so genuine GHC 9.14
diagnostics reach the golden compare untouched, without stripping real
errors and without weakening any normalizer (INV-TEST-001/003). The
adapter/wrapper seams are untouched.

Triad mapping:

* regression: the w255 classifiers/identity are absent at ``HEAD``
  (failing-first proof via ``git show``), and representative real
  diagnostics are non-empty bytes distinct from seam chrome;
* positive (``+``): location diagnostics (incl. ``[GHC-NNNNN]`` codes),
  the ``[-Wmissing-home-modules]`` tag, all three module-resolution
  sentences, and both GHC CLI banner shapes classify real and pass
  through byte-identical;
* negative (``-``): seam chrome (envelope headers, supervisor markers,
  stdout sections, make-progress lines, ``UNSUPPORTED``/``unsupported``
  refusals, empty/corrupt output, American ``unrecognized`` spelling,
  lowercase seam ``usage:``, location-less fragments) classifies
  non-real and the identity never strips, mutates, or accepts
  non-bytes.
"""

from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import pixel_pkg_and_banner_compat as compat

TRAILER = "Usage: For basic information, try the `--help' option."

MISSING_HOME_WARNING = (
    b"Main.hs:3:1: warning: [GHC-90174] [-Wmissing-home-modules]\n"
    b"    These modules are not listed in exposed-modules.\n"
)
MODULE_NOT_FOUND = (
    b"T.hs:5:1: error: [GHC-00123]\n"
    b"    Could not find module \xe2\x80\x98Data.Map\xe2\x80\x99.\n"
)
MODULE_NOT_LOADED = b"Foo.hs:1:1: error:\n    Could not load module `Bar'.\n"
INTERFACE_FAILED = (
    b"Foo.hs:1:1: error:\n    Failed to load interface for `Baz'.\n"
)
ADO002_DIAGNOSTIC = (
    b"\nado002.hs:8:8: [GHC-83865]\n"
    b"      Couldn't match expected type: Char -> IO b0\n"
)


class StderrDiagRegressionTest(unittest.TestCase):
    def test_regression_w255_helpers_absent_at_head(self):
        try:
            proc = subprocess.run(
                ["git", "show", "ce75c261c:scripts/pixel_pkg_and_banner_compat.py"],
                capture_output=True, cwd=str(REPO))
        except OSError as exc:
            self.skipTest("git unavailable: %s" % exc)
        if proc.returncode != 0:
            self.skipTest("HEAD helper source unavailable")
        old = proc.stdout.decode("utf-8", errors="replace")
        for name in ("is_real_ghc_diagnostic", "passthrough_stderr",
                     "is_missing_home_modules_warning",
                     "is_module_resolution_error",
                     "is_ghc_cli_banner_text",
                     "is_ghc_location_diagnostic"):
            self.assertNotIn(
                "def %s" % name, old,
                "w255 helper %s must be new in this slice" % name)

    def test_regression_real_diagnostics_distinct_from_chrome(self):
        chrome = (b"source-to-jar refused: frontend failed: ProcExit 1\n"
                  b"--- stderr ---\n")
        for real in (MISSING_HOME_WARNING, MODULE_NOT_FOUND,
                     MODULE_NOT_LOADED, INTERFACE_FAILED, ADO002_DIAGNOSTIC):
            with self.subTest(real=real[:24]):
                self.assertTrue(real)
                self.assertNotEqual(real, chrome)
                self.assertNotIn(b"ProcExit", real)


class StderrDiagPositiveTest(unittest.TestCase):
    def test_positive_location_diagnostics_are_real(self):
        for raw in (MISSING_HOME_WARNING, MODULE_NOT_FOUND,
                    MODULE_NOT_LOADED, INTERFACE_FAILED, ADO002_DIAGNOSTIC,
                    b"Main.hs:1:1: error: parse error on input `x'\n",
                    b"Lib.lhs:10:2: warning: unused import\n"):
            with self.subTest(raw=raw[:28]):
                self.assertTrue(compat.is_ghc_location_diagnostic(raw))
                self.assertTrue(compat.is_real_ghc_diagnostic(raw))
                self.assertEqual(compat.passthrough_stderr(raw), raw)

    def test_positive_missing_home_modules_tag(self):
        self.assertTrue(
            compat.is_missing_home_modules_warning(MISSING_HOME_WARNING))
        self.assertTrue(compat.is_real_ghc_diagnostic(MISSING_HOME_WARNING))
        self.assertEqual(
            compat.passthrough_stderr(MISSING_HOME_WARNING),
            MISSING_HOME_WARNING)

    def test_positive_module_resolution_sentences(self):
        for raw in (MODULE_NOT_FOUND, MODULE_NOT_LOADED, INTERFACE_FAILED):
            with self.subTest(raw=raw[:28]):
                self.assertTrue(compat.is_module_resolution_error(raw))
                self.assertTrue(compat.is_real_ghc_diagnostic(raw))
                self.assertEqual(compat.passthrough_stderr(raw), raw)
        self.assertEqual(
            set(compat.MODULE_RESOLUTION_SENTENCES),
            {"Could not find module",
             "Could not load module",
             "Failed to load interface for"})

    def test_positive_cli_banners_are_real(self):
        for text in (compat.unknown_flag_banner("--frobnicate"),
                     compat.missing_arg_banner("-I"),
                     TRAILER):
            with self.subTest(text=text[:40]):
                self.assertTrue(compat.is_ghc_cli_banner_text(text))
                self.assertTrue(compat.is_real_ghc_diagnostic(text))
                raw = text.encode("utf-8")
                self.assertEqual(compat.passthrough_stderr(raw), raw)

    def test_positive_str_input_also_classifies(self):
        self.assertTrue(
            compat.is_real_ghc_diagnostic(MISSING_HOME_WARNING.decode()))
        self.assertTrue(
            compat.is_ghc_cli_banner_text(
                compat.unknown_flag_banner("--frobnicate")))


class StderrDiagNegativeTest(unittest.TestCase):
    def test_negative_seam_chrome_is_not_real(self):
        chromes = [
            b"",
            b"compiling\n",
            b"source-to-jar refused: frontend failed: ProcExit 1\n"
            b"--- stderr ---\n",
            b"supervisor: tool-terminal si_code si_status 1 1\n",
            b"hello\n--- stdout ---\nworld\n",
            b"[1 of 2] Compiling M ( M.hs, M.o )\n",
            b"[2 of 2] Linking T\n",
            b"ghc-testsuite-target-wrapper: UNSUPPORTED: "
            b"usage: ghc_testsuite_target_wrapper.py TARGET [PROGRAM_ARG ...]\n",
            b"ghc-testsuite compiler adapter: "
            b"unsupported compiler flag '-Wfoo'\n",
            b"ghc-jvm-compiler: internal error: missing JSTG document\n",
            b"\xff\xfe binary \x00 noise\n",
        ]
        for raw in chromes:
            with self.subTest(raw=raw[:32]):
                self.assertFalse(compat.is_real_ghc_diagnostic(raw),
                                 "chrome misclassified as real: %r" % (raw,))
                self.assertFalse(compat.is_missing_home_modules_warning(raw))
                self.assertFalse(compat.is_module_resolution_error(raw))
                self.assertFalse(compat.is_ghc_location_diagnostic(raw))
                self.assertEqual(compat.passthrough_stderr(raw), raw)

    def test_negative_spelling_and_case_traps(self):
        # The American first line alone is never a GHC banner (the
        # shared ``Usage:`` trailer on its own still is -- see the
        # positive leg -- so spellings are tested trailer-free here).
        self.assertFalse(compat.is_ghc_cli_banner_text(
            "ghc: unrecognized flag: --frobnicate"))
        self.assertFalse(compat.is_ghc_cli_banner_text(
            "usage: ghc_testsuite_target_wrapper.py TARGET [ARGS ...]"))
        self.assertFalse(compat.is_ghc_location_diagnostic(
            b"Main.hs: parse error\n"))
        self.assertFalse(compat.is_missing_home_modules_warning(
            b"Main.hs:1:1: warning: [-Wmissing-methods]\n"))
        self.assertFalse(compat.is_module_resolution_error(
            b"Main.hs:1:1: error: Can't find interface-file\n"))
        self.assertFalse(compat.is_real_ghc_diagnostic(None))
        self.assertFalse(compat.is_real_ghc_diagnostic(123))

    def test_negative_identity_never_strips_or_mutates(self):
        for raw in (MISSING_HOME_WARNING, MODULE_NOT_FOUND,
                    b"", b"\n", b"supervisor: tool-terminal si_code 1 1\n"):
            with self.subTest(raw=raw[:24]):
                out = compat.passthrough_stderr(raw)
                self.assertEqual(out, raw)
                self.assertIs(out, raw)
        with self.assertRaises(TypeError):
            compat.passthrough_stderr("Main.hs:1:1: error: x\n")  # type: ignore[arg-type]
        with self.assertRaises(TypeError):
            compat.passthrough_stderr(None)  # type: ignore[arg-type]


if __name__ == "__main__":
    unittest.main()
