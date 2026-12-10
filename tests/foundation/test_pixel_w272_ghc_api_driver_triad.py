# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w272-s1c): driver path suffixes + ghc-api units.

Regression: ``driver`` rows died at the adapter seam on ordinary
output-path spellings the pinned frontend (and the Java driver's
``FRONTEND_VALUE_FLAGS`` table) already forward: ``T4114d`` carries
``-hisuf .myhi -osuf .myo -no-keep-o-files``, ``T4114c`` carries
``-no-keep-o-files``, and the ``driver/Makefile`` lanes
(``test013``/``test023``/``test018a``) carry ``-ohi <path>`` /
``-osuf <suf>`` under ``-c``. The adapter refused every one with
``unsupported compiler flag``, so the rows never reached the CLI.
Positive (+): suffix/path value flags ride in space, ``=`` and
joined spellings, the paired keep-files toggles ride in every
lane, and the ``ghc-api`` unit shapes (``-package ghc`` /
``exceptions``, space and ``=``, renaming suffix) keep riding
through validation and staging. Negative (-): missing/dash-led/
absolute/traversal suffix values, ``=`` payloads on the boolean
keep toggles, and the pinned-refused neighbours (``-outputdir`` /
``-odir`` / ``-hidir``, ``-D``, ``-Wfoo``, ``-fprefer-byte-code``)
still refuse fail-closed.
"""
import importlib.util
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
_spec = importlib.util.spec_from_file_location(
    "ghc_testsuite_compiler_adapter_w272s1c",
    REPO / "scripts" / "ghc_testsuite_compiler_adapter.py")
ad = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = ad
_spec.loader.exec_module(ad)


class DriverPathSuffixTriad(unittest.TestCase):
    def test_regression_t4114_suffixes_and_keep_o(self):
        got = ad.compile_arguments(
            ["--make", "-o", "prog", "T4114d.hs", "-hisuf", ".myhi",
             "-osuf", ".myo", "-no-keep-o-files"])
        for tok in ("-hisuf", ".myhi", "-osuf", ".myo", "-no-keep-o-files"):
            self.assertIn(tok, got)
        got = ad.compile_arguments(
            ["--make", "-o", "prog", "T4114c.hs", "-no-keep-o-files"])
        self.assertIn("-no-keep-o-files", got)

    def test_regression_makefile_ohi_and_osuf(self):
        got = ad.compile_arguments(["-c", "A013.hs", "-ohi", "A013.xhi"])
        self.assertEqual(got[1:], ["-c", "A013.hs", "-ohi", "A013.xhi"])
        got = ad.compile_arguments(["-c", "F018a.hs", "-osuf", "obj.018"])
        self.assertIn("obj.018", got)

    def test_positive_joined_eq_and_keep_toggles(self):
        for argv in (["-c", "M.hs", "-hisuf.myhi"],
                     ["-c", "M.hs", "-hiesuf.hie"],
                     ["-c", "M.hs", "-osuf=.o"],
                     ["-c", "M.hs", "-ohi=out/M.xhi"],
                     ["-c", "M.hs", "-hisuf=.hi", "-hiesuf", "hie"],
                     ["-c", "M.hs", "-keep-hi-files", "-keep-o-files"],
                     ["--make", "-o", "prog", "M.hs", "-keep-o-files"]):
            with self.subTest(argv=argv):
                got = ad.compile_arguments(list(argv))
                for tok in argv[2:]:
                    self.assertIn(tok, got)

    def test_positive_ghc_api_package_units(self):
        for argv in (["-c", "ghcApi.hs", "-package", "ghc"],
                     ["-c", "T8628.hs", "-package", "ghc",
                      "-package", "exceptions"],
                     ["-c", "T.hs", "-package=ghc"],
                     ["-c", "T.hs", "-package",
                      "ghc (GHC.Types.Unique.FM as Prelude)"]):
            with self.subTest(argv=argv):
                got = ad.compile_arguments(list(argv))
                for tok in argv[2:]:
                    self.assertIn(tok, got)
        units = ad.validated_package_units(
            ["-package", "ghc", "-package=exceptions"])
        self.assertEqual(units, ["ghc", "exceptions"])


class DriverPathSuffixNegativeTriad(unittest.TestCase):
    BAD = (
        ["-c", "M.hs", "-hisuf"], ["-c", "M.hs", "-hisuf", "-O0"],
        ["-c", "M.hs", "-hisuf=/abs"], ["-c", "M.hs", "-hisuf", "../x"],
        ["-c", "M.hs", "-osuf="], ["-c", "M.hs", "-ohi", "/abs/x.hi"],
        ["-c", "M.hs", "-ohi", "a//b"], ["-c", "M.hs", "-hisuf", "a b"],
        ["-c", "M.hs", "-keep-o-files=x"], ["-c", "M.hs", "-keep-hi-files="],
        ["-c", "M.hs", "-outputdir", "out"], ["-c", "M.hs", "-odir", "o"],
        ["-c", "M.hs", "-hidir=hi"], ["-c", "M.hs", "-DDEBUG=1"],
        ["-c", "M.hs", "-Wfoo"], ["-c", "M.hs", "-fprefer-byte-code"],
        ["-c", "M.hs", "-package", "boguspkg"],
    )

    def test_negative_bad_suffix_values_refuse(self):
        for argv in self.BAD:
            with self.subTest(argv=argv):
                with self.assertRaises(ad.AdapterError):
                    ad.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
