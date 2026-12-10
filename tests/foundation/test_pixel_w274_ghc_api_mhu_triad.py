# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w274-s2d): MHU o-files/pi-roots/reexport + ghc-api parity.

Regression: the remaining ``driver/multipleHomeUnits`` unit-file
shapes died at the adapter seam -- ``o-files`` names a prebuilt
``hello.o`` target beside ``Main`` under ``--make``; ``pi-roots``
(``unitP2``) and ``reexport`` (``unitP2``) pin the sibling home unit
with ``-package-id p1-0``; every such unit also names itself with
``-this-package-name p1``, and ``reexport``'s ``unitP1`` carries
``-reexported-module Data.Text``. The Java driver
(``ghc_jvm.py`` ``_UNIT_VALUE_FLAGS``/``_FRONTEND_VALUE_FLAGS``)
already forwards all of these; the adapter refused them, so an
expanded unit lane never reached the CLI. Positive (+): the exact
unit-file words ride space/``=`` forms on the unit/make lane and
``-package ghc`` ghc-api shapes keep riding. Negative (-): boot
``-package-id`` values keep the w254/w266 pinned refusal, missing/
flag-led/bad-grammar values refuse, ``.o`` positionals stay refused
off the make/unit lane (batch2/-c pins), and the wrapper's native
route refuses an empty run argument exactly like the JAR route
(w273 T9595 shape).
"""
import importlib.util
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
_spec = importlib.util.spec_from_file_location(
    "ghc_api_mhu_adapter_w274",
    REPO / "scripts" / "ghc_testsuite_compiler_adapter.py")
ad = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = ad
_spec.loader.exec_module(ad)
_wspec = importlib.util.spec_from_file_location(
    "ghc_api_mhu_wrapper_w274",
    REPO / "scripts" / "ghc_testsuite_target_wrapper.py")
wrapper = importlib.util.module_from_spec(_wspec)
sys.modules[_wspec.name] = wrapper
_wspec.loader.exec_module(wrapper)


def compile_(argv):
    return ad.restore_no_link_make(list(argv), ad.compile_arguments(list(argv)))


class MhuGhcApiAdapterTriad(unittest.TestCase):
    def test_regression_o_files_unit_words(self):
        got = compile_(["--make", "-working-dir", "p1", "Main",
                        "-this-unit-id", "p1-0", "-this-package-name",
                        "p1", "hello.o"])
        for tok in ("p1", "Main", "p1-0", "-this-package-name", "hello.o"):
            self.assertIn(tok, got)
        self.assertEqual(got[0], "--make")

    def test_regression_pi_roots_and_reexport_units(self):
        got = compile_(["--make", "-working-dir", "p2", "P", "Q",
                        "-this-unit-id", "p2-0", "-this-package-name",
                        "p2", "-package-id", "p1-0"])
        for tok in ("-package-id", "p1-0", "-this-package-name", "p2"):
            self.assertIn(tok, got)
        got = compile_(["--make", "-working-dir", "p1", "P",
                        "-this-unit-id", "p1-0", "-package", "text",
                        "-this-package-name", "p1",
                        "-reexported-module", "Data.Text"])
        for tok in ("-reexported-module", "Data.Text", "text"):
            self.assertIn(tok, got)
        got = compile_(["--make", "-working-dir", "p2", "Q",
                        "-this-package-name", "p2", "-hide-all-packages",
                        "-package-id", "p1-0", "-package", "base"])
        self.assertIn("p1-0", got)

    def test_positive_eq_forms_and_ghc_api(self):
        for argv in (["--make", "M.hs", "-this-package-name=p2"],
                     ["--make", "M.hs", "-package-id=p1-0"],
                     ["--make", "M.hs", "-reexported-module=Foo.Bar"],
                     ["--make", "-o", "ghcApi", "ghcApi.hs",
                      "-package", "ghc"],
                     ["--make", "-unit", "@unitP1", "p1/hello.o"]):
            with self.subTest(argv=argv):
                compile_(argv)

    def test_negative_boot_package_id_keeps_pin(self):
        for argv in (["-c", "M.hs", "-package-id", "base"],
                     ["-c", "M.hs", "-package-id=stm"],
                     ["--make", "M.hs", "-package-id", "ghc"]):
            with self.subTest(argv=argv):
                with self.assertRaises(ad.AdapterError):
                    ad.compile_arguments(list(argv))

    def test_negative_bad_unit_words_refuse(self):
        for argv in (["--make", "M.hs", "-this-package-name"],
                     ["--make", "M.hs", "-this-package-name", "-O0"],
                     ["--make", "M.hs", "-this-package-name="],
                     ["--make", "M.hs", "-this-package-name", "@p1"],
                     ["--make", "M.hs", "-package-id"],
                     ["--make", "M.hs", "-package-id", "../x"],
                     ["--make", "M.hs", "-reexported-module"],
                     ["--make", "M.hs", "-reexported-module", "data.Text"],
                     ["--make", "M.hs", "-reexported-module="]):
            with self.subTest(argv=argv):
                with self.assertRaises(ad.AdapterError):
                    ad.compile_arguments(list(argv))

    def test_negative_o_positional_off_make_lane_refuses(self):
        for argv in (["-c", "foo.o", "-O0"],
                     ["-o", "prog", "Main.hs", "foo.o"],
                     ["--make", "-c", "M.hs", "foo.o"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(ad.AdapterError, "unsupported"):
                    ad.compile_arguments(list(argv))


class GhcApiWrapperParityTriad(unittest.TestCase):
    def test_positive_native_args_ride(self):
        wrapper.check_native_arguments(["/nix/lib/ghc-9.14.1", "-unit",
                                        "@unitP1"])
        wrapper.check_arguments(["/nix/lib/ghc-9.14.1"], {})

    def test_regression_native_empty_arg_refuses_like_jar(self):
        for argv in ([""], ["ok", ""], ["", "ok"]):
            with self.subTest(argv=argv):
                with self.assertRaises(wrapper.Refused):
                    wrapper.check_native_arguments(list(argv))
                with self.assertRaises(wrapper.Refused):
                    wrapper.check_arguments(list(argv), {})


if __name__ == "__main__":
    unittest.main()
