#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk ptd. ltd.
"""Triad (W299, concrete backpack contract astra69): backpack elaboration, MHU diagnostics, inert
production flags, -Wfoo parity, -c progress suppression.
Regression: compile backpack refused; -unit clash got adapter
chrome; -optc/-g/-outputdir died at the production door; -Wfoo
lost GHC's diagnostic; synthesized --make+-c kept progress.
Positive: elaborated backpack rides once; clash/cycles exact;
valid unit translates; inert strip is production-only.
Negative: -o backpack, cross-unit package-id, unsafe spellings
and every default-lane pin refuse as before."""
import os, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402
import unified_testsuite_argv as ua  # noqa: E402

class W299Base(unittest.TestCase):
    def setUp(self):
        self.td = tempfile.TemporaryDirectory(); self.addCleanup(self.td.cleanup)
        self.root = Path(self.td.name); self.boot = self.root / "boot.jar"
        self.boot.write_bytes(b"x")
        (self.root / "Foo.hs").write_text("module Foo where\nx = 1\n")
        self._cwd = os.getcwd(); os.chdir(self.root); self.addCleanup(os.chdir, self._cwd)
    def prod(self, argv):
        return ua.production_argv(list(argv), self.boot)
    def unit(self, name, text):
        (self.root / name).write_text(text)

class CmmDumpArgs(W299Base):
    def translate(self, args):
        parsed = ad.compile_arguments(args, production_lane=True)
        return self.prod(ad._production_strip_inert(ad.restore_no_link_make(args, parsed)))

    def test_regression_multimod_compile_filter(self):
        args = ["--make", "Foo", "-fasm", "-O2", "-c", "-ddump-cmm-from-stg"]
        actual = self.translate(args)
        self.assertEqual(actual[-5:], ["Foo.hs", *args[2:]])
        self.assertIn("--target=jvm", actual)
        self.assertNotIn("--entry", actual)

    def test_positive_reversed_flags(self):
        flags = ["-ddump-cmm-from-stg", "-c", "-fasm"]
        actual = self.translate([*flags, "Foo.hs"])
        self.assertEqual(actual[-4:], [*flags, "Foo.hs"])

    def test_negative_native_assembly_outside_dump(self):
        for flags in (["-c"], ["-ddump-cmm-from-stg"],
                      ["-c", "-fno-code", "-ddump-cmm-from-stg"],
                      ["-c", "-ddump-cmm-from-stgx"]):
            args = ["--make", "Foo.hs", "-fasm", *flags]
            with self.subTest(flags=flags):
                with self.assertRaises(ad.AdapterError):
                    ad.compile_arguments(args, production_lane=True)
                with self.assertRaises(ValueError):
                    self.prod(args)
        with self.assertRaises(ad.AdapterError):
            ad.compile_arguments(["-c", "-fasm", "-ddump-cmm-from-stg", "Foo.hs"])


class W299Backpack(W299Base):
    def test_regression_compile_shape_elaborates_once(self):
        # Concrete contract (astra69): compile shapes elaborate for
        # real on the concrete door -- no injected -fno-code anywhere.
        shape = ["--backpack", "bkpfail05.bkp", "-O0", "-outputdir", "bkpfail05.out"]
        fwd = ad.compile_arguments(shape, backpack_typecheck_lane=True, backpack_elaborate_lane=True)
        self.assertEqual(fwd.count("-fno-code"), 0)
        prod = self.prod(fwd)
        self.assertNotIn("-fno-code", prod)
        self.assertTrue(ad._is_production_backpack_typecheck([ad.SANDBOX, "-f", "p", "exe", *prod]))
        tc = ["--backpack", "b.bkp", "-fno-code", "-fwrite-interface", "-outputdir", "b.out"]
        fwd2 = ad.compile_arguments(tc, backpack_typecheck_lane=True, backpack_elaborate_lane=True)
        self.assertEqual(fwd2.count("-fno-code"), 1); self.assertIn("-fwrite-interface", self.prod(fwd2))
    def test_negative_link_and_default_lane_refuse(self):
        link = ["-o", "bkprun01", "--backpack", "bkprun01.bkp", "-outputdir", "bkprun01.out"]
        comp = ["--backpack", "bkp01.bkp", "-outputdir", "bkp01.out"]
        # Run shape rides the concrete door on the elaborate lane:
        fwd = ad.compile_arguments(link, backpack_typecheck_lane=True, backpack_elaborate_lane=True)
        self.assertNotIn("-fno-code", fwd)
        prod = self.prod(fwd)
        self.assertIn("-o", prod); self.assertIn("bkprun01", prod)
        self.assertNotIn("-fno-code", prod)
        # Default (non-elaborate) lanes still refuse both shapes:
        for kw in (dict(backpack_typecheck_lane=True), dict()):
            with self.assertRaises(ad.AdapterError):
                ad.compile_arguments(link, **kw)
            with self.assertRaises(ad.AdapterError):
                ad.compile_arguments(comp, **kw)
    def test_positive_elaborated_progress_alignment(self):
        # Manufactured progress is gone: no aligner exists, and the
        # concrete door's own (pinned doBackpack) progress is kept
        # verbatim by the production-shape predicate.
        self.assertFalse(hasattr(ad, "_align_backpack_elaborated_progress"))
        prod = self.prod(["--backpack", "bkp01.bkp", "-O0", "-outputdir", "bkp01.out"])
        self.assertTrue(ad._keep_make_progress([ad.SANDBOX, "-f", "p", "exe", *prod]))

class W299Mhu(W299Base):
    def test_regression_unit_clash_exact_ghc_bytes(self):
        self.unit("unitA", "A"); self.unit("unitB", "B")
        with self.assertRaises(ad.GhcCliError) as ctx:
            ad._mhu_elaborate(["--make", "-unit", "@unitA", "-unit", "@unitB", "-fhide-source-paths"], self.boot)
        self.assertEqual(ad.render_cli_error(ctx.exception), (1,
            "<command line>: Multiple units with the same unit-id:\n"
            "  - main defined in @unitB\n  - main defined in @unitA\n"))
    def test_regression_unit_cycles_exact_ghc_bytes(self):
        self.unit("unitP1", "-this-unit-id p1-0 -package-id p2-0")
        self.unit("unitP2", "-this-unit-id p2-0 -package-id p1-0")
        with self.assertRaises(ad.GhcCliError) as ctx:
            ad._mhu_elaborate(["--make", "-unit", "@unitP1", "-unit", "@unitP2"], self.boot)
        self.assertEqual(ad.render_cli_error(ctx.exception), (1,
            "<command line>: Units form a dependency cycle:\n"
            "  - p1-0 depends on\n  - p2-0\n"))
    def test_positive_valid_single_unit_translates(self):
        self.unit("unitA", "Foo -this-unit-id a")
        tr = ad._mhu_elaborate(["--make", "-unit", "@unitA", "-fhide-source-paths"], self.boot)
        self.assertEqual(len(tr), 1); self.assertIn("--make", tr[0])
        self.assertIn("-this-unit-id", tr[0]); self.assertNotIn("-unit", tr[0])
    def test_positive_sibling_package_id_same_session_lane(self):
        # Behavioural correction (MHU initMulti lane): a -package-id
        # naming a sibling home unit is admitted on the one-graph
        # compile-only door; an operand naming no sibling and no
        # boot package still refuses before anything runs.
        self.unit("unitA", "Foo -this-unit-id a -package-id b")
        self.unit("unitB", "Foo -this-unit-id b")
        tr = ad._mhu_elaborate(["--make", "-unit", "@unitA", "-unit", "@unitB"], self.boot)
        self.assertEqual(len(tr), 1)
        self.assertEqual(tr[0].count("--ghc-jvm-mhu-unit-begin"), 2)
        self.unit("unitA", "Foo -this-unit-id a -package-id nowhere")
        with self.assertRaises(ad.AdapterError):
            ad._mhu_elaborate(["--make", "-unit", "@unitA", "-unit", "@unitB"], self.boot)

class W299Flags(W299Base):
    def test_regression_inert_flags_ride_then_strip(self):
        argv = ["-c", "Foo.hs", "-optc-Wno-implicit", "-optc", "-Wno-implicit",
                "-g", "-g3", "-fno-break-points", "-fno-safe-haskell",
                "-forig-thunk-info", "-finfo-table-map"]
        fwd = ad.compile_arguments(argv, production_lane=True)
        stripped = ad._production_strip_inert(fwd)
        for tok in ("-optc", "-Wno-implicit", "-g3", "-fno-break-points"):
            self.assertNotIn(tok, stripped)
        self.assertEqual(stripped.count("-fno-safe-haskell"), 1)
        self.assertEqual(self.prod(stripped).count("-fno-safe-haskell"), 1)
        self.assertIn("-c", self.prod(stripped))
    def test_regression_safe_ignore_keeps_frontend_switch(self):
        # SafeIgnore imports a module marked Unsafe from a Safe module.
        # Only the pinned frontend may decide what to do with the pragmas.
        fwd = ad.compile_arguments(
            ["--make", "SafeIgnore.hs", "-v0", "-fno-safe-haskell"],
            production_lane=True)
        args = self.prod(ad._production_strip_inert(fwd))
        self.assertEqual(args.count("-fno-safe-haskell"), 1)

    def test_positive_safe_ignore_keeps_pragma_processing_by_default(self):
        fwd = ad.compile_arguments(["-c", "Foo.hs"], production_lane=True)
        self.assertNotIn("-fno-safe-haskell", self.prod(ad._production_strip_inert(fwd)))

    def test_negative_safe_ignore_has_no_value_form(self):
        with self.assertRaises(ad.AdapterError):
            ad.compile_arguments(["-c", "Foo.hs", "-fno-safe-haskell=x"],
                                 production_lane=True)

    def test_positive_outputdir_and_rtsopts_strip_rules(self):
        fwd = ad.compile_arguments(["--make", "Foo.hs", "-outputdir", "out"])
        self.assertIn("Foo.hs", self.prod(ad._production_strip_inert(fwd)))
        comp = ad.compile_arguments(["-c", "Foo.hs", "-with-rtsopts=-B"])
        self.assertIn("-c", self.prod(ad._production_strip_inert(comp)))
        link = ad.compile_arguments(["-o", "Foo", "Foo.hs", "-with-rtsopts=-B"])
        # Link lane now bakes: payload rides =joined to GhcdMain.
        self.assertIn("-with-rtsopts=-B",
                      self.prod(ad._production_strip_inert(link)))
    def test_negative_unsafe_spellings_refuse(self):
        for argv in (["-c", "Foo.hs", "-optc-Werror=foo"], ["-c", "Foo.hs", "-g4"],
                     ["-c", "Foo.hs", "-finfo-table-map=1"]):
            with self.subTest(argv=argv), self.assertRaises(ad.AdapterError):
                ad.compile_arguments(argv, production_lane=True)
        with self.assertRaises(ad.AdapterError):
            ad.compile_arguments(["-c", "Foo.hs", "-g"])
    def test_regression_wfoo_error_parity(self):
        with self.assertRaises(ad.GhcCliError) as ctx:
            ad.compile_arguments(["-c", "Foo.hs", "-Werror", "-Wfoo"], production_lane=True)
        self.assertEqual(ad.render_cli_error(ctx.exception), (1,
            "\non the commandline: error: [GHC-93741] "
            "[-Wunrecognised-warning-flags, Werror=unrecognised-warning-flags]\n"
            "    unrecognised warning flag: -Wfoo\n"))
    def test_positive_wfoo_warning_and_suppression(self):
        out = {}
        fwd = ad.compile_arguments(["-c", "Foo.hs", "-Wfoo"], production_lane=True, cmdline_diag_out=out)
        self.assertNotIn("-Wfoo", fwd)
        self.assertEqual(out["cmdline_diag"],
            "\non the commandline: warning: [GHC-93741] "
            "[-Wunrecognised-warning-flags (in -Wdefault)]\n"
            "    unrecognised warning flag: -Wfoo\n")
        out2 = {}
        ad.compile_arguments(["-c", "Foo.hs", "-w", "-Wfoo", "-Wbar"], production_lane=True, cmdline_diag_out=out2)
        self.assertNotIn("cmdline_diag", out2)
        with self.assertRaises(ad.AdapterError) as ctx:
            ad.compile_arguments(["-c", "Foo.hs", "-Wfoo"])
        self.assertNotIsInstance(ctx.exception, ad.GhcCliError)
    def test_regression_c_progress_suppressed_make_keeps(self):
        self.assertFalse(ad._keep_make_progress(["exe", "--make", "--target=jvm", "-c", "Foo.hs"]))
        self.assertTrue(ad._keep_make_progress(["exe", "--make", "--target=jvm", "-c", "-v1", "Foo.hs"]))
        self.assertTrue(ad._keep_make_progress(["exe", "--make", "Foo.hs"]))

if __name__ == "__main__":
    unittest.main()
