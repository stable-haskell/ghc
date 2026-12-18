#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for the compile-only MHU same-session graph lane.

Regression: a two-unit lane whose second unit depends on the first
(``-package-id`` naming its sibling id, both units holding the same
module names) refused in ``production_argv``'s boot-unit gate, and
surviving lanes ran one invocation per unit, so progress could never
match the single-graph goldens.
Positive: one production argv freezes both units' validated tokens
inline between private markers (no ``@unit`` file rides to the
compiler), ``-working-dir``/``-I``/renaming re-exports survive
verbatim, and ``-v0`` suppresses the synthesized ``-v1``.
Negative: tool/plugin/output/response-file tokens and unknown
``-package-id`` operands inside a unit, plus multi-unit link shapes,
refuse before anything runs.  Ordinary sole-unit links keep the existing link path.
"""
import os, sys, tempfile, unittest
from pathlib import Path
REPO = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO / "scripts"))
import ghc_testsuite_compiler_adapter as ad  # noqa: E402

BEGIN = "--ghc-jvm-mhu-unit-begin"
END = "--ghc-jvm-mhu-unit-end"

class MhuInitMultiTriad(unittest.TestCase):
    def setUp(self):
        self.td = tempfile.TemporaryDirectory(); self.addCleanup(self.td.cleanup)
        self.root = Path(self.td.name); self.boot = self.root / "boot.jar"
        self.boot.write_bytes(b"x")
        (self.root / "Foo.hs").write_text("module Foo where\nx = 1\n")
        self._cwd = os.getcwd(); os.chdir(self.root); self.addCleanup(os.chdir, self._cwd)
    def unit(self, name, text):
        (self.root / name).write_text(text)
    def elaborate(self, argv):
        return ad._mhu_elaborate(list(argv), self.boot)

    def test_pixel_outer_no_user_db_is_forwarded(self):
        self.unit("unitA", "-i -ia A -this-unit-id a")
        self.unit("unitB", "-i -ib B -this-unit-id b")
        args = ["--make", "-unit", "@unitA", "-unit", "@unitB"]
        for flags in (["-no-user-package-db"],
                      ["-no-user-package-db", "-v0", "-fhide-source-paths"]):
            with self.subTest(flags=flags):
                (cmd,) = self.elaborate(args + flags)
                self.assertEqual(cmd.count("-no-user-package-db"), 1)
                self.assertLess(cmd.index("-no-user-package-db"), cmd.index(BEGIN))
                self.assertEqual(cmd.count(BEGIN), 2)
        for flag in ("-user-package-db", "-no-user-package-db=path",
                     "-no-user-package-dbX", "-package-db=db"):
            with self.subTest(flag=flag), self.assertRaises(ad.AdapterError):
                self.elaborate(args + [flag])
        self.unit("unitB", "-i -ib B -this-unit-id b -no-user-package-db")
        with self.assertRaises(ad.AdapterError):
            self.elaborate(args)

    def test_regression_sibling_edge_one_graph_argv(self):
        self.unit("unitA", "-i -ia A B -this-unit-id order1")
        self.unit("unitB", "-i -ib A B -package-id order1 -this-unit-id order2")
        tr = self.elaborate(["--make", "-unit", "@unitA", "-unit", "@unitB",
                             "-fhide-source-paths"])
        self.assertEqual(len(tr), 1)
        argv = tr[0]
        self.assertEqual(argv.count(BEGIN), 2); self.assertEqual(argv.count(END), 2)
        self.assertIn("-c", argv); self.assertIn("--boot-jar", argv)
        self.assertIn("-v1", argv)  # synthesized: no user verbosity
        self.assertNotIn("-unit", argv)
        self.assertFalse(any(t.startswith("@unit") for t in argv))
        frozen = argv[argv.index(BEGIN) + 1:argv.index(END)]
        self.assertIn("-ia", frozen); self.assertIn("order1", frozen)
        # The sibling edge rides frozen inside the second unit.
        second = argv[argv.index(BEGIN, argv.index(BEGIN) + 1) + 1:]
        self.assertIn("-package-id", second); self.assertIn("order1", second)

    def test_single_unit_cpp_keeps_header_search_and_forced_include(self):
        # Upstream multipleHomeUnits_cpp. Both headers are required even
        # by the module discovered during downsweep.
        src = ("-i -i. -working-dir=cpp-includes CPPIncludes -this-unit-id cpp "
               "-Iinclude -optP-include -optPinclude/header2.h")
        self.unit("unitCPPIncludes", src)
        (argv,) = self.elaborate(["--make", "-unit", "@unitCPPIncludes",
                                  "-fhide-source-paths"])
        self.assertEqual(argv.count(BEGIN), 1)
        self.assertEqual(argv[argv.index(BEGIN) + 1:argv.index(END)], src.split())
        self.assertIn("-c", argv)
        self.assertNotIn("--entry", argv)

    def test_single_unit_cpp_inherits_no_link_and_reset(self):
        for flag in ("-Iinc", "-optP-DFEATURE"):
            with self.subTest(flag=flag):
                self.unit("unitA", f"-iold -i -inew Foo -this-unit-id a {flag}")
                (argv,) = self.elaborate(["--make", "-c", "-unit", "@unitA"])
                group = argv[argv.index(BEGIN) + 1:argv.index(END)]
                self.assertEqual(group, ["-i", "-inew", "Foo", "-this-unit-id", "a", flag])

    def test_single_unit_cpp_cannot_hide_foreign_target_or_link(self):
        for tail in ("Bar.c", "-I@opts", "-optP@opts", "-package-id unknown", "-o app"):
            with self.subTest(tail=tail):
                self.unit("unitA", f"Foo -this-unit-id a -Iinc {tail}")
                with self.assertRaises(ad.AdapterError):
                    self.elaborate(["--make", "-unit", "@unitA"])

    def test_positive_frozen_tokens_and_v0(self):
        self.unit("unitA", '-working-dir=a A -this-unit-id a '
                           '-reexported-module "A as B" -Iinclude '
                           '-optP-include -this-package-name a')
        self.unit("unitB", "M -package-id a -this-unit-id b")
        argv = self.elaborate(["--make", "-unit", "@unitA", "-unit", "@unitB",
                               "-v0"])[0]
        self.assertNotIn("-v1", argv); self.assertIn("-v0", argv)
        for tok in ("-working-dir=a", "A", "-reexported-module", "A as B",
                    "-Iinclude", "-optP-include"):
            self.assertIn(tok, argv)

    def test_positive_single_unit_legacy_unchanged(self):
        self.unit("unitA", "Foo -this-unit-id a")
        tr = self.elaborate(["--make", "-unit", "@unitA", "-fhide-source-paths"])
        self.assertEqual(len(tr), 1)
        self.assertNotIn(BEGIN, tr[0]); self.assertIn("--make", tr[0])

    def test_negative_unsafe_unit_tokens_refuse(self):
        self.unit("unitB", "Foo -this-unit-id b")
        for bad in ("-pgmL /tmp/evil", "-fplugin Evil", "@resp",
                    "-package-db /tmp/db", "-o out", "-x c",
                    "-package-id nowhere"):
            with self.subTest(bad=bad):
                self.unit("unitA", "Foo -this-unit-id a " + bad)
                with self.assertRaises(ad.AdapterError):
                    self.elaborate(["--make", "-unit", "@unitA",
                                    "-unit", "@unitB"])

    def test_regression_previously_permitted_spellings_refuse(self):
        # Pre-fix these rode the permissive scan into initMulti: the
        # review blockers (wave35 a70-papword) -- attached operands
        # escaping checks, package-db/plugin families, -xc foreign
        # compilation, unknown flags, bare -I claiming the next flag.
        self.unit("unitB", "Foo -this-unit-id b")
        for bad in ("-plugin-package Evil", "-clear-package-db",
                    "-package-env env", "-hide-package=nowhere",
                    "-hide-packagenowhere", "-package-name a",
                    "-base-unit-id x", "-this-package-name=-bad",
                    "-xc", "-x=c", "-frobnicate", "-I -package-id nowhere",
                    "--package-db=/tmp/db", "-package-id base garbage",
                    "-haddock-opts -h", "-optP", "-I"):
            with self.subTest(bad=bad):
                self.unit("unitA", "Foo -this-unit-id a " + bad)
                with self.assertRaises(ad.AdapterError):
                    self.elaborate(["--make", "-unit", "@unitA",
                                    "-unit", "@unitB"])

    def test_regression_flags_only_and_foreign_units_refuse(self):
        self.unit("unitB", "Foo -this-unit-id b")
        for toks in ("-this-unit-id a", "-this-unit-id a -package-id b",
                     "Foo.hs -xc Bar.txt -this-unit-id a",
                     "Foo -this-unit-id a Bar.c",
                     "Foo -this-unit-id a -package-id=nowhere"):
            with self.subTest(toks=toks):
                self.unit("unitA", toks)
                with self.assertRaises(ad.AdapterError):
                    self.elaborate(["--make", "-unit", "@unitA",
                                    "-unit", "@unitB"])

    def test_regression_targetless_attached_only_unit_refuses(self):
        # Regression for the capture validator's target count
        # (ntargets == 0): attached/no-arg/verbosity forms are all
        # valid frozen tokens, but a unit carrying only those still
        # refuses; adding one Haskell target makes the same tokens
        # pass unchanged (positive), while a targetless unit whose
        # only pair operand is an equals form also refuses (negative).
        self.unit("unitB", "Foo -this-unit-id b")
        for toks in ("-Iinc -i -v2 -this-unit-id=a",
                     "-this-unit-id=a -hide-all-packages -Wall"):
            with self.subTest(toks=toks):
                self.unit("unitA", toks)
                with self.assertRaises(ad.AdapterError):
                    self.elaborate(["--make", "-unit", "@unitA",
                                    "-unit", "@unitB"])
        self.unit("unitA", "-Iinc -i -v2 -this-unit-id=a Foo")
        argv = self.elaborate(["--make", "-unit", "@unitA",
                               "-unit", "@unitB"])[0]
        self.assertIn("Foo", argv); self.assertIn("-Iinc", argv)

    def test_positive_renamed_sibling_and_boot_edges(self):
        self.unit("unitA", "A -this-unit-id order1")
        self.unit("unitB", 'B -package-id "order1 (with A as B)" '
                           "-package-id=base -this-unit-id=u2 "
                           '-package-id "base (with Data.Text as Text)"')
        argv = self.elaborate(["--make", "-unit", "@unitA",
                               "-unit", "@unitB"])[0]
        self.assertIn("order1 (with A as B)", argv)
        self.assertIn("-package-id=base", argv)
        self.assertIn("-this-unit-id=u2", argv)

    def test_negative_multiunit_link_shape_refuses(self):
        self.unit("unitA", "Foo -this-unit-id a")
        self.unit("unitB", "Foo -package-id a -this-unit-id b")
        with self.assertRaises(ad.AdapterError):
            self.elaborate(["--make", "-o", "prog", "-unit", "@unitA",
                            "-unit", "@unitB"])

if __name__ == "__main__":
    unittest.main()
