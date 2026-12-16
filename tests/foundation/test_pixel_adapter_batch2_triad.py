# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the testsuite-pixel
Batch 82 adapter mega-cluster (``temurin-jar/normal`` at
``runtests:temurin-jar:normal:7d09fba6d``, after the ``-c`` lane).

Cluster: once ``-c`` forwarded, the remaining top
``scripts/ghc_testsuite_compiler_adapter.py`` harness refusals were
whole valid GHC flag families and source shapes, not per-test
semantics -- ``--backpack`` (132), ``-package ghc`` / boot values
(45+), module-name source positionals (43+), bare ``-O`` / ``-O0`` /
``-O1`` / ``-O2`` normalization (33+), ``-unit`` (19+), and
``-fcheck-prim-bounds`` / ``-fobject-code`` / ``-main-is`` / ``-v1`` /
``-fno-warn-incomplete-patterns`` (40+).

Root cause: ``compile_arguments`` only knew exact spellings
(``-O0``/``-O1``/``-O2``, ``-v0``, lint/dump/diagnostic tables,
``-package template-haskell``) plus ``.hs`` positionals, so every
other upstream ``testlib.simple_build`` shape fail-closed before any
compiler stage ran: the ``--make`` whole-module lane (which passes
the runner's ``top_mod`` verbatim -- ``--make -o tcrun025
tcrun025``, ``--make T21752``, ``--make I.hs K.hs``), module-named
``extras_build`` sources, the units branch (``--make -unit @<unit>``),
the documented bare-``-O`` alias, ``-v1``, warning controls, and
``-unit`` / ``-main-is`` value pairs.

Fix (general, zero test-name/symbol special-casing): exact codegen
spellings ride via ``_CODEGEN_TOGGLES``; bare ``-O`` rides as the
``-O1`` alias and counts as an explicit opt level; ``-v1`` joins the
exact verbosity spellings; ``-fwarn-`` / ``-fno-warn-`` controls ride
by name grammar (``_is_warning_control``); ``-unit`` / ``-main-is``
ride as verbatim two-token pairs with value grammars (``_UNIT_ID_RE`` /
``_MAIN_IS_RE``); ``--backpack`` refuses explicitly naming the lane;
and source positionals accept GHC ``--make`` target words
(``_is_target_name`` -- ``Main``, ``T12870``, ``T1735``, lowercase
test-name targets like ``tcrun025``) while the ``--make`` lane itself
relaxes to at-least-one-source with optional ``-o`` (link vs
multimod no-link, validated loudly by the pinned CLI). Truly
unsupported modes fail closed loudly and unchanged: ``-package``
non-``template-haskell`` values, ``-fexternal-interpreter``,
unlisted ``-f`` toggles, ``-W`` spellings, ``-v``/``-v2``,
non-target positionals (``Main.hi``, ``Main.lhs``, ``foo.o``).

Regression legs: the exact failing-first harness argv shapes for 9
evidenced members -- ``driver:T18369``, ``codeGen:CheckBoundsOK``,
``driver/T20030:test1`` (multimod ``-v1``), ``typecheck:tcrun025``,
``typecheck:T1735``, ``module:T13704a``, ``module:T13704b``,
``module:T21752``, ``deSugar:dsrun014``, ``warnings:T12574`` --
refused before with ``unsupported ...`` and forward after.

Positive (+) legs: the general lanes -- ``-O`` suppresses the
``-O0`` default and preserves order/repeats, module/target words
ride in every profile (``-c``, ``--make`` link, ``--make`` no-link,
plain link), ``-unit`` / ``-main-is`` pairs repeat and combine with
every previously-forwarded shape, and warning controls sample the
open grammar.

Negative (-) legs: ``--backpack`` refuses naming the lane;
``-package ghc`` / ``containers`` / ``-package-db`` chains refuse;
``-fexternal-interpreter`` / ``-fno-full-laziness`` /
``-O3`` / ``-v`` /
``-v2`` / ``-j`` refuse (``-fshow-warning-groups`` /
``-Werror=compat`` now ride as default-line members -- see the
batch5 triad -- and ``-fhide-source-paths`` now rides as an
evidenced rendering spelling -- see the job-0119 triad); ``-unit`` /
``-main-is`` with a
missing, dash-led, blank, or ill-typed value refuse; non-target
positionals refuse; plain-link still requires exactly one source
plus explicit ``-o``; ``--make``/``-c`` with no source refuse.

Execution note: all legs are in-process adapter calls
(milliseconds), except the pinned-source existence legs which read
the pinned GHC 9.14.1 source tree (skipped when absent).
"""

import importlib.util as _ilu
import os
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
ADAPTER_PATH = REPO / "scripts" / "ghc_testsuite_compiler_adapter.py"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))


def _load_adapter():
    spec = _ilu.spec_from_file_location("batch2_cluster_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["batch2_cluster_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


# (pixel test id, pinned source file, exact upstream harness argv
# shape after testlib shell splitting: {{compiler}} to_do srcname
# common-flags extra_hc_opts).
FAILING_FIRST = (
    ("driver:T18369",
     "testsuite/tests/driver/T18369.hs",
     ["-c", "T18369.hs", "-O0", "-O"]),
    ("codeGen/should_run:CheckBoundsOK",
     "testsuite/tests/codeGen/should_run/CheckBoundsOK.hs",
     ["-c", "CheckBoundsOK.hs", "-O0", "-fcheck-prim-bounds",
      "-funoptimized-core-for-interpreter", "-O"]),
    ("driver/T20030:test1-multimod-v1",
     "testsuite/tests/driver/T20030/test1/I.hs",
     ["--make", "I.hs", "K.hs", "-O0", "-v1"]),
    ("typecheck/should_run:tcrun025",
     "testsuite/tests/typecheck/should_run/tcrun025.hs",
     ["--make", "-o", "tcrun025", "tcrun025", "-O0"]),
    ("typecheck/should_run:T1735",
     "testsuite/tests/typecheck/should_run/T1735.hs",
     ["--make", "-o", "T1735", "T1735", "-O0"]),
    ("module:T13704a",
     "testsuite/tests/module/T13704a.hs",
     ["-c", "T13704a.hs", "-O0", "-main-is", "Main.program"]),
    ("module:T13704b",
     "testsuite/tests/module/T13704b1.hs",
     ["--make", "T13704b1.hs", "T13704b2.hs", "-O0",
      "-main-is", "T13704b2.program", "-v0"]),
    ("module:T21752",
     "testsuite/tests/module/T21752.hs",
     ["--make", "T21752", "-O0", "-v0"]),
    ("deSugar/should_run:dsrun014",
     "testsuite/tests/deSugar/should_run/dsrun014.hs",
     ["-o", "dsrun014", "dsrun014.hs", "-O0", "-fobject-code"]),
    ("warnings/should_compile:T12574",
     "testsuite/tests/warnings/should_compile/T12574.hs",
     ["-c", "T12574.hs", "-O0", "-fwarn-missing-local-signatures"]),
)


class Batch2RegressionTest(unittest.TestCase):
    """Regression: the exact failing-first harness argvs forward."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_regression_failing_first_argvs_forward(self):
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                # '--make' denotes the installed CLI's own
                # whole-source/module load and is consumed, never
                # forwarded; every other token rides verbatim.
                want = argv[1:] if argv[0] == "--make" else argv
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), want)

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is grammar tables and value grammars,
        # never a per-test allowlist -- no member, suite, unit, entry,
        # or warning name from the cluster appears in the adapter.
        # Batch 82 cluster 4 (test_pixel_adapter_batch4_triad)
        # forwards the Session.hs-pinned -W warning vocabulary, which
        # includes -Wincomplete-patterns (12 live upstream rows): that
        # name is product vocabulary now, not a test identity, so it
        # left this token list. Every other token still pins the
        # no-allowlist contract, and unknown/custom warning
        # spellings still refuse.
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        for pid, _src, argv in FAILING_FIRST:
            self.assertNotIn(pid.split(":")[-1], text,
                             "per-test special-casing: %r" % pid)
        for token in ("T18369", "CheckBoundsOK", "tcrun025", "T13704b2",
                      "T21752", "dsrun014", "T12574", "unitA",
                      "Main.program",
                      "missing-local-signatures"):
            self.assertNotIn(token, text,
                             "per-test special-casing: %r" % token)

    def test_regression_pinned_sources_exist(self):
        # The cluster members are real upstream tests, not invented
        # shapes.
        for pid, src, _argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                if not PINNED.is_dir():
                    self.skipTest("pinned GHC source absent")
                self.assertTrue((PINNED / src).is_file(),
                                "pinned source missing: %s" % src)


class Batch2PositiveTest(unittest.TestCase):
    """Positive (+): the general repaired lanes."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_positive_bare_o_counts_as_explicit_opt(self):
        # Bare -O (the -O1 alias) suppresses the -O0 default exactly
        # like -O<n>, and preserves order and repeats.
        self.assertEqual(self.adapter.compile_arguments(
            ["-O", "Main.hs", "-o", "prog"]),
            ["-O", "Main.hs", "-o", "prog"])
        self.assertEqual(self.adapter.compile_arguments(
            ["-O", "-O2", "Main.hs", "-o", "prog", "-O"]),
            ["-O", "-O2", "Main.hs", "-o", "prog", "-O"])

    def test_positive_target_words_ride_every_profile(self):
        # Module/test-name targets ride in -c, --make link, --make
        # no-link, and plain link profiles alike ('--make' itself is
        # consumed, never forwarded).
        self.assertEqual(self.adapter.compile_arguments(
            ["-c", "Dep1", "-O0"]), ["-c", "Dep1", "-O0"])
        self.assertEqual(self.adapter.compile_arguments(
            ["--make", "-o", "prog", "Main", "-O0"]),
            ["-o", "prog", "Main", "-O0"])
        self.assertEqual(self.adapter.compile_arguments(
            ["--make", "Foo.Bar", "-v0"]), ["-O0", "Foo.Bar", "-v0"])
        self.assertEqual(self.adapter.compile_arguments(
            ["-o", "prog", "Main"]), ["-O0", "-o", "prog", "Main"])

    def test_positive_unit_pair_rides_make_lane(self):
        # The testlib units-branch shape (--make -unit @<unit>)
        # forwards verbatim ('--make' itself is consumed, never
        # forwarded); repeats ride like every other flag.
        self.assertEqual(self.adapter.compile_arguments(
            ["--make", "-unit", "@unitA", "-O0", "Main.hs"]),
            ["-unit", "@unitA", "-O0", "Main.hs"])
        self.assertEqual(self.adapter.compile_arguments(
            ["--make", "-unit", "main", "-unit", "@u2", "A.hs", "-O1"]),
            ["-unit", "main", "-unit", "@u2", "A.hs", "-O1"])

    def test_positive_main_is_values_ride(self):
        for value in ("Main.main", "AltMain.alt_main", "myCustomMain",
                      "foo'", "Main2", "T13704b2.program", "Test.main"):
            with self.subTest(value=value):
                argv = ["-o", "prog", "Main.hs", "-O0", "-main-is", value]
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_warning_grammar_is_open(self):
        # The warning family is a charset grammar, not a name list:
        # sampled valid controls across suites ride verbatim.
        for flag in ("-fwarn-incomplete-patterns",
                     "-fno-warn-incomplete-patterns",
                     "-fwarn-unused-imports", "-fno-warn-orphans",
                     "-fwarn-all", "-fno-warn-compat",
                     "-fwarn-missing-local-signatures"):
            with self.subTest(flag=flag):
                argv = ["-c", "M.hs", "-O0", flag]
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_combines_with_forwarded_shapes(self):
        argv = ["--make", "A.hs", "B.hs", "-O", "-v1", "-dcore-lint",
                "-dsuppress-uniques", "-ddump-splices",
                "-fdefer-type-errors", "-fcheck-prim-bounds",
                "-fobject-code", "-XTemplateHaskell",
                "-package", "template-haskell",
                "-unit", "@u", "-main-is", "M.m", "-O2"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])


class Batch2NegativeTest(unittest.TestCase):
    """Negative (-): fail-closed shapes stay closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_negative_backpack_lane_refuses_loudly(self):
        for argv in (["-o", "prog", "Main.hs", "--backpack"],
                     ["--backpack", "mini.bkp"],
                     ["-c", "A.hs", "--backpack", "-O0"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported.*--backpack"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_package_values_refuse(self):
        for argv in (["-o", "prog", "Main.hs", "-package", "ghc"],
                     ["-o", "prog", "Main.hs", "-package", "containers"],
                     ["-o", "prog", "Main.hs", "-package", "base"],
                     ["--make", "-o", "prog", "Main.hs",
                      "-package-db", "pkg.conf"],
                     ["--make", "-o", "prog", "Main.hs",
                      "-fplugin", "SomePlugin"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_unlisted_f_and_warn_shapes_refuse(self):
        # No generic -f / -W escape: neighbors of the admitted
        # spellings still refuse. (Batch 82 cluster 5
        # [test_pixel_adapter_batch5_triad] forwards
        # '-fshow-warning-groups' and '-Werror=compat' as upstream
        # default TEST_HC_OPTS members, so those two left this list;
        # the job-0119 triad forwards '-fhide-source-paths' as an
        # evidenced rendering spelling, so it left this list too;
        # batch6 forwards '-fno-full-laziness' as an evidenced
        # simplifier spelling, so it left this list too -- see
        # test_pixel_cluster_drain_batch6_triad.py. The RTS-bracket
        # lane forwards '+RTS ... -RTS' verbatim, so a bare '+RTS'
        # (an opener trailing to EOF) left this list too -- see
        # test_pixel_temurin_t25198_cli_triad.py.)
        for argv in (["-o", "prog", "Main.hs", "-fexternal-interpreter"],
                     ["-o", "prog", "Main.hs", "-Wfoo"],
                     ["-o", "prog", "Main.hs", "-fwarn-"],
                     ["-o", "prog", "Main.hs", "-fwarn-Foo"],
                     ["-o", "prog", "Main.hs", "-fwarn-a b"],
                     ["-o", "prog", "Main.hs", "-O3"],
                     ["-o", "prog", "Main.hs", "-Ofoo"],
                     ["-o", "prog", "Main.hs", "-v"],
                     ["-o", "prog", "Main.hs", "-v2"],
                     ["-o", "prog", "Main.hs", "-j"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_unit_main_is_values_refuse(self):
        # "foo bar" stays in this refusal test, in place: as a
        # two-word printable-ASCII value it earns GHC's exact banner
        # (exit 1) instead of the generic lane below.
        with self.assertRaises(self.adapter.GhcCliError) as cm:
            self.adapter.compile_arguments(
                ["-o", "prog", "Main.hs", "-main-is", "foo bar"])
        self.assertEqual(
            self.adapter.render_cli_error(cm.exception),
            (1, "ghc: on the commandline: Can't parse -main-is "
                "\"foo bar\" as an identifier or module.\n"
                "Usage: For basic information, try the `--help' "
                "option.\n"))
        for argv in (["-o", "prog", "Main.hs", "-unit"],
                     ["-o", "prog", "Main.hs", "-main-is"],
                     ["-o", "prog", "Main.hs", "-unit", "-O0"],
                     ["-o", "prog", "Main.hs", "-main-is", "-O0"],
                     ["-o", "prog", "Main.hs", "-unit", ""],
                     ["-o", "prog", "Main.hs", "-unit", "a b"],
                     ["-o", "prog", "Main.hs", "-main-is", "9lives"],
                     ["-o", "prog", "Main.hs", "-main-is", "Main..main"],
                     ["-o", "prog", "Main.hs", "-unit", "-main"],
                     ["-o", "prog", "Main.hs", "-main-is", "Main\nmain"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "needs|unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_non_target_positionals_refuse(self):
        for argv in (["-c", "main.hi", "-O0"],
                     ["-c", "Main.hi", "-O0"],
                     ["-o", "a", "Main.lhs"],
                     ["-o", "prog", "Main.hs", "foo.o"],
                     ["-c", "Foo.Bar.baz.qux2", "-O0"],
                     ["-c", ".Main", "-O0"],
                     ["-c", "Main.", "-O0"],
                     ["-c", "M-ain", "-O0"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported source"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_profiles_stay_strict(self):
        # Plain link still needs exactly one source plus explicit -o;
        # -c and --make still need at least one source.
        for argv in (["-o", "a", "Main.hs", "Other.hs"],
                     ["-o", "a", "Main", "Other"],
                     ["Main.hs"],
                     ["--make"],
                     ["--make", "-o", "prog"],
                     ["--make", "-v0"],
                     ["-c"],
                     ["-c", "-O0"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError,
                        "link profile|source|output"):
                    self.adapter.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
