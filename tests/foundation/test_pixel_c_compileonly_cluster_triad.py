# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the ``-c``
compile-only cluster (testsuite-pixel Batch 82, Slot 4c).

Cluster (``temurin-jar/normal`` at ``runtests:temurin-jar:normal:7d09fba6d``):
7141 recorded failures, of which 5256 share one diagnostic from
``scripts/ghc_testsuite_compiler_adapter.py``::

    ghc-testsuite compiler adapter: unsupported compiler flag '-c'

Top subdirs are ``typecheck`` (1474), ``indexed-types`` (386),
``parser`` (375), ``rename`` (334), ``deriving`` (209),
``simplCore`` (187) -- i.e. the ``ts-cluster-normal-*`` backlog
entries are dominated by one shared root cause, not per-subdir
semantics.

Root cause: upstream ``testlib.simple_build`` compiles every
non-link test (all ``should_compile`` members) as
``{{compiler}} -c <src>.hs <flags> <extra_hc_opts>`` (pinned
``testsuite/driver/testlib.py``, non-link branch: ``to_do = '-c'``).
``compile_arguments`` had no ``-c`` case, so every one of those
invocations fail-closed before any compiler stage ran. The installed
``jvm-unknown-java25-ghc`` CLI already owns the compile-only lane
(``-c`` / ``-fno-link``: ``.hs -> .jstg -> .class``, no ``:Main.main``
entry, no fat-JAR packaging), so the adapter was the sole
inconsistent stage.

Fix (``Note [Adapter compile-only lane]`` in the adapter): the exact
``-c`` token rides verbatim, order- and repeat-preserved, and the
invocation profile relaxes from the link profile (exactly one
``.hs`` source plus explicit ``-o``) to the compile-only profile
(at least one ``.hs`` source, ``-o`` optional, multi-source allowed
exactly like GHC). The harness ``-O0`` default rule is unchanged.
The pinned CLI validates every combination loudly. Zero
test-name/symbol/constant special-casing (pinned by
``test_regression_no_per_test_special_casing`` below).

Regression legs: the exact failing-first harness argv shapes for 5
evidenced members -- ``typecheck/T11342:T11342a``,
``deriving/should_compile:AutoDeriveTypeable``,
``dependent/should_compile:Dep1``,
``codeGen/should_compile:T10518``,
``parser/should_compile:BlockArguments`` (with its
``-XBlockArguments`` all.T extra opt) -- refused before with
``unsupported compiler flag '-c'`` and forward after.

Positive (+) legs: the general lane -- default ``-O0`` injection,
``-o`` naming the object, multi-source, and combination with every
previously-forwarded shape (``-X`` toggles, ``-v0``/lint,
output-normalization, oracle dumps, diagnostic toggles, ``-package
template-haskell``, ``-O1``/``-O2``); link-mode forwarding is
byte-identical to before.

Negative (-) legs: ``-c`` with no source, with a non-target
positional, or with an invalid ``-o`` refuses; plain-link mode still
requires exactly one source plus explicit ``-o`` (multi-source and
missing-output plain-link invocations keep refusing); every other
maintained pin (``-O3``,
``-fexternal-interpreter``, ``-package`` values, ``--backpack``,
bare ``-unit`` / ``-main-is``, unknown flags) refuses unchanged;
the ``+RTS ... -RTS`` bracket rides verbatim (see the positive leg)
while NUL/CR/LF smuggled inside a bracket word refuses.
(Batch 82 mega-cluster: ``-O``, ``-fobject-code``,
``-fcheck-prim-bounds``, ``-v1``, target words, multi-source /
``-o``-less ``--make``, and the ``-unit`` / ``-main-is`` pairs now
ride -- see the batch2 triad; ``-ddump-simpl`` now rides too -- see
the batch5 triad.)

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
    spec = _ilu.spec_from_file_location("c_cluster_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["c_cluster_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


# (pixel test id, pinned source file, exact upstream simple_build
# harness argv shape: {{compiler}} -c src flags extra_hc_opts).
FAILING_FIRST = (
    ("typecheck/T11342:T11342a",
     "testsuite/tests/typecheck/T11342/T11342a.hs",
     ["-c", "T11342a.hs", "-O0"]),
    ("deriving/should_compile:AutoDeriveTypeable",
     "testsuite/tests/deriving/should_compile/AutoDeriveTypeable.hs",
     ["-c", "AutoDeriveTypeable.hs", "-O0"]),
    ("dependent/should_compile:Dep1",
     "testsuite/tests/dependent/should_compile/Dep1.hs",
     ["-c", "Dep1.hs", "-O0"]),
    ("codeGen/should_compile:T10667",
     "testsuite/tests/codeGen/should_compile/T10667.hs",
     ["-c", "T10667.hs", "-O0"]),
    ("parser/should_compile:BlockArguments",
     "testsuite/tests/parser/should_compile/BlockArguments.hs",
     ["-c", "BlockArguments.hs", "-O0", "-XBlockArguments"]),
)


class CompileOnlyRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first harness argvs forward."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_regression_failing_first_argvs_forward(self):
        for pid, _src, argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is one general lane, not a per-test
        # allowlist -- no test id, file stem, or suite name from the
        # cluster appears anywhere in the adapter.
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        for pid, _src, argv in FAILING_FIRST:
            # The member name after the colon (T11342a, AutoDeriveTypeable,
            # Dep1, ...) must not appear: those are per-test identities.
            # The path segment before the colon (should_compile, T11342)
            # is a generic suite/kind label, not a test identity.
            self.assertNotIn(pid.split(":")[-1], text,
                             "per-test special-casing: %r" % pid)
            self.assertNotIn(Path(argv[1]).stem, text,
                             "per-test special-casing: %r" % argv[1])

    def test_regression_pinned_sources_exist(self):
        # The five cluster members are real upstream tests, not
        # invented shapes.
        for pid, src, _argv in FAILING_FIRST:
            with self.subTest(pid=pid):
                if not PINNED.is_dir():
                    self.skipTest("pinned GHC source absent")
                self.assertTrue((PINNED / src).is_file(),
                                "pinned source missing: %s" % src)


class CompileOnlyPositiveTest(unittest.TestCase):
    """Positive (+): the general compile-only lane."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_positive_default_opt_applies(self):
        self.assertEqual(self.adapter.compile_arguments(["-c", "Main.hs"]),
                         ["-O0", "-c", "Main.hs"])

    def test_positive_output_names_object(self):
        self.assertEqual(
            self.adapter.compile_arguments(["-c", "Main.hs", "-o", "Main.o"]),
            ["-O0", "-c", "Main.hs", "-o", "Main.o"])

    def test_positive_multi_source_rides(self):
        self.assertEqual(
            self.adapter.compile_arguments(["-c", "A.hs", "B.hs", "-O1"]),
            ["-c", "A.hs", "B.hs", "-O1"])

    def test_positive_combines_with_forwarded_shapes(self):
        argv = ["-c", "T17240.hs", "-O0", "-v0", "-dcore-lint",
                "-dsuppress-uniques", "-ddump-deriv",
                "-fdefer-type-errors", "-XTemplateHaskell",
                "-package", "template-haskell", "-O2"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_repeat_c_rides(self):
        argv = ["-c", "-c", "Main.hs", "-O0"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_link_mode_unchanged(self):
        argv = ["--make", "-o", "cgrun003", "cgrun003.hs", "-O0", "-O1"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv[1:])
        self.assertEqual(
            self.adapter.compile_arguments(["-o", "prog", "Main.hs"]),
            ["-O0", "-o", "prog", "Main.hs"])

    def test_positive_rts_bracket_rides_verbatim(self):
        # Note [Compile-only RTS bracket forwarding]
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # The ``+RTS ... -RTS`` runtime word bracket rides verbatim
        # in order (see Note [Adapter RTS bracket forwarding] in
        # the adapter): link-time ``-rtsopts`` opts the binary into
        # accepting it, and the bracket itself is never dropped or
        # translated. (See Note [Compile-only RTS bracket
        # forwarding]: only a NUL/CR/LF smuggled inside a bracket
        # word refuses, per the negative leg below.)
        cases = (
            (["-o", "prog", "Main.hs", "+RTS"],
             ["-O0", "-o", "prog", "Main.hs", "+RTS"]),
            (["-o", "prog", "Main.hs", "+RTS", "-K1G", "-RTS"],
             ["-O0", "-o", "prog", "Main.hs",
              "+RTS", "-K1G", "-RTS"]),
            (["-o", "prog", "Main.hs", "-rtsopts",
              "+RTS", "-K1G", "-RTS"],
             ["-O0", "-o", "prog", "Main.hs", "-rtsopts",
              "+RTS", "-K1G", "-RTS"]),
            (["-c", "A.hs", "-O0", "+RTS", "-K1G", "-RTS"],
             ["-c", "A.hs", "-O0", "+RTS", "-K1G", "-RTS"]),
        )
        for argv, want in cases:
            with self.subTest(argv=argv):
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), want)


class CompileOnlyNegativeTest(unittest.TestCase):
    """Negative (-): fail-closed shapes stay closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = _load_adapter()

    def test_negative_c_without_source_refuses(self):
        for argv in (["-c"], ["-c", "-O0"], ["-c", "-o", "out.o"],
                     ["-c", "-v0"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "compile-only|source"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_c_with_non_hs_source_refuses(self):
        # Batch 82 adapter mega-cluster: bare module/test-name words
        # (``Main``, ``T10487``) now ride as --make target words
        # (batch2 triad), so the non-source legs use dotted file
        # spellings, which match neither the .hs suffix nor the
        # target-word grammar.
        for argv in (["-c", "Main.lhs", "-O0"], ["-c", "foo.o", "-O0"],
                     ["-c", "Main.hi", "-O0"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported source"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_c_with_invalid_output_refuses(self):
        with self.assertRaisesRegex(self.adapter.AdapterError, "output"):
            self.adapter.compile_arguments(
                ["-c", "Main.hs", "-o", "bad\npath"])

    def test_negative_link_profile_unchanged(self):
        # No -c: exactly one .hs plus explicit -o, as before.
        for argv in ([], ["Main.hs"], ["-o", "a", "Main.hs", "Other.hs"],
                     ["-o", "a"], ["-o", "a", "-o", "b", "Main.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "link profile|output"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_other_pins_unchanged(self):
        # Batch 82 adapter mega-cluster: "-O", "-fobject-code",
        # "-fcheck-prim-bounds" and "-v1" now ride (batch2 triad),
        # and "-ddump-simpl" now rides (batch5 triad);
        # "--backpack" keeps its explicit lane refusal while bare
        # "-unit" / "-main-is" still refuse on the missing value.
        for option in ("-O3",
                       "-fexternal-interpreter", "--backpack", "-unit",
                       "-main-is",
                       "-bogus-flag"):
            with self.subTest(option=option):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported|needs"):
                    self.adapter.compile_arguments(
                        ["-o", "prog", "Main.hs", option])
        with self.assertRaisesRegex(self.adapter.AdapterError,
                                    "unsupported -package"):
            self.adapter.compile_arguments(
                ["-o", "prog", "Main.hs", "-package", "containers"])

    def test_negative_rts_bracket_smuggling_refuses(self):
        # (See Note [Compile-only RTS bracket forwarding]: the
        # bracket rides verbatim, but a NUL/CR/LF smuggled inside
        # a bracket word fails closed -- the one shape that never
        # reaches the installed CLI.)
        for argv in (["-o", "prog", "Main.hs",
                      "+RTS", "bad\nword", "-RTS"],
                     ["-o", "prog", "Main.hs",
                      "+RTS", "bad\rword", "-RTS"],
                     ["-o", "prog", "Main.hs",
                      "+RTS", "bad\0word", "-RTS"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "RTS bracket"):
                    self.adapter.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
