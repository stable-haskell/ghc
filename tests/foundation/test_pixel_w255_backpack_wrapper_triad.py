#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for Backpack & multi-unit
handling on the upstream-runtests entry path (w255-03).

Scope (``INV-TEST-001/003``): no oracle, threshold, normalizer, or
classification is touched -- the 135-test Backpack cluster that reads
``FAIL`` on the jar lanes keeps its verdicts (Backpack elaboration has
no JVM target lane; the compiler seam owns that refusal).  This triad
pins the two owned seams around it:

* ``run_upstream_runtests.validate_always_flags_for_multimod``: the
  shared ``ghc_compiler_always_flags`` channel must not carry the
  ``--backpack`` lane (bare, ``=``-spelling, or a stray ``.bkp``
  recipe positional).  A shared ``--backpack`` would prepend Backpack
  elaboration to EVERY test compile -- the backpack-shaped whole-lane
  corruption, same class as the w183 multimod guard.  Per-test
  ``--backpack`` / ``-unit`` invocations issued by the driver travel
  verbatim to TEST_HC (this guard never sees them).
* ``ghc_testsuite_target_wrapper.detect_target_kind``: file magic owns
  the route; a ``.bkp`` recipe misrouted here as the run target
  refuses with the ``backpack_compile`` lane named instead of the
  generic message.  Recipes elaborate per test, they never execute.

Defect (failing-first reproducer below): the guard accepted
``--backpack`` / ``foo.bkp`` in shared always-flags, and the wrapper
reported a ``.bkp`` run target with the generic non-executable text.
"""
from __future__ import annotations

import io
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_target_wrapper as wrapper
import run_upstream_runtests as runner


class BackpackSharedFlagsRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first shapes, now refused with the lane named."""

    def test_regression_shared_backpack_lane_refused(self):
        # Failing-first reproducer: before the fix each of these was
        # accepted (returned verbatim) so a shared --backpack reached
        # every test compile; now each refuses naming backpack_compile.
        for flags in ("--backpack",
                      "--backpack=bkp01.bkp",
                      "foo.bkp",
                      "-dcore-lint --backpack foo.bkp",
                      "-dcore-lint foo.bkp -dstg-lint"):
            with self.subTest(flags=flags):
                with self.assertRaises(SystemExit) as caught:
                    runner.validate_always_flags_for_multimod(flags)
                self.assertIn("backpack_compile", str(caught.exception))

    def test_regression_neighbor_guards_unchanged(self):
        # The fix widens nothing else: pre-existing families keep
        # their exact pre-fix lane messages.
        for flags, lane in (("-i/some/dir", "multimod_compile"),
                            ("-j4", "multiunit_compile"),
                            ("-unit @u1", "multiunit_compile"),
                            ("-this-unit-id main", "multiunit_compile"),
                            ("-odir /shared/out", "multimod_compile")):
            with self.subTest(flags=flags):
                with self.assertRaises(SystemExit) as caught:
                    runner.validate_always_flags_for_multimod(flags)
                self.assertIn(lane, str(caught.exception))

    def test_regression_bkp_run_target_names_lane(self):
        # Failing-first reproducer on the wrapper seam: a .bkp recipe
        # as TARGET used to fall into the generic message; now the
        # refusal names backpack_compile while staying a Refused.
        with tempfile.TemporaryDirectory() as tmp:
            recipe = Path(tmp) / "mini.bkp"
            recipe.write_text("unit main where\n  module Main\n",
                              encoding="utf-8")
            with self.assertRaises(wrapper.Refused) as caught:
                wrapper.detect_target_kind(str(recipe))
            self.assertIn("backpack_compile", str(caught.exception))
            # The generic contract for non-recipe junk is unchanged.
            script = Path(tmp) / "t.sh"
            script.write_bytes(b"#!/bin/sh\nexit 0\n")
            with self.assertRaises(wrapper.Refused) as caught:
                wrapper.detect_target_kind(str(script))
            self.assertNotIn("backpack_compile", str(caught.exception))

    def test_regression_bkp_target_refusal_exits_2_without_exec(self):
        # main() surfaces the lane-named refusal as exit 2 with the
        # UNSUPPORTED first line, never executing anything (no env
        # needed: the target check runs before any install lookup).
        with tempfile.TemporaryDirectory() as tmp:
            recipe = Path(tmp) / "mini.bkp"
            recipe.write_text("unit main where\n  module Main\n",
                              encoding="utf-8")
            stderr = io.StringIO()
            with mock.patch.object(wrapper.os, "execve") as execute:
                with redirect_stderr(stderr):
                    self.assertEqual(wrapper.main([str(recipe)], {}), 2)
            self.assertIn("UNSUPPORTED", stderr.getvalue())
            self.assertIn("backpack_compile", stderr.getvalue())
            execute.assert_not_called()


class MultiUnitForwardingPositiveTest(unittest.TestCase):
    """Positive (+): valid multi-unit/per-test shapes keep traveling verbatim."""

    def test_positive_default_always_flags_accepted(self):
        self.assertEqual(
            runner.validate_always_flags_for_multimod(
                runner.DEFAULT_COMPILER_ALWAYS_FLAGS),
            runner.DEFAULT_COMPILER_ALWAYS_FLAGS)

    def test_positive_phase_options_not_over_refused(self):
        # Boundary: -pgmL/-optc* phase options ride the shared channel
        # (the literate/C lanes need them); the backpack extension
        # must not mistake them for lane tokens.
        flags = "-dcore-lint -pgmL/unlit -optc-Wall foo.hs"
        self.assertEqual(
            runner.validate_always_flags_for_multimod(flags), flags)

    def test_positive_recipe_shim_forwards_unit_flags_verbatim(self):
        # Per-test multi-unit invocations exec through the shim
        # verbatim: single-token TEST_HC passes through untouched, and
        # the multi-token shim body carries -unit/-this-unit-id words
        # unchanged behind a fixed `exec ... "$@"` tail.
        self.assertEqual(
            runner.test_hc_shim_for_make("/abs/ghc"), "/abs/ghc")
        shim = runner.test_hc_shim_for_make(
            "%s -B /repo/scripts/ghc_testsuite_compiler_adapter.py"
            % sys.executable)
        body = Path(shim).read_text(encoding="utf-8")
        self.assertTrue(body.startswith("#!/bin/sh\nexec "))
        self.assertTrue(body.endswith(' "$@"\n'))
        self.assertIn("ghc_testsuite_compiler_adapter.py", body)

    def test_positive_unit_program_args_ride(self):
        # -unit/@-file as *program* arguments (not RTS controls) pass
        # through both wrapper seams unchanged.
        wrapper.check_native_arguments(["-unit", "@u1", "prog"])
        opts, rest = wrapper.translate_rts_args(["-unit", "@u1", "prog"])
        self.assertEqual((opts, rest), ([], ["-unit", "@u1", "prog"]))

    def test_positive_magic_owns_route_over_bkp_name(self):
        # A real packaged JAR keeps the jar lane whatever its name:
        # only the no-magic fallthrough consults the .bkp suffix.
        with tempfile.TemporaryDirectory() as tmp:
            target = Path(tmp) / "weird.bkp"
            target.write_bytes(b"PK\x03\x04" + b"\x00" * 64)
            self.assertEqual(wrapper.detect_target_kind(str(target)),
                             "jar")


class BackpackLaneRefusalTest(unittest.TestCase):
    """Negative (-): adversarial/missing Backpack inputs fail closed."""

    def test_negative_backpack_spellings_and_quote_gaps_refused(self):
        for flags in ("--backpack =bkp01.bkp",
                      "--backpack\tbkp01.bkp",
                      "dir/bkp01.bkp",
                      "'unterminated"):
            with self.subTest(flags=flags):
                with self.assertRaises(SystemExit):
                    runner.validate_always_flags_for_multimod(flags)

    def test_negative_nonstring_and_missing_inputs_refused(self):
        with self.assertRaises(SystemExit):
            runner.validate_always_flags_for_multimod(["--backpack"])
        # None stays the unset passthrough (parse_args default); it is
        # never a refusal and never a lane claim.
        self.assertIsNone(runner.validate_always_flags_for_multimod(None))

    def test_negative_missing_bkp_target_has_no_lane_claim(self):
        # A missing .bkp path cannot be distinguished from a missing
        # executable, so it keeps the unreadable-target refusal with
        # no backpack_compile claim (never invent a verdict).
        with tempfile.TemporaryDirectory() as tmp:
            missing = str(Path(tmp) / "absent.bkp")
            with self.assertRaises(wrapper.Refused) as caught:
                wrapper.detect_target_kind(missing)
            self.assertNotIn("backpack_compile", str(caught.exception))

    def test_negative_nul_bkp_target_refused(self):
        with self.assertRaises(wrapper.Refused):
            wrapper.detect_target_kind("mini.bkp\0")


if __name__ == "__main__":
    unittest.main()
