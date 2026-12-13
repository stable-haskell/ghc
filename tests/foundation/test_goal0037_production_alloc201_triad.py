#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 alloc201 triad: ``+RTS -xq<size>`` allocation-limit grace.

Regression: ``allocLimit4`` (``extra_run_opts('+RTS -xq300k -RTS')``)
refused at the target wrapper ("effective -xq300k control is
unsupported") before the guest ran, the dispatcher reset the counter
to a hardcoded 300k regardless of any flag, sub-block sizes such as
``-xq512`` were accepted unrounded, and a malformed grace property
surfaced only late inside dispatch on the first trip.
Positive (+): attached ``-xq`` spellings map to the block-rounded
``-Dghcjvm.rts.allocLimitGrace=<bytes>`` exactly like pinned
``decodeSize(..., BLOCK_SIZE, HS_INT_MAX) / BLOCK_SIZE`` (BLOCK_SIZE
4096, HS_INT_MAX 2**63-1), stay out of prog args, and the packaged
``JarMain`` preflight validates the property beside the ``-K`` stack
limit (EXIT_LOAD) before dispatch and passes it (pinned 100k when
unset) through ``runPackaged``/``runIo`` into the owning scheduler,
whose immutable grace is the trip reset; embedded/detached fibers
keep the historical 300k.
Negative (-): bare/malformed/zero/sub-block/overflow/duplicate/
fractional/huge-digit ``-xq`` and unknown ``-x*`` refuse
fail-closed.
Wrapper-only lane: direct ``java -jar ... +RTS -xq`` still refuses
in ``RtsFlags.parse`` (no ``-x`` case) and is not claimed to work.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_target_wrapper as wrapper  # noqa: E402

DISPATCHER = ROOT / "jvm/rts/src/ghcjvm/rts/Dispatcher.java"
JARMAIN = ROOT / "jvm/rts/src/ghcjvm/rts/JarMain.java"
SCHEDULER = ROOT / "jvm/rts/src/ghcjvm/rts/Scheduler.java"
MAIN = ROOT / "jvm/rts/src/ghcjvm/rts/Main.java"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/AllocLimitGraceSchedulerCheck.java"
BLOCK = 4096


def translate(*args):
    return wrapper.translate_rts_args(list(args))


class XqGraceTest(unittest.TestCase):
    def test_regression_xq300k_maps_not_refused(self):
        opts, prog = translate("arg1", "+RTS", "-xq300k", "-RTS", "arg2")
        self.assertEqual(opts, ["-Dghcjvm.rts.allocLimitGrace=307200"])
        self.assertEqual(prog, ["arg1", "arg2"])

    def test_regression_subblock_rounds_to_blocks(self):
        # Pinned: grace blocks * BLOCK_SIZE, so 4097/8191/5k/512w all
        # trip-reset to exactly one 4096 block, never the raw count.
        for flag in ("-xq4096", "-xq4097", "-xq8191", "-xq5k", "-xq512w"):
            with self.subTest(flag=flag):
                opts, _ = translate("+RTS", flag, "-RTS")
                self.assertEqual(
                    opts, [f"-Dghcjvm.rts.allocLimitGrace={BLOCK}"])

    def test_positive_units_and_bracket_shapes(self):
        cases = {
            "-xq300k": 300 * 1024, "-xq8192": 8192,
            "-xq1M": 1024 ** 2, "-xq1025w": 1025 * 8 // BLOCK * BLOCK,
            "-xq1g": 1024 ** 3, "-xq1t": 1024 ** 4,
        }
        for flag, nbytes in cases.items():
            with self.subTest(flag=flag):
                opts, prog = translate("+RTS", flag, "-RTS")
                self.assertEqual(
                    opts, [f"-Dghcjvm.rts.allocLimitGrace={nbytes}"])
                self.assertEqual(prog, [])
        # EOF ends the bracket; flags after it never leak to the guest.
        opts, prog = translate("+RTS", "-xq300k")
        self.assertEqual(opts, ["-Dghcjvm.rts.allocLimitGrace=307200"])
        self.assertEqual(prog, [])
        # Unset lane unchanged: no grace property without -xq.
        self.assertEqual(translate("+RTS", "-p", "-RTS")[0],
                         ["-Dghcjvm.rts.prof=true"])

    def test_negative_malformed_and_subblock_refused(self):
        bad = ["-xq", "-xq0", "-xq512", "-xq1k", "-xq2w", "-xq511w",
               "-xq-1", "-xqfoo", "-xq300x", "-xq1.5k", "-xq10.5k",
               "-xq300kk", "-x", "-x300k", "-xq9223372036854775808",
               "-xq99999999999999999999"]
        for flag in bad:
            with self.subTest(flag=flag):
                with self.assertRaises(wrapper.Refused):
                    translate("+RTS", flag, "-RTS")

    def test_negative_duplicate_refused(self):
        with self.assertRaisesRegex(wrapper.Refused, "duplicate -xq"):
            translate("+RTS", "-xq100k", "-xq300k", "-RTS")
        with self.assertRaisesRegex(wrapper.Refused, "duplicate -xq"):
            translate("+RTS", "-xq300k", "-RTS", "+RTS", "-xq300k", "-RTS")

    def test_negative_huge_token_refused_not_valueerror(self):
        # 5500 digits: int() bare-ValueErrors; lane must Refuse.
        with self.assertRaises(wrapper.Refused):
            translate("+RTS", "-xq" + "9" * 5500, "-RTS")
        with self.assertRaises(wrapper.Refused):
            translate("+RTS", "-xq" + "9" * 5500 + "k", "-RTS")
        # Leading zeros carry no magnitude: still the valid value.
        opts, _ = translate("+RTS", "-xq" + "0" * 5000 + "4096", "-RTS")
        self.assertEqual(opts, ["-Dghcjvm.rts.allocLimitGrace=4096"])

    def test_jarmain_preflight_validates_before_dispatch(self):
        src = JARMAIN.read_text(encoding="utf-8")
        self.assertIn('"ghcjvm.rts.allocLimitGrace"', src)
        self.assertIn("static long resolveAllocLimitGrace()", src)
        self.assertIn("100L * 1024L", src)  # pinned native default
        self.assertIn("4096L", src)  # pinned BLOCK_SIZE
        call = src.index("allocLimitGrace = resolveAllocLimitGrace();")
        self.assertLess(call, src.index("RtsFlags.parse(args)"))
        self.assertIn("return Abi.EXIT_LOAD;", src[call:call + 400])
        # Resolved beside stackLimit and plumbed into runPackaged.
        self.assertIn("progArgs.toArray(new String[0]), stackLimit, allocLimitGrace)", src)
        self.assertIn("is blank", src)  # blank set values refuse

    def test_scheduler_owns_immutable_grace(self):
        sched = SCHEDULER.read_text(encoding="utf-8")
        self.assertIn("static final long EMBEDDED_ALLOC_LIMIT_GRACE = 300L * 1024L;", sched)
        self.assertIn("final long allocLimitGrace;", sched)
        self.assertIn("this(ncaps, EMBEDDED_ALLOC_LIMIT_GRACE);", sched)
        self.assertIn("Scheduler(int ncaps, long allocLimitGrace)", sched)
        main = MAIN.read_text(encoding="utf-8")
        self.assertIn("new Scheduler(1, allocLimitGrace)", main)
        self.assertIn("Scheduler.EMBEDDED_ALLOC_LIMIT_GRACE", main)
        disp = DISPATCHER.read_text(encoding="utf-8")
        self.assertIn("owner.allocLimitGrace", disp)
        self.assertIn("Scheduler.EMBEDDED_ALLOC_LIMIT_GRACE", disp)
        # No property re-read on the trip lane, no global.
        self.assertNotIn("JarMain.resolveAllocLimitGrace()", disp)
        self.assertNotIn('"ghcjvm.rts.allocLimitGrace"', disp)
        self.assertNotIn("300L * 1024L", disp)

    def test_java_regression_present(self):
        src = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("new Scheduler(1)", src)  # embedded legacy lane
        self.assertIn("new Scheduler(1, 100L * 1024L)", src)  # configured
        self.assertIn("300L * 1024L", src)
        self.assertIn("5500", src)  # huge-digit resolver refusal
        self.assertIn('"garbage"', src)  # post-construction mutation


if __name__ == "__main__":
    unittest.main()
