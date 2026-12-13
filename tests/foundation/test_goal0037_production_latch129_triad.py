#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 (latch129): parked-caller adjustor fixtures, source triad.

Regression: AdjFreeQueued122Check frees the FunPtr after acceptance
(caller BLOCKED, callback child READY on the same Scheduler) but
before any Scheduler step, and still expects one run with the exact
W1 result and the job root released exactly once. The window is
predispatch and independent of safe-io worker exhaustion: no worker
count, no blocker fibers, no sleeps.

Positive (+): both Java checks drive the real Scheduler
(``stepCapability``), assert the caller parks (BLOCK/BLOCKED), the
callback does not run inline, runs off the ``safeio-*`` native lane,
and settles its normal W1 (115: 84/-42/wide/7 with errno preserved;
122: 84 predispatch, 42 free-while-running).

Negative (-): every pre-existing refusal label and fault needle is
retained verbatim (WW/unsupported/bad-args/freed-unknown/null/
no-scheduler in 115; freed-before-submit, stale re-call and
double-free "unknown FunPtr" in 122), no Java check references
SafeIoOps lane/worker internals, and neither uses Thread.sleep.

Behavioural execution stays in the adjword115/live122 wrappers;
this triad pins the fixture adaptation itself.
"""
from __future__ import annotations
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
T = ROOT / "jvm/rts/test/ghcjvm/rts"
W115 = ROOT / "tests/foundation/test_goal0037_production_adjword115_triad.py"
W122 = ROOT / "tests/foundation/test_goal0037_production_live122_triad.py"
SRC115 = (T / "AdjWord115Check.java").read_text()
SRC122 = (T / "AdjFreeQueued122Check.java").read_text()
BOTH = (SRC115, SRC122)


class Latch129TriadTest(unittest.TestCase):
    def test_regression_free_before_dispatch_completes(self) -> None:
        accept = SRC122.index("call(f, targetStub, 42L) == Abi.BLOCK")
        free = SRC122.index("MallocOps.freeHaskellFunPtr(targetStub);", accept)
        applied = SRC122.index("applied(f, 84L);", free)
        self.assertLess(accept, free)
        self.assertLess(free, applied)
        self.assertIn("target ran before dispatch instead of sitting READY", SRC122)
        self.assertIn("target runs.get() == 0", SRC122.replace("target.runs", "target runs"))
        self.assertIn('live() == baseline, "job root leak/double-release', SRC122)
        self.assertIn("regression.free-while-queued-completes", SRC122)
        self.assertNotIn("workersForTest", SRC122)
        self.assertNotIn("blocker", SRC122.lower())

    def test_positive_parked_caller_ready_child_settles_w1(self) -> None:
        for src in BOTH:
            self.assertIn("s.stepCapability(0)", src)
            self.assertIn("FiberState.BLOCKED", src)
            self.assertNotIn("SafeIoOps.LANE", src)
            self.assertNotIn("SafeIoOps.detach", src)
            self.assertNotIn("workersForTest", src)
            self.assertNotIn("Thread.sleep", src)
            for line in src.splitlines():
                if 'startsWith("safeio-")' in line:
                    self.assertIn('!callThread.startsWith("safeio-")', line)
        self.assertIn("callback ran inline instead of READY on Scheduler", SRC115)
        for needle in ("84L", "-42L", "6_000_000_000L", "deviceErrno == 777",
                       "leaked callback root", "leaked rejected request root"):
            self.assertIn(needle, SRC115)
        self.assertIn("adjword115 passed=10 failed=0", W115.read_text())

    def test_negative_refusals_retained_verbatim(self) -> None:
        for label in ("negative.ww-descriptor-refused",
                      "negative.unsupported-reps-refused",
                      "negative.bad-arguments-refused",
                      "negative.freed-and-unknown-refused",
                      "negative.null-and-malformed-refused",
                      "negative.no-scheduler-fault",
                      "regression.positive-ll-scheduler-apply",
                      "positive.negative-result-preserves-errno",
                      "positive.two-arg-wide-int", "positive.zero-arg"):
            self.assertIn(label, SRC115)
        for needle in ("not a live registered adjustor", "incompatible",
                       "unsupported", "not a Long", "null FunPtr",
                       "null signature", "malformed signature", "scheduler"):
            self.assertIn(needle, SRC115)
        for label in ("positive.free-while-running-completes",
                      "negative.freed-before-submit-refused"):
            self.assertIn(label, SRC122)
        for needle in ("unknown FunPtr", "double free must refuse loudly",
                       "freed-before-submit callback ran",
                       "stale call re-ran callback",
                       "stale re-ran callback"):
            self.assertIn(needle, SRC122)
        self.assertIn("adjfree122 passed=3 failed=0", W122.read_text())


if __name__ == "__main__":
    unittest.main()
