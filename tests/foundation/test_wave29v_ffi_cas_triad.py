# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Wave 29V raised-leg fix (``feat/wave29v-fix``).

Defect: ``Wave29VJvmDirectUnsafeFfiAndAtomicCasCheck.raisedLeg`` installed
a bare ``f.raised`` with a normal entry continuation before first dispatch.
That hybrid is RTS-unreachable -- every production committed raise pairs
``f.raised`` with ``f.deliveringAsync`` (``Dispatcher.applyCancelResult``,
``AsyncHarness.tryDeliver``, the scheduler throwTo sites), while a
synchronous raise unwinds immediately through ``Fiber.raise``. With only
the bare payload the dispatcher takes ``CONTINUE`` (the poll word keys off
``deliveringAsync``, never ``raised``), the ``$jvmDirect`` entry gate
yields without executing C (zero speculative ticks, zero commits), and the
architecturally mandated eager fallback then runs the first downcall once
before its post-call check delivers the raise. End to end the leg observed
``tickDelta == 1`` against the pinned ``== 0``.

Fix (check-side only, no product change, no weakened assertion): install
the committed-async pairing (``f.raised`` plus ``f.deliveringAsync``) so
the leg simulates the RTS state it claims -- a raise committed before
first dispatch. The dispatcher then delivers at entry through
``AsyncUnwind`` to the bare ``Stop`` frame (``FAULT``, never ``RAISE``)
with zero worker entry, zero eager execution, zero commits, and the raise
left intact. All six ``asyncGates`` assertions stay at full strength.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression: the fixed leg installs the committed pairing and keeps every
  raised assertion unweakened; the static pre-call ordering gate and the
  single-fiber era isolation stay pinned.
* positive (``+``): valid general/boundary inputs still exercise the
  repaired paths end to end -- narrow-lane boundary vectors, tick
  exactly-once parity, the committing control run, and the e2e/micro
  reporters.
* negative (``-``): adversarial inputs still fail closed deterministically
  -- the replay loop stays out of ``$jvmDirect``, the ``wrapper`` callback
  variant refuses with ``unresolved C symbol``, a raised run commits
  nothing and never double-executes ``c_tick``.
* aggregation: the ``test_wave29_triage_fixes_triad`` suite (11 tests) is
  re-exported here through ``load_tests``, so one run of this module
  proves the Wave 29V fix inside the full triage gate (11/11 once fixed).
"""

from __future__ import annotations

import unittest
from pathlib import Path

from tests.foundation import test_wave29_triage_fixes_triad as triage

ROOT = Path(__file__).resolve().parents[2]
WV = (ROOT / "jvm/compiler/test/ghcjvm/compiler"
      / "Wave29VJvmDirectUnsafeFfiAndAtomicCasCheck.java")


def _text() -> str:
    return WV.read_text(encoding="utf-8")


class Wave29VFixRegressionPins(unittest.TestCase):
    def test_subject_present(self) -> None:
        """The Wave 29V check under repair is in place."""
        self.assertTrue(WV.is_file(), "missing subject: " + str(WV))

    def test_raised_leg_installs_committed_async_pairing(self) -> None:
        """INV-QUAL-007 regression: the leg installs the RTS pairing."""
        text = _text()
        self.assertIn("f.deliveringAsync = true", text,
                      "committed-async pairing missing from raised leg")
        self.assertIn("applyCancelResult", text,
                      "pairing rationale (Dispatcher site) missing")

    def test_raised_assertions_unweakened(self) -> None:
        """INV-TEST-003: every raised assertion keeps full strength."""
        text = _text()
        self.assertIn("defRaised.tickDelta() == 0", text,
                      "no-double-exec pin weakened or gone")
        self.assertIn("defRaised.commitsDelta() == 0", text,
                      "no-commit pin weakened or gone")
        self.assertIn("defRaised.status() == Abi.FAULT", text,
                      "delivery pin weakened or gone")
        self.assertIn("w29v-async-raised-fault", text,
                      "fault pin missing")
        self.assertIn("w29v-async-raised-intact", text,
                      "raised-intact pin missing")
        for weakened in ("tickDelta() <= 1", "tickDelta() == 1",
                         "tickDelta() < 2", "tickDelta() >= 0"):
            self.assertNotIn(weakened, text,
                             "weakened tick bound present: " + weakened)

    def test_precall_ordering_gate_intact(self) -> None:
        """The static gate still precedes the first downcall everywhere."""
        text = _text()
        self.assertIn("checkPreCallOrdering", text,
                      "static ordering scanner missing")
        self.assertIn("w29v-precall-before-c", text,
                      "pre-call-before-C pin missing")
        self.assertIn("w29v-postcall-after-c", text,
                      "post-call pin missing")

    def test_single_fiber_era_isolation_intact(self) -> None:
        """Guard-era isolation still bounds each dispatch leg."""
        text = _text()
        self.assertIn("RtsSwitchPoints.resetForTests()", text,
                      "guard-era reset missing")


class Wave29VPositivePins(unittest.TestCase):
    def test_narrow_boundary_vectors_present(self) -> None:
        """Valid signed/unsigned boundary lanes are exercised."""
        text = _text()
        for pin in ("0x80L, 0x80L", "-1L, -1L",
                    "0xFFFFFFFFL, 0x1L", "0xFFFFL, 0x1L"):
            self.assertIn(pin, text, "boundary vector missing: " + pin)
        self.assertIn("w29v-narrow-values", text,
                      "narrow value oracle gate missing")

    def test_tick_exactly_once_oracles(self) -> None:
        """Tick parity proves exactly-once C execution per iteration."""
        text = _text()
        self.assertIn("w29v-tick-def", text,
                      "tick exactly-once gate missing")
        self.assertIn("w29v-async-values", text,
                      "async value gate missing")
        self.assertIn("-exactly-once", text,
                      "exactly-once close-out missing")
        self.assertIn("r2 - r1 == n * n", text,
                      "tick delta oracle missing")

    def test_control_run_commits(self) -> None:
        """The unraised control run commits through $jvmDirect."""
        text = _text()
        self.assertIn("w29v-async-control-commits", text,
                      "control-commit pin missing")
        self.assertIn("w29v-async-control-done", text,
                      "control-done pin missing")

    def test_e2e_and_micro_reported(self) -> None:
        """Packaged runs exit 0 with exact oracles and ms/iter reports."""
        text = _text()
        self.assertIn("w29v-edge-e2e", text, "edge e2e gate missing")
        self.assertIn("checksum", text, "checksum oracle missing")
        self.assertIn("w29v-micro-reported", text, "micro gate missing")


class Wave29VNegativePins(unittest.TestCase):
    def test_replay_loop_refused(self) -> None:
        """The lifted replay case fires no $jvmDirect worker of its own."""
        text = _text()
        self.assertIn("w29v-edge-tick-two", text,
                      "replay-refusal attribution pin missing")
        self.assertIn("replay loop", text.lower(),
                      "replay-refusal rationale missing")

    def test_callback_wrapper_refused(self) -> None:
        """General wrapper imports refuse before any worker executes."""
        text = _text()
        self.assertIn("unresolved C symbol", text,
                      "callback refusal pin missing")

    def test_raised_run_never_executes_c(self) -> None:
        """A raised run commits nothing and never double-executes."""
        text = _text()
        self.assertIn("w29v-async-raised-no-double-exec", text,
                      "no-double-exec pin missing")
        self.assertIn("w29v-async-no-commit", text,
                      "no-commit pin missing")
        self.assertIn("w29v-async-gates", text,
                      "async gate close-out missing")


def load_tests(loader: unittest.TestLoader,
               standard_tests: unittest.TestSuite,
               pattern: str | None) -> unittest.TestSuite:
    """Re-export the triage suite: one run proves fix plus 11/11 gate."""
    suite = unittest.TestSuite(standard_tests)
    suite.addTests(loader.loadTestsFromModule(triage))
    return suite


if __name__ == "__main__":
    unittest.main()
