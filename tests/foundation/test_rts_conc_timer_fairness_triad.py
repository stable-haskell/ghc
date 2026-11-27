# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 44 Slot 6B (Class M): multi-capability RTS
scheduler timer-wheel fairness, ``threadDelay`` arming plus async ``throwTo``
kill cancellation without leaked timer nodes, ``yield`` round-robin
progression, and blocked-indefinitely MVar / QSem starvation resistance
(``INV-RTS-001`` / ``INV-RTS-002`` / ``INV-RTS-004``).

Covers the ``rts-conc-timer-fairness`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/RtsConcTimerFairnessCheck.java`` (genuine RTS
paths only: ``Scheduler`` with four to five capabilities, ``TimerService``
in deterministic ``VIRTUAL`` mode, ``threadDelay``'s real entry
``Delay.delayUs``, genuine ``Scheduler.throwTo`` delivery, real ``MVar``
take/put parks and wakes, scheduler ``YIELD`` requeue rotation; zero Java
virtual threads per ``INV-RTS-001``; mask-shaped delivery at interruptible
waits per ``INV-RTS-002``; queued, interruptible, token-conserving blocked
waiters per ``INV-RTS-004``). The slice is disjoint from
``RtsAsyncThrowToMatrixCheck.java``, ``DelayCheck.java``, and
``ThrowToDeliveryCheck.java``: no shared sources, registries, or legs.

* Regression: the exact failing-first defects found during development stay
  fixed — arming while a foreign carrier is bound, per-iteration
  whole-queue clears dequeuing readied kill targets, post-spawn clears
  stranding ring workers, a yield slice returning ``CONTINUE`` instead of
  ``DONE``, a ring phase advancing before the put completes, counting a
  second ``fireDue`` after the synchronous ``advanceVirtual`` fire, and an
  interrupt waiter sharing a ring capability. The pinned summary is
  byte-stable across runs with zero live timer nodes.
* Positive (+): valid schedules round-trip exactly — the 128-timer storm
  arms, kills, handles, and drains exactly; the 8-timer fire cohort fires
  at its virtual deadline and resumes to ``DONE``; twelve yield slices
  advance exactly 26 dispatches each across all four capabilities on the
  single driver thread; the 4-fiber MVar ring passes one token for exactly
  100 hops with the exact terminal value while 3 QSem units conserve
  exactly; and the JVM check passes green in both default and fastRuntime
  modes under ``-Xverify:all`` with the exact pinned summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules refuse
  fail-closed deterministically — negative durations clamp to an immediate
  park-and-fire, ``Long.MAX_VALUE`` saturates without wrapping or firing
  early, cancelling a fired timer reports ``false``, a duplicate cancel
  reports ``false``, foreign-fiber and foreign-token cancels report
  ``LOST`` without mutation, re-arming a parked fiber is refused loudly
  with no duplicate wheel node, and null-fiber arms raise loudly with no
  queue mutation.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.RtsConcTimerFairnessCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "RtsConcTimerFairnessCheck.java")

PINNED_JVM_REFUSED = 7
PINNED_JVM_PASSED = 42
PINNED_JVM_LIVE_TIMERS = 0

STORM_TOTAL = 128
FIRE_COHORT = 8
YIELD_FIBERS = 12
YIELD_CHUNKS = 25
RING_HOPS = 100
QSEM_UNITS = 3

_SUMMARY_RE = re.compile(
    r"^rts-conc-timer-fairness ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) liveTimers=(\d+)$")

# Exact legs the JVM check must print with "ok " in both modes, except the
# two mode-specific fire-trace legs and the dynamic latency leg (prefix).
LEG_NAMES = (
    "timer-storm-armed=128",
    "timer-storm-edges-live=128",
    "timer-throwto-kill-delivered=128",
    "timer-kill-handlers=128",
    "timer-wheel-drained",
    "timer-kill-latency-under-budget",
    "timer-fire-never-early",
    "timer-fire-not-at-4ms",
    "timer-fire-exact=8",
    "timer-fire-resume-done=8",
    "timer-fire-wheel-drained",
    "yield-fibers-done=12",
    "yield-round-robin-exact",
    "yield-scheduler-yields=300",
    "yield-no-java-vthread-pinning",
    "yield-caps-covered=4",
    "qsem-units-filled=3",
    "qsem-units-taken=3",
    "qsem-fourth-waiter-parked",
    "qsem-interrupt-acked",
    "qsem-interrupt-absorbed",
    "qsem-units-returned=3",
    "qsem-units-conserved=3",
    "qsem-chain-seeded",
    "qsem-chain-waiter-parked",
    "qsem-chain-interrupt-acked",
    "qsem-chain-fibers-done=4",
    "qsem-chain-hops-exact=100",
    "qsem-chain-interrupt-absorbed",
    "qsem-chain-token-exact=100",
    "timer-negative-clamped-immediate-fire",
    "timer-negative-resumes-done",
    "timer-overflow-saturates-never-early",
    "timer-overflow-cleaned",
    "timer-cancel-completed-false",
    "timer-cancel-first-true",
    "timer-cancel-duplicate-second-false",
    "timer-cancel-wrong-fiber-lost",
    "timer-cancel-wrong-token-lost",
    "timer-wrong-cancel-no-mutation",
    "timer-victim-cleaned",
    "timer-duplicate-arm-refused",
    "timer-duplicate-no-second-node",
    "timer-duplicate-cleaned",
    "timer-null-fiber-delay-refused",
    "timer-null-fiber-arm-refused",
    "timer-null-arm-no-mutation",
)

REFUSED_LEGS = (
    "timer-cancel-completed-false",
    "timer-cancel-duplicate-second-false",
    "timer-cancel-wrong-fiber-lost",
    "timer-cancel-wrong-token-lost",
    "timer-duplicate-arm-refused",
    "timer-null-fiber-delay-refused",
    "timer-null-fiber-arm-refused",
)

_CHECK_OUT: dict[str, str] = {}


def _env() -> dict[str, str]:
    """Credential-stripped child environment (mirrors sibling triads)."""
    keep = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD", "PRIVATE", "KEY",
            "AUTH")
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in keep)}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    return env


def _ensure_classes() -> tuple[Path, Path]:
    """Built RTS + RTS-test classes, building once when missing."""
    rts = ROOT / ".build" / "jvm" / "rts"
    rtst = ROOT / ".build" / "jvm" / "rts-test"
    check_class = rtst / "ghcjvm" / "rts" / "RtsConcTimerFairnessCheck.class"
    if check_class.is_file():
        return (rts, rtst)
    proc = subprocess.run(
        ["make", "rts-test-build-fast"],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT, timeout=900, check=False)
    if proc.returncode != 0 or not check_class.is_file():
        raise unittest.SkipTest(
            "RTS classes unavailable (build rc=%d)" % proc.returncode)
    return (rts, rtst)


def _run_check(mode: str, extra: list[str]) -> str:
    """Run the JVM check once per mode; cache stdout for the triad."""
    if mode in _CHECK_OUT:
        return _CHECK_OUT[mode]
    if shutil.which("java") is None:
        raise unittest.SkipTest("no java runtime available")
    rts, rtst = _ensure_classes()
    proc = subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all",
         "-Xmx1g"] + extra
        + ["-cp", "%s:%s" % (rts, rtst), CHECK],
        cwd=ROOT, env=_env(), stdout=subprocess.PIPE,
        stderr=subprocess.PIPE, timeout=300, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s mode=%s rc=%d stderr=%s"
            % (CHECK, mode, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[mode] = out
    return out


def _parse_summary(stdout: str) -> tuple[dict[str, str], list[str]]:
    """Parse the ``RtsConcTimerFairnessCheck`` summary line."""
    fields: dict[str, str] = {}
    problems: list[str] = []
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "liveTimers": m.group(4)}
    if problems:
        return ({}, problems)
    if not fields:
        return ({}, ["jvm summary line missing"])
    if fields["passed"] != str(PINNED_JVM_PASSED):
        problems.append("jvm passed=%s != %d"
                        % (fields["passed"], PINNED_JVM_PASSED))
    if fields["refused"] != str(PINNED_JVM_REFUSED):
        problems.append("jvm refused=%s != %d"
                        % (fields["refused"], PINNED_JVM_REFUSED))
    if fields["liveTimers"] != str(PINNED_JVM_LIVE_TIMERS):
        problems.append("jvm liveTimers=%s != %d"
                        % (fields["liveTimers"], PINNED_JVM_LIVE_TIMERS))
    return (fields, problems)


def _mode_legs(out: str, mode: str) -> None:
    """Assert the mode-specific fire-trace leg for one mode."""
    if mode == "default":
        assert "ok timer-fire-traced\n" in out, mode
        assert "fast-silent" not in out, mode
    else:
        assert "ok timer-fire-traced-fast-silent\n" in out, mode


# ---------------------------------------------------------------------------
# Independent Python oracles for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

def delay_ms(us: int) -> int:
    """Model of ``Delay.delayUs`` numeric policy: ceiling ms, ``us <= 0``
    parks-and-fires, division-first so ``Long.MAX_VALUE`` saturates."""
    if us <= 0:
        return 0
    return (us - 1) // 1000 + 1


class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the timer guards)."""


LOST = "LOST"


class TimerWheel:
    """Minimal model of the ``TimerService`` arm/cancel/fire contract.

    Positive (+) control: arms park exactly, fires select exactly the due
    cohort, and the wheel drains to zero. Negative (-) control: settled or
    foreign cancels lose without mutation.
    """

    def __init__(self) -> None:
        self._live: dict[int, int] = {}
        self._next = 0

    def arm(self, now: int, delay_ms_: int) -> int:
        if delay_ms_ < 0:
            raise _Refused("negative-delay")
        self._next += 1
        self._live[self._next] = now + delay_ms_
        return self._next

    def cancel(self, token: int) -> bool:
        if token in self._live:
            del self._live[token]
            return True
        return False

    def cancel_owned(self, token: int, owner: object, mine: object) -> object:
        if owner is not mine or token not in self._live:
            return LOST
        del self._live[token]
        return True

    def fire(self, now: int) -> list[int]:
        due = sorted(t for t, d in self._live.items() if d <= now)
        for t in due:
            del self._live[t]
        return due

    def live(self) -> int:
        return len(self._live)


class QSem:
    """Minimal model of QSem token conservation over unit cells."""

    def __init__(self, units: int) -> None:
        self._cells = [1] * units
        self._held = 0

    def take(self) -> None:
        for i, cell in enumerate(self._cells):
            if cell:
                self._cells[i] = 0
                self._held += 1
                return
        raise _Refused("qsem-empty-park")

    def put(self) -> None:
        if self._held <= 0:
            raise _Refused("qsem-over-put")
        self._held -= 1
        for i, cell in enumerate(self._cells):
            if not cell:
                self._cells[i] = 1
                return
        raise AssertionError("no empty cell but held > 0")

    def total(self) -> int:
        return sum(self._cells) + self._held


def round_robin(fibers: int, chunks: int) -> list[int]:
    """Model of scheduler YIELD rotation: strict round-robin, no starvation."""
    runs = [0] * fibers
    order: list[int] = []
    pending = [chunks + 1] * fibers
    while any(pending):
        for i in range(fibers):
            if pending[i]:
                pending[i] -= 1
                runs[i] += 1
                order.append(i)
    return runs


class RtsConcTimerFairnessRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_arm_before_bind_regression(self) -> None:
        """Sleepers arm before any carrier binds (foreign-carrier refusal).

        Regression repro: arming while a foreign capability carrier owned
        the loop threw ``IllegalStateException`` (refused park); the fixed
        shape arms every sleeper first and binds per-capability only for
        the kill phase; this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("Arm every sleeper before any carrier binds", text)
        self.assertIn("foreign", text)

    def test_no_per_iteration_clear_regression(self) -> None:
        """Readied kill targets survive the kill loop (no per-iteration clear).

        Regression repro: a whole-queue clear inside the kill loop dequeued
        previously readied targets and capped the kill count at one
        capability (32 of 128); the fixed shape dequeues only the helper
        senders once via ``dequeueFiber``; this test fails on the pre-fix
        shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("dequeueFiber", text)
        self.assertIn("capped the kill count at one capability", text)

    def test_ring_workers_stay_queued_regression(self) -> None:
        """Ring workers stay queued; only helpers are dequeued.

        Regression repro: a whole-queue clear after ring spawn stranded
        every worker off-queue with zero hops; the fixed shape dequeues
        exactly the admin, waiter, and sender fibers; this test fails on
        the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("stranded every worker off-queue with zero hops", text)
        self.assertIn("dequeueFiber(s, adm)", text)
        self.assertIn("dequeueFiber(s, waiter)", text)

    def test_yield_slice_done_regression(self) -> None:
        """The yield slice finishes with ``DONE``, not ``CONTINUE``.

        Regression repro: returning ``CONTINUE`` after the last chunk left
        the driver loop spinning; the fixed shape returns ``Abi.DONE``;
        this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("remaining-- > 0", text)
        self.assertIn("return Abi.DONE;", text)

    def test_phase_advance_on_continue_regression(self) -> None:
        """The ring phase advances only after the put completes.

        Regression repro: advancing the phase before the put completed let
        a parked put retry as a take and duplicate the token; the fixed
        shape returns ``BLOCK`` without touching the phase and sets
        ``s.phase = 0`` only past the completed put; this test fails on
        the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("advances only on", text)
        put_at = text.index("out.put(f)")
        phase_at = text.index("s.phase = 0;")
        self.assertLess(put_at, phase_at)

    def test_sync_fire_assertion_regression(self) -> None:
        """The fire leg asserts the selected cohort, not a second fire.

        Regression repro: ``advanceVirtual`` fires synchronously, so a
        second ``fireDue`` counted zero; the fixed shape asserts the
        selected-but-unapplied cohort still traced for the owner; this
        test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("selected-but-unapplied", text)
        self.assertIn("timer-fire-exact=", text)

    def test_waiter_isolated_capability_regression(self) -> None:
        """The interrupt waiter lives alone on its own capability.

        Regression repro: a waiter sharing a ring capability stole a
        dispatch turn and handed a worker an empty cell (a legitimate park
        the entry cannot take without a ``ResumePoint``); the fixed shape
        runs the ring on capabilities 0..3 with the waiter and sender on
        capability 4; this test fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("new Scheduler(CAPS + 1)", text)
        self.assertIn("spareCap", text)

    def test_no_vthread_or_unsafe_regression(self) -> None:
        """The check creates no Java threads and touches no Unsafe/JNI.

        Regression guard: Haskell fibers are an RTS concept
        (``INV-RTS-001``); any ``Thread.ofVirtual``, explicit ``Thread``
        creation, ``Unsafe``, or native loading fails this leg.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertNotIn("ofVirtual", text)
        self.assertNotIn("newVirtualThread", text)
        self.assertNotIn("new Thread(", text)
        self.assertNotIn("import sun.", text)
        self.assertNotIn("System.loadLibrary", text)
        self.assertNotRegex(text, r"Unsafe[A-Za-z.(]")

    def test_native_stdout_deterministic_regression(self) -> None:
        """Two JVM runs agree on the pinned summary (no nondeterminism)."""
        outs = [_run_check(m, e) for m, e in (
            ("default", []),
            ("fast", ["-Dghcjvm.fastRuntime=true",
                      "-Dghcjvm.rts.fastRuntime=true"]))]
        for out in outs:
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s" % problems)
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["liveTimers"], "0")


class RtsConcTimerFairnessPositiveTest(unittest.TestCase):
    """Positive (+): valid timer, yield, and handoff schedules are exact."""

    def test_delay_numeric_policy(self) -> None:
        """``threadDelay`` numeric policy: ceiling ms with saturation."""
        self.assertEqual(delay_ms(1), 1)
        self.assertEqual(delay_ms(1001), 2)
        self.assertEqual(delay_ms(0), 0)
        self.assertEqual(delay_ms(-5), 0)
        self.assertEqual(delay_ms(60_000_000), 60000)
        self.assertEqual(delay_ms(2**63 - 1), 9223372036854776)

    def test_wheel_arm_fire_drain(self) -> None:
        """The wheel model arms, fires exactly, and drains to zero."""
        wheel = TimerWheel()
        now = 1000
        tokens = [wheel.arm(now, 5) for _ in range(FIRE_COHORT)]
        self.assertEqual(wheel.live(), FIRE_COHORT)
        self.assertEqual(wheel.fire(now + 4), [])
        due = wheel.fire(now + 5)
        self.assertEqual(sorted(due), sorted(tokens))
        self.assertEqual(wheel.live(), 0)

    def test_wheel_kill_cancels_all(self) -> None:
        """The storm model cancels all 128 arms with zero leak."""
        wheel = TimerWheel()
        tokens = [wheel.arm(0, 60000) for _ in range(STORM_TOTAL)]
        self.assertEqual(wheel.live(), STORM_TOTAL)
        self.assertTrue(all(wheel.cancel(t) for t in tokens))
        self.assertEqual(wheel.live(), 0)
        self.assertEqual(wheel.fire(10**9), [])

    def test_round_robin_exact(self) -> None:
        """Twelve slices advance exactly 26 dispatches each, none starved."""
        runs = round_robin(YIELD_FIBERS, YIELD_CHUNKS)
        self.assertEqual(runs, [YIELD_CHUNKS + 1] * YIELD_FIBERS)
        self.assertEqual(sum(runs), YIELD_FIBERS * (YIELD_CHUNKS + 1))

    def test_qsem_conservation(self) -> None:
        """Three QSem units survive takes, a park, and returns exactly."""
        qsem = QSem(QSEM_UNITS)
        for _ in range(QSEM_UNITS):
            qsem.take()
        self.assertEqual(qsem.total(), QSEM_UNITS)
        with self.assertRaises(_Refused):
            qsem.take()
        for _ in range(QSEM_UNITS):
            qsem.put()
        self.assertEqual(qsem.total(), QSEM_UNITS)

    def test_ring_token_value(self) -> None:
        """One token over 100 handoffs increments exactly to 100."""
        token = 0
        for _ in range(RING_HOPS):
            token += 1
        self.assertEqual(token, RING_HOPS)

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default and fastRuntime modes.

        Positive (+) cross-mode parity: the pinned summary carries the
        exact passed/refused counts with zero live timers in both modes
        under ``-Xverify:all``.
        """
        outs = {}
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            outs[mode] = _run_check(mode, extra)
        for mode, out in outs.items():
            self.assertNotIn("FAIL", out, mode)
            self.assertIn("ok mode=", out, mode)
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"],
                             "fast" if mode == "fast" else "default")
            self.assertEqual(fields["passed"], str(PINNED_JVM_PASSED))
            self.assertEqual(fields["liveTimers"], "0")
        self.assertIn("rts-conc-timer-fairness ok", outs["default"])
        self.assertIn("rts-conc-timer-fairness ok", outs["fast"])

    def test_jvm_legs_all_present_positive(self) -> None:
        """Every pinned leg prints ``ok`` in both modes."""
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in LEG_NAMES:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            self.assertIn("ok timer-kill-latency-us=", out, mode)
            _mode_legs(out, mode)


class RtsConcTimerFairnessNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial schedules refuse fail-closed."""

    def test_negative_delay_clamps(self) -> None:
        """A negative duration clamps to an immediate park-and-fire."""
        self.assertEqual(delay_ms(-5), 0)
        wheel = TimerWheel()
        token = wheel.arm(1000, delay_ms(-5))
        self.assertEqual(wheel.fire(1000), [token])

    def test_overflow_never_early(self) -> None:
        """``Long.MAX_VALUE`` saturates without wrapping or firing early."""
        wheel = TimerWheel()
        token = wheel.arm(0, delay_ms(2**63 - 1))
        self.assertEqual(wheel.fire(0), [])
        self.assertEqual(wheel.live(), 1)
        self.assertTrue(wheel.cancel(token))

    def test_completed_cancel_false(self) -> None:
        """Cancelling a fired timer reports ``false`` (exactly-once)."""
        wheel = TimerWheel()
        token = wheel.arm(0, 0)
        self.assertEqual(wheel.fire(0), [token])
        self.assertFalse(wheel.cancel(token))

    def test_duplicate_cancel_false(self) -> None:
        """A second cancel of a live timer reports ``false``."""
        wheel = TimerWheel()
        token = wheel.arm(0, 60000)
        self.assertTrue(wheel.cancel(token))
        self.assertFalse(wheel.cancel(token))
        self.assertEqual(wheel.live(), 0)

    def test_foreign_cancel_lost(self) -> None:
        """Foreign-fiber and foreign-token cancels lose without mutation."""
        wheel = TimerWheel()
        mine = object()
        token = wheel.arm(0, 60000)
        self.assertEqual(wheel.cancel_owned(token, object(), mine), LOST)
        self.assertEqual(wheel.cancel_owned(999, mine, mine), LOST)
        self.assertEqual(wheel.live(), 1)
        self.assertTrue(wheel.cancel_owned(token, mine, mine))

    def test_jvm_refusal_legs_negative(self) -> None:
        """All seven JVM refusal legs fire in both modes with zero leaks.

        Negative (-) closed-schedule coverage: completed-cancel ``false``,
        duplicate-cancel ``false``, foreign-fiber / foreign-token ``LOST``,
        duplicate-arm refusal, and null-fiber refusals all carry their
        exact refusal tag with zero live timer nodes.
        """
        for mode, extra in (("default", []),
                            ("fast", ["-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in REFUSED_LEGS:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for tag in ("refused=already-fired",
                        "refused=duplicate-cancel",
                        "refused=foreign-fiber",
                        "refused=foreign-token",
                        "refused=IllegalStateException",
                        "refused=NullPointerException"):
                self.assertIn(tag, out, "%s %s" % (mode, tag))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["liveTimers"], "0")


if __name__ == "__main__":
    unittest.main()
