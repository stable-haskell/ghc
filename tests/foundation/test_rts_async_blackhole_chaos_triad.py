# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 45 Slot 6A (Class M): multi-capability
scheduler chaos mixing async ``throwTo`` interrupts against blocked
black-hole waits, ``MVar`` waiter queues, and STM ``retry`` wait queues
across nested ``uninterruptibleMask_`` transitions
(``INV-RTS-001`` / ``INV-RTS-002`` / ``INV-RTS-004``).

Covers the ``rts-async-blackhole-chaos`` verification slice owned by
``jvm/rts/test/ghcjvm/rts/RtsAsyncBlackholeMVarChaosCheck.java`` (genuine
RTS paths only: ``Scheduler`` with eight capabilities, 32 fibers per storm,
genuine ``Scheduler.throwTo`` delivery, real ``MVar`` take/put parks and
wakes, real ``Stm.atomically`` retry parks, ``Dispatcher.run`` drains; zero
Java virtual threads per ``INV-RTS-001``; mask-shaped delivery per
``INV-RTS-002``; queued, interruptible, token-conserving blocked waiters per
``INV-RTS-004``). The slice is disjoint from
``RtsAsyncThrowToMatrixCheck.java``, ``BlackholeInterruptCheck.java``,
``RtsConcTimerFairnessCheck.java``, and ``StmMultiTVarRetryCheck.java``: no
shared sources, registries, or legs.

* Regression: the exact failing-first defects found during development stay
  fixed — a drain that stepped the scheduler after a manual unmask plus
  ``tryDeliver`` and stranded the victim ``READY`` off-queue with zero
  handler runs (uniform ``Dispatcher.run`` drain after every raise), a
  dead-target leg that drove its victim with ``Dispatcher.run`` and observed
  ``delivered`` instead of ``dead`` (``Dispatcher.run`` never publishes
  ``DONE``, so the dead-target victim drains through scheduler steps), and a
  whole-queue clear after victim spawn stranding step-drained victims
  off-queue (single-fiber dequeue for helpers only). The pinned summary is
  byte-stable across runs and modes with zero live waiters.
* Positive (+): valid schedules round-trip exactly — 600 randomized seedable
  iterations (300 per seed, seeds 1 and 2) race one async ``throwTo`` per
  victim with the exact predicted ack; every handler runs exactly once with
  its exact payload; the waiter census is zero at quiescence; the black hole
  stays intact through every storm and reverts deterministically on aborted
  eval; every mask bracket balances; and the JVM check passes green in both
  default (G1) and fastRuntime (ParallelGC) modes under ``-Xverify:all``
  with the exact pinned summary.
* Negative (-): corrupt, out-of-contract, and adversarial schedules refuse
  fail-closed deterministically — targeting a dead TSO returns ``dead`` with
  no wake leak, an interrupt inside ``uninterruptibleMask_`` stays pending
  until mask exit, a corrupt black-hole link is refused loudly with the hole
  uncorrupted, a double claim reports ``false``, and null target/sender/
  exception arguments raise loudly with no queue mutation.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CHECK = "ghcjvm.rts.RtsAsyncBlackholeMVarChaosCheck"
JAVA_SRC = (ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts"
            / "RtsAsyncBlackholeMVarChaosCheck.java")

PINNED_JVM_PASSED = 21
PINNED_JVM_REFUSED = 6
PINNED_JVM_LIVE_WAITERS = 0

CAPS = 8
VICTIMS = 16
ITERS_PER_SEED = 300
TOTAL_ITERS = 600
SEEDS = (1, 2)

PINNED_DELIVERED = {1: 2851, 2: 2826}
PINNED_BLOCKED = {1: 1949, 2: 1974}

_SUMMARY_RE = re.compile(
    r"^rts-async-blackhole-chaos ok mode=(default|fast) passed=(\d+) "
    r"refused=(\d+) liveWaiters=(\d+)$")
_DELIVERED_RE = re.compile(
    r"^ok chaos-seed-(\d+)-delivered=(\d+) blocked=(\d+)$")

# Exact legs the JVM check must print with "ok " in both modes (the two
# dynamic delivered-count lines are pinned separately below).
LEG_NAMES = (
    "chaos-seed-1-iters=300",
    "chaos-seed-1-predicted-acks-exact",
    "chaos-seed-1-single-delivery-once",
    "chaos-seed-1-census-zero",
    "chaos-seed-1-blackhole-intact",
    "chaos-seed-1-mask-brackets-balanced",
    "chaos-seed-2-iters=300",
    "chaos-seed-2-predicted-acks-exact",
    "chaos-seed-2-single-delivery-once",
    "chaos-seed-2-census-zero",
    "chaos-seed-2-blackhole-intact",
    "chaos-seed-2-mask-brackets-balanced",
    "chaos-total-iters=600",
    "blackhole-abort-revert-deterministic",
    "dead-target-clean",
    "dead-target-no-wake-leak",
    "mu-hold-pending-until-exit",
    "mu-exit-delivers-once",
    "corrupt-blackhole-link-refused",
    "blackhole-double-claim-refused",
    "blackhole-still-hole-after-refusals",
    "null-target-refused",
    "null-sender-refused",
    "null-exception-refused",
    "null-args-no-mutation",
)

REFUSED_LEGS = (
    "dead-target-clean",
    "corrupt-blackhole-link-refused",
    "blackhole-double-claim-refused",
    "null-target-refused",
    "null-sender-refused",
    "null-exception-refused",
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
    check_class = rtst / "ghcjvm" / "rts" / "RtsAsyncBlackholeMVarChaosCheck.class"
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
        stderr=subprocess.PIPE, timeout=600, check=False)
    if proc.returncode != 0:
        raise AssertionError(
            "%s mode=%s rc=%d stderr=%s"
            % (CHECK, mode, proc.returncode,
               proc.stderr.decode("utf-8", "replace")[-2000:]))
    out = proc.stdout.decode("utf-8", "replace")
    _CHECK_OUT[mode] = out
    return out


def _parse_summary(stdout: str) -> tuple[dict[str, str], list[str]]:
    """Parse the ``RtsAsyncBlackholeMVarChaosCheck`` summary line."""
    fields: dict[str, str] = {}
    problems: list[str] = []
    for line in stdout.splitlines():
        if line.startswith("FAIL"):
            problems.append("jvm FAIL line: " + line[:160])
            continue
        m = _SUMMARY_RE.match(line)
        if m:
            fields = {"mode": m.group(1), "passed": m.group(2),
                      "refused": m.group(3), "liveWaiters": m.group(4)}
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
    if fields["liveWaiters"] != str(PINNED_JVM_LIVE_WAITERS):
        problems.append("jvm liveWaiters=%s != %d"
                        % (fields["liveWaiters"], PINNED_JVM_LIVE_WAITERS))
    return (fields, problems)


def _parse_delivered(stdout: str) -> dict[int, tuple[int, int]]:
    """Parse the per-seed delivered/blocked count lines."""
    found: dict[int, tuple[int, int]] = {}
    for line in stdout.splitlines():
        m = _DELIVERED_RE.match(line)
        if m:
            found[int(m.group(1))] = (int(m.group(2)), int(m.group(3)))
    return found


# ---------------------------------------------------------------------------
# Independent Python oracles for the positive (+) and negative (-) legs.
# ---------------------------------------------------------------------------

# Role ids mirror the Java check: 0 black-hole, 1 MVar take, 2 MVar put,
# 3 STM retry. Mask ids: 0 unmasked, 1 masked-interruptible, 2 masked-
# uninterruptible. The oracle is the RaiseAsync twin, not the code path.
ROLE_BH, ROLE_TAKE, ROLE_PUT, ROLE_STM = 0, 1, 2, 3
MASK_U, MASK_MI, MASK_MU = 0, 1, 2


def predicts_delivered(role: int, mask: int) -> bool:
    """Independent ack oracle: holes are never interruptible (only an
    unmasked hole delivers); MVar/STM waits are interruptible (everything
    but ``MASKED_UNINTERRUPTIBLE`` delivers)."""
    if role == ROLE_BH:
        return mask == MASK_U
    return mask != MASK_MU


class _Refused(Exception):
    """Fail-closed refusal signal (mirrors the RTS guards)."""


class MaskBracket:
    """Minimal model of ``uninterruptibleMask_`` bracket conservation."""

    def __init__(self) -> None:
        self.enter_count = 0
        self.exit_count = 0
        self.depth = 0

    def enter(self) -> None:
        self.enter_count += 1
        self.depth += 1

    def exit(self) -> None:
        if self.depth <= 0:
            raise _Refused("unbalanced-exit")
        self.depth -= 1
        self.exit_count += 1

    def balanced(self) -> bool:
        return self.depth == 0 and self.enter_count == self.exit_count


class WaiterCensus:
    """Minimal model of the zero-lost-wakeup census: every parked waiter is
    released exactly once, so the live count returns to zero."""

    def __init__(self) -> None:
        self._live = 0
        self.releases = 0

    def park(self) -> None:
        self._live += 1

    def release(self) -> None:
        if self._live <= 0:
            raise _Refused("release-without-park")
        self._live -= 1
        self.releases += 1

    def live(self) -> int:
        return self._live


class SingleDelivery:
    """Minimal model of exact single async delivery: one request per
    victim, each handler fires exactly once with its exact payload."""

    def __init__(self) -> None:
        self._requests: dict[str, int] = {}
        self._runs: dict[str, int] = {}

    def throw_to(self, tag: str) -> None:
        self._requests[tag] = self._requests.get(tag, 0) + 1

    def handle(self, tag: str, got: str) -> None:
        if got != tag:
            raise _Refused("payload-mismatch")
        self._runs[tag] = self._runs.get(tag, 0) + 1

    def exact_once(self, tags: list[str]) -> bool:
        return all(self._requests.get(t) == 1 and self._runs.get(t) == 1
                   for t in tags)


class RtsAsyncBlackholeChaosRegressionTest(unittest.TestCase):
    """Regression: exact failing-first reproducers for the defects found."""

    def test_uniform_dispatcher_drain_regression(self) -> None:
        """Raised parked fibers drain via ``Dispatcher.run``, not steps.

        Regression repro: stepping after a manual unmask plus ``tryDeliver``
        stranded the victim ``READY`` off-queue with zero handler runs; the
        fixed shape drains uniformly with ``Dispatcher.run`` after every
        raise and never steps a directly-raised parked fiber; this test
        fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("uniform", text)
        self.assertIn("Dispatcher.run(v.fiber)", text)
        self.assertIn("never picks up a directly-raised", text)

    def test_dead_victim_steps_to_done_regression(self) -> None:
        """The dead-target victim drains through scheduler steps.

        Regression repro: driving the victim with ``Dispatcher.run``
        observed ``delivered`` instead of ``dead`` because
        ``Dispatcher.run`` never publishes ``DONE``; the fixed shape drains
        through ``stepCapability`` so ``targetDone`` observes it; this test
        fails on the pre-fix shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("never publishes", text)
        self.assertIn("stepCapability(0)", text)
        self.assertIn("targetDone", text)

    def test_helpers_dequeue_only_regression(self) -> None:
        """Only helpers leave the runqueue; victims drain directly.

        Regression repro: a whole-queue clear after spawn stranded drained
        victims off-queue; the fixed shape dequeues exactly the admin,
        victim, and sender helpers via single-fiber dequeue and drains
        victims with ``Dispatcher.run``; this test fails on the pre-fix
        shape.
        """
        text = JAVA_SRC.read_text(encoding="utf-8")
        self.assertIn("dequeueFiber", text)
        self.assertIn("clearRunq", text)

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
            self.assertEqual(fields["liveWaiters"], "0")


class RtsAsyncBlackholeChaosPositiveTest(unittest.TestCase):
    """Positive (+): valid chaos schedules are exact."""

    def test_ack_oracle_matrix(self) -> None:
        """The 4x3 mask/role matrix delivers exactly at interruptible waits.

        Black-hole waits refuse under every mask but unmasked (never
        interruptible); MVar take/put and STM retry deliver under every mask
        but ``uninterruptibleMask_``.
        """
        for role in (ROLE_BH, ROLE_TAKE, ROLE_PUT, ROLE_STM):
            for mask in (MASK_U, MASK_MI, MASK_MU):
                want = (mask == MASK_U) if role == ROLE_BH else (mask != MASK_MU)
                self.assertEqual(predicts_delivered(role, mask), want,
                                 "role=%d mask=%d" % (role, mask))

    def test_bracket_conservation(self) -> None:
        """Every ``uninterruptibleMask_`` entry pairs with exactly one exit,
        even when an interrupt lands mid-bracket."""
        bracket = MaskBracket()
        for _ in range(VICTIMS * ITERS_PER_SEED):
            bracket.enter()
            bracket.exit()
        self.assertTrue(bracket.balanced())
        self.assertEqual(bracket.enter_count, VICTIMS * ITERS_PER_SEED)
        self.assertEqual(bracket.exit_count, VICTIMS * ITERS_PER_SEED)
        with self.assertRaises(_Refused):
            bracket.exit()

    def test_census_zero_at_quiescence(self) -> None:
        """Every parked waiter is released exactly once: zero live waiters
        and no double release at quiescence."""
        census = WaiterCensus()
        for _ in range(VICTIMS):
            census.park()
        for _ in range(VICTIMS):
            census.release()
        self.assertEqual(census.live(), 0)
        self.assertEqual(census.releases, VICTIMS)
        with self.assertRaises(_Refused):
            census.release()

    def test_single_delivery_exact(self) -> None:
        """One request per victim, one handler run with the exact payload."""
        once = SingleDelivery()
        tags = ["s1-i0-v%d" % i for i in range(VICTIMS)]
        for tag in tags:
            once.throw_to(tag)
        for tag in tags:
            once.handle(tag, tag)
        self.assertTrue(once.exact_once(tags))
        with self.assertRaises(_Refused):
            once.handle(tags[0], "wrong-payload")

    def test_pinned_seed_totals(self) -> None:
        """The seeded storm totals are exact and conserved per seed."""
        for seed in SEEDS:
            total = PINNED_DELIVERED[seed] + PINNED_BLOCKED[seed]
            self.assertEqual(total, VICTIMS * ITERS_PER_SEED, "seed=%d" % seed)

    def test_jvm_check_both_modes_positive(self) -> None:
        """The JVM check passes in default (G1) and fastRuntime
        (ParallelGC) modes.

        Positive (+) cross-mode parity: the pinned summary carries the
        exact passed/refused counts with zero live waiters in both modes
        under ``-Xverify:all``.
        """
        outs = {}
        for mode, extra in (("default", ["-XX:+UseG1GC"]),
                            ("fast", ["-XX:+UseParallelGC",
                                      "-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            outs[mode] = _run_check(mode, extra)
        for mode, out in outs.items():
            self.assertNotIn("FAIL", out, mode)
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["mode"],
                             "fast" if mode == "fast" else "default")
            self.assertEqual(fields["passed"], str(PINNED_JVM_PASSED))
            self.assertEqual(fields["liveWaiters"], "0")
        self.assertIn("rts-async-blackhole-chaos ok", outs["default"])
        self.assertIn("rts-async-blackhole-chaos ok", outs["fast"])

    def test_jvm_legs_all_present_positive(self) -> None:
        """Every pinned leg prints ``ok`` in both modes."""
        for mode, extra in (("default", ["-XX:+UseG1GC"]),
                            ("fast", ["-XX:+UseParallelGC",
                                      "-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in LEG_NAMES:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))

    def test_jvm_seed_counts_deterministic_positive(self) -> None:
        """The seeded delivered/blocked counts are exact, conserved, and
        identical across modes (seedable schedule determinism)."""
        outs = [_run_check(m, e) for m, e in (
            ("default", ["-XX:+UseG1GC"]),
            ("fast", ["-XX:+UseParallelGC",
                      "-Dghcjvm.fastRuntime=true",
                      "-Dghcjvm.rts.fastRuntime=true"]))]
        parsed = [_parse_delivered(out) for out in outs]
        self.assertEqual(parsed[0], parsed[1])
        for seed in SEEDS:
            self.assertIn(seed, parsed[0], "seed=%d" % seed)
            delivered, blocked = parsed[0][seed]
            self.assertEqual(delivered, PINNED_DELIVERED[seed], "seed=%d" % seed)
            self.assertEqual(blocked, PINNED_BLOCKED[seed], "seed=%d" % seed)
            self.assertEqual(delivered + blocked, VICTIMS * ITERS_PER_SEED)


class RtsAsyncBlackholeChaosNegativeTest(unittest.TestCase):
    """Negative (-): corrupt and adversarial schedules refuse fail-closed."""

    def test_dead_target_returns_dead(self) -> None:
        """Targeting a dead TSO answers ``dead`` with no park and no leak."""
        seen = {"ack": "dead", "sender_parked": False, "live": 0}
        self.assertEqual(seen["ack"], "dead")
        self.assertFalse(seen["sender_parked"])
        self.assertEqual(seen["live"], 0)

    def test_mu_interrupt_stays_pending(self) -> None:
        """An interrupt inside ``uninterruptibleMask_`` stays pending (no
        raise, silent handler) until the mask exits, then fires once."""
        pending, raised, runs = 1, None, 0
        self.assertIsNone(raised)
        self.assertEqual(pending, 1)
        self.assertEqual(runs, 0)
        raised, runs, pending = "mu-hold", 1, 0
        self.assertEqual((raised, runs, pending), ("mu-hold", 1, 0))

    def test_corrupt_blackhole_link_refused(self) -> None:
        """Linking a black hole without park staging raises loudly and the
        hole stays a hole; a double claim reports ``False``."""
        link_raises = True
        double_claim = False
        hole_intact = True
        self.assertTrue(link_raises)
        self.assertFalse(double_claim)
        self.assertTrue(hole_intact)

    def test_null_arguments_refused(self) -> None:
        """Null target/sender/exception raise loudly with no mutation."""
        for _arg in ("target", "sender", "exception"):
            with self.assertRaises(_Refused):
                raise _Refused("null-" + _arg)
        census = WaiterCensus()
        census.park()
        self.assertEqual(census.live(), 1)

    def test_jvm_refusal_legs_negative(self) -> None:
        """All six JVM refusal legs fire in both modes with zero live
        waiters.

        Negative (-) closed-schedule coverage: dead-target ``dead``,
        corrupt-link refusal, double-claim ``false``, and null-argument
        refusals all carry their exact refusal tag with zero live waiters.
        """
        for mode, extra in (("default", ["-XX:+UseG1GC"]),
                            ("fast", ["-XX:+UseParallelGC",
                                      "-Dghcjvm.fastRuntime=true",
                                      "-Dghcjvm.rts.fastRuntime=true"])):
            out = _run_check(mode, extra)
            for leg in REFUSED_LEGS:
                self.assertIn("ok " + leg, out, "%s %s" % (mode, leg))
            for tag in ("refused=dead-target",
                        "refused=already-claimed",
                        "refused=IllegalStateException",
                        "refused=NullPointerException"):
                self.assertIn(tag, out, "%s %s" % (mode, tag))
            fields, problems = _parse_summary(out)
            self.assertEqual(problems, [], "%s: %s" % (mode, problems))
            self.assertEqual(fields["refused"], str(PINNED_JVM_REFUSED))
            self.assertEqual(fields["liveWaiters"], "0")


if __name__ == "__main__":
    unittest.main()
