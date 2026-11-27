# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Batch 35 Slot 6A RTS BlackHole blocking litmus (Class M).

The Java check class under test is
``ghcjvm.rts.RtsBlackholeBlockingLitmusCheck``: it exercises the RTS
BlackHole blocking contract (INV-RTS-001..004, INV-STACK-001..005) — a
12-virtual-thread start-gate race proving single-winner ``BlackHole``
ownership (one CAS owner per thunk token, losers parked, exactly-once
``noDuplicate#`` side effect, losers resuming with the exact value);
owner update sharing the evaluated value with parked losers; owner
async-death before update reverting cleanly to ``UNEVALUATED`` so losers
re-claim from the start instead of sticking; interruptible
``threadDelay``/``threadWaitRead`` suspension with exact-stack wake and
``throwTo`` unwinding; plus fail-closed negative legs — in both default
and ``-Dghcjvm.fastRuntime=true`` RTS modes with identical verdicts,
always under ``-Xverify:all``. It runs live whenever a JDK plus the RTS
sources are present (otherwise that leg skips loudly instead of faking
green).

Regression: the exact leg names below are the failing-first pin — they
fail when single-winner election, waiter parking, exactly-once
evaluation, exact-value resume, revert-to-start, delay/NIO wake shapes,
the mask predicate, or any refusal gate regresses, and pass after. The
suite names the check class so the Java-gating test observes a whole-token
mention.

Positive (+): the virtual-thread ownership race (one owner, parked
losers, one side effect per token, identical resume values); owner-update
wake-and-share with preserved stacks; revert-to-start with single
re-evaluation; delay/NIO interruptible parks, timeout/signal wakes with
bit-identical stacks, unmasked raises with exactly-once handlers, and
masked-uninterruptible defer-then-deliver.

Negative (-): self-entry cycle detection raising the ``NonTermination``
token (deadlock tokens present, peer contender parks instead of raising);
corrupt wait-queue link refused; unmasked-allows/masked-refuses mask
predicate; timerless delay faults closed; null park refused.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsBlackholeBlockingLitmusCheck.java"
RTS_SRC = ROOT / "jvm/rts/src"
FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "race.single-winner-exactly-one-owner: owners == rounds",
    "race.losers-all-park-on-blackhole: blocks == rounds*(racers-1)",
    "race.nodup-side-effect-exactly-once-per-token: effects == rounds",
    "race.losers-resume-with-exact-value: resumed == rounds*(racers-1)",
    "race.release-acquire-publish-visible: indirections shared",
    "share.owner-claims-losers-park: claim CONTINUE, losers BLOCK",
    "share.publish-acquire-visible: INDIRECTION over published",
    "share.losers-woken-no-strand: both READY, unblocked",
    "share.losers-resume-with-exact-value: RETURN same reference",
    "share.resume-preserves-explicit-stack: depths and tops identical",
    "revert.owner-claims-update-frame: claim CONTINUE, losers BLOCK",
    "revert.owner-throwto-delivered-before-update: ack delivered, raised",
    "revert.thunk-restored-cleanly: UNEVALUATED, no owner",
    "revert.losers-woken-no-strand: unblocked after revert",
    "revert.losers-complete-after-restart: both DONE, thunk published",
    "revert.single-reevaluation-after-restart: body ran once",
    "delay.mi-park-interruptible: BLOCK on timer handle",
    "delay.mi-park-allows: maskAllows true",
    "delay.park-preserves-explicit-stack: depth and top identical",
    "delay.timeout-wake-restores-exact-stack: ready, stack identical",
    "delay.resume-runs-to-stop: DONE",
    "delay.unmasked-throwto-raises: ack delivered, raised",
    "delay.stack-intact-at-delivery: depth and top preserved",
    "delay.handler-observes-once: payload exactly once",
    "delay.mu-defers-then-delivers-once: sender blocked, no raise",
    "delay.mu-stack-intact-while-deferred: depth and top preserved",
    "delay.mu-unmask-delivers-once: raises and releases sender",
    "delay.mu-handler-observes-once: payload exactly once",
    "niowait.mi-park-interruptible: BLOCK on live registration",
    "niowait.registration-declared-interruptible: INTERRUPTIBLE",
    "niowait.mi-park-allows: maskAllows true",
    "niowait.signal-wake-restores-exact-stack: ready, stack identical",
    "niowait.unmasked-throwto-raises-once: ack delivered, raised",
    "niowait.stack-intact-at-delivery: depth and top preserved",
    "niowait.handler-observes-once: payload exactly once",
    "neg.self-enter-raises-nontermination: RAISE with NonTermination token",
    "neg.deadlock-tokens-present: BlockedIndefinitelyOnMVar + NonTermination",
    "neg.peer-contender-parks-not-raises: BLOCK on active blackhole",
    "neg.corrupt-wait-queue-link-refused: link without staging throws",
    "neg.unmasked-bh-allows-but-masked-refuses: U true, MI/MU false",
    "neg.delay-without-timer-faults-closed: FAULT, never silent CONTINUE",
    "neg.park-null-fiber-refused: NPE",
)

POSITIVE_LEGS = tuple(
    leg for leg in LEG_NAMES
    if leg.split(":")[0].split(".")[0] in ("race", "share", "revert", "delay", "niowait")
)

NEGATIVE_LEGS = tuple(
    leg for leg in LEG_NAMES if leg.startswith("neg.")
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _run_java_check(extra_args=()):
    """Strict-compile the check against the RTS sources and run it live."""
    check_class = "ghcjvm.rts.RtsBlackholeBlockingLitmusCheck"
    with tempfile.TemporaryDirectory(prefix="blackhole-blocking-classes-") as tmp:
        classes = Path(tmp) / "classes"
        classes.mkdir()
        build = subprocess.run(
            [shutil.which("javac"), "-Xlint:all", "-Werror",
             "-d", str(classes),
             "--source-path", str(RTS_SRC),
             str(JAVA_CHECK)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=280)
        assert build.returncode == 0, \
            "strict javac failed:\n" + build.stderr[-4000:]
        proc = subprocess.run(
            [shutil.which("java"), "-Xverify:all",
             "--enable-native-access=ALL-UNNAMED",
             *extra_args, "-Xmx1g", "-cp", str(classes),
             check_class],
            cwd=str(ROOT), capture_output=True, text=True, timeout=180)
        return proc


class StressFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        """The check exists and pins every regression/+/− leg by name."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("RtsBlackholeBlockingLitmusCheck", check)
        for token in (
                "INV-RTS-001", "INV-STACK-002", "ThrowToBlocker",
                "CountingHandler", "claimedBlackhole",
                "See Note [Blackhole Blocking Litmus Shapes]",
                "rts-blackhole-blocking-cases"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_no_java_lang_ref_mechanism(self) -> None:
        """INV-HEAP-003: the litmus never uses host weak refs (prose excluded)."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("import java.lang.ref", check, "host weak-ref import in litmus")
        self.assertNotIn("WeakReference", check, "host WeakReference in litmus")

    def test_zero_new_flags(self) -> None:
        """The litmus adds no env reads, no sysprops, and no flags."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", check, "new env read in litmus")
        self.assertNotIn("getProperty", check, "new system property in litmus")
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", check):
            self.fail("new flag literal in litmus: " + match.group(1))

    def test_flag_sprawl_registry_untouched(self) -> None:
        """The registry records no new flag: this lane adds none."""
        self.assertTrue(FLAG_REGISTRY.is_file(), "flag-sprawl registry missing")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", str(FLAG_REGISTRY)],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, "git status failed: " + proc.stderr[-1000:])
        self.assertEqual(proc.stdout.strip(), "",
                         "flag-sprawl registry modified: " + proc.stdout.strip())

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        check = JAVA_CHECK.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", check)
        self.assertEqual(
            len(re.findall(r"Note \[Blackhole Blocking Litmus Shapes\]", bare)),
            1,
            "Java Note defined exactly once")
        self.assertIn("See Note [Blackhole Blocking Litmus Shapes]", check)

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the check: %r" % (findings,))


class JavaBlackholeBlocking(unittest.TestCase):
    def _assert_green(self, proc, mode: str) -> None:
        errmsg = "Java check failed (%s):\n%s%s" % (
            mode, proc.stdout[-4000:], proc.stderr[-4000:])
        self.assertEqual(proc.returncode, 0, errmsg)
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        tally = "rts-blackhole-blocking-cases %d" % len(LEG_NAMES)
        self.assertIn(tally, proc.stdout.splitlines(),
                      "final tally must be its own line (%s)" % mode)
        self.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (%s)" % mode)

    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode under -Xverify:all; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: litmus run deferred to a JDK gate")
        self._assert_green(_run_java_check(), "default")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with -Dghcjvm.fastRuntime=true under -Xverify:all; identical verdicts."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: litmus run deferred to a JDK gate")
        self._assert_green(_run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",)),
                           "fastRuntime")

    def test_positive_legs_cover_all_contracts(self) -> None:
        """The (+) legs span the race, sharing, revert, delay, and NIO contracts."""
        prefixes = {leg.split(":")[0] for leg in POSITIVE_LEGS}
        for required in (
                "race.single-winner-exactly-one-owner",
                "race.losers-all-park-on-blackhole",
                "race.nodup-side-effect-exactly-once-per-token",
                "race.losers-resume-with-exact-value",
                "race.release-acquire-publish-visible",
                "share.owner-claims-losers-park",
                "share.losers-resume-with-exact-value",
                "share.resume-preserves-explicit-stack",
                "revert.owner-throwto-delivered-before-update",
                "revert.thunk-restored-cleanly",
                "revert.losers-complete-after-restart",
                "revert.single-reevaluation-after-restart",
                "delay.mi-park-interruptible",
                "delay.timeout-wake-restores-exact-stack",
                "delay.handler-observes-once",
                "delay.mu-handler-observes-once",
                "niowait.mi-park-interruptible",
                "niowait.signal-wake-restores-exact-stack",
                "niowait.handler-observes-once"):
            self.assertIn(required, prefixes, "positive contract missing: " + required)
        self.assertEqual(len(POSITIVE_LEGS) + len(NEGATIVE_LEGS), len(LEG_NAMES))

    def test_negative_legs_refuse_closed(self) -> None:
        """The (-) legs pin every fail-closed refusal family."""
        self.assertEqual(len(NEGATIVE_LEGS), 7)
        for required in (
                "neg.self-enter-raises-nontermination",
                "neg.deadlock-tokens-present",
                "neg.peer-contender-parks-not-raises",
                "neg.corrupt-wait-queue-link-refused",
                "neg.unmasked-bh-allows-but-masked-refuses",
                "neg.delay-without-timer-faults-closed",
                "neg.park-null-fiber-refused"):
            self.assertTrue(any(leg.split(":")[0] == required for leg in NEGATIVE_LEGS),
                            "negative family missing: " + required)


if __name__ == "__main__":
    unittest.main()
