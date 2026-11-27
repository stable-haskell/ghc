# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Batch 33 Slot 6A RTS async-throwTo matrix (Class M).

The Java check class under test is
``ghcjvm.rts.RtsAsyncThrowToMatrixCheck``: it exercises the RTS mask /
uninterruptible / async-cancel contract (INV-RTS-001..004,
INV-STACK-001..005) — the full ``MaskState`` transition matrix
(``Unmasked``, ``MaskedInterruptible``, ``MaskedUninterruptible``) across
interruptible waits (``takeMVar``, ``putMVar``, ``delay#``, ``stmRetry``) vs
the uninterruptible black-hole wait vs no wait; synchronous ``throwTo``
sender blocking until a masked target unmasks or reaches an interruptible op
with zero TSO stack-frame tearing while deferred; and fail-closed negative
legs — in both default and ``-Dghcjvm.fastRuntime=true`` RTS modes with
identical verdicts. It runs live whenever a JDK plus the RTS sources are
present (otherwise that leg skips loudly instead of faking green).

Regression: the exact leg names below are the failing-first pin — they fail
when the mask predicate, the interruptible/uninterruptible declarations, the
sender-block handshake, the deferred stack preservation, the exactly-once
unmask delivery, or any refusal gate regresses, and pass after. The suite
names the check class so the Java-gating test observes a whole-token
mention.

Positive (+): ``MVar``/``Thunk``/``TimerService.Handle`` interruptibility
declarations; the 3x6 mask matrix on genuine parks (UNMASKED always allows,
MASKED_UNINTERRUPTIBLE never allows, MASKED_INTERRUPTIBLE allows exactly the
interruptible waits); an MU target on an interruptible ``takeMVar`` wait
parking the sender on ``ThrowToBlocker`` with depth+top intact, then raising
exactly once with a drained queue, a released sender, and one handler
observation after unmasking; an MI target on the same wait delivering
synchronously with no sender park; an MU target with no wait blocking then
delivering on unmask.

Negative (-): invalid mask inheritance (99, -1) refused at the fork boundary
with zero publication while a later valid fork still succeeds; null
``throwTo`` target/sender/exception and null enqueue refused loudly with no
pending installed; a masked (MU) sender's deferral preserving sender mask,
stack depth/top, and the target's exactly-one-pending queue with no raise.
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
JAVA_CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/RtsAsyncThrowToMatrixCheck.java"
RTS_SRC = ROOT / "jvm/rts/src"
FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

# Exact regression pin: every leg the Java check must print with "ok ".
LEG_NAMES = (
    "decl.mvar-interruptible",
    "decl.thunk-uninterruptible",
    "decl.timer-handle-interruptible",
    "matrix.nowait.mask=U: allows=true",
    "matrix.take.mask=U: parks",
    "matrix.take.mask=U: allows=true",
    "matrix.put.mask=U: parks",
    "matrix.put.mask=U: allows=true",
    "matrix.delay.mask=U: parks",
    "matrix.delay.mask=U: allows=true",
    "matrix.stm.mask=U: parks",
    "matrix.stm.mask=U: wait-interruptible",
    "matrix.stm.mask=U: allows=true",
    "matrix.blackhole.mask=U: allows=true",
    "matrix.nowait.mask=MI: allows=false",
    "matrix.take.mask=MI: parks",
    "matrix.take.mask=MI: allows=true",
    "matrix.put.mask=MI: parks",
    "matrix.put.mask=MI: allows=true",
    "matrix.delay.mask=MI: parks",
    "matrix.delay.mask=MI: allows=true",
    "matrix.stm.mask=MI: parks",
    "matrix.stm.mask=MI: wait-interruptible",
    "matrix.stm.mask=MI: allows=true",
    "matrix.blackhole.mask=MI: allows=false",
    "matrix.nowait.mask=MU: allows=false",
    "matrix.take.mask=MU: parks",
    "matrix.take.mask=MU: allows=false",
    "matrix.put.mask=MU: parks",
    "matrix.put.mask=MU: allows=false",
    "matrix.delay.mask=MU: parks",
    "matrix.delay.mask=MU: allows=false",
    "matrix.stm.mask=MU: parks",
    "matrix.stm.mask=MU: wait-interruptible",
    "matrix.stm.mask=MU: allows=false",
    "matrix.blackhole.mask=MU: allows=false",
    "sync.mu-take.sender-blocks: ack blocked",
    "sync.mu-take.sender-blocks: sender parked on ThrowToBlocker",
    "sync.mu-take.sender-blocks: held pending, no raise",
    "sync.mu-take.stack-intact-while-deferred: depth and top preserved",
    "sync.mu-take.unmask-delivers-once: raises",
    "sync.mu-take.unmask-delivers-once: exactly one claim, queue drained",
    "sync.mu-take.unmask-delivers-once: sender released at raise",
    "sync.mu-take.handler-observes-once: payload exactly once",
    "sync.mi-take.delivered-immediately: ack delivered",
    "sync.mi-take.delivered-immediately: sender never parks",
    "sync.mi-take.stack-intact-at-delivery: depth and top preserved",
    "sync.mi-take.handler-observes-once: payload exactly once",
    "sync.mu-nowait.blocked: ack blocked",
    "sync.mu-nowait.blocked: held pending, no raise",
    "sync.mu-nowait.stack-intact-while-deferred: depth and top preserved",
    "sync.mu-nowait.unmask-delivers: raises and releases sender",
    "sync.mu-nowait.handler-observes-once: payload exactly once",
    "neg.fork-invalid-mask-99-refused: throws cleanly",
    "neg.fork-invalid-mask-neg1-refused: throws cleanly",
    "neg.fork-no-publish-on-refusal: valid fork works after refusals",
    "neg.throwto-null-target-refuses: NPE",
    "neg.throwto-null-sender-refuses: NPE",
    "neg.throwto-null-ex-refuses: NPE",
    "neg.enqueue-null-refused: NPE",
    "neg.null-handshakes-leave-queues-empty: no pending installed",
    "neg.masked-sender-deferral-preserves: sender blocks",
    "neg.masked-sender-deferral-preserves: sender mask and stack preserved",
    "neg.masked-sender-deferral-preserves: target holds exactly one pending",
)

POSITIVE_LEGS = tuple(
    leg for leg in LEG_NAMES
    if leg.split(":")[0].split(".")[0] in ("decl", "matrix", "sync")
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
    check_class = "ghcjvm.rts.RtsAsyncThrowToMatrixCheck"
    with tempfile.TemporaryDirectory(prefix="async-throwto-matrix-classes-") as tmp:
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
            [shutil.which("java"), "--enable-native-access=ALL-UNNAMED",
             *extra_args, "-Xmx1g", "-cp", str(classes),
             check_class],
            cwd=str(ROOT), capture_output=True, text=True, timeout=120)
        return proc


class StressFiles(unittest.TestCase):
    def test_check_present_with_triad_legs(self) -> None:
        """The check exists and pins every regression/+/− leg by name."""
        self.assertTrue(JAVA_CHECK.is_file(), "missing check: " + str(JAVA_CHECK))
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertIn("RtsAsyncThrowToMatrixCheck", check)
        for token in (
                "INV-RTS-001", "INV-STACK-002", "ThrowToBlocker",
                "CountingHandler", "claimedBlackhole",
                "See Note [Async ThrowTo Matrix Shapes]",
                "rts-async-throwto-matrix-cases"):
            self.assertIn(token, check, "check leg missing: " + token)
        for leg in LEG_NAMES:
            self.assertIn('"%s"' % leg, check, "leg not pinned: " + leg)

    def test_no_java_lang_ref_mechanism(self) -> None:
        """INV-HEAP-003: the matrix never uses host weak refs (prose excluded)."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("import java.lang.ref", check, "host weak-ref import in matrix")
        self.assertNotIn("WeakReference", check, "host WeakReference in matrix")

    def test_zero_new_flags(self) -> None:
        """The matrix adds no env reads, no sysprops, and no flags."""
        check = JAVA_CHECK.read_text(encoding="utf-8")
        self.assertNotIn("System.getenv", check, "new env read in matrix")
        self.assertNotIn("getProperty", check, "new system property in matrix")
        for match in re.finditer(r"\"(--[A-Za-z][A-Za-z0-9_-]*)\"", check):
            self.fail("new flag literal in matrix: " + match.group(1))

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
            len(re.findall(r"Note \[Async ThrowTo Matrix Shapes\]", bare)),
            1,
            "Java Note defined exactly once")
        self.assertIn("See Note [Async ThrowTo Matrix Shapes]", check)

    def test_companion_file_is_lint_clean(self) -> None:
        findings, _ = lint.lint_roots([JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the check: %r" % (findings,))


class JavaAsyncThrowToMatrix(unittest.TestCase):
    def _assert_green(self, proc, mode: str) -> None:
        errmsg = "Java check failed (%s):\n%s%s" % (
            mode, proc.stdout[-4000:], proc.stderr[-4000:])
        self.assertEqual(proc.returncode, 0, errmsg)
        for leg in LEG_NAMES:
            self.assertIn("ok " + leg, proc.stdout, "missing leg marker: " + leg)
        tally = "rts-async-throwto-matrix-cases %d" % len(LEG_NAMES)
        self.assertIn(tally, proc.stdout.splitlines(),
                      "final tally must be its own line (%s)" % mode)
        self.assertNotIn("FAIL ", proc.stdout, "FAIL marker present (%s)" % mode)

    def test_java_check_runs_green_default_mode(self) -> None:
        """Live run in default mode; skips loudly without a JDK."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: matrix run deferred to a JDK gate")
        self._assert_green(_run_java_check(), "default")

    def test_java_check_runs_green_fast_runtime_mode(self) -> None:
        """Live run with -Dghcjvm.fastRuntime=true; identical verdicts."""
        if not _java_runs():
            self.skipTest("no working java+javac on PATH: matrix run deferred to a JDK gate")
        self._assert_green(_run_java_check(extra_args=("-Dghcjvm.fastRuntime=true",)),
                           "fastRuntime")

    def test_positive_legs_cover_all_contracts(self) -> None:
        """The (+) legs span declarations, the matrix, and sync delivery."""
        prefixes = {leg.split(":")[0] for leg in POSITIVE_LEGS}
        for required in (
                "decl.mvar-interruptible",
                "decl.thunk-uninterruptible",
                "decl.timer-handle-interruptible",
                "matrix.nowait.mask=U",
                "matrix.take.mask=MI",
                "matrix.put.mask=MI",
                "matrix.delay.mask=MI",
                "matrix.stm.mask=MI",
                "matrix.blackhole.mask=MI",
                "matrix.take.mask=MU",
                "sync.mu-take.sender-blocks",
                "sync.mu-take.stack-intact-while-deferred",
                "sync.mu-take.unmask-delivers-once",
                "sync.mu-take.handler-observes-once",
                "sync.mi-take.delivered-immediately",
                "sync.mu-nowait.unmask-delivers"):
            self.assertIn(required, prefixes, "positive contract missing: " + required)
        self.assertEqual(len(POSITIVE_LEGS) + len(NEGATIVE_LEGS), len(LEG_NAMES))

    def test_negative_legs_refuse_closed(self) -> None:
        """The (-) legs pin every fail-closed refusal family."""
        self.assertEqual(len(NEGATIVE_LEGS), 11)
        for required in (
                "neg.fork-invalid-mask-99-refused",
                "neg.fork-invalid-mask-neg1-refused",
                "neg.fork-no-publish-on-refusal",
                "neg.throwto-null-target-refuses",
                "neg.throwto-null-sender-refuses",
                "neg.throwto-null-ex-refuses",
                "neg.enqueue-null-refused",
                "neg.null-handshakes-leave-queues-empty",
                "neg.masked-sender-deferral-preserves"):
            self.assertTrue(any(leg.split(":")[0] == required for leg in NEGATIVE_LEGS),
                            "negative family missing: " + required)


if __name__ == "__main__":
    unittest.main()
