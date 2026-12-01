# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Slot 1 MVar/Scheduler single-lock sub-2x slice.

Context: every contended MVar slow path (``putSlow``/``takeSlow``,
``tryPutSyncSlow``/``tryTakeSyncSlow``/``readSlow``, ``tryPutSlow``,
``tryTakeSlow``, ``tryReadSlow``, both ``cancel`` overloads, ``waiters``,
and the test seams) nested the per-MVar monitor inside ``RtsLock.LOCK``,
and the traced-only monitor pre-claims added a second monitor trip for
traced cells — two lock acquisitions per contended hand-off on the
``mvar-pingpong``/``thread-ring`` hot path. The monitor serialized only
slow-vs-slow sections on the same cell, which the global lock already
covers (every slow path held it; the lock-free fast paths never took
either lock), so the nesting was pure overhead. The slice retires it:
every slow path holds only ``RtsLock.LOCK``, the pre-claims are deleted
(the locked loops claim flat words first with identical results, bank
writes, and trace lines), and STM retry wakes post under ONE lock section
(``Scheduler.postToOwnerLocked`` + batched ``TVar.postRetryWakes``).

+ / - / regression:
  * regression: the nesting is gone (no ``synchronized (this)`` in
    ``MVar.java``, deleted pre-claim helpers absent, ``postToOwnerLocked``
    present, ``postRetryWakes`` single-section) and the new
    Slot1MVarSingleLockSub2xCheck drives the production paths. Fails
    before the slice (symbols/shape absent).
  * positive (+): exact ping-pong/ring values, traced-cell event parity,
    try-op exactness on flat and contended cells, FIFO with middle
    cancel, 3-watcher single-section wake batch, 4-thread try-op
    conservation hammer; retained checks (P2 twins, Wave7, Wave40-42,
    StmFusedPublish, Wave29AX/W) and the Wave42 C2/inline budget gates
    stay green; the prose names no benchmark (INV-QUAL-006).
  * negative (-): stale-token wake is a no-op, double/wrong-token cancel
    is LOST, ``tryPut`` on FULL never consumes, ``tryTake`` on EMPTY never
    parks, async ``throwTo`` still preempts a parked taker, and
    ``postToOwnerLocked`` keeps the exact bad-cap diagnostic.
"""
from __future__ import annotations

import shutil
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
RT = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
MVAR = RT / "MVar.java"
SCHED = RT / "Scheduler.java"
TVAR = RT / "TVar.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "Slot1MVarSingleLockSub2xCheck.java"


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _method_body(src: str, signature: str) -> str:
    """Body of the first method starting with `signature` (2-space indent)."""
    start = src.index(signature)
    brace = src.index("{", start)
    # Body ends at the first "\n  }" closing the 2-space-indented method.
    end = src.index("\n  }", brace)
    return src[brace:end]


_BUILT = False


def _ensure_built(test: unittest.TestCase | None = None) -> None:
    """Build rts + rts-test once per triad run (fulljavac is minutes, not seconds)."""
    global _BUILT
    if _BUILT:
        return
    if shutil.which("java") is None or shutil.which("javac") is None:
        if test is not None:
            test.skipTest("java+javac not on PATH (non-Nix host); "
                          "live JVM legs deferred")
        raise unittest.SkipTest("java+javac not on PATH (non-Nix host); "
                                "live JVM legs deferred")
    for module in ("rts", "rts-test"):
        build = REPO / "scripts" / "jvm_module_build_fast.py"
        subprocess.run(
            [sys.executable, str(build), module],
            cwd=str(REPO),
            check=True,
            capture_output=True,
            text=True,
            timeout=900,
        )
    _BUILT = True


def _java_run(check: str, extra_flags: list[str] | None = None) -> subprocess.CompletedProcess[str]:
    build_root = REPO / ".build"
    cp = (
        str(build_root / "jvm" / "rts")
        + ":"
        + str(build_root / "jvm" / "compiler")
        + ":"
        + str(build_root / "jvm" / "rts-test")
    )
    return subprocess.run(
        ["java", "--enable-native-access=ALL-UNNAMED", "-Xverify:all", *(extra_flags or []),
         "-Xmx1g", "-XX:ActiveProcessorCount=4", "-cp", cp, check],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=300,
    )


class SingleLockRegression(unittest.TestCase):
    """The nesting is gone and the batched post exists."""

    def test_no_nested_monitor_in_mvar(self):
        src = _read(MVAR)
        self.assertNotIn("synchronized (this)", src,
                         "per-MVar monitor nesting retired: slow paths hold RtsLock alone")

    def test_deleted_preclaim_helpers_absent(self):
        # The retired monitor-only pre-claims survive only in Slot-1 prose
        # ("is deleted"); their method declarations must be gone.
        src = _read(MVAR)
        for decl in ("private boolean tryTakePreClaimSlow(",
                     "private Object tryTakeSyncSlowTraced("):
            self.assertNotIn(decl, src, f"retired pre-claim {decl} still present")

    def test_slow_paths_hold_rtslock(self):
        src = _read(MVAR)
        self.assertGreaterEqual(src.count("synchronized (RtsLock.LOCK)"), 10,
                                "slow paths must keep their single RtsLock section")

    def test_post_to_owner_locked_exists(self):
        src = _read(SCHED)
        self.assertIn("void postToOwnerLocked(Fiber fiber, Message message)", src,
                      "batched inbox post absent")

    def test_post_retry_wakes_single_section(self):
        src = _read(TVAR)
        body = _method_body(src, "static void postRetryWakes(List<MessageWakeup> pending")
        self.assertIn("if (pending.isEmpty())", body, "empty-batch early return absent")
        self.assertEqual(body.count("synchronized (RtsLock.LOCK)"), 1,
                         "retry wakes must post under exactly one lock section")
        self.assertIn("postToOwnerLocked(m.target(), m)", body,
                      "batch must use the lock-held post")

    def test_slot1_check_runs_green(self):
        _ensure_built(self)
        for flags in (None, ["-Dghcjvm.fastRuntime=true"]):
            with self.subTest(flags=flags):
                proc = _java_run("ghcjvm.rts.Slot1MVarSingleLockSub2xCheck", flags)
                self.assertEqual(proc.returncode, 0,
                                 f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
                self.assertIn("slot1-mvar-single-lock-sub2x-cases", proc.stdout)


class SingleLockPositive(unittest.TestCase):
    """Valid inputs keep working: exact values, retained checks, budgets."""

    def test_slot1_check_positive_legs(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.Slot1MVarSingleLockSub2xCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slot1:pong-seed3-final",
                    "ok slot1:pong-seed11-final",
                    "ok slot1:ring-seed5-final",
                    "ok slot1:ring-seed17-final",
                    "ok slot1:tryops-plain-full-intact",
                    "ok slot1:tryops-traced-notes",
                    "ok slot1:fifo-order[0]",
                    "ok slot1:fifo-order[1]",
                    "ok slot1:batch-order",
                    "ok slot1:batch-delivered",
                    "ok slot1:hammer-conservation"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_mvar_stm_checks_stay_green(self):
        _ensure_built(self)
        for check in ("ghcjvm.rts.P2MVarThreadRingCheck",
                      "ghcjvm.rts.Wave7StmMVarPerfCheck",
                      "ghcjvm.rts.StmFusedPublishCheck",
                      "ghcjvm.rts.MVarMissEntryCheck",
                      "ghcjvm.rts.MVarPutRegisterCheck",
                      "ghcjvm.rts.Wave29AXConcurrencyAndCancelSub2xCheck",
                      "ghcjvm.rts.Wave29WLazyPendingDirectThrowToCheck"):
            with self.subTest(check=check):
                proc = _java_run(check)
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")
                self.assertNotIn("FAIL", proc.stdout, f"{check} has failures")

    def test_wave42_budget_gates_stay_green(self):
        # The slice shrinks slow paths; the C2/inline budgets must still hold.
        _ensure_built(self)
        for check in ("ghcjvm.rts.Wave42HotPathC2BudgetCheck",
                      "ghcjvm.rts.Wave42CapabilityInlineBudgetCheck"):
            with self.subTest(check=check):
                proc = _java_run(check)
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")

    def test_no_benchmark_specific_prose(self):
        # INV-QUAL-006: name no benchmark in the changed files.
        tokens = ("pingpong", "ping-pong", "thread-ring", "thread_ring",
                  "contended-bank", "stm-contended", "mvar-pingpong")
        for path in (MVAR, SCHED, TVAR):
            current = [l for l in _read(path).splitlines()
                       if any(t in l for t in tokens)]
            old = subprocess.run(
                ["git", "show", f"HEAD:{path.relative_to(REPO).as_posix()}"],
                cwd=str(REPO), capture_output=True, text=True,
                check=True, timeout=60).stdout.splitlines()
            old_hits = [l for l in old if any(t in l for t in tokens)]
            self.assertEqual(current, old_hits,
                             f"{path.name}: slot 1 must add no benchmark-name lines")


class SingleLockNegative(unittest.TestCase):
    """Refusals and races fail closed: no consume, no park, no stale apply."""

    def test_slot1_check_negative_legs(self):
        _ensure_built(self)
        proc = _java_run("ghcjvm.rts.Slot1MVarSingleLockSub2xCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slot1:tryops-plain-take-empty",
                    "ok slot1:tryops-plain-read-empty",
                    "ok slot1:tryops-plain-tryput-full",
                    "ok slot1:tryops-plain-full-intact",
                    "ok slot1:fifo-cancel-token-lost",
                    "ok slot1:stale-noop",
                    "ok slot1:throwto-delivered",
                    "ok slot1:throwto-unlinked",
                    "ok slot1:post-null",
                    "ok slot1:post-badcap"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_flat_full_tryput_cannot_consume(self):
        # The rewritten tryPutSlow fail arm must not CAS-away the value:
        # the only compareAndSet against the observed word `s` is the
        # flat-EMPTY claim at the loop top; failure wraps the episode.
        src = _read(MVAR)
        body = _method_body(src, "private int tryPutSlow(Fiber f, Object v)")
        fail_at = body.index('note("mvar-try-put-fail")')
        window = body[max(0, fail_at - 900):fail_at]
        self.assertIn("ensureContendedLocked()", window,
                      "flat-FULL fail must wrap the episode, never consume it")
        self.assertNotIn("compareAndSet(this, s, EMPTY)", window,
                         "fail arm must not CAS the observed FULL word away")


if __name__ == "__main__":
    unittest.main()
