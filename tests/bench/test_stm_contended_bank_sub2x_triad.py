# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the slot-5 multi-carrier STM ordered try-lock commit.

Context: the multi-carrier locked 2-TVar ``StmTxn`` commit
(``stm-contended-bank`` transfer shape) acquired both ordered commit locks
with blocking ``lock()`` calls: under carrier contention every conflicting
commit parked its carrier (microseconds per park/unpark) even though the
holder's critical section is a handful of release stores, and doomed commits
paid the full ordered lock traffic before the authoritative validation
failed them. The slot-5 slice acquires the ordered ``lockOrderId`` pair with
try-lock plus bounded spinning (``Thread.onSpinWait``), aborts early when a
plain-load version probe proves the commit stale (versions increase
monotonically, so staleness implies the locked validation would fail too),
and falls back to blocking ``lock()`` when the spin budget is exhausted;
the authoritative validation stays acquire loads under the held locks
(same as ``readsValidLocked``, pairing with every release publication). See
Note [Slot-5 Ordered Try-Lock Commit] in ``StmTxn.java`` for the lock
hierarchy (commitLocks -> RtsLock -> edge, unchanged), the JMM argument,
and the generality case.

+ / - / regression:
  * regression: the ordered try-lock acquisition exists (try-lock on both
    locks, bounded spin with ``onSpinWait``, stale early-abort, blocking
    fallback, ordered unwind) and the 2-TVar authoritative validation is a
    plain-load check; both are absent on the pre-change tree (verified
    against ``git show HEAD:``), and the new Slot5StmContendedBankSub2xCheck
    runs green. Fails before the slice (symbols/properties absent).
  * positive (+): transfer conservation (single-threaded and 8-thread ring),
    held-lock progress, retry/ABA wake delivery, nested orElse, traced
    commit notes, opposite-direction deadlock freedom; retained STM/MVar
    checks (StmFusedPublishCheck, Wave7StmMVarPerfCheck,
    Wave42MVarStmFastPathCheck, Wave42CapabilityInlineBudgetCheck,
    Wave29AXConcurrencyAndCancelSub2xCheck) stay green; the slice adds
    zero benchmark-name lines (INV-QUAL-006).
  * negative (-): stale commits abort with zero partial publish (free and
    under a held lock), empty-read retry aborts, orphan-waiter and nested
    orElse parks cancel clean with zero watcher residue; audit_flag_sprawl
    stays clean (no new flags).
"""
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
RT = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
STMTXN = RT / "StmTxn.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "Slot5StmContendedBankSub2xCheck.java"


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _head_source(path: Path) -> str:
    """Committed (pre-change) bytes of a tracked file for fail-first proof."""
    proc = subprocess.run(
        ["git", "show", f"HEAD:{path.relative_to(REPO).as_posix()}"],
        cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
    )
    return proc.stdout


def _method_body(src: str, signature: str) -> str:
    """Body of the first method starting with `signature` (2-space indent)."""
    start = src.index(signature)
    brace = src.index("{", start)
    # Body ends at the first "\n  }" closing the 2-space-indented method.
    end = src.index("\n  }", brace)
    return src[brace:end]


_BUILT = False


def _ensure_built() -> None:
    """Build rts-test once per triad run (fulljavac is minutes, not seconds)."""
    global _BUILT
    if _BUILT:
        return
    build = REPO / "scripts" / "jvm_module_build_fast.py"
    subprocess.run(
        [sys.executable, str(build), "rts-test"],
        cwd=str(REPO),
        check=True,
        capture_output=True,
        text=True,
        timeout=600,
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


class TryLockRegression(unittest.TestCase):
    """The ordered try-lock acquisition exists and is absent pre-change."""

    def test_note_documents_lock_hierarchy_and_jmm(self):
        src = _read(STMTXN)
        self.assertIn("Note [Slot-5 Ordered Try-Lock Commit]", src)
        # Lock hierarchy and JMM substance, not just the title.
        self.assertIn("commitLocks", src)
        self.assertIn("lockOrderId", src)

    def test_acquire_ordered_pair_shape(self):
        src = _read(STMTXN)
        body = _method_body(src, "private static boolean acquireOrderedPair(")
        # Both locks are attempted without parking first.
        self.assertEqual(body.count(".tryLock()"), 3,
                         "two first attempts plus the spin re-attempt shape")
        self.assertIn("Thread.onSpinWait()", body)
        # Bounded spin with a blocking fallback: progress never needs a race win.
        self.assertIn("COMMIT_PAIR_SPIN_TRIES", body)
        self.assertIn(".lock();", body)
        # Stale observation aborts the doomed commit; the first lock unwinds.
        self.assertIn("staleOrderedPair(", body)
        self.assertIn("first.commitLock.unlock();", body)

    def test_authoritative_validation_stays_acquire(self):
        # INV-RTS-004: the authoritative check under the held ordered pair
        # must stay acquire loads (same as readsValidLocked) so it pairs
        # with every release publication; only the heuristic spin probe may
        # use plain loads (a lagging plain read there only delays an abort).
        src = _read(STMTXN)
        body = _method_body(src, "private List<MessageWakeup> finishInline2Locked() {")
        self.assertIn("t0.version() != sv0 || t1.version() != sv1", body)

    def test_finish_inline2_uses_ordered_pair(self):
        src = _read(STMTXN)
        body = _method_body(src, "private Outcome finishInline2() {")
        self.assertIn("acquireOrderedPair(first, second, firstExpect, secondExpect)", body)
        self.assertIn('note("stm-abort");', body)

    def test_absent_pre_change(self):
        old = _head_source(STMTXN)
        for token in ("acquireOrderedPair", "COMMIT_PAIR_SPIN_TRIES",
                      "staleOrderedPair", "Note [Slot-5 Ordered Try-Lock Commit]"):
            self.assertNotIn(token, old, f"{token} already present pre-change")
        # The behavioral check itself is new in this slice: it cannot exist
        # pre-change, so pin its presence in the working tree instead.
        self.assertTrue(CHECK.is_file(), "Slot5StmContendedBankSub2xCheck.java absent")
        self.assertIn("slot5-stm-contended-bank-cases", _read(CHECK))

    def test_slot5_check_runs_green(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.Slot5StmContendedBankSub2xCheck")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("slot5-stm-contended-bank-cases 33", proc.stdout)


class TryLockPositive(unittest.TestCase):
    """Valid inputs keep working: conservation, wakes, retained checks."""

    def test_slot5_check_positive_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.Slot5StmContendedBankSub2xCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slot5: 2tvar 500 transfers commit",
                    "ok slot5: 2tvar conservation",
                    "ok slot5: traced 2tvar commits",
                    "ok slot5: traced commit notes",
                    "ok slot5: held-lock commit completes",
                    "ok slot5: held-lock commit visible",
                    "ok slot5: retry parks",
                    "ok slot5: waking commit commits",
                    "ok slot5: canonical edge awoke",
                    "ok slot5: woken value visible",
                    "ok slot5: aba retry parks",
                    "ok slot5: aba first commit commits",
                    "ok slot5: aba still wakes",
                    "ok slot5: aba second commit commits",
                    "ok slot5: aba drains no orphan watcher",
                    "ok slot5: aba value visible",
                    "ok slot5: orelse picks live branch",
                    "ok slot5: orelse published value",
                    "ok slot5: opposite-order pairs join",
                    "ok slot5: opposite-order pairs conserve",
                    "ok slot5: 8-thread ring joins",
                    "ok slot5: 8-thread ring conserves"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_stm_mvar_checks_stay_green(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmFusedPublishCheck",
                      "ghcjvm.rts.Wave7StmMVarPerfCheck",
                      "ghcjvm.rts.Wave42MVarStmFastPathCheck",
                      "ghcjvm.rts.Wave42CapabilityInlineBudgetCheck",
                      "ghcjvm.rts.Wave29AXConcurrencyAndCancelSub2xCheck"):
            with self.subTest(check=check):
                proc = _java_run(check)
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")
                self.assertNotIn("FAIL", proc.stdout)

    def test_no_benchmark_specific_prose_in_slice(self):
        # INV-QUAL-006: the new optimization must not name benchmarks. The
        # file already mentions benchmark shapes in pre-existing prose, so
        # pin the exact count: this slice must add zero new name lines.
        tokens = ("pingpong", "thread-ring", "thread_ring", "contended-bank",
                  "stm-contended", "mvar-pingpong")
        current = [l for l in _read(STMTXN).splitlines()
                   if any(t in l for t in tokens)]
        old = [l for l in _head_source(STMTXN).splitlines()
               if any(t in l for t in tokens)]
        self.assertEqual(current, old,
                         "slot-5 must add no benchmark-name lines")


class TryLockNegative(unittest.TestCase):
    """Refusals and races fail closed: stale aborts, no residue, no new flags."""

    def test_slot5_check_negative_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.Slot5StmContendedBankSub2xCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok slot5: stale 2tvar aborts",
                    "ok slot5: no partial publish",
                    "ok slot5: stale under held lock aborts",
                    "ok slot5: stale under held lock published nothing",
                    "ok slot5: empty retry aborts",
                    "ok slot5: 2tvar retry parks",
                    "ok slot5: throwTo abort releases park",
                    "ok slot5: throwTo abort drained watchers",
                    "ok slot5: re-park after throwTo abort",
                    "ok slot5: nested orelse parks",
                    "ok slot5: nested orelse cancels clean"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_flag_sprawl_stays_clean(self):
        proc = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"), "--check"],
            cwd=str(REPO), capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")


if __name__ == "__main__":
    unittest.main()
