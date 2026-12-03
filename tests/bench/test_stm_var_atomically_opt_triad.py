# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 stm-var-atomically-opt slice.

Context: the multi-carrier 2-TVar ``StmTxn`` commit (the contended transfer
shape) acquired its ordered ``lockOrderId`` pair with a CAS ``tryLock``
re-attempt on every spin iteration: under contention each waiter hammered
the holder's cache line with failed CAS traffic while the holder's release
stores were still in flight, slowing the holder and burning the spin budget
on interconnect contention instead of lock waiting (4-thread ring: ~1515
ns/op with ~3% aborts vs ~393 ns/op uncontended). Single-TVar transactions
additionally paid the full ``lockInlineN`` selection dispatch plus the
union-set-capable general commit/park paths for a one-lock log. This slice
(1) converts the ordered-pair spin to test-and-test-and-set: waiters spin
on the volatile ``isLocked()`` read and CAS-grab only when the lock appears
free, keeping the stale-version early abort and the blocking ``lock()``
fallback (see Note [TTAS Ordered-Pair Acquisition] in ``StmTxn.java``); (2)
adds dedicated single-TVar inline commit (``finishInline1``) and retry park
(``parkInline1``) under the one commit lock with the same authoritative
acquire validation, payload-before-version publication, and D-028 wake
discipline (see Note [Single-TVar Inline Commit and Park]); (3) hoists the
repeated ``Integer.bitCount`` census in ``finishInline2Locked``. Read-only
transactions need no separate path: write application is already
mask-gated. See Note [Slot-5 Ordered Try-Lock Commit] in ``StmTxn`` for the
discipline this refines.

+ / - / regression:
  * regression: the TTAS spin shape (volatile ``isLocked()`` spin, CAS only
    when apparently free, stale early abort, blocking fallback) and the
    single-TVar gates/paths exist now and are absent on the pre-change tree
    (verified against the parent commit resolved via ``git log --reverse
    --format=%P -S <marker>``, falling back to ``HEAD`` when uncommitted),
    and the new StmVarAtomicallyOptCheck runs green. Fails before the slice
    (symbols absent).
  * positive (+): 1-TVar write conservation and read-only commits, traced
    1-TVar parity, 1-TVar park/wake delivery with zero watcher residue,
    2-TVar conservation, held-lock progress, opposite-order and 4-thread
    ring conservation, AtomicallyFrame 1-TVar integration; retained STM
    checks (StmFusedPublishCheck, Slot5StmContendedBankSub2xCheck,
    Wave7StmMVarPerfCheck, Wave42MVarStmFastPathCheck,
    Wave42CapabilityInlineBudgetCheck,
    Wave29AXConcurrencyAndCancelSub2xCheck) stay green; the slice adds zero
    benchmark-name lines and zero new flags (INV-QUAL-006).
  * negative (-): stale 1-TVar and 2-TVar commits abort with zero partial
    publish (including while TTAS-spinning on a held first/second lock,
    with the partial acquisition unwound), stale 1-TVar parks report
    CONFLICT with no registration, 1-TVar parks cancel clean; the traced
    1-TVar leg stays on the general path (NO_TRACE gate pinned).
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
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StmVarAtomicallyOptCheck.java"
MARKER = "Note [TTAS Ordered-Pair Acquisition]"


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


_PRE_CHANGE_REV: str | None = None


def _remember_rev(rev: str) -> str:
    global _PRE_CHANGE_REV
    _PRE_CHANGE_REV = rev
    return rev


def _pre_change_rev() -> str:
    """Parent commit before this slice for fail-first proof.

    Resolves the oldest commit that changed the slice marker count and
    returns its first parent (the pre-change tree); falls back to HEAD when
    the marker is uncommitted. Never a bare HEAD: once committed. The
    pickaxe is scoped to the owned production file carrying the marker,
    and the answer is memoized (one git invocation per process).
    """
    if _PRE_CHANGE_REV is not None:
        return _PRE_CHANGE_REV
    proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P", "-S", MARKER,
         "--", STMTXN.relative_to(REPO).as_posix()],
        cwd=str(REPO), capture_output=True, text=True, timeout=300,
    )
    for line in proc.stdout.splitlines():
        parents = line.split()
        if parents:
            return _remember_rev(parents[0])
    return _remember_rev("HEAD")


def _pre_change_source(path: Path) -> str | None:
    """Committed (pre-change) bytes of a tracked file, or None if absent."""
    rev = _pre_change_rev()
    rel = path.relative_to(REPO).as_posix()
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        cwd=str(REPO), capture_output=True, text=True, timeout=60,
    )
    if proc.returncode != 0:
        return None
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


class PairTtasRegression(unittest.TestCase):
    """The TTAS acquisition and single-TVar paths exist; absent pre-change."""

    def test_notes_document_hierarchy_and_jmm(self):
        src = _read(STMTXN)
        self.assertIn("Note [TTAS Ordered-Pair Acquisition]", src)
        self.assertIn("Note [Single-TVar Inline Commit and Park]", src)
        # Lock hierarchy and JMM substance, not just the titles.
        self.assertIn("commitLock", src)
        self.assertIn("lockOrderId", src)
        self.assertIn("INV-RTS-004", src)
        # Bidirectional cross-references (lint_ghc_quality gate).
        for title in ("Note [TTAS Ordered-Pair Acquisition]",
                      "Note [Single-TVar Inline Commit and Park]",
                      "Note [Slot-5 Ordered Try-Lock Commit]"):
            self.assertIn(f"See {title}", src, f"missing See {title}")

    def test_acquire_ordered_pair_ttas_shape(self):
        src = _read(STMTXN)
        body = _method_body(src, "private static boolean acquireOrderedPair(")
        # Volatile spin, no CAS storm: the loop condition reads isLocked().
        self.assertIn(".isLocked()", body, "TTAS volatile spin absent")
        # The acquisition still CAS-grabs and still blocks as fallback.
        self.assertEqual(body.count(".tryLock()"), 3,
                         "two first attempts plus the first-lock TTAS re-attempt")
        self.assertIn("Thread.onSpinWait()", body)
        self.assertIn("COMMIT_PAIR_SPIN_TRIES", body)
        self.assertIn(".lock();", body)
        # Stale observation aborts the doomed commit; the first lock unwinds.
        self.assertIn("staleOrderedPair(", body)
        self.assertIn("first.commitLock.unlock();", body)
        # No CAS-per-spin re-attempt remains on either leg.
        self.assertNotIn("while (!first.commitLock.tryLock())", body,
                         "first-leg CAS spin retained")
        self.assertNotIn("while (!second.commitLock.tryLock())", body,
                         "second-leg CAS spin retained")

    def test_authoritative_validation_stays_acquire(self):
        # INV-RTS-004: the authoritative check under the held ordered pair
        # must stay acquire loads (same as readsValidLocked) so it pairs
        # with every release publication; only the heuristic spin probe may
        # use plain loads (a lagging plain read there only delays an abort).
        src = _read(STMTXN)
        body = _method_body(src, "private List<MessageWakeup> finishInline2Locked() {")
        self.assertIn("t0.version() != sv0 || t1.version() != sv1", body)
        # The write census is computed once, not once per write slot.
        self.assertIn("int census = Integer.bitCount(wm);", body)

    def test_single_tvar_gates(self):
        src = _read(STMTXN)
        fin = _method_body(src, "private Outcome finishInline(Fiber fiber) {")
        self.assertIn("if (n == 1 && trace == NO_TRACE) {", fin)
        self.assertIn("return finishInline1();", fin)
        # The 2-TVar pair gate is untouched.
        self.assertIn("if (n == 2 && trace == NO_TRACE) {", fin)
        self.assertIn("return finishInline2();", fin)
        park = _method_body(src, "private Outcome parkInline(Fiber fiber) {")
        self.assertIn("if (inlineSize == 1) {", park)
        self.assertIn("return parkInline1(fiber);", park)

    def test_finish_inline1_shape(self):
        src = _read(STMTXN)
        body = _method_body(src, "private Outcome finishInline1() {")
        # One lock, no ordering dispatch, no union set.
        self.assertIn("t0.commitLock.lock();", body)
        self.assertNotIn("lockInlineN", body)
        self.assertIn("LOCKED_ABORTED", body)
        locked = _method_body(src, "private List<MessageWakeup> finishInline1Locked() {")
        self.assertIn("t0.version() != sv0", locked)
        self.assertIn("t0.publishWriteLocked(sv0, w0, deferred);", locked)
        park = _method_body(src, "private Outcome parkInline1(Fiber fiber) {")
        self.assertIn("t0.commitLock.lock();", park)
        self.assertIn("Outcome.CONFLICT", park)
        self.assertIn("StmRetryGroup", park)

    def test_absent_pre_change(self):
        old = _pre_change_source(STMTXN)
        self.assertIsNotNone(old, "pre-change StmTxn.java unresolvable")
        assert old is not None
        for token in ("acquireOrderedPair", "TTAS", "isLocked()", "finishInline1",
                      "parkInline1", "Note [TTAS Ordered-Pair Acquisition]",
                      "Note [Single-TVar Inline Commit and Park]"):
            if token == "acquireOrderedPair":
                continue  # slot-5 method predates this slice; its TTAS body is new
            self.assertNotIn(token, old, f"{token} already present pre-change")
        # The TTAS body itself is new: the CAS-spin loops are gone.
        old_body = _method_body(old, "private static boolean acquireOrderedPair(")
        self.assertNotIn(".isLocked()", old_body, "TTAS already present pre-change")
        self.assertIn("while (!first.commitLock.tryLock())", old_body,
                      "expected pre-change CAS spin shape")
        # The behavioral check itself is new in this slice: it cannot exist
        # pre-change, so pin its presence in the working tree instead.
        self.assertTrue(CHECK.is_file(), "StmVarAtomicallyOptCheck.java absent")
        self.assertIn("stm-var-atomically-opt-cases", _read(CHECK))
        self.assertIsNone(_pre_change_source(CHECK), "check predates the slice")

    def test_opt_check_runs_green(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmVarAtomicallyOptCheck")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-var-atomically-opt-cases", proc.stdout)


class PairTtasPositive(unittest.TestCase):
    """Valid inputs keep working: conservation, wakes, retained checks."""

    def test_opt_check_positive_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmVarAtomicallyOptCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok p0: 1tvar 200 writes commit",
                    "ok p0: 1tvar conservation",
                    "ok p0: 1tvar read-only commits",
                    "ok p0: 1tvar read-only published nothing",
                    "ok p0: traced 1tvar commits",
                    "ok p0: traced 1tvar commit notes",
                    "ok p0: 1tvar retry parks",
                    "ok p0: waking 1tvar commit commits",
                    "ok p0: 1tvar canonical edge awoke",
                    "ok p0: 1tvar woken value visible",
                    "ok p0: 1tvar wake drains watchers",
                    "ok p0: 2tvar 500 transfers commit",
                    "ok p0: 2tvar conservation",
                    "ok p0: held-lock pair commit completes",
                    "ok p0: held-lock pair commit visible",
                    "ok p0: opposite-order pairs join",
                    "ok p0: 4-thread ring joins",
                    "ok p0: 4-thread ring conserves",
                    "ok p0: frame 1tvar pushes",
                    "ok p0: frame 1tvar commits",
                    "ok p0: frame 1tvar pops frame",
                    "ok p0: frame 1tvar value visible"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_stm_checks_stay_green(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmFusedPublishCheck",
                      "ghcjvm.rts.Slot5StmContendedBankSub2xCheck",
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
        old_src = _pre_change_source(STMTXN)
        self.assertIsNotNone(old_src)
        assert old_src is not None
        old = [l for l in old_src.splitlines() if any(t in l for t in tokens)]
        self.assertEqual(current, old,
                         "p0 must add no benchmark-name lines")

    def test_no_new_runtime_flags(self):
        # This sparse worktree does not materialize docs/reports, so the
        # flag-sprawl registry audit cannot run here; pin the equivalent
        # property structurally instead: no new system-property reads.
        tokens = ("Boolean.getBoolean", "System.getProperty")
        current = [l for l in _read(STMTXN).splitlines()
                   if any(t in l for t in tokens)]
        old_src = _pre_change_source(STMTXN)
        self.assertIsNotNone(old_src)
        assert old_src is not None
        old = [l for l in old_src.splitlines() if any(t in l for t in tokens)]
        self.assertEqual(current, old, "p0 must add no runtime flags")


class PairTtasNegative(unittest.TestCase):
    """Refusals and races fail closed: stale aborts, no residue."""

    def test_opt_check_negative_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmVarAtomicallyOptCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok p0: stale 1tvar aborts",
                    "ok p0: stale 1tvar published nothing",
                    "ok p0: stale first-while-spinning aborts",
                    "ok p0: stale first-while-spinning published nothing",
                    "ok p0: stale second-while-spinning aborts",
                    "ok p0: stale second-while-spinning released first",
                    "ok p0: stale second-while-spinning published nothing",
                    "ok p0: stale 1tvar park conflicts",
                    "ok p0: stale 1tvar park registers nothing",
                    "ok p0: 1tvar retry parks",
                    "ok p0: 1tvar cancel releases park"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_traced_1tvar_stays_general(self):
        # The dedicated paths are production-only: traced 1-TVar commits
        # and parks must keep the exact general path.
        src = _read(STMTXN)
        self.assertIn("if (n == 1 && trace == NO_TRACE) {", src,
                      "1-TVar commit gate must stay production-only")
        gen = _method_body(src, "private Outcome finishInlineGeneral(int n) {")
        self.assertIn("lockInlineN(n);", gen, "general path lost its ordered locks")


if __name__ == "__main__":
    unittest.main()
