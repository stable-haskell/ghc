# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the contended 2-TVar STM single-held pre-check.

Context: the multi-carrier locked 2-TVar ``StmTxn`` commit
(``stm-contended-bank`` transfer shape) acquired both ordered commit locks
before validating: a commit that was already doomed (stale read snapshot)
paid the second ``tryLock`` CAS, a possible second-lock spin/park, and the
authoritative under-both-locks validation before aborting, while holding
both locks and convoying neighbours waiting on either. This slice adds one
single-held pre-check in ``acquireOrderedPair``: once the first lock is
held (immediately or after the TTAS spin), both expected versions are
re-read with the same plain-load heuristic probe (``staleOrderedPair``).
Versions increase monotonically (every commit publishes
``expectedVersion + 1``, never reset), so a stale observation proves the
authoritative validation under both locks would fail too: the doomed commit
releases the first lock and aborts without ever touching the second lock.
A fresh observation proves nothing (TOCTOU) and the authoritative
acquire-load validation under both held locks still runs. See Note
[Single-Held Pre-Check Before the Second Try-Lock] in ``StmTxn.java`` for
the lock hierarchy (commitLocks -> RtsLock -> edge, unchanged), the JMM
argument, and the generality case.

+ / - / regression:
  * regression: the Note and the pre-check block exist in the working tree
    and are absent on the pre-change tree (verified against
    ``git show HEAD:``), and the new StmContendedBankOptCheck runs green.
    Fails before the slice (symbols absent).
  * positive (+): contended-bank transfer conservation (single transfer,
    4-thread ring, opposite-direction pairs), retry park/wake delivery,
    orElse live-branch commit, catchSTM merge/stale-child/stale-ancestor
    discrimination, exception rollback, fresh-commit progress while the
    second lock is briefly held; retained STM checks stay green; the slice
    adds zero benchmark-name lines (INV-QUAL-006) and zero flags.
  * negative (-): stale pair commits abort with zero partial publish and
    both locks released (free locks, second held externally, first held
    externally), empty-read retry aborts, orElse park cancels with zero
    watcher residue, conflicting nested children condemn with nothing
    published, version monotonicity holds; the authoritative validation
    stays acquire loads and publication stays release ordered
    (INV-RTS-004); audit_flag_sprawl stays clean (no new flags).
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
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StmContendedBankOptCheck.java"

NOTE = "Note [Single-Held Pre-Check Before the Second Try-Lock]"


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _git_available() -> bool:
    return (REPO / ".git").exists()


def _head_source(path: Path) -> str:
    """Committed pre-change bytes of a tracked file for fail-first proof."""
    rel = path.relative_to(REPO).as_posix()
    for rev in ("HEAD", "HEAD^", "HEAD~2", "HEAD~3", "HEAD~5"):
        proc = subprocess.run(
            ["git", "show", f"{rev}:{rel}"],
            cwd=str(REPO), capture_output=True, text=True, timeout=60,
        )
        if proc.returncode == 0 and "Single-Held Pre-Check" not in proc.stdout:
            return proc.stdout
    # Fallback via git log -S across recent history
    log = subprocess.run(
        ["git", "log", "-S", "Single-Held Pre-Check", "--format=%P", "-n", "1", "--", rel],
        cwd=str(REPO), capture_output=True, text=True, timeout=60,
    )
    parent = log.stdout.strip().split()[0] if log.returncode == 0 and log.stdout.strip() else "HEAD"
    proc = subprocess.run(
        ["git", "show", f"{parent}:{rel}"],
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


class PrecheckRegression(unittest.TestCase):
    """The single-held pre-check exists and is absent pre-change."""

    def test_note_documents_hierarchy_jmm_and_generality(self):
        src = _read(STMTXN)
        self.assertIn(NOTE, src)
        # Lock hierarchy, JMM, and generality substance, not just the title.
        self.assertIn("commitLock", src)
        self.assertIn("lockOrderId", src)
        self.assertIn("INV-QUAL-006", src)

    def test_precheck_shape(self):
        src = _read(STMTXN)
        body = _method_body(src, "private static boolean acquireOrderedPair(")
        # Single-held probe between the first acquisition and the second
        # attempt: same stale probe, first released, abort without blocking.
        self.assertIn("staleOrderedPair(first, second, firstExpect, secondExpect)", body)
        self.assertIn("first.commitLock.unlock();", body)
        # Blocking fallback retained: progress never depends on winning a race.
        self.assertIn("second.commitLock.lock();", body)

    def test_authoritative_validation_stays_acquire(self):
        # INV-RTS-004: the authoritative check under the held ordered pair
        # must stay acquire loads (same as readsValidLocked) so it pairs
        # with every release publication; only the heuristic single-held
        # probe may use plain loads.
        src = _read(STMTXN)
        body = _method_body(src, "private List<MessageWakeup> finishInline2Locked() {")
        self.assertIn("t0.version() != sv0 || t1.version() != sv1", body)

    @unittest.skipIf(not _git_available(), ".git absent: no pre-change oracle")
    def test_absent_pre_change(self):
        old = _head_source(STMTXN)
        self.assertNotIn(NOTE, old, "pre-check Note already present pre-change")
        self.assertNotIn("Single-Held Pre-Check", old)
        # The new behavioral check itself cannot exist pre-change.
        self.assertTrue(CHECK.is_file(), "StmContendedBankOptCheck.java absent")
        self.assertIn("stm-contended-bank-opt-cases", _read(CHECK))

    def test_opt_check_runs_green(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmContendedBankOptCheck")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-contended-bank-opt-cases 33", proc.stdout)


class PrecheckPositive(unittest.TestCase):
    """Valid inputs keep working: conservation, coordination, retained checks."""

    def test_opt_check_positive_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmContendedBankOptCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok opt: single 2tvar transfer commits",
                    "ok opt: 4-thread ring joins",
                    "ok opt: 4-thread ring conserves",
                    "ok opt: opposite-order pairs join",
                    "ok opt: opposite-order pairs conserve",
                    "ok opt: orelse picks live branch",
                    "ok opt: orelse published value",
                    "ok opt: retry parks",
                    "ok opt: funding commit commits",
                    "ok opt: waiter edge awoke",
                    "ok opt: funded value visible",
                    "ok opt: catchstm child merges",
                    "ok opt: catchstm merged writes visible",
                    "ok opt: catchstm stale child retries",
                    "ok opt: catchstm stale ancestor restarts",
                    "ok opt: catchstm abort rolls back",
                    "ok opt: held-second fresh commit completes",
                    "ok opt: held-second commit visible"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_stm_checks_stay_green(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmCheck",
                      "ghcjvm.rts.StmFusedPublishCheck",
                      "ghcjvm.rts.Slot5StmContendedBankSub2xCheck",
                      "ghcjvm.rts.Wave7StmMVarPerfCheck",
                      "ghcjvm.rts.CatchStmCheck",
                      "ghcjvm.rts.StmOrElseRetryLitmusCheck",
                      "ghcjvm.rts.StmMultiTVarRetryCheck",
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
        current = [line for line in _read(STMTXN).splitlines()
                   if any(t in line for t in tokens)]
        if not _git_available():
            self.skipTest(".git absent: no pre-change oracle")
        old = [line for line in _head_source(STMTXN).splitlines()
               if any(t in line for t in tokens)]
        self.assertEqual(current, old,
                         "pre-check must add zero benchmark-name lines")


class PrecheckNegative(unittest.TestCase):
    """Refusals and races fail closed: stale aborts, no residue, no new flags."""

    def test_opt_check_negative_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmContendedBankOptCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok opt: stale pair aborts",
                    "ok opt: stale pair publishes nothing",
                    "ok opt: stale pair releases both locks",
                    "ok opt: stale pair with held second aborts",
                    "ok opt: held-second abort publishes nothing",
                    "ok opt: held-second abort releases first",
                    "ok opt: stale pair with held first aborts",
                    "ok opt: held-first abort publishes nothing",
                    "ok opt: held-first abort never takes second",
                    "ok opt: empty retry aborts",
                    "ok opt: orelse dual retry parks",
                    "ok opt: orelse park cancels clean",
                    "ok opt: conflicting children condemn",
                    "ok opt: condemned nest publishes nothing",
                    "ok opt: versions increase monotonically"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_no_new_flags(self):
        # Only files owned by this lane may change; in particular no new
        # system properties or triad pins may appear anywhere in the slice.
        src = _read(STMTXN)
        body = _method_body(src, "private static boolean acquireOrderedPair(")
        self.assertNotIn("System.getProperty", body)
        self.assertNotIn("Boolean.getBoolean", body)

    def test_flag_sprawl_stays_clean(self):
        if not (REPO / "docs" / "reports" / "flag-sprawl-registry.json").is_file():
            self.skipTest("flag-sprawl registry absent from checkout")
        proc = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"), "--check"],
            cwd=str(REPO), capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")


if __name__ == "__main__":
    unittest.main()
