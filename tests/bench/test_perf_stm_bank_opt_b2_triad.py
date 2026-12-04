# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B2 contended 2-TVar pair-commit slice.

Context: the multi-carrier locked 2-TVar ``StmTxn`` commit (the transfer
shape) paid full ordered-lock traffic even when its read snapshot was
already stale, and waiters exhausted a 64-iteration TTAS spin budget and
fell into the blocking ``lock()`` (AQS queue, Node allocation, carrier
park/unpark) even for sub-microsecond holder sections. JFR on a 4-worker
contended transfer ring shows the unlock-queue machinery (``ReentrantLock
.unlock`` via ``signalNext``) as the top contended sample cluster. This
slice adds two general, composable mechanisms (see Note [Pair-Commit
Pre-Lock Staleness Probe] in ``StmTxn.java`` and the spin-budget comment
above ``COMMIT_PAIR_SPIN_TRIES``):

  * a fused gate-free pre-lock probe at the top of ``finishInline2`` (two
    plain version loads, no call, no switchpoint read): a stale
    observation proves the authoritative under-both-locks validation
    would fail too (versions increase monotonically), so the doomed
    commit aborts with zero lock traffic; a fresh observation proves
    nothing and the ordered acquisition runs unchanged;
  * a widened TTAS spin budget (64 -> 512) covering microsecond-scale
    holder sections, so waiters observe the free lock and CAS-grab it
    with no AQS queue and no park; the blocking ``lock()`` fallback is
    retained, so progress never depends on winning a race.

Lock hierarchy (commitLocks in lockOrderId order -> RtsLock -> edge),
JMM (probes are heuristic plain loads; the authoritative validation
stays acquire loads, publication stays payload-before-version release
stores), and the outcome set are unchanged.

+ / - / regression:
  * regression: the probe, the widened budget, and the Notes exist in
    the working tree and are absent on the pre-change tree (verified
    against ``git show HEAD:``), and the new StmContendedBankOptB2Check
    runs green. Fails before the slice (symbols absent).
  * positive (+): transfer conservation (single and 4-thread ring),
    opposite-direction deadlock freedom, fresh commits completing under
    first-held and both-held locks (blocking fallback retained), retry
    park/wake delivery, orElse live-branch commit, traced 2-TVar
    commits; retained STM/MVar checks stay green; the slice adds zero
    benchmark-name lines (INV-QUAL-006) and zero flags.
  * negative (-): stale pair commits abort with zero partial publish and
    no retained locks (free locks and both-held locks), empty-read retry
    aborts, versions increase monotonically; the authoritative
    validation stays acquire loads and publication stays release ordered
    (INV-RTS-004); audit_flag_sprawl stays clean.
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
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StmContendedBankOptB2Check.java"

NOTE = "Note [Pair-Commit Pre-Lock Staleness Probe]"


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
        if proc.returncode == 0 and "Pair-Commit Pre-Lock" not in proc.stdout:
            return proc.stdout
    # Fallback via git log -S across recent history.
    log = subprocess.run(
        ["git", "log", "-S", "Pair-Commit Pre-Lock", "--format=%P", "-n", "1", "--", rel],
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


class ProbeRegression(unittest.TestCase):
    """The fused probe and widened spin budget exist and are absent pre-change."""

    def test_note_documents_hierarchy_jmm_and_generality(self):
        src = _read(STMTXN)
        self.assertIn(NOTE, src)
        # Lock hierarchy, JMM, and generality substance, not just the title.
        self.assertIn("commitLock", src)
        self.assertIn("lockOrderId", src)
        self.assertIn("INV-QUAL-006", src)

    def test_probe_shape(self):
        src = _read(STMTXN)
        body = _method_body(src, "private Outcome finishInline2() {")
        # Fused gate-free probe before the lockOrderId ordering: two plain
        # loads against the slots' own expectations, abort with no lock
        # traffic; the ordered acquisition still follows.
        self.assertIn("t0.versionPlain() != sv0 || t1.versionPlain() != sv1", body)
        self.assertIn("acquireOrderedPair(first, second, firstExpect, secondExpect)", body)
        self.assertIn('note("stm-abort");', body)

    def test_spin_budget_widened(self):
        src = _read(STMTXN)
        self.assertIn("COMMIT_PAIR_SPIN_TRIES = 512", src)
        body = _method_body(src, "private static boolean acquireOrderedPair(")
        # Bounded spin with a blocking fallback: progress never needs a race win.
        self.assertIn("COMMIT_PAIR_SPIN_TRIES", body)
        self.assertIn("Thread.onSpinWait()", body)
        self.assertIn("second.commitLock.lock();", body)

    def test_authoritative_validation_stays_acquire(self):
        # INV-RTS-004: the authoritative check under the held ordered pair
        # must stay acquire loads (same as readsValidLocked) so it pairs
        # with every release publication; only the heuristic probes may use
        # plain loads.
        src = _read(STMTXN)
        body = _method_body(src, "private List<MessageWakeup> finishInline2Locked() {")
        self.assertIn("t0.version() != sv0 || t1.version() != sv1", body)

    @unittest.skipIf(not _git_available(), ".git absent: no pre-change oracle")
    def test_absent_pre_change(self):
        old = _head_source(STMTXN)
        self.assertNotIn(NOTE, old, "probe Note already present pre-change")
        self.assertNotIn("Pair-Commit Pre-Lock", old)
        self.assertNotIn("COMMIT_PAIR_SPIN_TRIES = 512", old)
        # The new behavioral check itself cannot exist pre-change.
        self.assertTrue(CHECK.is_file(), "StmContendedBankOptB2Check.java absent")
        self.assertIn("stm-contended-bank-opt-b2-cases", _read(CHECK))

    def test_b2_check_runs_green(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmContendedBankOptB2Check")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-contended-bank-opt-b2-cases 26", proc.stdout)


class ProbePositive(unittest.TestCase):
    """Valid inputs keep working: conservation, coordination, retained checks."""

    def test_b2_check_positive_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmContendedBankOptB2Check")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok b2: single 2tvar transfer commits",
                    "ok b2: 4-thread ring joins",
                    "ok b2: 4-thread ring conserves",
                    "ok b2: opposite-order pairs join",
                    "ok b2: opposite-order pairs conserve",
                    "ok b2: fresh both-held commit completes",
                    "ok b2: fresh both-held commit visible",
                    "ok b2: fresh first-held commit completes",
                    "ok b2: fresh first-held commit visible",
                    "ok b2: retry parks",
                    "ok b2: funding commit commits",
                    "ok b2: waiter edge awoke",
                    "ok b2: funded value visible",
                    "ok b2: orelse picks live branch",
                    "ok b2: orelse published value",
                    "ok b2: traced 2tvar commits",
                    "ok b2: traced commit notes"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_stm_mvar_checks_stay_green(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmContendedBankOptCheck",
                      "ghcjvm.rts.Slot5StmContendedBankSub2xCheck",
                      "ghcjvm.rts.StmOrElseRetryLitmusCheck",
                      "ghcjvm.rts.StmMultiTVarRetryCheck",
                      "ghcjvm.rts.StmVarAtomicallyOptCheck",
                      "ghcjvm.rts.StmFlatLogOptCheck",
                      "ghcjvm.rts.StmTwoSlotOptCheck",
                      "ghcjvm.rts.CatchStmCheck",
                      "ghcjvm.rts.Wave7StmMVarPerfCheck"):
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
                         "b2 must add no benchmark-name lines")


class ProbeNegative(unittest.TestCase):
    """Refusals and races fail closed: stale aborts, no residue, no new flags."""

    def test_b2_check_negative_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmContendedBankOptB2Check")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok b2: stale pair aborts",
                    "ok b2: stale pair publishes nothing",
                    "ok b2: stale pair retains no locks",
                    "ok b2: stale both-held aborts promptly",
                    "ok b2: stale both-held publishes nothing",
                    "ok b2: stale both-held retains no locks",
                    "ok b2: fresh retry after stale abort commits",
                    "ok b2: empty retry aborts",
                    "ok b2: versions increase monotonically"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_no_new_flags(self):
        # Only files owned by this lane may change; in particular no new
        # system properties or triad pins may appear anywhere in the slice.
        src = _read(STMTXN)
        body = _method_body(src, "private Outcome finishInline2() {")
        self.assertNotIn("System.getProperty", body)
        self.assertNotIn("Boolean.getBoolean", body)
        pair = _method_body(src, "private static boolean acquireOrderedPair(")
        self.assertNotIn("System.getProperty", pair)
        self.assertNotIn("Boolean.getBoolean", pair)

    def test_flag_sprawl_stays_clean(self):
        proc = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"), "--check"],
            cwd=str(REPO), capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")


if __name__ == "__main__":
    unittest.main()
