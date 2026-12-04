# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B3 STM transaction-log/commit/retry slice.

Context: the general multi-carrier 1/2-TVar ``StmTxn`` commit paid one
volatile watcher-census read per written TVar in the caller plus a second
identical volatile read inside ``TVar.publishWriteLocked`` (which at 127
bytes C2 also refused to inline into the pair commit), the pair-commit
wake-posting tail rode the hot ``finishInline2`` entry, the grouped
retry-cancel path re-took ``RtsLock`` per watch of a park that installs
exactly one shared group, and ``cancelWatch`` allocated an ``Iterator``
even for the common single-watch queue. JFR on the contended 2-TVar
transfer shape shows the ordered lock acquisition plus publication as the
dominant commit share with a ~40% abort rate, and the breakdown shows the
uncontended transfer at ~60ns/op with locks, boxing, and the mandatory
snapshot triple as the floor.

This slice adds four general, composable mechanisms (all cardinality- or
shape-gated, zero benchmark identity, zero new flags):

  * fused census publication (Note [B3 Fused Census Publication] in
    ``TVar.java``): ``publishWriteFused`` performs the single authoritative
    volatile census read, allocates the drain list only when the TVar
    actually drains, and keeps the cold traced-note and queue-drain arms in
    outlines so the hot leaf inlines on C2 and GraalVM;
  * a cold wake-posting outline for the pair commit
    (``postPairWakesCommitted``) shrinking the hot entry;
  * a grouped-cancel dedupe in ``clearWatchesOnWake`` (one pre-cancel and
    one settled-state query per distinct group; the state is frozen under
    the held ``RtsLock``);
  * a ``cancelWatch`` head fast path (no ``Iterator`` for the common
    single-watch queue) plus fail-closed null-cell guards on the
    read/write entries.

Lock hierarchy (commitLocks in lockOrderId order -> RtsLock -> edge),
JMM (probes stay acquire, publication stays payload-before-version
release stores, the census read stays under the commit locks that exclude
new insertions), and the outcome set are unchanged.

+ / - / regression:
  * regression: the B3 Notes, the fused entry, the outlines, and the null
    guards exist in the working tree and are absent on the committed
    pre-change tree (verified against ``git show HEAD:``), the new
    PerfStmTxnB3Check runs green with all 40 legs, and the paired A/B
    (pooled vs fresh transaction) proves zero-heap-allocation small-txn
    commits with identical outcomes. Fails before the slice (symbols
    absent).
  * positive (+): read-only 1/2-TVar, 1/2/many-TVar write commits with
    conservation, nested orElse both-branch shapes, catchSTM child merge,
    single/pair/general retry park/wake delivery to concurrent waiters;
    retained STM checks stay green; the slice adds zero benchmark-name
    lines (INV-QUAL-006) and zero flags.
  * negative (-): stale/exception aborts roll back every speculative write
    with no partial publish and no retained locks, nested failure leaves
    the parent log intact, empty-read retry aborts, null cells fail closed;
    the authoritative validation stays acquire loads and publication stays
    release ordered (INV-RTS-004); audit_flag_sprawl stays clean.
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
STMTVAR = RT / "TVar.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PerfStmTxnB3Check.java"

ALLOWED_OWNED = {
    "jvm/rts/src/ghcjvm/rts/StmTxn.java",
    "jvm/rts/src/ghcjvm/rts/Stm.java",
    "jvm/rts/src/ghcjvm/rts/TVar.java",
    "jvm/rts/src/ghcjvm/rts/StmRetryGroup.java",
    "jvm/rts/test/ghcjvm/rts/PerfStmTxnB3Check.java",
    "tests/bench/test_perf_stm_txn_b3_triad.py",
}

FUSED_NOTE = "Note [B3 Fused Census Publication]"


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
        if proc.returncode == 0 and "publishWriteFused" not in proc.stdout:
            return proc.stdout
    # Fallback via git log -S across recent history.
    log = subprocess.run(
        ["git", "log", "-S", "publishWriteFused", "--format=%P", "-n", "1", "--", rel],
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


class SliceFiles(unittest.TestCase):
    """The slice touches only its owned files."""

    def test_only_owned_files_changed(self):
        if not _git_available():
            self.skipTest(".git absent: no scope oracle")
        rev = subprocess.run(
            ["git", "log", "-n", "1", "--grep=^perf-stm-txn-b3:", "--format=%H"],
            cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
        ).stdout.strip()
        if rev:
            proc = subprocess.run(
                ["git", "diff", "--name-only", f"{rev}^", rev],
                cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
            )
            changed = {ln.strip() for ln in proc.stdout.splitlines() if ln.strip()}
        else:
            proc = subprocess.run(
                ["git", "status", "--porcelain", "--", *sorted(ALLOWED_OWNED)],
                cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
            )
            changed = {
                line[3:].split(" -> ")[-1].strip().strip('"')
                for line in proc.stdout.splitlines() if line.strip()
            }
        extra = {p for p in (changed - ALLOWED_OWNED) if not p.startswith(".build/")}
        self.assertEqual(extra, set(), f"slice touches unowned files: {sorted(extra)}")


class B3Regression(unittest.TestCase):
    """The fused entry, outlines, and guards exist and are absent pre-change."""

    def test_fused_note_documents_hierarchy_jmm_and_generality(self):
        src = _read(STMTVAR)
        self.assertIn(FUSED_NOTE, src)
        self.assertIn("commitLock -> RtsLock", src)
        self.assertIn("payload-before-version", src)
        self.assertIn("INV-QUAL-006", src)

    def test_fused_entry_shape(self):
        src = _read(STMTVAR)
        body = _method_body(
            src, "List<Watch> publishWriteFused(")
        # Single authoritative census read, lazy drain-list allocation,
        # release publication, frozen RtsLock drain outline.
        self.assertEqual(body.count("watcherCount == 0"), 1)
        self.assertIn("new ArrayList<>(census)", body)
        self.assertIn("publishReleases(expectedVersion, newValue);", body)
        self.assertIn("drainWatchersLocked(deferred);", body)
        self.assertIn("return deferred;", body)

    def test_hot_leaf_outlines_cold_arms(self):
        src = _read(STMTVAR)
        slim = _method_body(
            src, "void publishWriteLocked(long expectedVersion, Object newValue, List<Watch> deferred) {")
        # The hot leaf keeps only releases, one census read, and the trace
        # gate; the monitor sections live in the cold outlines.
        self.assertIn("publishReleases(expectedVersion, newValue);", slim)
        self.assertIn("noteTracedWriteLocked();", slim)
        self.assertIn("drainWatchersLocked(deferred);", slim)
        self.assertNotIn("synchronized", slim)
        self.assertNotIn("new ArrayList", slim)

    def test_pair_commit_wake_post_outlined(self):
        src = _read(STMTXN)
        body = _method_body(src, "private Outcome finishInline2() {")
        self.assertIn("return postPairWakesCommitted(pending);", body)
        self.assertNotIn("postRetryWakes", body)
        tail = _method_body(src, "private Outcome postPairWakesCommitted(List<MessageWakeup> pending) {")
        self.assertIn("TVar.postRetryWakes(pending, trace);", tail)

    def test_null_guards_present(self):
        src = _read(STMTXN)
        read_body = _method_body(src, "public Object read(TVar tv) {")
        self.assertIn('Objects.requireNonNull(tv, "readTVar# of null TVar");', read_body)
        write_body = _method_body(src, "public void write(TVar tv, Object value) {")
        self.assertIn('Objects.requireNonNull(tv, "writeTVar# of null TVar");', write_body)

    def test_cancel_paths_restructured(self):
        src = _read(STMTXN)
        drain = _method_body(src, "public static void clearWatchesOnWake(Fiber fiber) {")
        self.assertIn("group != cancelled", drain)
        self.assertIn("lastGroupCancelled", drain)
        tvar = _read(STMTVAR)
        cancel = _method_body(tvar, "public boolean cancelWatch(Fiber f, long token) {")
        self.assertIn("watchers.peekFirst()", cancel)

    @unittest.skipIf(not _git_available(), ".git absent: no pre-change oracle")
    def test_absent_pre_change(self):
        old_txn = _head_source(STMTXN)
        old_tvar = _head_source(STMTVAR)
        for marker in ("publishWriteFused", "postPairWakesCommitted", "B3 Fused Census",
                       "readTVar# of null TVar", "postPairWakesCommitted",
                       "B3 cold outline", "B3: fused census publication"):
            self.assertNotIn(marker, old_txn, f"B3 marker already present pre-change: {marker}")
            self.assertNotIn(marker, old_tvar, f"B3 marker already present pre-change: {marker}")
        # The new behavioral check itself cannot exist pre-change.
        self.assertTrue(CHECK.is_file(), "PerfStmTxnB3Check.java absent")
        self.assertIn("stm-contended-bank-opt-b3-cases", _read(CHECK))

    def test_b3_check_runs_green(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.PerfStmTxnB3Check")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-contended-bank-opt-b3-cases 40", proc.stdout)


class B3Positive(unittest.TestCase):
    """Valid inputs keep working: conservation, coordination, retained checks."""

    def test_b3_check_positive_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.PerfStmTxnB3Check")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok b3: single 2tvar transfer commits",
                    "ok b3: 4-thread ring joins",
                    "ok b3: 4-thread ring conserves",
                    "ok b3: abort ratio bounded",
                    "ok b3: versions increase monotonically",
                    "ok b3: pooled small-txn zero heap allocation",
                    "ok b3: pooled writes visible",
                    "ok b3: fresh-vs-pooled outcomes identical",
                    "ok b3: pooled allocates less than fresh",
                    "ok b3: pooled not slower than fresh",
                    "ok b3: read-only 1tvar commits",
                    "ok b3: read-only 2tvar commits",
                    "ok b3: 1tvar write commits",
                    "ok b3: 10tvar commit conserves",
                    "ok b3: orelse picks live branch",
                    "ok b3: orelse published value",
                    "ok b3: orelse both-retry parks",
                    "ok b3: catchstm child merges and commits",
                    "ok b3: single retry parks",
                    "ok b3: funding commit commits",
                    "ok b3: waiter edge awoke",
                    "ok b3: first waiter parks",
                    "ok b3: second waiter parks",
                    "ok b3: funder commits",
                    "ok b3: both waiters awoke",
                    "ok b3: funded value visible",
                    "ok b3: 3tvar retry parks",
                    "ok b3: 3tvar funding commits",
                    "ok b3: 3tvar waiter awoke"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_stm_mvar_checks_stay_green(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmContendedBankOptB2Check",
                      "ghcjvm.rts.StmContendedBankOptCheck",
                      "ghcjvm.rts.Slot5StmContendedBankSub2xCheck",
                      "ghcjvm.rts.StmOrElseRetryLitmusCheck",
                      "ghcjvm.rts.StmMultiTVarRetryCheck",
                      "ghcjvm.rts.StmRetryCancelRaceCheck",
                      "ghcjvm.rts.StmFusedPublishCheck",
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
        for path in (STMTXN, STMTVAR):
            current = [line for line in _read(path).splitlines()
                       if any(t in line for t in tokens)]
            if not _git_available():
                self.skipTest(".git absent: no pre-change oracle")
            old = [line for line in _head_source(path).splitlines()
                   if any(t in line for t in tokens)]
            with self.subTest(path=path.name):
                self.assertEqual(current, old,
                                 "b3 must add no benchmark-name lines")


class B3Negative(unittest.TestCase):
    """Refusals and races fail closed: stale aborts, no residue, no new flags."""

    def test_b3_check_negative_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.PerfStmTxnB3Check")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok b3: stale pair aborts",
                    "ok b3: stale pair publishes nothing",
                    "ok b3: stale pair retains no locks",
                    "ok b3: doomed 3tvar aborts",
                    "ok b3: doomed 3tvar rolls back everything",
                    "ok b3: stale child does not merge",
                    "ok b3: parent log intact after nested failure",
                    "ok b3: parent commits after nested failure",
                    "ok b3: empty retry aborts",
                    "ok b3: null read fails closed",
                    "ok b3: null write fails closed"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_no_new_flags(self):
        # Only files owned by this lane may change; in particular no new
        # system properties, env reads, or triad pins may appear anywhere
        # in the slice's added lines.
        if not _git_available():
            self.skipTest(".git absent: no pre-change oracle")
        proc = subprocess.run(
            ["git", "diff", "HEAD", "--"] + sorted(ALLOWED_OWNED),
            cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
        )
        for line in proc.stdout.splitlines():
            if line.startswith("+") and not line.startswith("+++"):
                for token in ("System.getProperty", "Boolean.getBoolean", "System.getenv"):
                    self.assertNotIn(token, line, f"new flag in added line: {line}")

    def test_flag_sprawl_stays_clean(self):
        proc = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"), "--check"],
            cwd=str(REPO), capture_output=True, text=True, timeout=300,
        )
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")


if __name__ == "__main__":
    unittest.main()
