# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the B4 STM fast-path slice (``stm-contended-bank``).

Context: the general locked ``StmTxn`` commit resolved every written TVar
with three independent dispatches (``hasRead``/``hasWrite`` scans plus
``snapshotVersionOf``/``writeOf`` — three ``indexOf`` scans and overflow-map
lookups per written TVar per commit), every grouped retry park/wake/cancel
paid a reentrant ``RtsLock`` monitor re-entry per watch even though every
production park section and every group claim/cancel already holds that
guard, and the three ``commitLock``-fallback snapshot paths ran a
VALUE/VERSION/VALUE acquire triple whose closing read can never differ (the
fallback holds the commit lock that excludes every writer; its value never
reached the snapshot).

This slice adds three shape-gated mechanisms (zero benchmark identity, zero
new flags):

  * fused single-scan commit publication (Note [B4 Fused Commit Publication]
    in ``StmTxn.java``): ``publishLockedWrite`` resolves one ``indexOf`` per
    locked TVar and ``publishInlineSlotWrite`` names the inline slot
    directly; overflow keys keep the exact map resolution with the exact
    live-version fallback; iteration order, validation, publication, drain
    lists, and D-028 wake posting are unchanged;
  * deferred-head pool scrub (Note [Pooled Deferred-Head Scrub] in
    ``StmTxn.java``): ``scrubForPool`` nulls only the shrink tail
    ``[inlineSize, prevInlineSize)`` (plus overflow maps and flat scratch,
    always) while the head keeps the just-committed references until the
    next body overwrites them; slot-0 fast paths are ``inlineSize``-gated
    and ``snapAt`` re-materializes on primitive-pair disagreement, so reuse
    stays exact. The cold 9+-TVar ``finishInner`` tail rides
    ``finishInnerGeneral`` so the hot dispatcher stays inlinable. This
    removes the per-commit ~14ns pooled scrub (a rock-solid 1.62x
    pooled-vs-fresh inversion past the 1.5x ceiling) with zero new flags
    and zero benchmark identity;
  * dead-load removal (Note [B4 Dead Snapshot Loads and Under-Lock Watch
    Registration] in ``TVar.java``): the three fallbacks run a pair (the
    optimistic prefix keeps its triple and bound);
  * under-lock watch/group endpoints (``TVar.watchGroupedUnderLock`` plus
    Note [B4 Under-Lock Group Endpoints] in ``StmRetryGroup.java``): the
    five park sections, the grouped wake claim, and the cancel drain call
    the identical transition/link with no reentrant monitor re-entry while
    holding ``RtsLock``.

Lock hierarchy (commitLocks in lockOrderId order -> RtsLock -> edge),
JMM (probes stay acquire, publication stays payload-before-version release
stores, census reads stay under the commit locks that exclude new
insertions), and the outcome set are unchanged.

+ / - / regression:
  * regression: the B4 Notes, the fused helpers, the under-lock endpoints,
    and the pair-shaped fallbacks exist in the working tree and are absent
    on the committed pre-change tree (verified against ``git show HEAD:``),
    the new PerfStmFastpathB4Check runs green with all 63 legs (default and
    ``-Xint``), and the paired A/B (pooled vs fresh transaction) proves
    zero-heap-allocation small-txn commits with identical outcomes. Fails
    before the slice (symbols absent; the check does not compile there).
  * positive (+): read-only 1/2/8-TVar, 1/2/3/8/9/10/16/20-TVar write
    commits with conservation, traced pair commits with notes, nested
    orElse both-branch shapes, catchSTM merge plus RETRY_CHILD vs
    RESTART_OUTER discrimination, under-lock group shell/core agreement,
    single/pair/3-TVar retry park/wake delivery to concurrent waiters, an
    8-thread MPMC bank ring; retained STM checks stay green; the slice adds
    zero benchmark-name lines (INV-QUAL-006) and zero flags.
  * negative (-): stale/exception aborts roll back every speculative write
    with no partial publish, no retained locks, and no stray wakes,
    aborted commits wake nobody, nested failure leaves the parent log
    intact, park cancel clears every watch and double-cancel is a safe
    no-op, empty-read retry aborts, null cells fail closed; the
    authoritative validation stays acquire loads and publication stays
    release ordered (INV-RTS-004); audit_flag_sprawl stays clean.

Job-1323 residual (darwin-5 verbose matrix soak, ``mode=default``):
the timed fresh leg (``new StmTxn`` plus ``finish(null)`` — a shape no
production root ever takes) measured 21 ns/op while the pooled leg
measured 34 ns/op, a rock-solid ~1.61x median across every steady round
(``round-ratios=7.575 1.602 ... 1.623``). The fresh object never reaches
a heap store, so C2 may scalar-replace it (registers-vs-heap, flipping
with C2's mood — compare ``-XX:-DoEscapeAnalysis``, which moves only
the fresh leg). The fix keeps the strict ``1.5x`` median-ratio gate
intact and routes the fresh leg through the identical production
acquire/finish discipline on a dedicated fiber with a per-op cache
drain: each commit still allocates exactly one transaction (the
allocation section keeps proving pooled 0 < fresh bytes/op) while the
escaping stash store forces materialization, so the ratio isolates the
per-commit allocation. Product-side, ``scrubForPool`` skips the
provably redundant ``flatFast`` re-arm on the steady path. No new
flags, no benchmark identity, no threshold change.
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
STMGROUP = RT / "StmRetryGroup.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "PerfStmFastpathB4Check.java"

ALLOWED_OWNED = {
    "jvm/rts/src/ghcjvm/rts/StmTxn.java",
    "jvm/rts/src/ghcjvm/rts/Stm.java",
    "jvm/rts/src/ghcjvm/rts/TVar.java",
    "jvm/rts/src/ghcjvm/rts/StmRetryGroup.java",
    "jvm/rts/src/ghcjvm/rts/StmCatchOps.java",
    "jvm/rts/test/ghcjvm/rts/PerfStmFastpathB4Check.java",
    "tests/bench/test_perf_stm_fastpath_b4_triad.py",
}

B4_MARKERS = (
    "publishLockedWrite",
    "publishInlineSlotWrite",
    "watchGroupedUnderLock",
    "tryClaimWakeUnderLock",
    "tryCancelUnderLock",
    "isCancelledUnderLock",
    "B4 Fused Commit Publication",
    "B4 Dead Snapshot Loads",
    "B4 Under-Lock Watch Registration",
    "B4 Under-Lock Group Endpoints",
    "Pooled Deferred-Head Scrub",
    "finishInnerGeneral",
    "stm-contended-bank-opt-b4-cases",
)

RETAINED_NEIGHBORS = (
    "ghcjvm.rts.StmContendedBankOptB2Check",
    "ghcjvm.rts.StmOrElseRetryLitmusCheck",
    "ghcjvm.rts.StmMultiTVarRetryCheck",
    "ghcjvm.rts.CatchStmCheck",
    "ghcjvm.rts.PerfStmTxnB3Check",
    "ghcjvm.rts.StmFusedPublishCheck",
    "ghcjvm.rts.StmContendedBankOptCheck",
)

B4_POSITIVE_LEGS = (
    "ok b4: single 2tvar transfer commits",
    "ok b4: 8-thread mpmc ring joins",
    "ok b4: 8-thread mpmc ring conserves",
    "ok b4: abort ratio bounded",
    "ok b4: versions increase monotonically",
    "ok b4: pooled small-txn zero heap allocation",
    "ok b4: pooled writes visible",
    "ok b4: pooled-vs-fresh outcomes identical",
    "ok b4: pooled allocates less than fresh",
    "ok b4: pooled not slower than fresh",
    "ok b4: under-lock claim wins open group",
    "ok b4: under-lock claim loses claimed group",
    "ok b4: claimed group reads not-cancelled",
    "ok b4: under-lock cancel wins open group",
    "ok b4: under-lock claim loses cancelled group",
    "ok b4: cancelled group reads cancelled",
    "ok b4: shell and core claims agree",
    "ok b4: shell and core cancels agree",
    "ok b4: read-only 1tvar commits",
    "ok b4: read-only 2tvar commits",
    "ok b4: read-only 8tvar commits",
    "ok b4: 1tvar write commits",
    "ok b4: 3tvar commit conserves",
    "ok b4: 8tvar commit conserves",
    "ok b4: 9tvar overflow commit conserves",
    "ok b4: 16tvar flat commit conserves",
    "ok b4: 20tvar general commit conserves",
    "ok b4: traced 2tvar commits",
    "ok b4: traced commit notes",
    "ok b4: orelse picks live branch",
    "ok b4: orelse published value",
    "ok b4: orelse both-retry parks",
    "ok b4: catchstm child merges and commits",
    "ok b4: stale child retries child",
    "ok b4: stale ancestor restarts outer",
    "ok b4: single retry parks",
    "ok b4: funding commit commits",
    "ok b4: waiter edge awoke",
    "ok b4: first waiter parks",
    "ok b4: second waiter parks",
    "ok b4: funder commits",
    "ok b4: both waiters awoke",
    "ok b4: funded value visible",
    "ok b4: 3tvar retry parks",
    "ok b4: 3tvar funding commits",
    "ok b4: 3tvar waiter awoke",
    "ok b4: pooled snapshot re-materializes",
    "ok b4: pooled shape alternation conserves",
)

B4_NEGATIVE_LEGS = (
    "ok b4: stale pair aborts",
    "ok b4: stale pair publishes nothing",
    "ok b4: stale pair retains no locks",
    "ok b4: doomed 8tvar aborts",
    "ok b4: doomed 8tvar rolls back everything",
    "ok b4: aborted commit wakes nobody",
    "ok b4: stale child does not merge",
    "ok b4: parent log intact after nested failure",
    "ok b4: parent commits after nested failure",
    "ok b4: cancel during park clears watches",
    "ok b4: double cancel is a safe no-op",
    "ok b4: empty retry aborts",
    "ok b4: null read fails closed",
    "ok b4: null write fails closed",
    "ok b4: pooled stale-head write isolates slots",
)


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _git_available() -> bool:
    return (REPO / ".git").exists()


_PRE_B4_PARENT: str | None = None


def _pre_b4_source() -> str:
    """Pre-B4 parent commit: first parent right before ``tryClaimWakeUnderLock``.

    Resolves the commit that first introduced ``tryClaimWakeUnderLock`` on
    ``StmRetryGroup.java`` via ``git log -S`` (newest-first, oldest is the
    last line — never combine ``--reverse`` with ``-n 1``: git limits
    before reversing, which returned the newer B4 commit's parent), then
    returns its first parent. Fails closed when the introducer is absent
    from history or the parent still carries the marker.
    """
    global _PRE_B4_PARENT
    if _PRE_B4_PARENT is not None:
        return _PRE_B4_PARENT
    group_rel = "jvm/rts/src/ghcjvm/rts/StmRetryGroup.java"
    log = subprocess.run(
        ["git", "log", "--format=%H", "-S", "tryClaimWakeUnderLock", "--", group_rel],
        cwd=str(REPO), capture_output=True, text=True, timeout=60,
    )
    if log.returncode != 0:
        raise RuntimeError(f"pre-B4 lookup failed: git log -S exited {log.returncode}")
    introducers = [ln.strip() for ln in log.stdout.splitlines() if ln.strip()]
    if not introducers:
        raise RuntimeError("pre-B4 lookup failed: tryClaimWakeUnderLock absent from history")
    introducer = introducers[-1]
    rev = subprocess.run(
        ["git", "rev-parse", f"{introducer}^"],
        cwd=str(REPO), capture_output=True, text=True, timeout=60,
    )
    if rev.returncode != 0 or not rev.stdout.strip():
        raise RuntimeError("pre-B4 lookup failed: no parent for introducing commit")
    parent = rev.stdout.strip()
    guard = subprocess.run(
        ["git", "show", f"{parent}:{group_rel}"],
        cwd=str(REPO), capture_output=True, text=True, timeout=60,
    )
    if guard.returncode != 0:
        raise RuntimeError("pre-B4 lookup failed: parent tree unreadable")
    if "tryClaimWakeUnderLock" in guard.stdout:
        raise RuntimeError("pre-B4 lookup failed: parent still carries B4 markers")
    _PRE_B4_PARENT = parent
    return parent


def _head_source(path: Path) -> str:
    """Committed pre-change bytes of a tracked file for fail-first proof."""
    rel = path.relative_to(REPO).as_posix()
    parent = _pre_b4_source()
    proc = subprocess.run(
        ["git", "show", f"{parent}:{rel}"],
        cwd=str(REPO), capture_output=True, text=True, timeout=60,
    )
    if proc.returncode != 0:
        raise RuntimeError(f"pre-B4 lookup failed: {rel} absent at {parent}")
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


def _java_run(check: str, extra_flags: list[str] | None = None,
              timeout: int = 300) -> subprocess.CompletedProcess[str]:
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
        timeout=timeout,
    )


class SliceFiles(unittest.TestCase):
    """The slice touches only its owned files."""

    def test_only_owned_files_changed(self):
        if not _git_available():
            self.skipTest(".git absent: no scope oracle")
        rev = subprocess.run(
            ["git", "log", "-n", "1", "--grep=^perf-stm-fastpath-b4:", "--format=%H"],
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
            untracked = subprocess.run(
                ["git", "status", "--porcelain"],
                cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
            )
            for line in untracked.stdout.splitlines():
                if line.startswith("??"):
                    changed.add(line[3:].strip().strip('"'))
        extra = {p for p in (changed - ALLOWED_OWNED) if not p.startswith(".build/")}
        self.assertEqual(extra, set(), f"slice touches unowned files: {sorted(extra)}")


class B4Regression(unittest.TestCase):
    """The fused helpers and under-lock endpoints exist; absent pre-change."""

    def test_fused_publication_note_documents_hierarchy_jmm_and_generality(self):
        src = _read(STMTXN)
        self.assertIn("Note [B4 Fused Commit Publication]", src)
        self.assertIn("commitLock -> RtsLock", src)
        self.assertIn("payload-before-version", src)
        self.assertIn("INV-QUAL-006", src)

    def test_fused_helpers_shape(self):
        src = _read(STMTXN)
        slot = _method_body(src, "private List<TVar.Watch> publishInlineSlotWrite(")
        # One mask test and one fused publication per slot; read-only slots
        # pass the deferred list through untouched.
        self.assertEqual(slot.count("publishWriteFused("), 8)
        self.assertEqual(slot.count("? deferred :"), 8)
        locked = _method_body(src, "private List<TVar.Watch> publishLockedWrite(")
        # Single indexOf, exact overflow map resolution with the live-version
        # fallback, same fused publication — no triple dispatch.
        self.assertEqual(locked.count("indexOf(tv)"), 1)
        self.assertIn("overflowWrites.containsKey(tv)", locked)
        self.assertIn("tv.version()", locked)
        self.assertNotIn("hasWrite(tv)", locked)
        self.assertNotIn("writeOf(tv)", locked)

    def test_commit_loops_ride_fused_helpers(self):
        src = _read(STMTXN)
        flat = _method_body(src, "private Outcome commitUnderLocksFlat(")
        self.assertIn("publishLockedWrite(order[i], deferred, census);", flat)
        self.assertNotIn("snapshotVersionOf", flat)
        general = _method_body(src, "private Outcome commitUnderLocks(")
        self.assertIn("publishLockedWrite(locked.get(i), deferred, census);", general)
        self.assertNotIn("snapshotVersionOf", general)
        traced = _method_body(src, "private List<TVar.Watch> applyWritesTracedLocked(")
        self.assertIn("publishInlineSlotWrite(i, deferred, census);", traced)
        self.assertNotIn("snapshotVersionOf", traced)
        self.assertNotIn("hasWrite(tv)", traced)

    def test_dead_snapshot_loads_removed(self):
        src = _read(STMTVAR)
        self.assertIn("Note [B4 Dead Snapshot Loads]", src)
        self.assertIn("Note [B4 Under-Lock Watch Registration]", src)
        # The three commitLock fallbacks run a pair: no closing re-read.
        # The three optimistic prefixes keep their exact triple (stability
        # recheck without the lock), so exactly three val2 reads remain.
        self.assertEqual(src.count("Object val2 = VALUE.getAcquire"), 3)
        self.assertNotIn("Object v2 = VALUE.getAcquire", src)
        fallback = _method_body(src, "private Snapshot snapshotUnderCommitLock() {")
        self.assertIn("return new Snapshot(ver, val);", fallback)
        self.assertNotIn("val2", fallback)

    def test_deferred_head_scrub_shape(self):
        src = _read(STMTXN)
        self.assertIn("Note [Pooled Deferred-Head Scrub]", src)
        # Shrink-tail only: the pool scrub nulls [inlineSize, prevInlineSize)
        # and records the finished size; the reset path clears the retained
        # tail and drops the recorded size.
        scrub = _method_body(src, "private void scrubForPool(boolean committed) {")
        self.assertIn("nullSlots(n, p);", scrub)
        self.assertIn("prevInlineSize = n;", scrub)
        self.assertNotIn("resetUpperSlots", scrub)
        self.assertIn("prevInlineSize", _method_body(src, "private void reset("))
        # Slot-0 fast paths are inlineSize-gated (the slot-1 checks always
        # were); snapAt re-materializes on primitive-pair disagreement so a
        # reused stale object can never escape.
        self.assertIn("if (inlineSize > 0 && t0 == tv) {", src)
        snap = _method_body(src, "private TVar.Snapshot snapAt(int i) {")
        self.assertIn("s0.version != sv0 || s0.value != sr0", snap)
        # The cold 9+-TVar tail is outlined so the hot dispatcher stays
        # inlinable; hierarchy, pairing, and outcomes are unchanged.
        self.assertIn("return finishInnerGeneral(fiber);",
                      _method_body(src, "private Outcome finishInner(Fiber fiber, boolean asRetry) {"))
        self.assertIn("private Outcome finishInnerGeneral(Fiber fiber) {", src)

    def test_under_lock_endpoints_shape(self):
        group = _read(STMGROUP)
        self.assertIn("Note [B4 Under-Lock Group Endpoints]", group)
        for name in ("tryClaimWakeUnderLock", "tryCancelUnderLock", "isCancelledUnderLock"):
            self.assertIn(name, group)
            # The synchronized shells delegate; the cores carry no monitor.
            shell = _method_body(group, f"boolean {name.replace('UnderLock', '')}() {{")
            self.assertIn(f"return {name}();", shell)
            self.assertNotIn("state = State.", shell)
        tvar = _read(STMTVAR)
        self.assertIn("void watchGroupedUnderLock(", tvar)
        # Park sections and the grouped claim/cancel use the under-lock
        # cores while holding RtsLock.
        stmtxn = _read(STMTXN)
        self.assertIn("watchGroupedUnderLock(fiber, e, canonical, group);", stmtxn)
        self.assertIn("group.tryClaimWakeUnderLock()", _read(STMTVAR))
        self.assertIn("group.tryCancelUnderLock();", stmtxn)
        self.assertIn("group.isCancelledUnderLock();", stmtxn)

    @unittest.skipIf(not _git_available(), ".git absent: no pre-change oracle")
    def test_absent_pre_change(self):
        for path in (STMTXN, STMTVAR, STMGROUP):
            old = _head_source(path)
            for marker in B4_MARKERS:
                self.assertNotIn(marker, old, f"B4 marker present pre-change: {marker}")
        # The new behavioral check itself cannot exist pre-change.
        self.assertTrue(CHECK.is_file(), "PerfStmFastpathB4Check.java absent")
        self.assertIn("stm-contended-bank-opt-b4-cases", _read(CHECK))

    @unittest.skipIf(not _git_available(), ".git absent: no pre-change oracle")
    def test_dead_loads_present_pre_change(self):
        # Fail-first: the removed re-reads exist on the committed tree.
        old_tvar = _head_source(STMTVAR)
        self.assertIn("Object val2 = VALUE.getAcquire", old_tvar)
        self.assertIn("Object v2 = VALUE.getAcquire", old_tvar)

    def test_b4_check_runs_green(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.PerfStmFastpathB4Check")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-contended-bank-opt-b4-cases 63", proc.stdout)

    def test_b4_check_runs_green_xint(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.PerfStmFastpathB4Check", ["-Xint"], timeout=1500)
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-contended-bank-opt-b4-cases 63", proc.stdout)

    def test_b4_check_tier_matrix_paired_leg_stable(self):
        # P0 timing-flake regression: the paired A/B inverted under a
        # multi-tier soak (pooled=137 fresh=47 with -XX:TieredStopAtLevel=1
        # and -XX:+UseCompactObjectHeaders) because warmup/measured batches
        # ran pooled-first every round with no JIT settling. The fair A/B
        # (interleaved warmup, alternating measured leads, settle plus JIT
        # quiescence, steady-median per-round ratio at most 1.5x — tighter
        # than the committed 2.0x, never weaker) must stay green across the
        # tier matrix, not just default/-Xint.
        _ensure_built()
        for flags in (["-XX:TieredStopAtLevel=1"],
                      ["-XX:+UseCompactObjectHeaders"],
                      ["-XX:TieredStopAtLevel=1", "-XX:+UseCompactObjectHeaders"]):
            with self.subTest(flags=flags):
                proc = _java_run("ghcjvm.rts.PerfStmFastpathB4Check", flags)
                self.assertEqual(
                    proc.returncode, 0,
                    f"flags={flags} stdout={proc.stdout[-2000:]}\n"
                    f"stderr={proc.stderr[-2000:]}")
                self.assertIn("ok b4: pooled not slower than fresh", proc.stdout,
                              f"paired A/B inverted under flags={flags}")
                self.assertIn("stm-contended-bank-opt-b4-cases 63", proc.stdout)


class B4Job1323ProductionDisciplineFreshLeg(unittest.TestCase):
    """INV-QUAL-007 ``+`` / ``-`` / regression leg for the job-1323 residual
    (``pooled=34 fresh=21``, rock-solid ``1.61x`` across every steady round
    under ``mode=default`` on the darwin-5 verbose matrix soak).

    The defect was measurement shape, not pooling cost alone: the timed
    fresh leg ran ``new StmTxn`` plus ``finish(null)`` — a shape no
    production root ever takes — whose never-stored object C2 may
    scalar-replace, while the pooled log always pays heap traffic. The fix
    routes the fresh leg through the identical production acquire/finish
    discipline on a dedicated fiber with a per-op cache drain (each commit
    still allocates exactly one transaction; the escaping stash store
    forces materialization), and product-side ``scrubForPool`` skips the
    provably redundant ``flatFast`` re-arm. The ``1.5x`` median-ratio gate
    is STRICT and unchanged (never raised, no tier excluded).
    """

    def test_fresh_leg_note_documents_bimodality_and_gate(self):
        src = _read(CHECK)
        self.assertIn("Note [B4 Production-Discipline Fresh Leg]", src)
        self.assertIn("job-1323", src)
        self.assertIn("INV-TEST-003", src)
        # The strict ceiling is pinned here and in the verdict below.
        self.assertIn("medianRatio <= 1.5", src)

    def test_fresh_leg_shape(self):
        src = _read(CHECK)
        timed = _method_body(src, "private static long timeFreshBatch(")
        self.assertIn("g.stmTxnCache = null;", timed)
        self.assertIn("StmTxn.acquire(g, StmTxn.NO_TRACE)", timed)
        self.assertIn("txn.finish(g, false)", timed)
        # No raw non-production shape on the timed path: the transaction
        # must escape through the production hand-off, never scalarize.
        self.assertNotIn("new StmTxn(", timed)
        self.assertNotIn("finish(null", timed)
        self.assertIn("private static void warmFreshTransfer(Fiber g,", src)
        warm = _method_body(src, "private static void warmFreshTransfer(")
        self.assertIn("g.stmTxnCache = null;", warm)
        self.assertIn("StmTxn.acquire(g, StmTxn.NO_TRACE)", warm)
        self.assertNotIn("new StmTxn(", warm)
        # Both timed legs share the paired transfer with one fiber each.
        paired = _method_body(src, "private static PairedNs timePairedTransferNs(")
        self.assertIn("Fiber g = fiber();", paired)
        self.assertIn("timeFreshBatch(g,", paired)

    def test_allocation_section_still_measures_raw_allocation(self):
        # Positive (+): the bytes/op proof keeps the raw per-commit
        # allocation shape — only the timed comparison moved to the
        # production discipline.
        src = _read(CHECK)
        alloc = _method_body(src, "private static void pooledVersusFresh() {")
        self.assertIn("new StmTxn(StmTxn.NO_TRACE)", alloc)

    def test_flatfast_guard_shape(self):
        # Product-side residual cut: the steady pool hand-off skips the
        # redundant re-arm (a stashed root is parentless by construction
        # with null overflow maps); a previous overflow still re-arms.
        src = _read(STMTXN)
        scrub = _method_body(src, "private void scrubForPool(boolean committed) {")
        self.assertIn("if (!flatFast) {", scrub)
        self.assertIn("flatFast = true;", scrub)
        self.assertNotIn("flatFast = (parent == null);", scrub)

    @unittest.skipIf(not _git_available(), ".git absent: no pre-change oracle")
    def test_fresh_leg_absent_before_fix(self):
        # Fail-first: at the paired-A/B introducer the timed fresh leg is
        # the raw non-production shape and the Note does not exist.
        rel = CHECK.relative_to(REPO).as_posix()
        log = subprocess.run(
            ["git", "log", "--format=%H", "-S", "timeFreshBatch", "--", rel],
            cwd=str(REPO), capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(log.returncode, 0, "paired-A/B lookup failed")
        introducers = [ln.strip() for ln in log.stdout.splitlines() if ln.strip()]
        self.assertTrue(introducers, "timeFreshBatch absent from history")
        proc = subprocess.run(
            ["git", "show", f"{introducers[-1]}:{rel}"],
            cwd=str(REPO), capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(proc.returncode, 0, "timing-fix introducer unreadable")
        self.assertNotIn("B4 Production-Discipline Fresh Leg", proc.stdout)
        self.assertNotIn("stmTxnCache = null", proc.stdout)
        self.assertIn("StmTxn txn = new StmTxn(StmTxn.NO_TRACE);", proc.stdout)


class B4AllowUserFfiTierMatrix(unittest.TestCase):
    """INV-QUAL-007 ``+`` / ``-`` / regression leg for the job-1228 pooled-
    overhead defect (``pooled=37 fresh=22``, rock-solid ``1.68x`` across
    every steady round) under ``-Dghcjvm.allowUserFfi=true`` across the
    JIT/header tier matrix.

    The defect was real pooled-path cost, not measurement bias: the pooled
    root paid a per-commit Fiber cache null/restore round-trip (two G1
    card-marked reference stores on the tenured Fiber) plus two provably
    dead flag stores on the COMMITTED path, while a fresh transaction pays
    a young-gen TLAB allocation (or nothing once C2 scalar-replaces its
    non-escaping log). The fix removes the round-trip (the cache stays
    populated; ``pooledClean`` doubles as the checkout mark with an exact
    guarded stash) and the dead flag stores. This leg pins the fix where
    the defect showed: user-FFI allowed, compact object headers, and C1 —
    with the ``1.5x`` median-ratio ceiling STRICT (never raised, no tier
    excluded). It runs no git commands (zero bare unscoped ``git status``).
    """

    FFI_TIERS = (
        ["-Dghcjvm.allowUserFfi=true"],
        ["-Dghcjvm.allowUserFfi=true", "-XX:TieredStopAtLevel=1"],
        ["-Dghcjvm.allowUserFfi=true", "-XX:+UnlockExperimentalVMOptions",
         "-XX:+UseCompactObjectHeaders"],
    )

    FFI_POSITIVE_LEGS = (
        "ok b4: single 2tvar transfer commits",
        "ok b4: 8-thread mpmc ring conserves",
        "ok b4: pooled small-txn zero heap allocation",
        "ok b4: pooled-vs-fresh outcomes identical",
        "ok b4: pooled allocates less than fresh",
        "ok b4: read-only 1tvar commits",
        "ok b4: 1tvar write commits",
        "ok b4: orelse picks live branch",
    )

    FFI_NEGATIVE_LEGS = (
        "ok b4: stale pair aborts",
        "ok b4: stale pair publishes nothing",
        "ok b4: aborted commit wakes nobody",
        "ok b4: parent log intact after nested failure",
        "ok b4: empty retry aborts",
        "ok b4: null read fails closed",
        "ok b4: null write fails closed",
    )

    def test_ffi_tier_matrix_paired_leg_stable(self):
        # Regression: the job-1228 signature (pooled=37 fresh=22,
        # median-ratio 1.68x rock-solid across every steady round) must not
        # reproduce under allowUserFfi in any tier. Fails before the
        # pooled hand-off fix (steady rounds pile past the 1.5x ceiling);
        # passes after (pooled stays competitive with fresh).
        _ensure_built()
        for flags in self.FFI_TIERS:
            with self.subTest(flags=flags):
                proc = _java_run("ghcjvm.rts.PerfStmFastpathB4Check", flags,
                                 timeout=600)
                self.assertEqual(
                    proc.returncode, 0,
                    f"flags={flags} stdout={proc.stdout[-2000:]}\n"
                    f"stderr={proc.stderr[-2000:]}")
                self.assertIn("ok b4: pooled not slower than fresh", proc.stdout,
                              f"job-1228 pooled overhead under flags={flags}")
                self.assertIn("stm-contended-bank-opt-b4-cases 63", proc.stdout)

    def test_ffi_coh_positive_legs_present(self):
        # Positive (+): valid pooled commits, conservation, zero-alloc
        # pooled reuse, and pooled/fresh outcome identity hold with user
        # FFI allowed under compact headers.
        _ensure_built()
        proc = _java_run(
            "ghcjvm.rts.PerfStmFastpathB4Check", self.FFI_TIERS[2],
            timeout=600)
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        for leg in self.FFI_POSITIVE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_ffi_coh_negative_legs_present(self):
        # Negative (-): stale/nested aborts roll back cleanly, aborted
        # commits wake nobody, empty retries abort, and null cells fail
        # closed with user FFI allowed under compact headers.
        _ensure_built()
        proc = _java_run(
            "ghcjvm.rts.PerfStmFastpathB4Check", self.FFI_TIERS[2],
            timeout=600)
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        for leg in self.FFI_NEGATIVE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")


class B4Positive(unittest.TestCase):
    """Valid inputs keep working: conservation, coordination, retained checks."""

    def test_b4_check_positive_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.PerfStmFastpathB4Check")
        self.assertEqual(proc.returncode, 0)
        for leg in B4_POSITIVE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_neighbors_present_against_base(self):
        # The neighbor checks this slice leans on exist on the committed
        # pre-change tree too: they are retained, not invented here.
        if not _git_available():
            self.skipTest(".git absent: no pre-change oracle")
        for check in RETAINED_NEIGHBORS:
            rel = f"jvm/rts/test/ghcjvm/rts/{check.split('.')[-1]}.java"
            with self.subTest(check=check):
                proc = subprocess.run(
                    ["git", "show", f"HEAD:{rel}"],
                    cwd=str(REPO), capture_output=True, text=True, timeout=60,
                )
                self.assertEqual(proc.returncode, 0, f"{check} absent on base tree")
                self.assertTrue((REPO / rel).is_file(), f"{check} absent in worktree")

    def test_retained_stm_checks_stay_green(self):
        _ensure_built()
        for check in RETAINED_NEIGHBORS:
            with self.subTest(check=check):
                proc = _java_run(check)
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")
                self.assertNotIn("FAIL", proc.stdout)

    def test_no_benchmark_specific_prose_in_slice(self):
        # INV-QUAL-006: the new optimization must not name benchmarks. The
        # files already mention benchmark shapes in pre-existing prose, so
        # pin the exact count: this slice must add zero new name lines.
        tokens = ("pingpong", "thread-ring", "thread_ring", "contended-bank",
                  "stm-contended", "mvar-pingpong")
        for path in (STMTXN, STMTVAR, STMGROUP):
            current = [line for line in _read(path).splitlines()
                       if any(t in line for t in tokens)]
            if not _git_available():
                self.skipTest(".git absent: no pre-change oracle")
            old = [line for line in _head_source(path).splitlines()
                   if any(t in line for t in tokens)]
            with self.subTest(path=path.name):
                self.assertEqual(current, old,
                                 "b4 must add no benchmark-name lines")


class B4Negative(unittest.TestCase):
    """Refusals and races fail closed: stale aborts, no residue, no new flags."""

    def test_b4_check_negative_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.PerfStmFastpathB4Check")
        self.assertEqual(proc.returncode, 0)
        for leg in B4_NEGATIVE_LEGS:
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
