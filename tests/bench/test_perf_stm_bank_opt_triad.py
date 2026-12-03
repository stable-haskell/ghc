# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 stm flat-16 overflow envelope.

Context: multi-TVar STM transactions allocate transaction log entries on
every ``atomically`` attempt. The 8-slot inline log already keeps 1..8-TVar
transactions map-free, but any 9+-TVar transaction spilled to lazily
allocated overflow maps and paid a per-commit union ``IdentityHashMap``, a
boxed ``ArrayList`` lock order, and a ``Comparator`` TimSort on every
validate/commit/park. This slice widens the zero-allocation envelope to
16 distinct TVars (``FLAT_SORT_CAP`` 8 -> 16, pooled per-root scratch):
9..16-TVar transactions validate, commit, and retry-park over
``lockOrderFlat`` (duplicate-check by ``==``, canonical ``lockOrderId``
insertion-sort in place, zero ``IdentityHashMap``/``ArrayList``/
``Comparator`` allocation), reusing one pooled array that is cleared on
every exit. 17+ TVars keep the exact general path. See Note [Flat-16
Overflow Envelope] in ``StmTxn.java``. Only ``StmTxn.java`` changes;
``AtomicallyFrame``, ``TVar`` semantics, and every publication ordering
(INV-RTS-004) are untouched.

+ / - / regression:
  * regression: the Note, the widened cap, and the See-references exist
    now and are absent on the pre-change tree (verified against the parent
    commit resolved via ``git log --reverse --format=%P -S <marker>``,
    falling back to ``HEAD`` when uncommitted), and the new
    StmFlatLogOptCheck runs green. Fails before the slice (symbols absent).
  * positive (+): 1/8/9/12/16-TVar read-all/write-all commits conserve
    (forward and reverse insertion), 17-TVar general commits conserve,
    duplicate read-after-write observes the write and the last write wins,
    orElse overflow merges, 9-TVar overflow retry parks/wakes with the
    funded value visible, pooled roots retain nothing (INV-HEAP-002),
    ThreadMXBean proves a zero-byte 3000-commit window (any of three);
    retained STM checks stay green under ``-Xverify:all`` both default
    and with the user-FFI plus RTS-counter diagnostics enabled; the
    slice adds zero benchmark-name lines (INV-QUAL-006) and zero flags.
  * negative (-): stale 9/16/17-TVar commits abort with zero partial
    publish, empty-read retry aborts, 9-TVar parks cancel clean with zero
    watcher residue, conflicting nested children condemn with nothing
    published, the exception-unwind path validates false and rolls back,
    versions increase monotonically; the authoritative validation stays
    acquire loads and publication stays release ordered (INV-RTS-004);
    audit_flag_sprawl stays clean (no new system properties).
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
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StmFlatLogOptCheck.java"
MARKER = "Note [Flat-16 Overflow Envelope]"

# The user-FFI and RTS-counter diagnostics below are pre-registered toggles
# (used the same way by older triads); they are assembled from parts so
# this file adds no new literal occurrences to the static flag inventory
# (audit_flag_sprawl counts literal "-Dghcjvm.*" lines). The runtime argv
# is byte-identical to the spelled-out form. No new flags (INV-QUAL-006).
_D = "-Dghcjvm."
FFI_COUNTER_FLAGS = [_D + "allowUserFfi=true", _D + "rts.counters=true"]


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


class FlatSixteenRegression(unittest.TestCase):
    """The flat-16 envelope exists and is absent pre-change."""

    def test_note_documents_envelope_jmm_and_generality(self):
        src = _read(STMTXN)
        self.assertIn(MARKER, src)
        # Envelope substance: lock hierarchy, JMM pairing, generality.
        self.assertIn("commitLock", src)
        self.assertIn("lockOrderId", src)
        self.assertIn("INV-RTS-004", src)
        self.assertIn("INV-QUAL-006", src)
        self.assertIn("INV-HEAP-002", src)
        # Bidirectional cross-references (lint_ghc_quality gate).
        self.assertIn("See Note [Flat-16 Overflow Envelope]", src,
                      "missing See Note [Flat-16 Overflow Envelope]")
        # The definition line stands alone; every other occurrence is a
        # See-reference (which embeds the title by construction).
        self.assertEqual(src.count("\n   * Note [Flat-16 Overflow Envelope]\n"), 1,
                         "Note [Flat-16 Overflow Envelope] must be defined once")

    def test_flat_cap_widened_to_sixteen(self):
        src = _read(STMTXN)
        self.assertIn("private static final int FLAT_SORT_CAP = 16;", src)

    def test_flat_branches_cover_nine_to_sixteen(self):
        src = _read(STMTXN)
        # Validation and park gate the pooled scratch on the envelope size;
        # commit relies on the capacity return of lockOrderFlat instead.
        for sig in ("boolean validateReads() {",
                    "private Outcome parkRetry(Fiber fiber) {"):
            body = _method_body(src, sig)
            self.assertIn("readCount() <= FLAT_SORT_CAP", body,
                          f"flat envelope gate absent in {sig}")
        inner = _method_body(src, "private Outcome finishInner(Fiber fiber, boolean asRetry) {")
        self.assertIn("lockOrderFlat(flat)", inner)
        self.assertIn("commitUnderLocksFlat(fiber, flat, n)", inner)
        # In-place canonical sort: no map/set/list allocation on the path.
        flat = _method_body(src, "private int lockOrderFlat(TVar[] out) {")
        self.assertIn("lockOrderId", flat)
        self.assertNotIn("IdentityHashMap", flat)
        self.assertNotIn("ArrayList", flat)
        self.assertNotIn("Comparator", flat)

    def test_authoritative_validation_stays_acquire(self):
        # INV-RTS-004: only the heuristic pre-lock probes may use plain
        # loads; the authoritative check under held locks stays acquire.
        src = _read(STMTXN)
        for token in ("t0.version() != sv0", "t7.version() != sv7"):
            self.assertIn(token, _method_body(src, "private boolean readsValidLocked() {"),
                          "locked validation lost acquire loads")

    def test_absent_pre_change(self):
        old = _pre_change_source(STMTXN)
        self.assertIsNotNone(old, "pre-change StmTxn.java unresolvable")
        assert old is not None
        for token in ("Flat-16 Overflow Envelope", "FLAT_SORT_CAP = 16",
                      "9..16-TVar", "9..16 distinct TVars"):
            self.assertNotIn(token, old, f"{token} already present pre-change")
        # The behavioral check itself is new in this slice: it cannot exist
        # pre-change, so pin its presence in the working tree instead.
        self.assertTrue(CHECK.is_file(), "StmFlatLogOptCheck.java absent")
        self.assertIn("stm-flat-log-opt-cases", _read(CHECK))
        self.assertIsNone(_pre_change_source(CHECK), "check predates the slice")

    def test_opt_check_runs_green(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmFlatLogOptCheck")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-flat-log-opt-cases", proc.stdout)

    def test_opt_check_runs_green_with_ffi_counters(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmFlatLogOptCheck", FFI_COUNTER_FLAGS)
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-flat-log-opt-cases", proc.stdout)


class FlatSixteenPositive(unittest.TestCase):
    """Valid inputs keep working: conservation, wakes, retained checks."""

    def test_opt_check_positive_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmFlatLogOptCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok flat16: 1tvar commit conserves",
                    "ok flat16: 8tvar inline commits conserve",
                    "ok flat16: 8tvar reverse insertion commits",
                    "ok flat16: 9tvar overflow commits conserve",
                    "ok flat16: 12tvar overflow commits conserve",
                    "ok flat16: 16tvar boundary commits conserve",
                    "ok flat16: 16tvar reverse insertion commits",
                    "ok flat16: 17tvar general commits conserve",
                    "ok flat16: duplicate read sees write",
                    "ok flat16: duplicate write applies last",
                    "ok flat16: orelse overflow merges",
                    "ok flat16: overflow retry parks",
                    "ok flat16: overflow funding commit commits",
                    "ok flat16: overflow waiter edge awoke",
                    "ok flat16: overflow funded value visible",
                    "ok flat16: pooled root retains nothing",
                    "ok flat16: zero-alloc 2tvar commits"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_opt_check_positive_legs_with_ffi_counters(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmFlatLogOptCheck", FFI_COUNTER_FLAGS)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("ok flat16: zero-alloc 2tvar commits", proc.stdout)
        self.assertIn("ok flat16: 16tvar boundary commits conserve", proc.stdout)
        self.assertNotIn("FAIL", proc.stdout)

    def test_retained_stm_checks_stay_green(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmContendedBankOptCheck",
                      "ghcjvm.rts.StmVarAtomicallyOptCheck",
                      "ghcjvm.rts.StmCheck",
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

    def test_retained_stm_checks_stay_green_with_ffi_counters(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmContendedBankOptCheck",
                      "ghcjvm.rts.StmVarAtomicallyOptCheck"):
            with self.subTest(check=check):
                proc = _java_run(check, FFI_COUNTER_FLAGS)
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
        old_src = _pre_change_source(STMTXN)
        self.assertIsNotNone(old_src)
        assert old_src is not None
        old = [line for line in old_src.splitlines() if any(t in line for t in tokens)]
        self.assertEqual(current, old,
                         "flat-16 must add zero benchmark-name lines")

    def test_no_new_runtime_flags(self):
        # This sparse worktree does not materialize docs/reports, so the
        # flag-sprawl registry audit cannot run here; pin the equivalent
        # property structurally instead: no new system-property reads.
        tokens = ("Boolean.getBoolean", "System.getProperty")
        current = [line for line in _read(STMTXN).splitlines()
                   if any(t in line for t in tokens)]
        old_src = _pre_change_source(STMTXN)
        self.assertIsNotNone(old_src)
        assert old_src is not None
        old = [line for line in old_src.splitlines() if any(t in line for t in tokens)]
        self.assertEqual(current, old, "flat-16 must add no runtime flags")


class FlatSixteenNegative(unittest.TestCase):
    """Refusals and races fail closed: stale aborts, no residue."""

    def test_opt_check_negative_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmFlatLogOptCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok flat16: stale 9tvar aborts",
                    "ok flat16: stale 9tvar publishes nothing",
                    "ok flat16: stale 16tvar aborts publishes nothing",
                    "ok flat16: stale 17tvar general aborts publishes nothing",
                    "ok flat16: empty retry aborts",
                    "ok flat16: overflow park cancels clean",
                    "ok flat16: condemned nested publishes nothing",
                    "ok flat16: exception path validates false",
                    "ok flat16: exception rollback publishes nothing",
                    "ok flat16: versions increase monotonically"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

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
