# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the two-slot direct STM log access fusion.

Context: every 1-2 TVar ``StmTxn`` read/write previously paid the shared
8-way log dispatch (``indexOf`` 149B, ``snapValAt``/``writeAt`` 84B,
``setWriteAt`` 192B, ``appendSlotFast`` 208B — all observed refusing
cold/tier-1 callers in ``-XX:+PrintInlining`` while HotSpot
``MaxInlineSize=35`` admits only heat-qualified callers up to
``FreqInlineSize=325B``), and every 1/2-TVar production commit paid the
speculative pre-lock staleness scan plus its switchpoint-gate call even
though the dedicated entries probe under their own acquisition
discipline. This slice adds 1-2 TVar direct-slot read/write entries
(``readSmall2``/``writeSmall2`` with slot-indexed snapshot appends, no
shared-switch dispatch) and moves the dedicated 1/2-TVar commit entries
ahead of the heuristic-only pre-scan (which stays on the general path).
See Note [Two-Slot Direct Log Access] in ``TVar.java`` and Note
[Dedicated-Entry Pre-Scan Exemption] in ``StmTxn.java`` for the lock
hierarchy (commitLocks -> RtsLock -> edge, unchanged), the JMM argument,
and the generality case.

+ / - / regression:
  * regression: both Notes, the two-slot entries, the slot-indexed
    appends, and the commit reorder exist in the working tree and are
    absent on the pre-change tree (verified against ``git show HEAD:``),
    and the new StmTwoSlotOptCheck runs green. Fails before the slice
    (symbols absent).
  * positive (+): fused-slot transfer conservation (single, 1-TVar,
    write-miss, read-after-write, 3-TVar fallthrough, reverse insertion,
    4-thread ring), orElse live-branch commit, catchSTM merge,
    retry park/wake delivery, zero-alloc fused commits; retained STM
    checks stay green; the slice adds zero benchmark-name lines
    (INV-QUAL-006) and zero flags.
  * negative (-): stale commits abort with zero partial publish and free
    locks (pair on free locks, single, pair with held second lock),
    empty-read retry aborts, conflicting nested children condemn with
    nothing published, park-cancel leaves zero watcher residue, version
    monotonicity holds; the authoritative validation stays acquire
    loads and publication stays release ordered (INV-RTS-004);
    audit_flag_sprawl stays clean (no new flags).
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
TVAR = RT / "TVar.java"
CHECK = REPO / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StmTwoSlotOptCheck.java"

NOTE_SLOTS = "Note [Two-Slot Direct Log Access]"
NOTE_SCAN = "Note [Dedicated-Entry Pre-Scan Exemption]"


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
        if proc.returncode == 0 and "readSmall2" not in proc.stdout:
            return proc.stdout
    parent = subprocess.run(
        ["git", "log", "--format=%P", "-n", "1", "--", rel],
        cwd=str(REPO), capture_output=True, text=True, timeout=60,
    )
    parent = parent.stdout.strip().split()[0] if parent.returncode == 0 and parent.stdout.strip() else "HEAD"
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
         "-Xmx384m", "-XX:ActiveProcessorCount=4", "-cp", cp, check],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=300,
    )


XINT_FLAGS = ["-Xint", "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true"]


class TwoSlotRegression(unittest.TestCase):
    """The fused entries and the reorder exist and are absent pre-change."""

    def test_slot_note_documents_semantics_jmm_and_generality(self):
        src = _read(TVAR)
        self.assertIn(NOTE_SLOTS, src)
        # Same triple, same bound, same fallback; JMM and generality substance.
        self.assertIn("SNAPSHOT_OPTIMISTIC_TRIPLES", src)
        self.assertIn("commitLock", src)
        self.assertIn("INV-QUAL-006", src)
        # StmTxn cites the TVar-owned Note; no same-file duplicate.
        tsrc = _read(STMTXN)
        self.assertIn("See Note [Two-Slot Direct Log Access] in {@link TVar}", tsrc)
        self.assertNotIn("/*\n   * Note [Two-Slot Direct Log Access]", tsrc)

    def test_scan_note_documents_exemption(self):
        src = _read(STMTXN)
        self.assertIn(NOTE_SCAN, src)
        self.assertIn("INV-QUAL-006", src)
        self.assertIn("INV-RTS-004", src)
        self.assertIn("finishInline1", src)
        self.assertIn("finishInline2", src)

    def test_read_small_shape(self):
        src = _read(STMTXN)
        body = _method_body(src, "private Object readSmall2(TVar tv) {")
        # Direct two-slot probe, direct slot fields, no shared dispatch.
        self.assertIn("t0 == tv", body)
        self.assertIn("t1 == tv", body)
        self.assertIn("(writeMask & 1) != 0 ? w0 : sr0", body)
        self.assertIn("(writeMask & 2) != 0 ? w1 : sr1", body)
        self.assertIn("appendSnapshotIntoSmall(this, j)", body)
        self.assertNotIn("indexOf(tv)", body)
        self.assertNotIn("snapValAt", body)
        # Miss on a full 2-slot log falls through to the general body.
        self.assertIn("readFlatGeneral(tv)", body)

    def test_write_small_shape(self):
        src = _read(STMTXN)
        body = _method_body(src, "private boolean writeSmall2(TVar tv, Object value) {")
        self.assertIn("w0 = value;", body)
        self.assertIn("writeMask |= 1;", body)
        self.assertIn("w1 = value;", body)
        self.assertIn("writeMask |= 2;", body)
        self.assertIn("appendSnapshotIntoSmall(this, j)", body)
        self.assertNotIn("indexOf(tv)", body)
        self.assertNotIn("setWriteAt", body)
        # Miss on a full 2-slot log reports false for the overflow tail.
        self.assertIn("return false;", body)

    def test_slot_append_shape(self):
        tsrc = _read(TVAR)
        body = _method_body(tsrc, "void appendSnapshotIntoSmall(StmTxn txn, int slot) {")
        # Exact triple loop, same bound, cold outline fallback, slot-indexed store.
        self.assertIn("VALUE.getAcquire(this)", body)
        self.assertIn("VERSION.getAcquire(this)", body)
        self.assertIn("SNAPSHOT_OPTIMISTIC_TRIPLES", body)
        self.assertIn("appendSnapshotIntoSmallLocked(txn, slot)", body)
        self.assertIn("txn.appendSlotSmall(slot, this, ver, val)", body)
        self.assertNotIn("appendSlotFast", body)

    def test_commit_reorder_shape(self):
        src = _read(STMTXN)
        body = _method_body(src, "private Outcome finishInline(Fiber fiber) {")
        # Dedicated 1/2-TVar entries precede the speculative scan; the scan
        # stays for the general path (3+-TVar/traced/overflow).
        i1 = body.index("return finishInline1();")
        i2 = body.index("return finishInline2();")
        scan = body.index("readsStalePlain()")
        general = body.index("return finishInlineGeneral(n);")
        self.assertLess(i1, scan)
        self.assertLess(i2, scan)
        self.assertLess(scan, general)

    def test_authoritative_validation_stays_acquire(self):
        # INV-RTS-004: the authoritative check under the held ordered pair
        # must stay acquire loads; only the heuristic probes use plain loads.
        src = _read(STMTXN)
        body = _method_body(src, "private List<MessageWakeup> finishInline2Locked() {")
        self.assertIn("t0.version() != sv0 || t1.version() != sv1", body)

    @unittest.skipIf(not _git_available(), ".git absent: no pre-change oracle")
    def test_absent_pre_change(self):
        old_txn = _head_source(STMTXN)
        self.assertNotIn(NOTE_SCAN, old_txn)
        self.assertNotIn("readSmall2", old_txn)
        self.assertNotIn("Two-Slot Direct Log Access", old_txn)
        old_tvar = _head_source(TVAR)
        self.assertNotIn(NOTE_SLOTS, old_tvar)
        self.assertNotIn("appendSnapshotIntoSmall", old_tvar)
        # The new behavioral check itself is new (untracked pre-change).
        self.assertTrue(CHECK.is_file(), "StmTwoSlotOptCheck.java absent")
        self.assertIn("stm-twoslot-opt-cases", _read(CHECK))

    def test_opt_check_runs_green(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmTwoSlotOptCheck")
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-twoslot-opt-cases 31", proc.stdout)

    def test_opt_check_runs_green_xint_counters(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmTwoSlotOptCheck", XINT_FLAGS)
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("stm-twoslot-opt-cases 31", proc.stdout)


class TwoSlotPositive(unittest.TestCase):
    """Valid inputs keep working: conservation, coordination, retained checks."""

    def test_opt_check_positive_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmTwoSlotOptCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok twoslot: 2tvar transfer commits",
                    "ok twoslot: 1tvar commits",
                    "ok twoslot: write-miss commits",
                    "ok twoslot: read-after-write sees write",
                    "ok twoslot: 3tvar falls through and conserves",
                    "ok twoslot: reverse insertion commits",
                    "ok twoslot: 4-thread ring joins",
                    "ok twoslot: 4-thread ring conserves",
                    "ok twoslot: orelse picks live branch",
                    "ok twoslot: orelse published value",
                    "ok twoslot: catchstm child merges",
                    "ok twoslot: catchstm merged writes visible",
                    "ok twoslot: retry parks",
                    "ok twoslot: funding commit commits",
                    "ok twoslot: waiter edge awoke",
                    "ok twoslot: funded value visible",
                    "ok twoslot: zero-alloc commits"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_retained_stm_checks_stay_green(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmContendedBankOptCheck",
                      "ghcjvm.rts.StmFlatLogOptCheck",
                      "ghcjvm.rts.StmVarAtomicallyOptCheck"):
            with self.subTest(check=check):
                proc = _java_run(check)
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")
                self.assertNotIn("FAIL", proc.stdout)

    def test_retained_stm_checks_stay_green_xint_counters(self):
        _ensure_built()
        for check in ("ghcjvm.rts.StmContendedBankOptCheck",
                      "ghcjvm.rts.StmFlatLogOptCheck",
                      "ghcjvm.rts.StmVarAtomicallyOptCheck"):
            with self.subTest(check=check):
                proc = _java_run(check, XINT_FLAGS)
                self.assertEqual(proc.returncode, 0,
                                 f"{check} stdout={proc.stdout[-1500:]}\nstderr={proc.stderr[-1500:]}")
                self.assertNotIn("FAIL", proc.stdout)

    def test_no_benchmark_specific_prose_in_slice(self):
        # INV-QUAL-006: the new optimization must not name benchmarks. The
        # files already mention benchmark shapes in pre-existing prose, so
        # pin the exact count: this slice must add zero new name lines.
        tokens = ("pingpong", "thread-ring", "thread_ring", "contended-bank",
                  "stm-contended", "mvar-pingpong")
        current = [line for line in _read(STMTXN).splitlines()
                   if any(t in line for t in tokens)]
        current_tv = [line for line in _read(TVAR).splitlines()
                      if any(t in line for t in tokens)]
        if not _git_available():
            self.skipTest(".git absent: no pre-change oracle")
        old = [line for line in _head_source(STMTXN).splitlines()
               if any(t in line for t in tokens)]
        old_tv = [line for line in _head_source(TVAR).splitlines()
                  if any(t in line for t in tokens)]
        # Subset (not equality): rewording or removing a pre-existing
        # mention is fine; adding a new benchmark-name line is not.
        for line in current:
            self.assertIn(line, old,
                          f"new benchmark-name line in StmTxn: {line!r}")
        for line in current_tv:
            self.assertIn(line, old_tv,
                          f"new benchmark-name line in TVar: {line!r}")


class TwoSlotNegative(unittest.TestCase):
    """Refusals and races fail closed: stale aborts, no residue, no new flags."""

    def test_opt_check_negative_legs(self):
        _ensure_built()
        proc = _java_run("ghcjvm.rts.StmTwoSlotOptCheck")
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok twoslot: stale pair aborts",
                    "ok twoslot: stale pair publishes nothing",
                    "ok twoslot: stale pair releases both locks",
                    "ok twoslot: stale single aborts",
                    "ok twoslot: stale single publishes nothing",
                    "ok twoslot: stale single releases lock",
                    "ok twoslot: stale pair with held second aborts",
                    "ok twoslot: held-second abort publishes nothing",
                    "ok twoslot: held-second abort releases first",
                    "ok twoslot: empty retry aborts",
                    "ok twoslot: conflicting child condemned",
                    "ok twoslot: conflict publishes nothing",
                    "ok twoslot: park then cancel leaves no residue",
                    "ok twoslot: versions increase monotonically"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_no_new_flags(self):
        # Only files owned by this lane may change; in particular no new
        # system properties or triad pins may appear anywhere in the slice.
        for src, sig in ((STMTXN, "private Object readSmall2(TVar tv) {"),
                         (STMTXN, "private boolean writeSmall2(TVar tv, Object value) {"),
                         (TVAR, "void appendSnapshotIntoSmall(StmTxn txn, int slot) {")):
            body = _method_body(_read(src), sig)
            self.assertNotIn("System.getProperty", body)
            self.assertNotIn("Boolean.getBoolean", body)
        txn = _read(STMTXN)
        finish = _method_body(txn, "private Outcome finishInline(Fiber fiber) {")
        self.assertNotIn("System.getProperty", finish)
        self.assertNotIn("Boolean.getBoolean", finish)

    def test_no_new_sysprops_in_slice(self):
        # No getProperty/Boolean.getBoolean additions in either owned file.
        if not _git_available():
            self.skipTest(".git absent: no pre-change oracle")
        for path in (STMTXN, TVAR):
            current = _read(path).count("getProperty") + _read(path).count("getBoolean")
            old_text = _head_source(path)
            old = old_text.count("getProperty") + old_text.count("getBoolean")
            self.assertEqual(current, old, f"new flag reads in {path.name}")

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
