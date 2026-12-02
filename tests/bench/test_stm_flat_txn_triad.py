# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the flat-transaction direct-slot commit (Astra item 5b).

Profiling (``RtsCounters`` with ``ghcjvm.rts.counters=true`` plus a
throwaway multi-TVar microbenchmark over 1/2/4/8-TVar read-all/write-all
commit shapes): the multi-carrier flat commit (validate + ordered lock +
publish + unlock) is ~50-65% of a parentless transaction cycle for 4-8
TVars, log-build ~35-50%, ``AtomicallyFrame`` push/finish ~0%. The old
commit path re-dispatched the ``keyAt``/``snapVerAt``/``writeAt`` slot
switches on every access (the ordered selection in ``lockInlineN`` alone
paid ~n^2/2 dispatches). This slice names the inline slots directly
(``t0..t7``/``sv0..sv7``/``w0..w7``) in ``readsStalePlain``,
``readsValidLocked``, the ``finishInlineGeneral`` NO_TRACE publish loop,
and the ``lockInlineN``/``unlockInlineN`` pair (slots/ids cached in
locals once): same loads (acquire stays acquire, plain stays plain), same
slot order and short-circuit, same ``lockOrderId`` order, same
partial-acquire unwind, same validate-all-before-publish-any atomicity.
See Note [Flat-Txn Direct-Slot Commit] in ``StmTxn.java``. Generality: the
shape is slot-count only (1-8 distinct TVars on any workload) — no
workload, account, or benchmark identity anywhere on this path
(INV-QUAL-006). Only ``StmTxn.java`` changes; ``AtomicallyFrame``,
``TVar`` semantics and every publication ordering (INV-RTS-004) are
untouched.

+ / - / regression:
  * regression: the Note, the ``no unpicked slot`` fail-closed guard, and
    the direct-slot markers are present now and absent on the pre-change
    tree (verified against ``git show HEAD:``); the throwaway probe below
    runs green. The slice adds no new flags and no new system properties.
  * positive (+): 1/4/8-TVar read-all/write-all commits conserve funds;
    reverse-insertion order still commits (same ``lockOrderId`` order);
    nested orElse merges and commits; the frame push/finishInline path
    conserves; counters attribute the commits as flat (``stmFlatCommit``)
    with zero general commits; retained STM checks stay green.
  * negative (-): a stale multi-TVar commit aborts with zero partial
    publish (versions advance exactly once, values are exactly the
    external bump); empty-read retry aborts (M9); a parked retry cancels
    clean with zero residue and the TVars commit afterwards.
"""
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
STMTXN = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "StmTxn.java"
PROBE_DIR = Path("/tmp/flat_txn_probe")


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _head_source(path: Path) -> str:
    """Committed pre-change bytes of a tracked file for fail-first proof.

    When testing uncommitted local changes, ``HEAD`` is pre-change; once the
    introducing change is committed, resolve the parent commit immediately
    before ``Note [Flat-Txn Direct-Slot Commit]`` appeared.
    """
    rel = path.relative_to(REPO).as_posix()
    rev_proc = subprocess.run(
        ["git", "log", "--reverse", "--format=%P",
         "-S", "Note [Flat-Txn Direct-Slot Commit]", "--", rel],
        cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
    )
    lines = [ln.strip() for ln in rev_proc.stdout.splitlines() if ln.strip()]
    parents = lines[0].split() if lines else []
    rev = parents[0] if parents else "HEAD"
    proc = subprocess.run(
        ["git", "show", f"{rev}:{rel}"],
        cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
    )
    return proc.stdout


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


def _rts_classes() -> str:
    return str(REPO / ".build" / "jvm" / "rts")


def _tool(name: str) -> str:
    """Resolve a JDK tool via JAVA_HOME first, else PATH."""
    import os
    import shutil
    home = os.environ.get("JAVA_HOME", "")
    if home:
        cand = str(Path(home) / "bin" / name)
        if Path(cand).is_file():
            return cand
    found = shutil.which(name)
    if found:
        return found
    raise AssertionError(f"no JDK {name}: set JAVA_HOME to pinned Temurin 25")


# A throwaway runtime probe (regenerable under /tmp, never committed: the
# durable check is this file). It lives in package ghcjvm.rts so it can use
# the same package-visible transaction APIs the checks use.
PROBE_SRC = r"""// Throwaway flat-txn triad probe (see test_stm_flat_txn_triad.py).
package ghcjvm.rts;

import java.util.ArrayList;

public final class FlatTxnTriadProbe {
  static int failures = 0;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok flat-txn: " : "FAIL flat-txn: ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      failures++;
    }
  }

  static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    f.next = ContinueResume.frame();
    f.state = FiberState.RUNNING;
    return f;
  }

  static TVar[] tvars(int k, long v0) {
    TVar[] tvs = new TVar[k];
    for (int i = 0; i < k; i++) {
      tvs[i] = new TVar(v0 + i, StmTxn.NO_TRACE);
    }
    return tvs;
  }

  /** Read-all + write-all(+1) body over an acquired txn. */
  static void body(StmTxn txn, TVar[] tvs) {
    long[] vals = new long[tvs.length];
    for (int i = 0; i < tvs.length; i++) {
      vals[i] = (Long) txn.read(tvs[i]);
    }
    for (int i = 0; i < tvs.length; i++) {
      txn.write(tvs[i], vals[i] + 1L);
    }
  }

  /** Positive: k-TVar commits conserve funds over `rounds` rounds. */
  static void conserve(int k, int rounds) {
    Fiber f = fiber();
    TVar[] tvs = tvars(k, 1000L);
    for (int r = 0; r < rounds; r++) {
      StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
      body(txn, tvs);
      StmTxn.Outcome out = txn.finish(f, false);
      if (out != StmTxn.Outcome.COMMITTED) {
        check("conserve/k=" + k, false, "round " + r + " outcome=" + out);
        return;
      }
    }
    boolean ok = true;
    for (int i = 0; i < k; i++) {
      if (!tvs[i].readRaw().equals(1000L + i + rounds)) {
        ok = false;
      }
    }
    check("conserve/k=" + k, ok, "funds mismatch");
  }

  /** Positive: reverse-insertion order still commits under ordered locks. */
  static void reverseInsert() {
    Fiber f = fiber();
    TVar[] tvs = tvars(8, 500L);
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (int i = 7; i >= 0; i--) {
      txn.write(tvs[i], 600L + i);
    }
    StmTxn.Outcome out = txn.finish(f, false);
    check("reverse-insert commits", out == StmTxn.Outcome.COMMITTED, "outcome=" + out);
    boolean ok = out == StmTxn.Outcome.COMMITTED;
    for (int i = 0; i < 8 && ok; i++) {
      ok = tvs[i].readRaw().equals(600L + i);
    }
    check("reverse-insert publishes", ok, "values mismatch");
  }

  /** Positive: nested orElse child merges and the whole nest commits. */
  static void orElseMerge() {
    Fiber f = fiber();
    TVar a = new TVar(10L, StmTxn.NO_TRACE);
    TVar b = new TVar(20L, StmTxn.NO_TRACE);
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long av = (Long) parent.read(a);
    StmTxn child = parent.beginOrElse();
    long bv = (Long) child.read(b);
    child.write(b, bv + 5L);
    boolean merged = parent.commitChild(child);
    check("orelse merges", merged, "commitChild refused");
    if (!merged) {
      return;
    }
    parent.write(a, av + 1L);
    StmTxn.Outcome out = parent.finish(f, false);
    check("orelse nest commits", out == StmTxn.Outcome.COMMITTED, "outcome=" + out);
    check("orelse publishes", a.readRaw().equals(11L) && b.readRaw().equals(25L),
        "a=" + a.readRaw() + " b=" + b.readRaw());
  }

  /** Positive: the AtomicallyFrame push/finishInline path conserves. */
  static void frameCommit() {
    Fiber f = fiber();
    TVar[] tvs = tvars(4, 0L);
    Object action = new Object();
    int d0 = f.stackDepthRefs();
    for (int r = 0; r < 50; r++) {
      if (!AtomicallyFrame.push(f, action)) {
        check("frame commits", false, "push declined");
        return;
      }
      body(f.currentTxn, tvs);
      int st = AtomicallyFrame.finishInline(f, d0 + 3);
      if (st != Abi.RETURN && st != Integer.MIN_VALUE) {
        check("frame commits", false, "status=" + st);
        return;
      }
    }
    boolean ok = f.stackDepthRefs() == d0;
    for (int i = 0; i < 4 && ok; i++) {
      ok = tvs[i].readRaw().equals(50L + i);
    }
    check("frame commits", ok, "funds or depth mismatch");
  }

  /** Negative: stale commit aborts with zero partial publish. */
  static void staleAbort() {
    Fiber f = fiber();
    TVar[] tvs = tvars(4, 700L);
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    body(txn, tvs);
    // External invalidation: bump every TVar once via a second txn.
    StmTxn saved = f.currentTxn;
    StmTxn bump = StmTxn.acquire(f, StmTxn.NO_TRACE);
    for (int i = 0; i < 4; i++) {
      bump.write(tvs[i], (Long) tvs[i].readRaw() + 1000L);
    }
    StmTxn.Outcome bout = bump.finish(f, false);
    f.currentTxn = saved;
    if (bout != StmTxn.Outcome.COMMITTED) {
      check("stale aborts", false, "bump outcome=" + bout);
      return;
    }
    StmTxn.Outcome out = txn.finish(f, false);
    check("stale aborts", out == StmTxn.Outcome.ABORTED, "outcome=" + out);
    boolean ok = out == StmTxn.Outcome.ABORTED;
    for (int i = 0; i < 4 && ok; i++) {
      // Exactly one external bump: no partial publish from the loser.
      ok = tvs[i].readRaw().equals(1700L + i) && tvs[i].version() == 2L;
    }
    check("stale publishes nothing", ok, "torn publish observed");
  }

  /** Negative: empty-read retry aborts (M9 boundary). */
  static void emptyRetry() {
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    txn.requestRetry();
    StmTxn.Outcome out = txn.finish(f, true);
    check("empty retry aborts", out == StmTxn.Outcome.ABORTED, "outcome=" + out);
  }

  /** Negative: a parked retry cancels clean with zero residue. */
  static void parkCancelClean() {
    Fiber f = fiber();
    TVar[] tvs = tvars(2, 42L);
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    txn.read(tvs[0]);
    txn.read(tvs[1]);
    txn.requestRetry();
    StmTxn.Outcome out = txn.finish(f, true);
    check("park parks", out == StmTxn.Outcome.RETRY, "outcome=" + out);
    if (out != StmTxn.Outcome.RETRY) {
      return;
    }
    StmTxn.cancelWatches(f);
    f.blockedOn = null;
    f.waitToken = null;
    if (f.state == FiberState.BLOCKED) {
      f.state = FiberState.RUNNING;
    }
    boolean empty = f.stmWatchTokens == null || f.stmWatchTokens.isEmpty();
    check("park cancels clean", empty, "watch residue");
    // The TVars still commit afterwards (no leaked lock or watcher).
    StmTxn txn2 = StmTxn.acquire(f, StmTxn.NO_TRACE);
    txn2.write(tvs[0], 43L);
    StmTxn.Outcome out2 = txn2.finish(f, false);
    check("park then commits", out2 == StmTxn.Outcome.COMMITTED
        && tvs[0].readRaw().equals(43L), "outcome=" + out2);
  }

  public static void main(String[] args) {
    RtsCounters.resetForTest();
    conserve(1, 200);
    conserve(4, 200);
    conserve(8, 200);
    reverseInsert();
    orElseMerge();
    frameCommit();
    staleAbort();
    emptyRetry();
    parkCancelClean();
    if (RtsCounters.ENABLED) {
      RtsCounters.printNow();
    } else {
      System.out.println("flat-txn probe counters=disabled");
    }
    if (failures != 0) {
      System.out.println("flat-txn probe failures: " + failures);
      System.exit(1);
    }
    System.out.println("flat-txn probe done");
  }
}
"""


def _probe_classes() -> str:
    return str(PROBE_DIR / "classes")


def _ensure_probe() -> None:
    """Materialize and compile the throwaway runtime probe under /tmp."""
    _ensure_built()
    src_dir = PROBE_DIR / "src" / "ghcjvm" / "rts"
    src_dir.mkdir(parents=True, exist_ok=True)
    probe_java = src_dir / "FlatTxnTriadProbe.java"
    probe_java.write_text(PROBE_SRC, encoding="utf-8")
    out_dir = PROBE_DIR / "classes"
    out_dir.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run(
        [_tool("javac"), "-cp", _rts_classes(), "-d", str(out_dir), str(probe_java)],
        cwd=str(REPO), capture_output=True, text=True, timeout=300,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"probe javac failed:\nstdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")


def _probe_run() -> subprocess.CompletedProcess[str]:
    _ensure_probe()
    return subprocess.run(
        [_tool("java"), "--enable-native-access=ALL-UNNAMED",
         "-Dghcjvm.rts.counters=true",
         "-Xmx1g", "-XX:ActiveProcessorCount=4",
         "-cp", _rts_classes() + ":" + _probe_classes(),
         "ghcjvm.rts.FlatTxnTriadProbe"],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=300,
    )


class FlatTxnRegression(unittest.TestCase):
    """The direct-slot shape exists now and is absent pre-change."""

    MARKERS = (
        "Note [Flat-Txn Direct-Slot Commit]",
        "lockInlineN: no unpicked slot",
        "zero keyAt/snapVerAt dispatch",
        "zero keyAt/snapVerAt/writeAt dispatch",
    )

    def test_markers_present_now(self):
        src = _read(STMTXN)
        for marker in self.MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, src)

    def test_markers_absent_pre_change(self):
        old = _head_source(STMTXN)
        for marker in self.MARKERS:
            with self.subTest(marker=marker):
                self.assertNotIn(marker, old, f"{marker} already in HEAD")

    def test_no_new_flags_or_properties(self):
        old = _head_source(STMTXN)
        new = _read(STMTXN)
        for token in ("System.getProperty", "Boolean.getBoolean", "getenv"):
            with self.subTest(token=token):
                self.assertEqual(new.count(token), old.count(token),
                                 f"{token} count changed")

    def test_probe_runs_green(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("flat-txn probe done", proc.stdout)


class FlatTxnPositive(unittest.TestCase):
    """Multi-TVar commits conserve; counters attribute flat commits."""

    def test_conservation_legs(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok flat-txn: conserve/k=1",
                    "ok flat-txn: conserve/k=4",
                    "ok flat-txn: conserve/k=8",
                    "ok flat-txn: reverse-insert commits",
                    "ok flat-txn: reverse-insert publishes",
                    "ok flat-txn: orelse merges",
                    "ok flat-txn: orelse nest commits",
                    "ok flat-txn: orelse publishes",
                    "ok flat-txn: frame commits"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_counters_attribute_flat_commits(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        line = next((l for l in proc.stdout.splitlines()
                     if l.startswith("rts.counters ")), "")
        self.assertTrue(line, "no rts.counters line (run with counters=true)")
        self.assertIn('"stmGeneralCommit":0', line,
                      "flat shapes must never take the general path")
        flat = int(line.split('"stmFlatCommit":')[1].split(",")[0])
        self.assertGreaterEqual(flat, 600,
                                f"expected hundreds of flat commits, got {flat}")


class FlatTxnNegative(unittest.TestCase):
    """Stale commits abort cleanly; retry boundaries refuse deterministically."""

    def test_refusal_legs(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok flat-txn: stale aborts",
                    "ok flat-txn: stale publishes nothing",
                    "ok flat-txn: empty retry aborts",
                    "ok flat-txn: park parks",
                    "ok flat-txn: park cancels clean",
                    "ok flat-txn: park then commits"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")

    def test_no_fail_lines(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        self.assertNotIn("FAIL flat-txn:", proc.stdout)


if __name__ == "__main__":
    unittest.main()

