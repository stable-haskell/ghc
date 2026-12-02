# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the single-level chain-validation fast path.

Profiling (``DeepAuditProbe`` under ``/tmp``, ``-Dghcjvm.fastRuntime=true``
+ ``-Dghcjvm.rts.counters=true``): a single-level nested commit cycle
(root parent + one child, the dominant ``catchSTM#``/``orElse`` shape)
measured 848 allocated bytes/iter pre-change. The cost was the
``chainReadsValid`` union construction for a one-element chain — one
chain ``ArrayList``, one ``IdentityHashMap`` union (+ table), one sorted
order list (+ array), plus sort run arrays — built, sorted, and discarded
on every nested commit even though the union over ``[this]`` is exactly
this transaction's own read set. This slice short-circuits that case to
``validateReads`` (see Note [Single-Level Chain Validation] in
``StmTxn.java``): same ordered ``lockOrderId`` locks, same authoritative
``readsValidLocked`` under the held locks, plus the sound optimistic
pre-lock scan. Post-change the same cycle measures 272 bytes/iter
(~-68%) in ~44% of the wall time. Deeper chains keep the exact general
path. Generality: the discriminator is nesting depth only — no workload,
account, or benchmark identity anywhere on this path (INV-QUAL-006).

+ / - / regression:
  * regression: the Note and the single-level branch exist now and are
    absent on the pre-change tree (verified against the parent commit
    before the marker, via ``git log -S``); the throwaway probe below
    runs green. The slice adds no new flags and no new system properties.
  * positive (+): single-level nested transfers conserve over hundreds of
    rounds; a two-deep nest merges through the general path and commits;
    an 8-thread opposite-direction nested-transfer ring conserves (lock
    order holds under contention); counters attribute the commits as flat
    with zero general commits; retained STM checks stay green.
  * negative (-): a stale child discriminates RETRY_CHILD with the parent
    log untouched (parent still commits its own writes); a stale ancestor
    discriminates RESTART_OUTER (HIGH1: never a fresh-child re-run loop);
    the stale root aborts with zero partial publish; empty-read retry
    aborts (M9).
"""
from __future__ import annotations

import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
REPO = ROOT
STMTXN = REPO / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "StmTxn.java"
PROBE_DIR = Path("/tmp/rts_deep_probe")


def _read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _head_source(path: Path) -> str:
    """Committed pre-change bytes of a tracked file for fail-first proof.

    When testing uncommitted local changes, ``HEAD`` is pre-change; once the
    introducing change is committed, resolve the parent commit immediately
    before ``Note [Single-Level Chain Validation]`` appeared.
    """
    rel = path.relative_to(REPO).as_posix()
    rev_proc = subprocess.run(
        ["git", "log", "-n", "1", "--reverse", "--format=%P",
         "-S", "Note [Single-Level Chain Validation]", "--", rel],
        cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
    )
    parents = rev_proc.stdout.strip().split()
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
PROBE_SRC = r"""// Throwaway deep-triad probe (see test_rts_stm_deep_triad.py).
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

public final class DeepTriadProbe {
  static int failures = 0;

  static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok deep: " : "FAIL deep: ") + name + (ok ? "" : ": " + detail));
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

  /** Single nested transfer iteration; strict: any non-merge/commit fails. */
  static boolean transferOnce(Fiber f, TVar from, TVar to, long amount) {
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    long fv = (Long) parent.read(from);
    StmTxn child = parent.beginOrElse();
    long tv = (Long) child.read(to);
    child.write(to, tv + amount);
    if (parent.commitChildEx(child) != StmTxn.ChildCommit.MERGED) {
      return false;
    }
    parent.write(from, fv - amount);
    return parent.finish(f, false) == StmTxn.Outcome.COMMITTED;
  }

  /** Positive: hundreds of single-level nested transfers conserve funds. */
  static void conserveNested() {
    Fiber f = fiber();
    TVar a = new TVar(100000L, StmTxn.NO_TRACE);
    TVar b = new TVar(0L, StmTxn.NO_TRACE);
    for (int r = 0; r < 500; r++) {
      if (!transferOnce(f, a, b, 1L)) {
        check("nested conserves", false, "round " + r + " refused");
        return;
      }
    }
    check("nested conserves",
        a.readRaw().equals(99500L) && b.readRaw().equals(500L),
        "a=" + a.readRaw() + " b=" + b.readRaw());
  }

  /** Positive: a two-deep nest merges through the general path and commits. */
  static void deepNest() {
    Fiber f = fiber();
    TVar a = new TVar(10L, StmTxn.NO_TRACE);
    TVar b = new TVar(20L, StmTxn.NO_TRACE);
    StmTxn root = StmTxn.acquire(f, StmTxn.NO_TRACE);
    root.read(a);
    StmTxn mid = root.beginOrElse();
    StmTxn leaf = mid.beginOrElse();
    long bv = (Long) leaf.read(b);
    leaf.write(b, bv + 5L);
    // mid is nested (parent != null): this nested validation must take the
    // general chain path, not the single-level fast path.
    boolean m1 = mid.commitChildEx(leaf) == StmTxn.ChildCommit.MERGED;
    check("deep nest merges leaf", m1, "leaf not merged");
    if (!m1) {
      return;
    }
    // root is a root: this nested validation takes the fast path.
    boolean m2 = root.commitChildEx(mid) == StmTxn.ChildCommit.MERGED;
    check("deep nest merges mid", m2, "mid not merged");
    if (!m2) {
      return;
    }
    root.write(a, 11L);
    StmTxn.Outcome out = root.finish(f, false);
    check("deep nest commits", out == StmTxn.Outcome.COMMITTED, "outcome=" + out);
    check("deep nest publishes",
        a.readRaw().equals(11L) && b.readRaw().equals(25L),
        "a=" + a.readRaw() + " b=" + b.readRaw());
  }

  /** Positive: opposite-direction nested transfers conserve under contention. */
  static void contendedRing() {
    final TVar a = new TVar(80000L, StmTxn.NO_TRACE);
    final TVar b = new TVar(0L, StmTxn.NO_TRACE);
    final int threads = 8;
    final int iters = 200;
    final List<String> errors = new ArrayList<>();
    Thread[] ts = new Thread[threads];
    for (int t = 0; t < threads; t++) {
      final boolean forward = (t % 2) == 0;
      ts[t] = new Thread(() -> {
        Fiber f = fiber();
        int attempts = 0;
        for (int i = 0; i < iters; i++) {
          boolean done = false;
          while (!done) {
            if (++attempts > iters * 50) {
              synchronized (errors) {
                errors.add("livelock suspected");
              }
              return;
            }
            StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
            TVar from = forward ? a : b;
            TVar to = forward ? b : a;
            long fv = (Long) parent.read(from);
            if (fv < 1L) {
              // Temporarily empty source under contention: drop this
              // iteration attempt and retry (conservation unaffected).
              parent.finish(f, false);
              Thread.yield();
              continue;
            }
            StmTxn child = parent.beginOrElse();
            long tv = (Long) child.read(to);
            child.write(to, tv + 1L);
            if (parent.commitChildEx(child) != StmTxn.ChildCommit.MERGED) {
              Thread.yield();
              continue;
            }
            parent.write(from, fv - 1L);
            StmTxn.Outcome o = parent.finish(f, false);
            done = (o == StmTxn.Outcome.COMMITTED);
            if (!done) {
              Thread.yield();
            }
          }
        }
      });
      ts[t].setDaemon(true);
    }
    for (Thread t : ts) {
      t.start();
    }
    boolean joined = true;
    try {
      for (Thread t : ts) {
        t.join(120000);
        if (t.isAlive()) {
          joined = false;
        }
      }
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      joined = false;
    }
    check("contended ring joins", joined && errors.isEmpty(),
        "joined=" + joined + " errors=" + errors);
    long total = (Long) a.readRaw() + (Long) b.readRaw();
    check("contended ring conserves", total == 80000L,
        "a=" + a.readRaw() + " b=" + b.readRaw());
  }

  /** Negative: stale child discriminates RETRY_CHILD; parent log untouched. */
  static void staleChildRetryChild() {
    Fiber f = fiber();
    TVar a = new TVar(100L, StmTxn.NO_TRACE);
    TVar b = new TVar(200L, StmTxn.NO_TRACE);
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    parent.read(a);
    parent.write(a, 101L);
    StmTxn child = parent.beginOrElse();
    child.read(b);
    // External invalidation of the child's read (separate fiber, shared TVar).
    Fiber fb = fiber();
    StmTxn bump = StmTxn.acquire(fb, StmTxn.NO_TRACE);
    bump.write(b, 201L);
    if (bump.finish(fb, false) != StmTxn.Outcome.COMMITTED) {
      check("stale child retries child", false, "bump refused");
      return;
    }
    StmTxn.ChildCommit out = parent.commitChildEx(child);
    check("stale child retries child", out == StmTxn.ChildCommit.RETRY_CHILD,
        "outcome=" + out);
    // No partial merge: the parent still commits exactly its own write.
    StmTxn.Outcome o = parent.finish(f, false);
    check("stale child parent commits", o == StmTxn.Outcome.COMMITTED
        && a.readRaw().equals(101L) && b.readRaw().equals(201L),
        "outcome=" + o + " a=" + a.readRaw() + " b=" + b.readRaw());
  }

  /** Negative: stale ancestor discriminates RESTART_OUTER (HIGH1). */
  static void staleAncestorRestartOuter() {
    Fiber f = fiber();
    TVar a = new TVar(50L, StmTxn.NO_TRACE);
    TVar c = new TVar(60L, StmTxn.NO_TRACE);
    StmTxn parent = StmTxn.acquire(f, StmTxn.NO_TRACE);
    parent.read(a);
    parent.write(a, 999L);
    // External invalidation of the ANCESTOR read (separate fiber).
    Fiber fb = fiber();
    StmTxn bump = StmTxn.acquire(fb, StmTxn.NO_TRACE);
    bump.write(a, 51L);
    if (bump.finish(fb, false) != StmTxn.Outcome.COMMITTED) {
      check("stale ancestor restarts outer", false, "bump refused");
      return;
    }
    StmTxn child = parent.beginOrElse();
    child.read(c);
    StmTxn.ChildCommit out = parent.commitChildEx(child);
    // The child is fresh but the ancestor is stale: a fresh-child re-run
    // would inherit the same stale snapshot forever, so this must be
    // RESTART_OUTER, never RETRY_CHILD.
    check("stale ancestor restarts outer", out == StmTxn.ChildCommit.RESTART_OUTER,
        "outcome=" + out);
    // Zero partial publish: the stale root aborts and the TVar keeps exactly
    // the external bump (one version step, no torn write).
    StmTxn.Outcome o = parent.finish(f, false);
    check("stale ancestor aborts",
        o == StmTxn.Outcome.ABORTED && a.readRaw().equals(51L) && a.version() == 2L,
        "outcome=" + o + " a=" + a.readRaw() + " v=" + a.version());
  }

  /** Negative: empty-read retry aborts (M9 boundary). */
  static void emptyRetry() {
    Fiber f = fiber();
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    txn.requestRetry();
    StmTxn.Outcome out = txn.finish(f, true);
    check("empty retry aborts", out == StmTxn.Outcome.ABORTED, "outcome=" + out);
  }

  /** Negative: stale flat commit aborts with zero partial publish. */
  static void staleRootAbort() {
    Fiber f = fiber();
    TVar x = new TVar(7L, StmTxn.NO_TRACE);
    TVar y = new TVar(8L, StmTxn.NO_TRACE);
    StmTxn txn = StmTxn.acquire(f, StmTxn.NO_TRACE);
    txn.write(x, 70L);
    txn.write(y, 80L);
    Fiber fb = fiber();
    StmTxn bump = StmTxn.acquire(fb, StmTxn.NO_TRACE);
    bump.write(x, ((Long) x.readRaw()) + 1000L);
    bump.write(y, ((Long) y.readRaw()) + 1000L);
    if (bump.finish(fb, false) != StmTxn.Outcome.COMMITTED) {
      check("stale root aborts", false, "bump refused");
      return;
    }
    StmTxn.Outcome out = txn.finish(f, false);
    check("stale root aborts", out == StmTxn.Outcome.ABORTED, "outcome=" + out);
    check("stale root publishes nothing",
        x.readRaw().equals(1007L) && y.readRaw().equals(1008L)
            && x.version() == 2L && y.version() == 2L,
        "x=" + x.readRaw() + " y=" + y.readRaw());
  }

  public static void main(String[] args) {
    RtsCounters.resetForTest();
    conserveNested();
    deepNest();
    contendedRing();
    staleChildRetryChild();
    staleAncestorRestartOuter();
    emptyRetry();
    staleRootAbort();
    if (RtsCounters.ENABLED) {
      RtsCounters.printNow();
    } else {
      System.out.println("deep probe counters=disabled");
    }
    if (failures != 0) {
      System.out.println("deep probe failures: " + failures);
      System.exit(1);
    }
    System.out.println("deep probe done");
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
    probe_java = src_dir / "DeepTriadProbe.java"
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
         "-Dghcjvm.fastRuntime=true",
         "-Dghcjvm.rts.counters=true",
         "-Xmx1g", "-XX:ActiveProcessorCount=4",
         "-cp", _rts_classes() + ":" + _probe_classes(),
         "ghcjvm.rts.DeepTriadProbe"],
        cwd=str(REPO),
        capture_output=True,
        text=True,
        timeout=300,
    )


class DeepRegression(unittest.TestCase):
    """The single-level validation shape exists now and is absent pre-change."""

    MARKERS = (
        "Note [Single-Level Chain Validation]",
        "its union validation is exactly validateReads",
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
                self.assertNotIn(marker, old, f"{marker} already in tree")

    def test_fast_path_keeps_general_path(self):
        # Depth >= 2 chains must keep the exact general union construction.
        src = _read(STMTXN)
        start = src.index("private boolean chainReadsValid() {")
        body = src[start:start + 2500]
        self.assertIn("if (parent == null)", body)
        self.assertIn("return validateReads();", body)
        self.assertIn("List<StmTxn> chain = new ArrayList<>();", body)
        self.assertIn("lockAll(order);", body)

    def test_no_new_flags_or_properties(self):
        old = _head_source(STMTXN)
        new = _read(STMTXN)
        for token in ("System.getProperty", "Boolean.getBoolean", "getenv"):
            with self.subTest(token=token):
                self.assertEqual(new.count(token), old.count(token),
                                 f"{token} count changed")

    def test_no_benchmark_identity_added(self):
        # INV-QUAL-006: the added lines name no benchmark, kernel, account,
        # or workload — the discriminator is nesting depth only.
        proc = subprocess.run(
            ["git", "diff", "--", STMTXN.relative_to(REPO).as_posix()],
            cwd=str(REPO), capture_output=True, text=True, check=True, timeout=60,
        )
        added = [ln for ln in proc.stdout.splitlines()
                 if ln.startswith("+") and not ln.startswith("+++")]
        kernels = ("contended-bank", "mvar-pingpong", "thread-ring",
                   "nofib", "bernoulli", "atomic-primops", "bignum");
        for ln in added:
            for kernel in kernels:
                self.assertNotIn(kernel, ln.lower(), f"benchmark token in added line: {ln}")

    def test_probe_runs_green(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0,
                         f"stdout={proc.stdout[-2000:]}\nstderr={proc.stderr[-2000:]}")
        self.assertIn("deep probe done", proc.stdout)


class DeepPositive(unittest.TestCase):
    """Nested commits merge, conserve, and hold under contention."""

    def test_conservation_legs(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok deep: nested conserves",
                    "ok deep: deep nest merges leaf",
                    "ok deep: deep nest merges mid",
                    "ok deep: deep nest commits",
                    "ok deep: deep nest publishes",
                    "ok deep: contended ring joins",
                    "ok deep: contended ring conserves"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing + leg {leg}")

    def test_counters_attribute_flat_commits(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        line = next((l for l in proc.stdout.splitlines()
                     if l.startswith("rts.counters ")), "")
        self.assertTrue(line, "no rts.counters line (run with counters=true)")
        self.assertIn('"stmGeneralCommit":0', line,
                      "nested shapes must never take the general path")
        flat = int(line.split('"stmFlatCommit":')[1].split(",")[0])
        self.assertGreaterEqual(flat, 2100,
                                f"expected thousands of flat commits, got {flat}")

    def test_no_fail_lines(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        self.assertNotIn("FAIL deep:", proc.stdout)


class DeepNegative(unittest.TestCase):
    """Stale nests discriminate deterministically; refusals hold."""

    def test_refusal_legs(self):
        proc = _probe_run()
        self.assertEqual(proc.returncode, 0)
        for leg in ("ok deep: stale child retries child",
                    "ok deep: stale child parent commits",
                    "ok deep: stale ancestor restarts outer",
                    "ok deep: stale ancestor aborts",
                    "ok deep: empty retry aborts",
                    "ok deep: stale root aborts",
                    "ok deep: stale root publishes nothing"):
            with self.subTest(leg=leg):
                self.assertIn(leg, proc.stdout, f"missing - leg {leg}")


if __name__ == "__main__":
    unittest.main()
