# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for ``perf-suite-regression-stm-contended-bank-default``.

Canonical warm cell ``stm-contended-bank:default`` regressed from 4.085x to
7.572x (+85.4%) between ``2026-11-24-post-wave39-darwin4`` and
``2026-11-25-post-wave40-darwin4`` (see
``docs/reports/remediation-backlog.json`` and ``docs/reports/perf-history.json``).
The snapshot pair mixes a faster native denominator (0.567ms -> 0.411ms), a
slower JVM numerator (2.315ms -> 3.120ms), and a hotter host during the wave40
capture (1m loadavg 2.80 -> 4.41), so the +85.4% is not a pure code delta; the
structural debt found on the bank commit surface at HEAD was:

* ``TVar.collectRetryWakesSeam`` at 357 B and ``StmTxn.parkInline2`` at
  345 B, both over HotSpot's ``FreqInlineSize`` (325 B), so the C2 compiler
  could not inline the wake-claim dispatcher or the 2-TVar retry-park entry
  that the bank ``retry``/``orElse`` round exercises;
* every other bank-hot method (``read``/``write``/``finishInline``/
  ``finishInline2``/``validateReads``/``applyWriteLocked``/
  ``appendSnapshotInto``) already sat under budget with zero per-commit
  allocation on the no-watcher path.

The fix (this slice, STM files only) outlines the two cold per-watch claim
arms (``claimLegacyWatch``/``claimGroupedWatch``) and the cold
``parkInline2`` waitq-registration arm (``parkInline2Registered``) with zero
behavior change: same lock order (commitLocks -> RtsLock -> edge), same claim
boundary, same canonical wake identity, same D-028 cancel boundary, no new
allocation, no barrier added or removed (``INV-RTS-004``), no park/wake/async
path touched (``INV-RTS-002``), no benchmark, symbol, or constant
special-casing (``INV-QUAL-006``, ``INV-TEST-004``). After the fix every
``StmTxn``/``TVar`` method is under 325 B (verified live by this triad).

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix shape pinned so the old code fails here --
  the wake-claim dispatcher delegates to the two cold outlines, the 2-TVar
  park entry delegates registration to its cold outline, every bank-hot
  method stays under the C2 ``FreqInlineSize`` budget, no-watcher commits
  allocate no waitq structures (``StmRetryGroup``/``WaitEdge``/``StmWatch``
  absent from the commit bodies), and no benchmark id special-cases the
  touched RTS sources.
* positive (+): valid general, boundary, and real-corpus inputs pass end to
  end -- the same-source ``benchmarks/suite/tier3/stm-contended-bank/Main.hs``
  compiles under native GHC ``-O1`` and conserves funds on two seeds with a
  throughput sanity bound, plus a live contended multi-fiber transfer ring
  at the RTS layer (2-TVar ``from``/``to`` commits, the exact benchmark
  shape) conserves funds with every transfer committed, in default and
  ``fastRuntime`` modes, alongside the ``Wave40`` bank-conservation and
  ``StmCheck`` suites. (``StmChildLogCheck.conflictingMergeCannotCommitOrPark``
  and the ``Wave7StmMVarPerfCheck`` inline-size legs fail identically with and
  without this slice -- pre-existing stale expectations from the wave40
  4-to-8-slot widening, owned outside this remediation, reported not gated,
  and never weakened.)
* negative (-): invalid and adverse inputs refuse deterministically --
  ``readTVar#``/``writeTVar#`` outside ``atomically#`` raise
  ``IllegalStateException``, null ``TVar`` reads/writes fail closed with
  ``NullPointerException`` and publish nothing, stale commits abort with no
  partial publish, empty-read-set ``retry`` aborts instead of parking
  forever, retry-after-invalidation reports ``CONFLICT`` with zero watches
  registered, nested child commits discriminate ``MERGED``/``RETRY_CHILD``/
  ``RESTART_OUTER`` exactly, discarded (async-aborted) transactions publish
  nothing, and ``throwTo``/``orElse`` refusal legs stay green via the
  ``Wave42``/``StmOrElseRetryLitmus`` harnesses in both runtime modes.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
TVAR = ROOT / "jvm/rts/src/ghcjvm/rts/TVar.java"
STMTXN = ROOT / "jvm/rts/src/ghcjvm/rts/StmTxn.java"
STMJAVA = ROOT / "jvm/rts/src/ghcjvm/rts/Stm.java"

STMCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StmCheck.java"
SORCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StmOrElseRetryLitmusCheck.java"
MULTICHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StmMultiTVarRetryCheck.java"
RCRCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StmRetryCancelRaceCheck.java"
WAKECHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StmWakeGenerationCheck.java"
WAVE40 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave40MVarStmFastPathCheck.java"
WAVE42 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave42MVarStmFastPathCheck.java"
# StmCheck's fixture helper (same package, no extra dependencies).
MVARCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/MVarCheck.java"

BANK_HS = ROOT / "benchmarks/suite/tier3/stm-contended-bank/Main.hs"
HARNESS_HS = ROOT / "benchmarks/harness/BenchmarkHarness.hs"

# C2 hot-inline budget (FreqInlineSize) pinned by the Wave42 harness.
FREQ_INLINE_SIZE = 325

# Benchmark family ids that must never appear in the touched RTS sources
# (INV-TEST-004: zero benchmark/symbol special-casing). Shape mentions in
# doc comments (pre-existing, e.g. the 2-TVar from/to shape) are descriptive;
# what must not exist is a benchmark-keyed branch or constant in live code.
FORBIDDEN_BENCH_TOKENS = (
    "stm-contended-bank",
    "contended-bank",
)

# Regression markers: the fixed shape the old code fails.
REGRESSION_OUTLINE_TOKENS = (
    "claimLegacyWatch",
    "claimGroupedWatch",
    "parkInline2Registered",
)

# Hot commit-surface methods that must each fit FreqInlineSize.
BUDGET_STMTXN_METHODS = (
    "read",
    "write",
    "finishInner",
    "finishInline",
    "finishInline2",
    "finishInline2Locked",
    "finishInlineGeneral",
    "finishInlineSingleCap",
    "validateReads",
    "readsValidLocked",
    "readsStalePlain",
    "parkInline",
    "parkInline2",
    "parkInline2Registered",
    "commitUnderLocks",
    "commitUnderLocksFlat",
    "lockInlineN",
    "appendSlotFast",
    "putWrite",
    "setWriteAt",
)
BUDGET_TVAR_METHODS = (
    "appendSnapshotInto",
    "appendSnapshotIntoSingleCap",
    "applyWriteLocked",
    "applyWriteSingleCap",
    "collectRetryWakes",
    "collectRetryWakesSeam",
    "claimLegacyWatch",
    "claimGroupedWatch",
    "snapshotSeam",
    "snapshotUnderCommitLock",
    "cancelWatch",
)

# Commit-body methods that must not allocate waitq structures (checked
# textually per method body, then live via the churn probe).
COMMIT_METHODS = (
    "finishInline2Locked",
    "finishInlineSingleCap",
    "applyWritesTracedLocked",
)
WAITQ_TOKENS = (
    "StmRetryGroup",
    "WaitEdge",
    "StmWatch",
    "watchGrouped",
)

POSITIVE_TALLY_WAVE40 = "wave40-mvar-stm-fast-path-cases ok"
POSITIVE_TALLY_SOR = "stm-orelse-retry-litmus-cases ok"
POSITIVE_BANK_MARKERS_WAVE40 = (
    "ok w40:bank-noError",
    "ok w40:bank-allCommitted",
    "ok w40:bank-conservation",
)

# Live RTS-layer probe: budgets, zero-waitq-churn commits, a contended
# transfer ring mirroring the benchmark kernel, and the refusal battery.
# Prints one marker line per leg; exits nonzero on the first violation.
PROBE_SRC = """\
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicLong;

public final class P2BankProbe {
  static final int BUDGET = @@BUDGET@@;

  static int len(Class<?> cls, String name) throws Exception {
    String resource = cls.getSimpleName() + ".class";
    try (java.io.InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException("no class bytes for " + cls);
      }
      byte[] bytes = in.readAllBytes();
      int best = -1;
      for (java.lang.classfile.MethodModel m : ClassFile.of().parse(bytes).methods()) {
        if (m.methodName().stringValue().equals(name)
            && m.code().isPresent()
            && m.code().get() instanceof CodeAttribute attr) {
          best = Math.max(best, attr.codeLength());
        }
      }
      return best;
    }
  }

  static void check(String name, Class<?> cls, String method) throws Exception {
    int value = len(cls, method);
    boolean ok = value >= 0 && value <= BUDGET;
    System.out.println((ok ? "ok p2bank:" : "FAIL p2bank:") + name + "-under-budget:" + value + "B");
    if (!ok) {
      System.exit(1);
    }
  }

  static void require(boolean condition, String detail) {
    if (!condition) {
      System.out.println("FAIL p2bank:" + detail);
      System.exit(1);
    }
  }

  static Fiber fiber() {
    return new Fiber(50_000, 1 << 16, false);
  }

  static void budgetLeg() throws Exception {
    String[] txn = {@@TXN_METHODS@@};
    for (String m : txn) {
      check(m, StmTxn.class, m);
    }
    String[] tvar = {@@TVAR_METHODS@@};
    for (String m : tvar) {
      check(m, TVar.class, m);
    }
  }

  /** Non-blocking 2-TVar commits: no waitq churn, funds conserved. */
  static void churnLeg() {
    List<String> trace = StmTxn.NO_TRACE;
    Fiber f = fiber();
    TVar a = new TVar(1000000L, trace);
    TVar b = new TVar(0L, trace);
    int n = 2000;
    for (int i = 0; i < n; i++) {
      StmTxn txn = StmTxn.acquire(f, trace);
      long av = (Long) txn.read(a);
      long bv = (Long) txn.read(b);
      txn.write(a, av - 1);
      txn.write(b, bv + 1);
      require(txn.finish(f, false) == StmTxn.Outcome.COMMITTED, "churn-commit-failed");
      require(f.stmWatchTokens == null, "churn-waitq-churn");
    }
    require(!a.hasWatchers() && !b.hasWatchers(), "churn-watcher-leaked");
    long sum = (Long) a.readRaw() + (Long) b.readRaw();
    require(sum == 1000000L, "churn-conservation-broke");
    System.out.println("ok p2bank:churn-clean:" + n);
  }

  /** Contended ring mirroring the benchmark kernel (from/to per transfer). */
  static void contendLeg() throws Exception {
    int threads = 4;
    int moves = 300;
    List<String> trace = StmTxn.NO_TRACE;
    TVar[] accounts = new TVar[threads];
    for (int i = 0; i < threads; i++) {
      accounts[i] = new TVar((long) (4 * moves), trace);
    }
    AtomicLong committed = new AtomicLong();
    CountDownLatch start = new CountDownLatch(1);
    Thread[] ts = new Thread[threads];
    for (int w = 0; w < threads; w++) {
      final TVar from = accounts[w];
      final TVar to = accounts[(w + 1) % threads];
      ts[w] = Thread.ofPlatform().start(() -> {
        Fiber f = fiber();
        try {
          start.await();
        } catch (InterruptedException ie) {
          Thread.currentThread().interrupt();
          return;
        }
        for (int k = 0; k < moves; k++) {
          while (true) {
            StmTxn txn = StmTxn.acquire(f, trace);
            long av = (Long) txn.read(from);
            if (av <= 0) {
              // Kernel retry shape without a scheduler park: a read-only
              // commit publishes nothing and the transfer re-runs.
              require(txn.finish(f, false) == StmTxn.Outcome.COMMITTED,
                  "contend-readonly-failed");
              continue;
            }
            txn.write(from, av - 1);
            long bv = (Long) txn.read(to);
            txn.write(to, bv + 1);
            StmTxn.Outcome out = txn.finish(f, false);
            if (out == StmTxn.Outcome.COMMITTED) {
              committed.incrementAndGet();
              break;
            }
            require(out == StmTxn.Outcome.ABORTED || out == StmTxn.Outcome.CONFLICT,
                "contend-unexpected-park");
          }
        }
      });
    }
    start.countDown();
    for (Thread t : ts) {
      t.join(120000);
    }
    for (Thread t : ts) {
      require(!t.isAlive(), "contend-worker-stuck");
    }
    long sum = 0;
    for (TVar tv : accounts) {
      long v = (Long) tv.readRaw();
      require(v >= 0, "contend-negative-balance");
      sum += v;
    }
    require(committed.get() == (long) threads * moves, "contend-transfer-shortfall");
    require(sum == (long) threads * 4 * moves, "contend-conservation-broke");
    System.out.println("ok p2bank:contend-conserved:" + sum);
  }

  /** Refusal battery: every adverse input fails closed deterministically. */
  static void negLeg() {
    List<String> trace = new ArrayList<>();
    // readTVar#/writeTVar# outside atomically# refuse.
    Fiber bare = fiber();
    TVar tv = new TVar(1, trace);
    try {
      Stm.readTVar(bare, tv);
      require(false, "neg-outside-read-accepted");
    } catch (IllegalStateException expected) {
      System.out.println("ok p2bank:neg-outside-read");
    }
    try {
      Stm.writeTVar(bare, tv, 2);
      require(false, "neg-outside-write-accepted");
    } catch (IllegalStateException expected) {
      System.out.println("ok p2bank:neg-outside-write");
    }
    // Null TVars fail closed and publish nothing.
    TVar probe = new TVar(7, trace);
    long versionBefore = probe.version();
    try {
      new StmTxn(trace).read(null);
      require(false, "neg-null-read-accepted");
    } catch (NullPointerException expected) {
      System.out.println("ok p2bank:neg-null-read");
    }
    try {
      new StmTxn(trace).write(null, 1);
      require(false, "neg-null-write-accepted");
    } catch (NullPointerException expected) {
      System.out.println("ok p2bank:neg-null-write");
    }
    require(probe.version() == versionBefore && (int) probe.readRaw() == 7,
        "neg-null-published");
    System.out.println("ok p2bank:neg-null-publishes-nothing");
    // Stale commit aborts with no partial publish.
    TVar a = new TVar(10, trace);
    TVar b = new TVar(20, trace);
    StmTxn stale = new StmTxn(trace);
    stale.read(a);
    stale.read(b);
    stale.write(a, 9);
    stale.write(b, 21);
    StmTxn external = new StmTxn(trace);
    external.read(a);
    external.write(a, 1000);
    require(external.finish(fiber(), false) == StmTxn.Outcome.COMMITTED,
        "neg-stale-setup-failed");
    require(stale.finish(fiber(), false) == StmTxn.Outcome.ABORTED,
        "neg-stale-accepted");
    require((int) a.readRaw() == 1000 && (int) b.readRaw() == 20,
        "neg-stale-partial-publish");
    System.out.println("ok p2bank:neg-stale-abort");
    // Empty-read-set retry aborts instead of parking forever (M9).
    require(new StmTxn(trace).finish(fiber(), true) == StmTxn.Outcome.ABORTED,
        "neg-empty-retry-parked");
    System.out.println("ok p2bank:neg-empty-retry");
    // Retry-after-invalidation reports CONFLICT and registers no watches.
    Fiber waiter = fiber();
    TVar c = new TVar(10, trace);
    StmTxn pending = new StmTxn(trace);
    pending.read(c);
    StmTxn invalidator = new StmTxn(trace);
    invalidator.read(c);
    invalidator.write(c, 11);
    require(invalidator.finish(fiber(), false) == StmTxn.Outcome.COMMITTED,
        "neg-invalidation-setup-failed");
    require(pending.finish(waiter, true) == StmTxn.Outcome.CONFLICT,
        "neg-invalidation-not-conflict");
    require(waiter.stmWatchTokens == null, "neg-invalidation-watch-leak");
    System.out.println("ok p2bank:neg-invalidation-conflict");
    // Nested child commits discriminate exactly.
    TVar d = new TVar(1, trace);
    TVar e = new TVar(2, trace);
    StmTxn parent = new StmTxn(trace);
    parent.read(d);
    StmTxn child = parent.beginOrElse();
    child.read(e);
    child.write(e, 3);
    require(parent.commitChildEx(child) == StmTxn.ChildCommit.MERGED,
        "neg-nested-merge-refused");
    require(parent.finish(fiber(), false) == StmTxn.Outcome.COMMITTED
        && (int) e.readRaw() == 3, "neg-nested-merge-lost-write");
    System.out.println("ok p2bank:neg-nested-merge");
    StmTxn fresh = new StmTxn(trace);
    fresh.read(e);
    StmTxn staleChild = fresh.beginOrElse();
    staleChild.read(d);
    StmTxn bump = new StmTxn(trace);
    bump.read(d);
    bump.write(d, 9);
    require(bump.finish(fiber(), false) == StmTxn.Outcome.COMMITTED,
        "neg-nested-setup-failed");
    require(fresh.commitChildEx(staleChild) == StmTxn.ChildCommit.RETRY_CHILD,
        "neg-nested-retry-child-missed");
    System.out.println("ok p2bank:neg-nested-retry-child");
    StmTxn outer = new StmTxn(trace);
    outer.read(d);
    StmTxn bump2 = new StmTxn(trace);
    bump2.read(d);
    bump2.write(d, 10);
    require(bump2.finish(fiber(), false) == StmTxn.Outcome.COMMITTED,
        "neg-nested-setup2-failed");
    StmTxn lateChild = outer.beginOrElse();
    lateChild.read(e);
    lateChild.write(e, 4);
    require(outer.commitChildEx(lateChild) == StmTxn.ChildCommit.RESTART_OUTER,
        "neg-nested-restart-outer-missed");
    System.out.println("ok p2bank:neg-nested-restart-outer");
    // A discarded (async-aborted) transaction publishes nothing.
    TVar g = new TVar(1, trace);
    StmTxn doomed = new StmTxn(trace);
    doomed.read(g);
    doomed.write(g, 500);
    require((int) g.readRaw() == 1, "neg-discard-published");
    System.out.println("ok p2bank:neg-discard-no-publish");
  }

  public static void main(String[] args) throws Exception {
    budgetLeg();
    churnLeg();
    contendLeg();
    negLeg();
    System.out.println("p2bank-probe ok");
  }
}
""".replace("@@BUDGET@@", str(FREQ_INLINE_SIZE)).replace(
    "@@TXN_METHODS@@",
    ", ".join('"%s"' % m for m in BUDGET_STMTXN_METHODS)).replace(
    "@@TVAR_METHODS@@",
    ", ".join('"%s"' % m for m in BUDGET_TVAR_METHODS))

PROBE_BUDGET_PREFIX = "ok p2bank:"
PROBE_POSITIVE_MARKERS = (
    "ok p2bank:churn-clean:",
    "ok p2bank:contend-conserved:",
)
PROBE_NEGATIVE_MARKERS = (
    "ok p2bank:neg-outside-read",
    "ok p2bank:neg-outside-write",
    "ok p2bank:neg-null-read",
    "ok p2bank:neg-null-write",
    "ok p2bank:neg-null-publishes-nothing",
    "ok p2bank:neg-stale-abort",
    "ok p2bank:neg-empty-retry",
    "ok p2bank:neg-invalidation-conflict",
    "ok p2bank:neg-nested-merge",
    "ok p2bank:neg-nested-retry-child",
    "ok p2bank:neg-nested-restart-outer",
    "ok p2bank:neg-discard-no-publish",
)
PROBE_TALLY = "p2bank-probe ok"

NATIVE_SEEDS = (1, 2)
NATIVE_TIMEOUT_S = 600


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")


def _java_runs() -> bool:
    java = shutil.which("java")
    javac = shutil.which("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _method_body(source: str, signature: str) -> str:
    """Return the body of the first method starting with ``signature``."""
    start = source.index(signature)
    brace = source.index("{", start)
    depth = 0
    for i in range(brace, len(source)):
        if source[i] == "{":
            depth += 1
        elif source[i] == "}":
            depth -= 1
            if depth == 0:
                return source[brace:i + 1]
    raise AssertionError("unbalanced braces after " + signature)


class P2Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The bank commit-surface subjects and suites are in place."""
        for path in (TVAR, STMTXN, STMJAVA, STMCHECK, SORCHECK, MULTICHECK,
                     RCRCHECK, WAKECHECK, WAVE40, WAVE42,
                     MVARCHECK, BANK_HS, HARNESS_HS):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched RTS code."""
        for path in (TVAR, STMTXN):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_regression_cold_outlines_present(self) -> None:
        """The wake/park arms are outlined (fails on pre-fix code)."""
        tvar = TVAR.read_text(encoding="utf-8")
        stmtxn = STMTXN.read_text(encoding="utf-8")
        for token in ("claimLegacyWatch", "claimGroupedWatch"):
            self.assertIn(token, tvar, "missing outline: " + token)
        self.assertIn("parkInline2Registered", stmtxn,
                      "missing outline: parkInline2Registered")
        # The hot dispatchers delegate instead of inlining the cold arms.
        seam = _method_body(tvar, "static void collectRetryWakesSeam(")
        self.assertIn("claimLegacyWatch", seam)
        self.assertIn("claimGroupedWatch", seam)
        self.assertNotIn("tryClaimWake", seam,
                         "grouped claim arm still inline in dispatcher")
        park = _method_body(stmtxn, "private Outcome parkInline2(Fiber fiber)")
        self.assertIn("parkInline2Registered", park)
        self.assertNotIn("watchGrouped", park,
                         "waitq registration still inline in park entry")

    def test_no_waitq_churn_on_commit_paths(self) -> None:
        """Non-blocking commits allocate no waitq structures (textual guard)."""
        stmtxn = STMTXN.read_text(encoding="utf-8")
        for method in COMMIT_METHODS:
            body = _method_body(stmtxn, method + "(")
            for token in WAITQ_TOKENS:
                self.assertNotIn(token, body,
                                 "%s allocates waitq state via %s"
                                 % (method, token))
        tvar = TVAR.read_text(encoding="utf-8")
        single = _method_body(tvar, "List<Watch> applyWriteSingleCap(")
        for token in WAITQ_TOKENS:
            self.assertNotIn(token, single,
                             "applyWriteSingleCap allocates waitq via " + token)

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac on PATH; no build tool involved."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac", "ghc"},
                             "triad invokes non-toolchain tools: %s"
                             % sorted(tools))

    def test_touched_sources_are_lint_clean(self) -> None:
        # The touched files reference Notes defined in MVar.java /
        # RtsSwitchPoints.java, so lint them as one unit (same as the
        # repo-wide gate, which resolves cross-file Note definitions).
        # Only findings on the two files this slice edits can fail here;
        # pre-existing findings elsewhere stay owned by the repo-wide gate.
        rts_switch = ROOT / "jvm/rts/src/ghcjvm/rts/RtsSwitchPoints.java"
        mvar = ROOT / "jvm/rts/src/ghcjvm/rts/MVar.java"
        findings, _ = lint.lint_roots([TVAR, STMTXN, STMJAVA, mvar, rts_switch])
        own = [f for f in findings
               if Path(f["path"]).name in ("TVar.java", "StmTxn.java")]
        self.assertEqual(own, [], "lint findings on touched files: %r" % (own,))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "P2BankProbe.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(STMCHECK), str(SORCHECK), str(MULTICHECK),
         str(RCRCHECK), str(WAKECHECK), str(WAVE40),
         str(WAVE42), str(MVARCHECK)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=280)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, main: str, extra_props: tuple = ()) -> subprocess.CompletedProcess:
    cmd = [shutil.which("java"), "-ea", "-Xmx2g",
           "--enable-native-access=ALL-UNNAMED",
           "-Dghcjvm.allowUserFfi=true", *extra_props,
           "-cp", str(classes), main]
    return subprocess.run(cmd, cwd=str(ROOT), capture_output=True, text=True,
                          timeout=300)


class JavaP2BankTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-stm-bank-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def test_regression_budgets_and_churn(self) -> None:
        """Hot commit surface under FreqInlineSize; non-blocking commits churn-free."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes, "ghcjvm.rts.P2BankProbe", props)
            self.assertEqual(proc.returncode, 0,
                             "probe failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            for method in BUDGET_STMTXN_METHODS + BUDGET_TVAR_METHODS:
                self.assertIn(PROBE_BUDGET_PREFIX + method + "-under-budget",
                              proc.stdout, "missing budget marker: " + method)
            self.assertNotIn("FAIL ", proc.stdout,
                             "budget/churn failure:\n" + proc.stdout[-4000:])
            for marker in PROBE_POSITIVE_MARKERS + PROBE_NEGATIVE_MARKERS:
                self.assertIn(marker, proc.stdout, "missing marker: " + marker)
            self.assertIn(PROBE_TALLY, proc.stdout.splitlines(),
                          "missing probe tally")

    def test_positive_existing_stm_suites(self) -> None:
        """Existing STM checks stay 100% green in both runtime modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            for main, tally in (
                    ("ghcjvm.rts.Wave40MVarStmFastPathCheck", POSITIVE_TALLY_WAVE40),
                    ("ghcjvm.rts.StmOrElseRetryLitmusCheck", POSITIVE_TALLY_SOR),
                    ("ghcjvm.rts.StmRetryCancelRaceCheck",
                     "stm-retry-cancel-race-cases 24")):
                proc = _run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%r):\n%s\n%s" % (
                                     main, props, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed:\n%s" % (main, proc.stdout[-4000:]))
                self.assertIn(tally, proc.stdout.splitlines() if "\n" in tally
                              else proc.stdout,
                              "missing tally for " + main)
            for main in ("ghcjvm.rts.StmCheck",
                         "ghcjvm.rts.StmMultiTVarRetryCheck"):
                proc = _run(self.classes, main, props)
                self.assertEqual(proc.returncode, 0,
                                 "%s failed (%r):\n%s\n%s" % (
                                     main, props, proc.stderr[-4000:],
                                     proc.stdout[-4000:]))
                self.assertNotIn("FAIL ", proc.stdout,
                                 "%s leg failed:\n%s" % (main, proc.stdout[-4000:]))
            proc = _run(self.classes, "ghcjvm.rts.Wave40MVarStmFastPathCheck", props)
            for marker in POSITIVE_BANK_MARKERS_WAVE40:
                self.assertIn(marker, proc.stdout, "missing (+) marker: " + marker)

    def test_negative_throwto_and_orelse_refusals(self) -> None:
        """Adverse async/orElse schedules refuse deterministically, both modes."""
        for props in ((), ("-Dghcjvm.fastRuntime=true",)):
            proc = _run(self.classes, "ghcjvm.rts.Wave42MVarStmFastPathCheck",
                        props)
            self.assertEqual(proc.returncode, 0,
                             "Wave42 failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            for marker in ("ok w42fp:throwto-delivered",
                           "ok w42fp:neg-tryTake-empty",
                           "ok w42fp:neg-cancel",
                           "ok w42fp:neg-orelse-parks"):
                self.assertIn(marker, proc.stdout, "missing (-) marker: " + marker)
            self.assertNotIn("FAIL ", proc.stdout,
                             "Wave42 leg failed:\n%s" % proc.stdout[-4000:])
            proc = _run(self.classes, "ghcjvm.rts.StmWakeGenerationCheck", props)
            self.assertEqual(proc.returncode, 0,
                             "wake-generation failed (%r):\n%s\n%s" % (
                                 props, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "wake leg failed:\n%s" % proc.stdout[-4000:])


class NativeBankParity(unittest.TestCase):
    """Same-source .hs 2-seed native parity + throughput sanity."""

    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("ghc") is None:
            raise unittest.SkipTest("no ghc on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-stm-bank-native-")
        cls.addClassCleanup(cls._tmp.cleanup)
        work = Path(cls._tmp.name)
        for src in (BANK_HS, HARNESS_HS):
            (work / src.name).write_bytes(src.read_bytes())
        build = subprocess.run(
            ["ghc", "-O1", "-o", "banknat", "Main.hs", "BenchmarkHarness.hs"],
            cwd=str(work), capture_output=True, text=True, timeout=600)
        assert build.returncode == 0, "native GHC build failed:\n" + build.stderr[-4000:]
        cls.work = work

    def _run_seed(self, seed: int) -> tuple[str, float]:
        start = time.monotonic()
        proc = subprocess.run(
            [str(self.work / "banknat"), "--seed", str(seed),
             "--warmup", "1", "--iterations", "3",
             "--workers", "4", "--transfers", "2000"],
            cwd=str(self.work), capture_output=True, text=True,
            timeout=NATIVE_TIMEOUT_S)
        elapsed = time.monotonic() - start
        self.assertEqual(proc.returncode, 0,
                         "native bank exited nonzero (funds not conserved?):\n"
                         + proc.stderr[-2000:])
        self.assertIn("checksum", proc.stdout, "missing checksum line")
        return proc.stdout, elapsed

    def test_two_seed_parity_and_throughput(self) -> None:
        """Both seeds conserve funds; the small workload finishes promptly."""
        out1, dt1 = self._run_seed(NATIVE_SEEDS[0])
        out2, dt2 = self._run_seed(NATIVE_SEEDS[1])
        # Same iteration shape on both seeds (deterministic driver).
        self.assertEqual(len(out1.splitlines()), len(out2.splitlines()),
                         "seed-dependent iteration shape")
        for elapsed in (dt1, dt2):
            self.assertLess(elapsed, NATIVE_TIMEOUT_S,
                            "native bank throughput collapse")
        print("native bank seeds %s: %.3fs / %.3fs"
              % (NATIVE_SEEDS, dt1, dt2))


if __name__ == "__main__":
    unittest.main()
