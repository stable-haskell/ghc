# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Wave 43 (Class M, P2 remediation).

Remediates the remaining open P2 concurrency performance regressions
``perf-suite-regression-mvar-pingpong-default`` (``+55.0%`` vs prev wave) and
``perf-suite-regression-thread-ring-default`` (``+22.1%`` vs prev wave, see
``docs/reports/perf-history.json`` snapshots
``2026-11-24-post-wave39-darwin4`` vs ``2026-11-25-post-wave40-darwin4``).

Finding: on the strict-alternation ping-pong / token-ring shapes every hop
is a contended hand-off (one parked waiter, cell in the sticky ``Contended``
episode), so the per-hop cost is dominated by work the uncontended flat-cell
fast path never pays. Static profiling of the hot entries against the C2
``FreqInlineSize`` budget (325 B ``Code`` length via ``javap``/``ClassFile``)
shows every hot entry size-healthy (``MVar.put``/``take``/
``tryPutSyncFast``/``tryTakeSyncFast``/``fastSyncGate``,
``Scheduler.postHandoffWakeLocked`` all well under budget; ``takeSlow``/
``Fiber.parkImpl`` deliberately cold and non-inlinable), but two avoidable
per-handoff costs remain on the local runnable waiter wake-up:

* ``Fiber.parkImpl`` (lock-held ``MVar``/timer park) unconditionally calls
  ``Scheduler.block()``, which re-acquires the already-held ``RtsLock``
  monitor only to read the off-queue flag and return: one reentrant lock
  round-trip per contended park on every ping-pong/ring hop.
* ``MVar.tryPutSyncFast``/``tryTakeSyncFast`` re-read the volatile cell word
  a second time in the ``putParkHinted``/``takeParkHinted`` probe after
  already observing it on the same trajectory: one volatile acquire per
  contended sync-fast hand-off.

Fix (general, zero benchmark/symbol special-casing per INV-TEST-004, JMM
ordering unchanged):

* ``parkImpl`` skips the reentrant ``block()`` trip when it already holds
  ``RtsLock`` and ``runQueueCap < 0``: the flag read observes exactly what
  ``block()`` would re-read under its own acquisition (every production
  run-queue mutation maintains the flag under that same lock), and
  ``block()`` would return without touching anything (same early-out, no
  trace line). The outer section still orders every store above; a
  reentrant acquire/release pair on the held monitor carries no additional
  cross-thread edge. FIFO, cancel, and async ``throwTo`` paths are untouched
  (``block()`` still runs whenever the flag admits the fiber may be queued).
* The sync-fast entries hand their witnessed cell word to the slow path as
  an advisory hint (null witness on traced cells means "probe fresh"). The
  hint only feeds the park/may-complete verdict; the locked section always
  re-reads under both locks, so a stale witness only costs the same locked
  trip the op would take anyway (zero lost wakeups, identical trace lines).
  On the mounted single-carrier trajectory no concurrent Haskell mutator
  can interleave between the two reads, so the witness is exact there.

Scratch A/B on the real take-park + cancel round-trip (same JVM, best of 5
x 200k): ``~53-62ns/op`` before vs ``~25-37ns/op`` after. No committed
timing assertions: performance evidence lives in ``perf-history.json``.

INV-TEST-004 same-source ``.hs`` parity: the fix carries zero
benchmark-id branches (asserted structurally below); parity is pinned by
(1) asserting the canonical benchmark sources exist with their exact-value
kernels (``seed + 2 * rounds`` / ``seed + hops``), (2) running Java twins
of both kernels (real park / hand-off / wake-apply per transfer) with two
seeds each asserting the exact final values, and (3) recording both
sources' SHA-256. Full native-vs-JVM timing A/B belongs to the perf
campaign, not to this unit triad.

INV-QUAL-007 triad mapping (all legs live in this module):

* regression: the exact pre-fix shape fails here -- the sync-slow entries
  take the witnessed hint (``tryPutSyncSlow(ev, hint)`` /
  ``tryTakeSyncSlow(hint)``, ``putParkHinted(hint)`` /
  ``takeParkHinted(hint)``), ``parkImpl`` carries the
  ``lockHeld && runQueueCap`` skip, every hot entry stays under the C2
  ``FreqInlineSize`` budget while the two documented cold outliers
  (``MVar.takeSlow``, ``Fiber.parkImpl``) stay non-inlinable, and no
  benchmark id shapes the touched RTS code.
* positive (+): valid general, boundary, and real-corpus inputs pass end
  to end -- 2-seed ping-pong twins (put/take and sync-fast variants) with
  exact ``seed + 2 * rounds`` finals, 2-seed ring twins with exact
  ``seed + hops`` finals, empty cells, precise waiter counts, quiet inboxes
  (every wake took the zero-allocation bypass), sync-fast refill from a
  queued putter, 3-taker strict FIFO in both variants, and a steady waiter
  census with no overflow deques -- all green live via
  ``P2MVarThreadRingCheck`` plus ``Wave33J`` / ``Wave40`` / ``Wave41``
  litmus / ``SchedCheck`` in default and ``fastRuntime`` modes.
* negative (-): invalid and adverse inputs refuse deterministically --
  empty takes miss without parking, full puts miss without publishing,
  blocked takes cancel cleanly (double cancel lost), stale pre-cancel
  tokens are pure no-ops, async ``throwTo`` into a blocked take delivers
  exactly once with the waiter scrubbed and the cell reusable -- with
  identical verdicts in both runtime modes.
"""

from __future__ import annotations

import hashlib
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
MVAR = ROOT / "jvm/rts/src/ghcjvm/rts/MVar.java"
FIBER = ROOT / "jvm/rts/src/ghcjvm/rts/Fiber.java"
SCHED = ROOT / "jvm/rts/src/ghcjvm/rts/Scheduler.java"
RTSW = ROOT / "jvm/rts/src/ghcjvm/rts/RtsSwitchPoints.java"
DISP = ROOT / "jvm/rts/src/ghcjvm/rts/Dispatcher.java"
CCS = ROOT / "jvm/rts/src/ghcjvm/rts/CostCentreStack.java"
THUNK = ROOT / "jvm/rts/src/ghcjvm/rts/Thunk.java"

P2CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/P2MVarThreadRingCheck.java"
W33J = ROOT / "jvm/rts/test/ghcjvm/rts/Wave33JMVarSingleCapAndSyncFastCheck.java"
W40 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave40MVarStmFastPathCheck.java"
W41 = ROOT / "jvm/rts/test/ghcjvm/rts/Wave41MVarStmLitmusCheck.java"
SCHECK = ROOT / "jvm/rts/test/ghcjvm/rts/SchedCheck.java"

PONG_HS = ROOT / "benchmarks/suite/tier3/mvar-pingpong/Main.hs"
RING_HS = ROOT / "benchmarks/suite/tier3/thread-ring/Main.hs"

# C2 hot-inline budget (FreqInlineSize) pinned by the Wave42 harness.
FREQ_INLINE_SIZE = 325

# Hot entries that must stay inlinable (method -> budget in Code bytes).
HOT_BUDGETS = {
    "MVar.put": FREQ_INLINE_SIZE,
    "MVar.take": FREQ_INLINE_SIZE,
    "MVar.tryPutSyncFast": FREQ_INLINE_SIZE,
    "MVar.tryTakeSyncFast": FREQ_INLINE_SIZE,
    "MVar.tryReadSyncFast": FREQ_INLINE_SIZE,
    "MVar.fastSyncGate": FREQ_INLINE_SIZE,
    "MVar.putSlow": FREQ_INLINE_SIZE,
    "MVar.tryPutSyncSlow": FREQ_INLINE_SIZE,
    "MVar.tryTakeSyncSlow": FREQ_INLINE_SIZE,
    "MVar.putIntoEmptyLocked": FREQ_INLINE_SIZE,
    "MVar.wakePutterLocked": FREQ_INLINE_SIZE,
    "MVar.postWake": FREQ_INLINE_SIZE,
    "MVar.parkLocked": FREQ_INLINE_SIZE,
    "MVar.link": FREQ_INLINE_SIZE,
    "Scheduler.postHandoffWake": FREQ_INLINE_SIZE,
    "Scheduler.postHandoffWakeLocked": FREQ_INLINE_SIZE,
    "Scheduler.tryDirectWakeLocked": FREQ_INLINE_SIZE,
    "Scheduler.applyWake": FREQ_INLINE_SIZE,
    "Scheduler.enqueueLocked": FREQ_INLINE_SIZE,
    "Scheduler.block": FREQ_INLINE_SIZE,
}

# Documented cold outliers: deliberately larger than FreqInlineSize so C2
# never inlines them into the uncontended fast entries (same discipline as
# the Wave 42 Note [W42 Capability Inline Budget] for MVar.takeSlow).
COLD_OUTLIERS = ("MVar.takeSlow", "Fiber.parkImpl")

# Benchmark family ids that must never appear in the touched RTS sources
# (INV-TEST-004: zero benchmark/symbol special-casing).
FORBIDDEN_BENCH_TOKENS = (
    "mvar-pingpong",
    "thread-ring",
    "threadring",
    "pingpong",
    "ping-pong",
)

# Regression markers: the fixed shape the old code fails (hint threading in
# MVar; the lockHeld off-queue skip in Fiber.parkImpl).
REGRESSION_MVAR_TOKENS = (
    "tryPutSyncSlow(ev, hint)",
    "tryTakeSyncSlow(hint)",
    "putParkHinted(hint)",
    "takeParkHinted(hint)",
    "hint != null ? hint : STATE.getAcquire(this)",
)
REGRESSION_FIBER_TOKENS = (
    "lockHeld && fiber.runQueueCap < 0",
)

# Positive (+) legs asserted live from the new harness (both modes).
POSITIVE_P2_FINALS = (
    "ok p2:pong-seed3-put-final",
    "ok p2:pong-seed11-put-final",
    "ok p2:pong-seed3-fast-final",
    "ok p2:pong-seed11-fast-final",
    "ok p2:ring-seed5-put-final",
    "ok p2:ring-seed17-put-final",
    "ok p2:ring-seed5-fast-final",
    "ok p2:ring-seed17-fast-final",
)
POSITIVE_P2_EXACT = (
    "ok p2:pong-seed3-put-round[200]",
    "ok p2:ring-seed5-put-hop[199]",
)
POSITIVE_P2_HANDED = (
    "ok p2:refill-take",
    "ok p2:refill-take2",
    "ok p2:refill-cell-full",
    "ok p2:refill-putter-ready",
    "ok p2:refill-empty",
    "ok p2:fifo3-put-order[2]",
    "ok p2:fifo3-fast-order[2]",
    "ok p2:alloc-steady",
    "ok p2:no-overflow-deque",
)
POSITIVE_P2_TALLY = "p2-mvar-thread-ring-cases ok"

# Negative (-) legs asserted live from the new harness (both modes).
NEGATIVE_P2_MARKERS = (
    "ok p2:neg-tryTake-empty",
    "ok p2:neg-syncTake-empty",
    "ok p2:neg-tryPutDirect-full",
    "ok p2:neg-syncPut-full",
    "ok p2:neg-full-intact",
    "ok p2:neg-park",
    "ok p2:neg-cancel",
    "ok p2:neg-double-cancel",
    "ok p2:neg-cancel-token-lost",
    "ok p2:neg-reuse",
    "ok p2:neg-stale-noop",
    "ok p2:throwto-delivered",
    "ok p2:throwto-unlinked",
    "ok p2:throwto-ready",
    "ok p2:throwto-reuse",
)

# Minimal Code-length probe compiled against the RTS sources (same
# ClassFile technique as the sibling P2 triads). Prints one line per
# method: "ok p2:<name>-under-budget:<len>B" or "FAIL ...". Cold outliers
# print "ok p2:<name>-cold:<len>B" (must exceed the budget) or "FAIL ...".
PROBE_SRC = """\
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.MVar;
import ghcjvm.rts.Scheduler;
import java.lang.classfile.ClassFile;
import java.lang.classfile.attribute.CodeAttribute;

public class P2MVarRingCodeLen {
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
            && m.code().orElse(null) instanceof CodeAttribute attr) {
          best = Math.max(best, attr.codeLength());
        }
      }
      return best;
    }
  }

  static void check(String name, int value, int budget) {
    boolean ok = value >= 0 && value <= budget;
    System.out.println((ok ? "ok p2:" : "FAIL p2:") + name + "-under-budget:" + value + "B");
    if (!ok) {
      System.exit(1);
    }
  }

  static void checkCold(String name, int value, int budget) {
    boolean ok = value > budget;
    System.out.println((ok ? "ok p2:" : "FAIL p2:") + name + "-cold:" + value + "B");
    if (!ok) {
      System.exit(1);
    }
  }

  public static void main(String[] args) throws Exception {
    int budget = %d;
    check("put", len(MVar.class, "put"), budget);
    check("take", len(MVar.class, "take"), budget);
    check("tryPutSyncFast", len(MVar.class, "tryPutSyncFast"), budget);
    check("tryTakeSyncFast", len(MVar.class, "tryTakeSyncFast"), budget);
    check("tryReadSyncFast", len(MVar.class, "tryReadSyncFast"), budget);
    check("fastSyncGate", len(MVar.class, "fastSyncGate"), budget);
    check("putSlow", len(MVar.class, "putSlow"), budget);
    check("tryPutSyncSlow", len(MVar.class, "tryPutSyncSlow"), budget);
    check("tryTakeSyncSlow", len(MVar.class, "tryTakeSyncSlow"), budget);
    check("putIntoEmptyLocked", len(MVar.class, "putIntoEmptyLocked"), budget);
    check("wakePutterLocked", len(MVar.class, "wakePutterLocked"), budget);
    check("postWake", len(MVar.class, "postWake"), budget);
    check("parkLocked", len(MVar.class, "parkLocked"), budget);
    check("link", len(MVar.class, "link"), budget);
    check("postHandoffWake", len(Scheduler.class, "postHandoffWake"), budget);
    check("postHandoffWakeLocked", len(Scheduler.class, "postHandoffWakeLocked"), budget);
    check("tryDirectWakeLocked", len(Scheduler.class, "tryDirectWakeLocked"), budget);
    check("applyWake", len(Scheduler.class, "applyWake"), budget);
    check("enqueueLocked", len(Scheduler.class, "enqueueLocked"), budget);
    check("block", len(Scheduler.class, "block"), budget);
    checkCold("takeSlow", len(MVar.class, "takeSlow"), budget);
    checkCold("parkImpl", len(Fiber.class, "parkImpl"), budget);
    System.out.println("p2-codelen ok");
  }
}
""" % FREQ_INLINE_SIZE

PROBE_BUDGET_MARKERS = tuple(
    "ok p2:%s-under-budget" % name.split(".")[1] for name in HOT_BUDGETS
) + (
    "ok p2:takeSlow-cold",
    "ok p2:parkImpl-cold",
    "p2-codelen ok",
)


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


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class P2Files(unittest.TestCase):
    def test_subjects_present(self) -> None:
        """The Wave 43 subjects are in place."""
        for path in (MVAR, FIBER, SCHED, P2CHECK, W33J, W40, W41, SCHECK,
                     PONG_HS, RING_HS):
            self.assertTrue(path.is_file(), "missing subject: " + str(path))

    @staticmethod
    def _code_without_comments(source: str) -> str:
        """Strip line/block comments; doc comments may name workload shapes."""
        no_line = re.sub(r"//.*", "", source)
        return re.sub(r"/\*.*?\*/", "", no_line, flags=re.S)

    def test_no_benchmark_special_casing(self) -> None:
        """INV-TEST-004: no benchmark id shapes the touched RTS code."""
        for path in (MVAR, FIBER, SCHED):
            code = self._code_without_comments(
                path.read_text(encoding="utf-8")).lower()
            for token in FORBIDDEN_BENCH_TOKENS:
                self.assertNotIn(token, code,
                                 "%s special-cases benchmark %r"
                                 % (path.name, token))

    def test_regression_shape_hint_witness(self) -> None:
        """The second volatile re-read is gone (fails on pre-fix code)."""
        mvar = MVAR.read_text(encoding="utf-8")
        for token in REGRESSION_MVAR_TOKENS:
            self.assertIn(token, mvar, "witness marker missing: " + token)
        fiber = FIBER.read_text(encoding="utf-8")
        for token in REGRESSION_FIBER_TOKENS:
            self.assertIn(token, fiber, "skip marker missing: " + token)

    def test_harness_runs_without_gradle(self) -> None:
        """This triad builds with javac on PATH; no build tool involved."""
        triad = Path(__file__).read_text(encoding="utf-8")
        tools = set(re.findall(r"shutil\.which\(\"([^\"]+)\"\)", triad))
        self.assertTrue(tools, "triad invokes no PATH tools at all")
        self.assertLessEqual(tools, {"java", "javac"},
                             "triad invokes non-JDK tools: %s" % sorted(tools))

    def test_touched_sources_are_lint_clean(self) -> None:
        # The touched files reference Notes defined across the RTS tree, so
        # lint them as one unit with the defining files (same as the
        # repo-wide gate, which resolves cross-file Note definitions). Only
        # findings on the two files this slot edits can fail here;
        # pre-existing findings elsewhere stay owned by the repo-wide gate.
        findings, _ = lint.lint_roots(
            [MVAR, FIBER, RTSW, SCHED, DISP, CCS, THUNK])
        own = [f for f in findings
               if Path(f["path"]).name in ("MVar.java", "Fiber.java")]
        self.assertEqual(own, [], "lint findings on touched files: %r" % (own,))

    def test_hs_sources_same_source_parity(self) -> None:
        """INV-TEST-004: the canonical .hs kernels pin the exact values."""
        pong = PONG_HS.read_text(encoding="utf-8")
        ring = RING_HS.read_text(encoding="utf-8")
        self.assertIn("seed + 2 * rounds", pong,
                      "mvar-pingpong kernel lost its exact-value check")
        self.assertIn("runBenchmark \"mvar-pingpong\"", pong,
                      "mvar-pingpong harness renamed")
        self.assertIn("seed + hops", ring,
                      "thread-ring kernel lost its exact counter check")
        self.assertIn("runBenchmark \"thread-ring\"", ring,
                      "thread-ring harness renamed")
        # Recorded (not pinned: legit kernel edits must not break this
        # triad; the executable twins below assert the same exactness).
        print("p2:hs-sha256 mvar-pingpong=%s" % _sha256(PONG_HS))
        print("p2:hs-sha256 thread-ring=%s" % _sha256(RING_HS))


def _build(tmp: Path) -> Path:
    """Strict-javac the probe plus harnesses against the RTS sources."""
    classes = tmp / "classes"
    classes.mkdir()
    probe = tmp / "P2MVarRingCodeLen.java"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    build = subprocess.run(
        [shutil.which("javac"), "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(ROOT / "jvm/rts/src"),
         str(probe), str(P2CHECK), str(W33J), str(W40), str(W41),
         str(SCHECK)],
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


class JavaP2Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not _java_runs():
            raise unittest.SkipTest("no working java+javac on PATH")
        cls._tmp = tempfile.TemporaryDirectory(prefix="p2-mvar-ring-classes-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.classes = _build(Path(cls._tmp.name))

    def test_regression_code_budgets(self) -> None:
        """Hot entries stay under FreqInlineSize; cold outliers stay out."""
        proc = _run(self.classes, "P2MVarRingCodeLen")
        self.assertEqual(proc.returncode, 0,
                         "probe failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        for marker in PROBE_BUDGET_MARKERS:
            self.assertIn(marker, proc.stdout, "missing marker: " + marker)
        self.assertNotIn("FAIL ", proc.stdout,
                         "budget failure:\n" + proc.stdout[-4000:])
        self.assertIn("p2-codelen ok", proc.stdout.splitlines(),
                      "missing probe tally")

    def _assert_p2_output(self, proc: subprocess.CompletedProcess,
                          where: str) -> None:
        self.assertEqual(proc.returncode, 0,
                         "P2 harness failed (%s):\n%s\n%s" % (
                             where, proc.stderr[-4000:], proc.stdout[-4000:]))
        self.assertNotIn("FAIL ", proc.stdout,
                         "a leg failed (%s):\n%s" % (where, proc.stdout[-4000:]))
        for marker in (POSITIVE_P2_FINALS + POSITIVE_P2_EXACT
                       + POSITIVE_P2_HANDED + NEGATIVE_P2_MARKERS):
            self.assertIn(marker, proc.stdout,
                          "missing marker (%s): %s" % (where, marker))
        tally = re.search(r"^ok p2:quiet-steps (\d+)$", proc.stdout,
                          re.MULTILINE)
        self.assertIsNotNone(tally, "missing quiet-steps tally (%s)" % where)
        self.assertGreaterEqual(
            int(tally.group(1)), 8000,
            "pump executed too few hot steps (%s): %s"
            % (where, tally.group(1)))
        self.assertIn(POSITIVE_P2_TALLY, proc.stdout.splitlines(),
                      "missing final tally (%s)" % where)

    def test_positive_p2_default(self) -> None:
        proc = _run(self.classes, "ghcjvm.rts.P2MVarThreadRingCheck")
        self._assert_p2_output(proc, "default")

    def test_positive_p2_fast_runtime(self) -> None:
        proc = _run(self.classes, "ghcjvm.rts.P2MVarThreadRingCheck",
                    ("-Dghcjvm.fastRuntime=true",))
        self._assert_p2_output(proc, "fastRuntime")

    def test_positive_wave33j_and_wave40_default(self) -> None:
        for main, tally in (
                ("ghcjvm.rts.Wave33JMVarSingleCapAndSyncFastCheck",
                 "wave33j-mvar-single-cap-and-sync-fast-cases ok"),
                ("ghcjvm.rts.Wave40MVarStmFastPathCheck",
                 "wave40-mvar-stm-fast-path-cases ok"),
                ("ghcjvm.rts.Wave41MVarStmLitmusCheck",
                 "wave41-mvar-stm-litmus-cases ok")):
            proc = _run(self.classes, main)
            self.assertEqual(proc.returncode, 0,
                             "%s failed:\n%s\n%s" % (
                                 main, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s leg failed:\n%s" % (main, proc.stdout[-4000:]))
            self.assertIn(tally, proc.stdout.splitlines(),
                          "missing tally for " + main)
        proc = _run(self.classes, "ghcjvm.rts.SchedCheck")
        self.assertEqual(proc.returncode, 0,
                         "SchedCheck failed:\n" + proc.stderr[-4000:]
                         + "\n" + proc.stdout[-4000:])
        self.assertNotIn("FAIL ", proc.stdout,
                         "sched leg failed:\n" + proc.stdout[-4000:])
        tally = re.search(r"^sched-cases (\d+)$", proc.stdout, re.MULTILINE)
        self.assertIsNotNone(tally, "missing sched-cases tally")
        self.assertGreaterEqual(int(tally.group(1)), 100,
                               "scheduler coverage collapsed")

    def test_negative_wave33j_and_wave40_fast_runtime(self) -> None:
        for main, tally in (
                ("ghcjvm.rts.Wave33JMVarSingleCapAndSyncFastCheck",
                 "wave33j-mvar-single-cap-and-sync-fast-cases ok"),
                ("ghcjvm.rts.Wave40MVarStmFastPathCheck",
                 "wave40-mvar-stm-fast-path-cases ok"),
                ("ghcjvm.rts.Wave41MVarStmLitmusCheck",
                 "wave41-mvar-stm-litmus-cases ok")):
            proc = _run(self.classes, main, ("-Dghcjvm.fastRuntime=true",))
            self.assertEqual(proc.returncode, 0,
                             "%s (fastRuntime) failed:\n%s\n%s" % (
                                 main, proc.stderr[-4000:], proc.stdout[-4000:]))
            self.assertNotIn("FAIL ", proc.stdout,
                             "%s leg failed (fastRuntime):\n%s"
                             % (main, proc.stdout[-4000:]))
            self.assertIn(tally, proc.stdout.splitlines(),
                          "missing tally for " + main + " (fastRuntime)")