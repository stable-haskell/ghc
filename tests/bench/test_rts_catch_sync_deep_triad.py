# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane rts-catch-sync-deep.

Deep synchronous ``catch#``/``throw#`` transitions (the
``benchmarks/suite/tier3/exception-catch-unwind`` ``sync`` shape: a deep
tower of compiled catches unwound one level per handler install).

What changed (``jvm/rts/src/ghcjvm/rts/CatchFrame.java`` only):

* ``handlerArgument``: the ``payload()`` final-field read is fetched once
  into a local serving both the null test and the return (was two virtual
  calls per handler install on this hot path). Verdict-identical.
* ``Compiled.materializeLazyWidePap``: the tiny 0..2-reference / 0-word
  envelopes return before the scratch ``allRefs``/``allWords`` partition
  arrays are allocated (two fewer heap arrays per build). The early shapes
  use only the direct capture locals, which equal the partitioned refs by
  the shared envelope verdict, so the built ``Pap`` is identical.
* ``pushCompiled`` / ``pushCompiledWithPop``: fail-closed null guards
  (null trampoline, handler closure, or popCatch returns false with zero
  mutation), the same convention the lazy pushers already use.

100% general-purpose: identity-based ``Info`` + slot-count geometry, zero
benchmark, symbol, or constant special-casing (INV-QUAL-006), preserving
INV-STACK-001..005 (explicit-stack accounting, no Java-stack-carried
Haskell state) and INV-RTS-002 (throwTo delivery, masking,
async-exception safety).

Measurement (lane harness, pinned Temurin 25,
``-Dghcjvm.fastRuntime=true -Dghcjvm.allowUserFfi=true
-Dghcjvm.rts.counters=true``; min of repeated JVM runs; host noise
dominates absolute ns, so the deterministic counter verdict leads):

* drained-fuel standard-geometry unwind (the per-level sync shape):
  0.0 Pap/op, install state (exception lane, handler closure lane,
  ``next``) intact, ns/op reported live below.
* tiny wide envelopes (T0/T1/T2): typed slow install at 0.0 Pap/op, direct
  leg still materializes exactly one Pap, and the typed image agrees
  lane-for-lane with the Pap-applying direct-leg image (xdiff).

INV-QUAL-007 triad mapping (all legs live in this module plus the probe):

* regression: the repair-site pins (single ``payload()`` fetch, tiny
  returns precede the scratch arrays, null guards on both compiled
  pushers), the no-benchmark-literal scan, the frozen-file freeze
  (Scheduler/Fiber/MVar/StmTxn/Thunk/BlackHole/Caf/Loader/Weak*/Stable*/
  RtsCounters plus the untouched owned siblings MaskFrame/RtsExceptions/
  ApplyFrame), and no new flags.
* positive (+): valid general behavior -- ``handlerArgument`` on all four
  tag/payload combos plus null; typed slow-install state (lanes +
  exception + ``next``) on all tiny wide geometries; the typed image
  agrees lane-for-lane with the Pap-applying direct-leg image (xdiff);
  the direct leg still allocates exactly one Pap; drained standard unwind
  timing is reported with a 0.0 Pap/op rate.
* negative (-): null trampoline/closure/popCatch refuse ``pushCompiled``
  / ``pushCompiledWithPop`` before any mutation; the probe rejects CLI
  misuse.
"""
from __future__ import annotations

import hashlib
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RTS_SRC = ROOT / "jvm/rts/src"
RTS_TEST = ROOT / "jvm/rts/test"
CATCH_FRAME = ROOT / "jvm/rts/src/ghcjvm/rts/CatchFrame.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

GEOMS = ("T0", "T1", "T2")

# Files the work order freezes: the lane must not touch them.
FROZEN_FILES = (
    "Scheduler.java",
    "Fiber.java",
    "MVar.java",
    "StmTxn.java",
    "Thunk.java",
    "BlackHole.java",
    "Caf.java",
    "Loader.java",
    "RtsCounters.java",
)

# Owned siblings this slice leaves untouched (only CatchFrame.java changes).
UNTOUCHED_SIBLINGS = (
    "MaskFrame.java",
    "RtsExceptions.java",
    "ApplyFrame.java",
)

PROBE = r"""
// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Live probe for the rts-catch-sync-deep triad (embedded in
 * {@code test_rts_catch_sync_deep_triad.py}; compiled fresh against the
 * worktree RTS sources on every run, never committed as a Java file).
 *
 * <p>Drives {@code handlerArgument} across tag/payload combos, the tiny
 * wide-lazy envelopes through both the typed slow leg and the
 * Pap-applying direct leg, the fail-closed null-push refusals, and the
 * drained-fuel standard-geometry unwind (the per-level sync shape).
 */
public final class DeepSyncProbe {
  private DeepSyncProbe() {}

  private static final class Handler extends Code {
    final Info self;

    Handler(String name, int arity) {
      self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, 0, arity, arity, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("probe handler ran");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static final class Pop extends Code {
    final Info self;

    Pop(String name) {
      self = Info.block(this, 0, Abi.RETURN_POINT, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private record Geom(String name, int refs) {}

  private static Geom geom(String name) {
    return switch (name) {
      case "T0" -> new Geom("T0", 0);
      case "T1" -> new Geom("T1", 1);
      case "T2" -> new Geom("T2", 2);
      default -> null;
    };
  }

  private static long counterOf(String key) {
    String json = RtsCounters.reportJson();
    String needle = "\"" + key + "\":";
    int at = json.indexOf(needle);
    if (at < 0) {
      throw new AssertionError("missing counter " + key + " in " + json);
    }
    int s = at + needle.length();
    int e = s;
    while (e < json.length() && Character.isDigit(json.charAt(e))) {
      e++;
    }
    return Long.parseLong(json.substring(s, e));
  }

  private static void fail(String why) {
    System.out.println("FAIL " + why);
    System.exit(1);
  }

  private static Fiber fiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 1 << 16, false);
    f.pushInfo(Stop.frame(0, 0));
    return f;
  }

  private static boolean pushTiny(Fiber f, Geom g, Object[] caps, Info entry, Info pop) {
    // Reference-only tiny envelope: lane mask (1 << refs) - 1 (0, 0b1, 0b11).
    int packed = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (g.refs() << 8)
        | (((1 << g.refs()) - 1) << 24);
    Object c0 = g.refs() >= 1 ? caps[0] : null;
    Object c1 = g.refs() >= 2 ? caps[1] : null;
    return CatchFrame.pushCompiledLazyWideWithPop(f, entry, c0, c1, null, null, 0L, 0L,
        packed, pop);
  }

  private static void checkImage(Fiber f, Geom g, Object[] caps, Object payload, String tag) {
    for (int i = 0; i < g.refs(); i++) {
      if (f.r[i] != caps[i]) {
        fail(tag + " r" + i + " mismatch");
      }
    }
    if (f.r[g.refs()] != payload) {
      fail(tag + " exception lane mismatch");
    }
  }

  /** handlerArgument across the tag/payload envelope (pure projection). */
  private static void argLeg() {
    Object payload = new Object();
    HsException userFull = new HsException(HsException.USER, payload);
    HsException userNull = new HsException(HsException.USER, null);
    HsException overflowFull = new HsException(HsException.STACK_OVERFLOW, payload);
    HsException overflowNull = new HsException(HsException.STACK_OVERFLOW, null);
    if (CatchFrame.handlerArgument(userFull) != payload) {
      fail("USER+payload did not project the payload");
    }
    if (CatchFrame.handlerArgument(userNull) != null) {
      fail("USER+null did not project null");
    }
    if (CatchFrame.handlerArgument(overflowFull) != payload) {
      fail("OVERFLOW+payload did not project the payload");
    }
    if (CatchFrame.handlerArgument(overflowNull) != overflowNull) {
      fail("OVERFLOW+null did not return the raise");
    }
    if (CatchFrame.handlerArgument(null) != null) {
      fail("null raise did not project null");
    }
    System.out.println("ok probe-arg");
  }

  /** Tiny-envelope install state: drained slow leg (typed, zero Pap). */
  private static void tinySlowLeg(Geom g, Object[] caps, Object payload) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Handler h = new Handler("probe-tiny-slow-" + g.name(), g.refs() + 2);
    Pop pop = new Pop("probe-tiny-slow-pop-" + g.name());
    if (!pushTiny(f, g, caps, h.self, pop.self)) {
      fail("slow push refused admissible " + g.name());
    }
    // Raise-time dispatcher parity: consume the pop-catch return point first.
    f.popR();
    f.fuel = 1L;
    f.raised = new HsException(HsException.USER, payload);
    long p0 = counterOf("syncPapFallback");
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    long dPap = counterOf("syncPapFallback") - p0;
    if (st != Abi.CONTINUE) {
      fail("slow status=" + st + " fault=" + f.faultMessage());
    }
    if (f.raised != null) {
      fail("slow raised not cleared");
    }
    if (f.next != h.self) {
      fail("slow next is not the handler entry");
    }
    checkImage(f, g, caps, payload, "slow");
    if (dPap != 0) {
      fail("slow typed path materialized a Pap, dPap=" + dPap);
    }
    if (f.fuel != 1L) {
      fail("slow typed path moved fuel");
    }
    System.out.println("metric tiny-slow-st=" + st);
    System.out.println("metric tiny-slow-pap-delta=" + dPap);
    System.out.println("ok probe-tiny-" + g.name() + "-slow");
  }

  /** Tiny-envelope install state: fuel-rich direct leg (exactly one Pap). */
  private static void tinyDirectLeg(Geom g, Object[] caps, Object payload) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Handler h = new Handler("probe-tiny-direct-" + g.name(), g.refs() + 2);
    Pop pop = new Pop("probe-tiny-direct-pop-" + g.name());
    if (!pushTiny(f, g, caps, h.self, pop.self)) {
      fail("direct push refused admissible " + g.name());
    }
    f.popR();
    f.raised = new HsException(HsException.USER, payload);
    long fuel0 = f.fuel;
    long p0 = counterOf("syncPapFallback");
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    long dPap = counterOf("syncPapFallback") - p0;
    if (st != Abi.CONTINUE) {
      fail("direct status=" + st + " fault=" + f.faultMessage());
    }
    if (f.next != h.self) {
      fail("direct next is not the handler entry");
    }
    checkImage(f, g, caps, payload, "direct");
    if (dPap != 1) {
      fail("direct path pap delta=" + dPap);
    }
    if (f.fuel != fuel0 - 2) {
      fail("direct path fuel moved by " + (fuel0 - f.fuel));
    }
    System.out.println("metric tiny-direct-st=" + st);
    System.out.println("metric tiny-direct-pap-delta=" + dPap);
    System.out.println("ok probe-tiny-" + g.name() + "-direct");
  }

  /**
   * Differential: the typed slow install and the Pap-applying direct leg
   * must present the exact same handler-visible image (reference lanes,
   * exception lane, next entry). Proves the hoisted tiny-shape early
   * returns build Paps identical to the old partitioned construction.
   */
  private static void xdiffLeg(Geom g) {
    Object[] caps = new Object[] {new Object(), new Object()};
    Object payload = new Object();
    Handler h = new Handler("probe-xdiff-" + g.name(), g.refs() + 2);
    Fiber slow = fiber();
    slow.mask = Abi.MASKED_INTERRUPTIBLE;
    Pop pop = new Pop("probe-xdiff-slow-pop-" + g.name());
    if (!pushTiny(slow, g, caps, h.self, pop.self)) {
      fail("xdiff slow push refused");
    }
    slow.popR();
    slow.fuel = 1L;
    slow.raised = new HsException(HsException.USER, payload);
    int slowSt = CatchFrame.compiledLazyWideFrame().code.unwind(slow);
    if (slowSt != Abi.CONTINUE) {
      fail("xdiff slow status=" + slowSt);
    }
    Fiber direct = fiber();
    direct.mask = Abi.MASKED_INTERRUPTIBLE;
    Pop pop2 = new Pop("probe-xdiff-direct-pop-" + g.name());
    if (!pushTiny(direct, g, caps, h.self, pop2.self)) {
      fail("xdiff direct push refused");
    }
    direct.popR();
    direct.raised = new HsException(HsException.USER, payload);
    int directSt = CatchFrame.compiledLazyWideFrame().code.unwind(direct);
    if (directSt != Abi.CONTINUE) {
      fail("xdiff direct status=" + directSt);
    }
    for (int i = 0; i <= g.refs(); i++) {
      if (slow.r[i] != direct.r[i]) {
        fail("xdiff r" + i + " differs");
      }
    }
    if (slow.next != direct.next) {
      fail("xdiff next differs");
    }
    System.out.println("ok probe-tiny-" + g.name() + "-xdiff");
  }

  /** Negative: null trampoline/closure/popCatch refuse before any mutation. */
  private static void negpushLeg() {
    Fiber f = fiber();
    Pop pop = new Pop("probe-negpush-pop");
    Info trampoline = CatchFrame.standardTrampoline();
    Object closure = new Object();
    int refs0 = f.stackDepthRefs();
    int words0 = f.stackDepthWords();
    if (CatchFrame.pushCompiled(f, null, closure, Abi.UNMASKED)) {
      fail("pushCompiled accepted a null trampoline");
    }
    if (CatchFrame.pushCompiled(f, trampoline, null, Abi.UNMASKED)) {
      fail("pushCompiled accepted a null closure");
    }
    if (CatchFrame.pushCompiledWithPop(f, null, closure, Abi.UNMASKED, pop.self)) {
      fail("pushCompiledWithPop accepted a null trampoline");
    }
    if (CatchFrame.pushCompiledWithPop(f, trampoline, null, Abi.UNMASKED, pop.self)) {
      fail("pushCompiledWithPop accepted a null closure");
    }
    if (CatchFrame.pushCompiledWithPop(f, trampoline, closure, Abi.UNMASKED, null)) {
      fail("pushCompiledWithPop accepted a null popCatch");
    }
    if (f.stackDepthRefs() != refs0 || f.stackDepthWords() != words0
        || f.raised != null) {
      fail("refused pushes mutated the fiber");
    }
    System.out.println("ok probe-negpush");
  }

  /**
   * Drained-fuel standard-geometry unwind (the per-level sync shape:
   * bulk pop, handler-argument resolve, legacy install, zero Pap).
   * Reports ns/op live; the verdict is the 0.0 Pap/op rate plus the
   * install-state checks, never an absolute time gate (host noise).
   */
  private static void timeLeg() {
    final int warmup = 15_000;
    final int rounds = 3;
    final int perRound = 20_000;
    Pop pop = new Pop("probe-time-pop");
    Object closure = new Object();
    Object payload = new Object();
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    int refs0 = f.stackDepthRefs();
    int words0 = f.stackDepthWords();
    Runnable op = () -> {
      if (!CatchFrame.pushCompiledWithPop(f, CatchFrame.standardTrampoline(), closure,
          Abi.MASKED_INTERRUPTIBLE, pop.self)) {
        fail("timed push refused");
      }
      // Raise-time dispatcher parity: consume the pop-catch return point first.
      f.popR();
      f.fuel = 1L;
      f.raised = new HsException(HsException.USER, payload);
      int st = CatchFrame.compiledFrame().code.unwind(f);
      if (st != Abi.CONTINUE) {
        fail("timed status=" + st + " fault=" + f.faultMessage());
      }
      if (f.next != CatchFrame.standardTrampoline() || f.r[1] != closure
          || f.r[0] != payload || f.raised != null) {
        fail("timed install state mismatch");
      }
      f.next = null;
      f.r[0] = null;
      f.r[1] = null;
    };
    for (int i = 0; i < warmup; i++) {
      op.run();
    }
    if (f.stackDepthRefs() != refs0 || f.stackDepthWords() != words0) {
      fail("timed loop is not stack-neutral");
    }
    long p0 = counterOf("syncPapFallback");
    long best = Long.MAX_VALUE;
    int total = 0;
    for (int r = 0; r < rounds; r++) {
      long start = System.nanoTime();
      for (int i = 0; i < perRound; i++) {
        op.run();
      }
      long elapsed = System.nanoTime() - start;
      if (elapsed < best) {
        best = elapsed;
      }
      total += perRound;
    }
    double perOp = (double) best / (double) perRound;
    double papPerOp = (double) (counterOf("syncPapFallback") - p0) / (double) total;
    System.out.println("metric time-ns-per-op=" + perOp);
    System.out.println("metric time-pap-per-op=" + papPerOp);
    System.out.println("ok probe-time");
  }

  public static void main(String[] args) {
    if (args.length < 1) {
      System.out.println("usage: DeepSyncProbe <leg> ...");
      System.exit(2);
    }
    switch (args[0]) {
      case "arg" -> {
        if (args.length != 1) {
          System.out.println("usage: arg");
          System.exit(2);
        }
        argLeg();
      }
      case "tiny" -> {
        if (args.length != 3) {
          System.out.println("usage: tiny <slow|direct|xdiff> <T0|T1|T2>");
          System.exit(2);
        }
        Geom g = geom(args[2]);
        if (g == null) {
          System.out.println("unknown geom " + args[2]);
          System.exit(2);
        }
        Object[] caps = new Object[] {new Object(), new Object()};
        Object payload = new Object();
        switch (args[1]) {
          case "slow" -> tinySlowLeg(g, caps, payload);
          case "direct" -> tinyDirectLeg(g, caps, payload);
          case "xdiff" -> xdiffLeg(g);
          default -> {
            System.out.println("unknown tiny leg " + args[1]);
            System.exit(2);
          }
        }
      }
      case "negpush" -> {
        if (args.length != 1) {
          System.out.println("usage: negpush");
          System.exit(2);
        }
        negpushLeg();
      }
      case "time" -> {
        if (args.length != 1) {
          System.out.println("usage: time");
          System.exit(2);
        }
        timeLeg();
      }
      default -> {
        System.out.println("unknown leg " + args[0]);
        System.exit(2);
      }
    }
  }
}
"""


def _resolve_tool(name: str) -> str | None:
    """JAVA_HOME-first tool resolution (devshell sets JAVA_HOME; CI has PATH)."""
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


def _java_runs() -> bool:
    java = _resolve_tool("java")
    javac = _resolve_tool("javac")
    if java is None or javac is None:
        return False
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return False
    return probe.returncode == 0


def _build_probe(tmp: Path) -> Path:
    """Strict-javac the embedded probe against the worktree RTS sources."""
    javac = _resolve_tool("javac")
    assert javac is not None, "javac is required"
    classes = tmp / "classes"
    classes.mkdir()
    probe_src = tmp / "DeepSyncProbe.java"
    probe_src.write_text(PROBE)
    build = subprocess.run(
        [javac, "--release", "25", "-Xlint:all", "-Werror",
         "-d", str(classes),
         "--source-path", str(RTS_SRC) + os.pathsep + str(RTS_TEST),
         str(probe_src)],
        cwd=str(ROOT), capture_output=True, text=True, timeout=BUILD_TIMEOUT)
    assert build.returncode == 0, "strict javac failed:\n" + build.stderr[-4000:]
    return classes


def _run(classes: Path, args: list[str]) -> subprocess.CompletedProcess:
    java = _resolve_tool("java")
    assert java is not None, "java is required"
    cmd = ["java", "-Xmx1g", "-XX:ActiveProcessorCount=4",
           "-XX:+UseCompactObjectHeaders", "--enable-native-access=ALL-UNNAMED",
           "-Dghcjvm.fastRuntime=true", "-Dghcjvm.allowUserFfi=true",
           "-Dghcjvm.rts.counters=true",
           "-cp", str(classes), "ghcjvm.rts.DeepSyncProbe"]
    cmd += args
    return subprocess.run(cmd, capture_output=True, text=True,
                          timeout=RUN_TIMEOUT)


def _metrics(out: str) -> dict[str, float]:
    vals: dict[str, float] = {}
    for line in out.splitlines():
        m = re.match(r"metric (\S+)=(\S+)", line.strip())
        if m:
            vals[m.group(1)] = float(m.group(2))
    return vals


def _method_region(src: str, start: str, end: str) -> str:
    i = src.index(start)
    j = src.index(end, i)
    return src[i:j]


class ToolchainReportTests(unittest.TestCase):
    def test_toolchain_report(self) -> None:
        self.assertTrue(_java_runs(), msg="java+javac are required")
        java = _resolve_tool("java")
        assert java is not None
        proc = subprocess.run([java, "-version"], capture_output=True,
                              text=True, timeout=60)
        version = (proc.stderr or proc.stdout).strip().splitlines()[0]
        print("toolchain java: " + version[:200])
        self.assertIn("25", version, msg="expected JDK 25 series")
        self.assertTrue(CATCH_FRAME.is_file(), msg="missing CatchFrame.java")
        digest = hashlib.sha256(CATCH_FRAME.read_bytes()).hexdigest()
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        print("catchframe sha256: " + digest)


class RegressionTests(unittest.TestCase):
    """Regression: the deep-sync repair sites are present and general."""

    def test_single_payload_fetch(self) -> None:
        src = CATCH_FRAME.read_text()
        region = _method_region(src, "static Object handlerArgument(",
                                "@Override")
        self.assertIn("Object payload = raised.payload();", region)
        self.assertEqual(region.count("raised.payload()"), 1,
                         msg="payload() must be fetched exactly once")
        self.assertIn("if (tag == HsException.USER", region)

    def test_tiny_pap_before_scratch(self) -> None:
        src = CATCH_FRAME.read_text()
        region = _method_region(src, "private static Object materializeLazyWidePap(",
                                "private static Object resolveRtsExceptionCaf")
        c0 = region.index("return new Pap.C0(handlerEntry, 2);")
        r1 = region.index("return new Pap.R1(handlerEntry, c0, 2);")
        r2 = region.index("return new Pap.R2(handlerEntry, c0, c1, 2);")
        scratch = region.index("new Object[] {c0, c1, c2, c3}")
        self.assertLess(c0, scratch, msg="C0 must precede scratch allocs")
        self.assertLess(r1, scratch, msg="R1 must precede scratch allocs")
        self.assertLess(r2, scratch, msg="R2 must precede scratch allocs")
        self.assertLess(c0, r1)
        self.assertLess(r1, r2)

    def test_push_null_guards(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn("if (trampoline == null || handlerClosure == null) {", src,
                      msg="pushCompiled must fail closed on null")
        self.assertIn(
            "if (trampoline == null || handlerClosure == null || popCatch == null) {",
            src, msg="pushCompiledWithPop must fail closed on null")

    def test_lane_owns_only_catch_frame(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src/ghcjvm/rts"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip() and not ln.startswith("??")]
        java_touched = [ln for ln in touched if ln.strip().endswith(".java")]
        self.assertLessEqual(len(java_touched), 1, msg=f"touched: {touched}")
        for line in java_touched:
            self.assertTrue(line.strip().endswith("CatchFrame.java"),
                            msg=f"unexpected RTS edit: {line}")

    def test_frozen_and_siblings_unmodified(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src/ghcjvm/rts"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip() and not ln.startswith("??")]
        for line in touched:
            for frozen in FROZEN_FILES + UNTOUCHED_SIBLINGS:
                self.assertFalse(line.strip().endswith(frozen),
                                 msg=f"frozen/sibling file touched: {line}")

    def test_no_benchmark_special_casing(self) -> None:
        src = CATCH_FRAME.read_text()
        src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
        code = "\n".join(
            line.split("//")[0] for line in src.splitlines()).lower()
        for token in ("nofib", "criterion", "benchmark suite",
                      "exception-catch-unwind", "bracket_nev", "modifymvar_nev",
                      "microbenchmark", "sync-profile", "catch-sync",
                      "typed-transfer", "deep-sync", "sync-deep"):
            self.assertNotIn(token, code,
                             msg=f"benchmark-specific token: {token}")

    def test_no_new_flags(self) -> None:
        src = CATCH_FRAME.read_text()
        for token in ("ghcjvm." + "catchSync", "ghcjvm." + "syncProfile",
                      "ghcjvm." + "deepSync", "ghcjvm." + "typed",
                      "deep-sync", "sync-deep"):
            self.assertNotIn(token.lower(), src.lower(), msg=f"new flag: {token}")
        if FLAG_REGISTRY.is_file():
            registry = FLAG_REGISTRY.read_text()
            self.assertNotIn("catch-sync", registry.lower())
            self.assertNotIn("deep-sync", registry.lower())


class ProbeCache:
    _tmpdirs: list = []
    _ready = False
    classes: Path | None = None
    outs: dict[str, subprocess.CompletedProcess] = {}

    @classmethod
    def ensure(cls, test: unittest.TestCase) -> None:
        if cls._ready:
            return
        assert _java_runs(), "java+javac are required"
        tmpdir = tempfile.TemporaryDirectory(prefix="catch-sync-deep-")
        cls._tmpdirs.append(tmpdir)
        classes = _build_probe(Path(tmpdir.name))
        cls.classes = classes
        legs: list[list[str]] = [["arg"]]
        for geom in GEOMS:
            legs.append(["tiny", "slow", geom])
        for geom in GEOMS:
            legs.append(["tiny", "direct", geom])
        for geom in GEOMS:
            legs.append(["tiny", "xdiff", geom])
        legs.append(["negpush"])
        legs.append(["time"])
        for leg in legs:
            proc = _run(classes, leg)
            key = "-".join(leg)
            assert proc.returncode == 0, (f"probe {key} failed:\n"
                                         + (proc.stdout or "")[-2000:]
                                         + (proc.stderr or "")[-1000:])
            cls.outs[key] = proc
        cls._ready = True


class PositiveTests(unittest.TestCase):
    """Positive (+): argument projection, typed install state, xdiff, timing."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_handler_argument_envelope(self) -> None:
        proc = ProbeCache.outs["arg"]
        self.assertIn("ok probe-arg", proc.stdout or "")
        print("handlerArgument: USER/OVERFLOW x payload/null all project")

    def test_tiny_install_zero_pap(self) -> None:
        for geom in GEOMS:
            proc = ProbeCache.outs[f"tiny-slow-{geom}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-tiny-{geom}-slow", proc.stdout or "")
            self.assertEqual(vals.get("tiny-slow-pap-delta"), 0.0,
                             msg=f"{geom} allocated on the typed leg")
        print("typed: T0/T1/T2 install with 0 Pap allocations")

    def test_direct_leg_still_materializes(self) -> None:
        for geom in GEOMS:
            proc = ProbeCache.outs[f"tiny-direct-{geom}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-tiny-{geom}-direct", proc.stdout or "")
            self.assertEqual(vals.get("tiny-direct-pap-delta"), 1.0,
                             msg=f"{geom} direct leg changed")
        print("direct: fuel-rich leg still materializes exactly one Pap")

    def test_xdiff_image_agreement(self) -> None:
        for geom in GEOMS:
            proc = ProbeCache.outs[f"tiny-xdiff-{geom}"]
            self.assertIn(f"ok probe-tiny-{geom}-xdiff", proc.stdout or "")
        print("xdiff: typed slow image == Pap direct image on T0-T2")

    def test_timing_reported_zero_pap_rate(self) -> None:
        proc = ProbeCache.outs["time"]
        vals = _metrics(proc.stdout or "")
        self.assertIn("ok probe-time", proc.stdout or "")
        ns = vals.get("time-ns-per-op", 0.0)
        self.assertGreater(ns, 0.0, msg="non-positive timing")
        self.assertEqual(vals.get("time-pap-per-op"), 0.0,
                         msg="drained standard unwind Pap rate nonzero")
        print(f"sync-shape: drained standard unwind {ns:.1f} ns/op at "
              f"{vals.get('time-pap-per-op'):.1f} Pap/op")


class NegativeTests(unittest.TestCase):
    """Negative (-): null pushes refuse cleanly, misuse is refused."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_null_pushes_refuse(self) -> None:
        proc = ProbeCache.outs["negpush"]
        self.assertIn("ok probe-negpush", proc.stdout or "")
        print("negpush: null trampoline/closure/popCatch refuse with no mutation")

    def test_probe_rejects_misuse(self) -> None:
        assert ProbeCache.classes is not None
        for argv in (["bogus"], ["tiny"], ["tiny", "slow"],
                     ["tiny", "sideways", "T0"], ["tiny", "slow", "T9"],
                     ["negpush", "extra"], ["time", "extra"]):
            proc = _run(ProbeCache.classes, argv)
            self.assertNotEqual(proc.returncode, 0,
                                msg=f"probe accepted {argv}")


if __name__ == "__main__":
    unittest.main()
