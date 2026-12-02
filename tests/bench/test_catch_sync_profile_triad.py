# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for lane rts-catch-sync-profile (Astra item 5a).

Wave 5a: Pap-free typed transfer for the wide-lazy ``catch#`` dispatcher slow
path (``CatchFrame.unwindLazyWide``) plus sync-exception profiling via the
pre-existing ``RtsCounters`` (``ghcjvm.rts.counters=true``). 100%
general-purpose: identity-based ``Info`` + slot-count geometry, zero
benchmark, symbol, or constant special-casing (INV-QUAL-006), preserving
INV-STACK-001..005 (explicit-stack accounting, no Java-stack-carried Haskell
state) and INV-RTS-002 (throwTo delivery, masking, async-exception safety).

What changed (``jvm/rts/src/ghcjvm/rts/CatchFrame.java`` only):

* ``checkLazyWideEnvelope``: one shared wide-geometry envelope verdict used by
  both the Pap-building and the Pap-free installs, so they can never disagree
  on which shapes are admissible.
* ``tryInstallLazyWide``: Pap-free install for structurally admissible wide
  handlers on the dispatcher slow path (checking, armed async delivery,
  raised poll flags, drained fuel, ``STACK_OVERFLOW`` tag): the exact
  post-``Pap.enterWithRef`` fiber image (captured words, captured references,
  exception in the lanes, ``next`` = the handler entry) with the exact
  ``installHandler`` mask transition, poll-skip arming, fault clearing, and
  delivery clearing. Zero allocation; exotic shapes decline.
* ``installWidePapCold``: the outlined exact previous sequence
  (materialize the handler ``Pap`` + ``STANDARD_TRAMPOLINE`` install) for
  declined shapes, so fail-closed behavior is bit-for-bit the old path.

Measurement (lane harness, pinned Temurin 25, ``-Dghcjvm.allowUserFfi=true
-Dghcjvm.rts.counters=true``; min of repeated JVM runs; host noise dominates
absolute ns, so the deterministic counter verdict leads):

* slow-path ``syncPapFallback`` rate: 1.0 Pap/op before -> 0.0 Pap/op after,
  on all four general wide geometries (2r+1w, 0r+2w, 4r+2w max, 1r+1w).
* slow-path install timing (push + drained-fuel unwind per op): after is at or
  below before on every geometry (min-of-runs, ns/op reported live below).
* the fuel-rich direct leg is untouched: still exactly one Pap per install on
  both trees with an identical handler-visible image.

INV-QUAL-007 triad mapping (all legs live in this module plus the probe):

* regression: the repair-site pins (shared envelope called from both
  installs, typed-before-cold order in ``unwindLazyWide``, direct leg still
  materializes + transfers under the fuel gate, narrow path untouched,
  fail-closed message preserved), the no-benchmark-literal scan, the
  forbidden-file freeze (BigNatOps/StmTxn/AtomicallyFrame/TVar/Linker/Loader/
  RtsCounters unmodified), and no new flags.
* positive (+): valid general behavior -- typed slow-path install state
  (lanes + exception + ``next``) on all wide geometries plus a
  ``STACK_OVERFLOW``-tag variant; the typed image agrees lane-for-lane with
  the Pap-applying direct-leg image (``xdiff`` differential); the direct leg
  still allocates exactly one Pap; slow-path timing is reported with a 0.0
  Pap/op rate.
* negative (-): a lane-mask/ref-count disagreement faults closed with the
  exact pre-existing message; out-of-range counts and null handler entries
  refuse before any mutation; the probe rejects CLI misuse.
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
RTS_COUNTERS = ROOT / "jvm/rts/src/ghcjvm/rts/RtsCounters.java"

FLAG_REGISTRY = ROOT / "docs/reports/flag-sprawl-registry.json"

BUILD_TIMEOUT = 280
RUN_TIMEOUT = 600

GEOMS = ("W1", "W2", "W3", "W4")

# Files the work order freezes: the lane must not touch them.
FROZEN_FILES = (
    "BigNatOps.java",
    "StmTxn.java",
    "AtomicallyFrame.java",
    "TVar.java",
    "Linker.java",
    "Loader.java",
    "RtsCounters.java",
)

PROBE = r"""
// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Live probe for the Wave 5a wide-lazy {@code catch#} triad (embedded in
 * {@code test_catch_sync_profile_triad.py}; compiled fresh against the
 * worktree RTS sources on every run, never committed as a Java file).
 *
 * <p>Drives the dispatcher slow path of {@code unwindLazyWide} (fuel drained)
 * and the fuel-rich direct leg across general wide geometries, reporting
 * install-state verdicts, {@code syncPapFallback} counter deltas (with
 * {@code -Dghcjvm.rts.counters=true}), ns/op timing, and the typed-vs-Pap
 * install-image differential.
 */
public final class WideSyncProfileProbe {
  private WideSyncProfileProbe() {}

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

  private record Geom(String name, int refs, int words, int mask) {}

  private static Geom geom(String name) {
    return switch (name) {
      case "W1" -> new Geom("W1", 2, 1, 0b101);
      case "W2" -> new Geom("W2", 0, 2, 0b00);
      case "W3" -> new Geom("W3", 4, 2, 0b001111);
      case "W4" -> new Geom("W4", 1, 1, 0b10);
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

  private static boolean pushWide(Fiber f, Geom g, Object[] caps, long[] words, Info entry,
      Info pop) {
    int packed = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (g.refs() << 8) | (g.words() << 16)
        | ((g.mask() & 0x3F) << 24);
    Object c0 = g.refs() >= 1 ? caps[0] : null;
    Object c1 = g.refs() >= 2 ? caps[1] : null;
    Object c2 = g.refs() >= 3 ? caps[2] : null;
    Object c3 = g.refs() >= 4 ? caps[3] : null;
    long w0 = g.words() >= 1 ? words[0] : 0L;
    long w1 = g.words() >= 2 ? words[1] : 0L;
    return CatchFrame.pushCompiledLazyWideWithPop(f, entry, c0, c1, c2, c3, w0, w1, packed,
        pop);
  }

  private static void checkImage(Fiber f, Geom g, Object[] caps, long[] words, Object payload,
      String tag) {
    for (int i = 0; i < g.words(); i++) {
      if (f.w[i] != words[i]) {
        fail(tag + " w" + i + " mismatch");
      }
    }
    for (int i = 0; i < g.refs(); i++) {
      if (f.r[i] != caps[i]) {
        fail(tag + " r" + i + " mismatch");
      }
    }
    if (f.r[g.refs()] != payload) {
      fail(tag + " exception lane mismatch");
    }
  }

  /** Slow-path install state: fuel drained, mask pre-masked (no restore push). */
  private static void stateLeg(boolean after, Geom g, boolean overflow) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Handler h = new Handler("probe-handler-" + g.name(), g.refs() + g.words() + 2);
    Pop pop = new Pop("probe-pop-" + g.name());
    Object[] caps =
        new Object[] {new Object(), new Object(), new Object(), new Object()};
    long[] words = new long[] {0x1111111111111111L, 0x2222222222222222L};
    Object payload = new Object();
    if (!pushWide(f, g, caps, words, h.self, pop.self)) {
      fail("push refused admissible " + g.name());
    }
    // Raise-time dispatcher parity: the pop-catch return point above the frame
    // is consumed before the frame's unwind runs (cf. the manual narrow-frame
    // pushes in RtsPhaseCountersCheck, which omit it entirely).
    f.popR();
    f.fuel = 1L;
    f.raised = overflow ? new HsException(HsException.STACK_OVERFLOW, payload)
        : new HsException(HsException.USER, payload);
    long p0 = counterOf("syncPapFallback");
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    long dPap = counterOf("syncPapFallback") - p0;
    if (st != Abi.CONTINUE) {
      fail("status=" + st + " fault=" + f.faultMessage());
    }
    if (f.raised != null) {
      fail("raised not cleared");
    }
    if (after) {
      if (f.next != h.self) {
        fail("next is not the handler entry");
      }
      checkImage(f, g, caps, words, payload, "typed");
      if (dPap != 0) {
        fail("typed path materialized a Pap, dPap=" + dPap);
      }
      if (f.fuel != 1L) {
        fail("typed path moved fuel");
      }
    } else {
      if (f.next != CatchFrame.standardTrampoline()) {
        fail("legacy next is not the trampoline");
      }
      if (!(f.r[1] instanceof Pap)) {
        fail("legacy r1 is not a Pap");
      }
      if (f.r[0] != payload) {
        fail("legacy exception lane mismatch");
      }
      if (dPap != 1) {
        fail("legacy path pap delta=" + dPap);
      }
    }
    System.out.println("metric state-st=" + st);
    System.out.println("metric state-pap-delta=" + dPap);
    System.out.println("ok probe-state-" + g.name() + (overflow ? "-overflow" : ""));
  }

  /** Direct (fuel-rich) leg: identical Pap + apply image on both trees. */
  private static void directLeg(Geom g) {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Handler h = new Handler("probe-direct-" + g.name(), g.refs() + g.words() + 2);
    Pop pop = new Pop("probe-direct-pop-" + g.name());
    Object[] caps =
        new Object[] {new Object(), new Object(), new Object(), new Object()};
    long[] words = new long[] {0x3333333333333333L, 0x4444444444444444L};
    Object payload = new Object();
    if (!pushWide(f, g, caps, words, h.self, pop.self)) {
      fail("direct push refused admissible " + g.name());
    }
    // Raise-time dispatcher parity: consume the pop-catch return point first.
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
    checkImage(f, g, caps, words, payload, "direct");
    if (dPap != 1) {
      fail("direct path pap delta=" + dPap);
    }
    // Two decrements: directHandlerTransfer plus the Pap enterWithRef YIELD
    // check (identical on both trees; the direct leg is untouched by Wave 5a).
    if (f.fuel != fuel0 - 2) {
      fail("direct path fuel moved by " + (fuel0 - f.fuel));
    }
    System.out.println("metric direct-st=" + st);
    System.out.println("metric direct-pap-delta=" + dPap);
    System.out.println("ok probe-direct-" + g.name());
  }

  /** Slow-path timing: push + drained-fuel unwind per op, min of 3 rounds. */
  private static void timeLeg(Geom g) {
    final int warmup = 15_000;
    final int rounds = 3;
    final int perRound = 20_000;
    Handler h = new Handler("probe-time-" + g.name(), g.refs() + g.words() + 2);
    Pop pop = new Pop("probe-time-pop-" + g.name());
    Object[] caps =
        new Object[] {new Object(), new Object(), new Object(), new Object()};
    long[] words = new long[] {0x5555555555555555L, 0x6666666666666666L};
    Object payload = new Object();
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Runnable op = () -> {
      if (!pushWide(f, g, caps, words, h.self, pop.self)) {
        fail("timed push refused");
      }
      // Raise-time dispatcher parity: consume the pop-catch return point first.
      f.popR();
      f.fuel = 1L;
      f.raised = new HsException(HsException.USER, payload);
      int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
      if (st != Abi.CONTINUE) {
        fail("timed status=" + st);
      }
    };
    for (int i = 0; i < warmup; i++) {
      op.run();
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
    System.out.println("ok probe-time-" + g.name());
  }

  /**
   * Differential: the typed slow-path install and the Pap-applying direct leg
   * must present the exact same handler-visible image (word lanes, reference
   * lanes, exception lane, next entry). Fuel/poll-flag cells differ by design
   * (the direct leg decrements fuel and arms the bounced poll skip) and are
   * excluded from the comparison.
   */
  private static void xdiffLeg(Geom g) {
    Object[] caps =
        new Object[] {new Object(), new Object(), new Object(), new Object()};
    long[] words = new long[] {0x7777777777777777L, 0x8888888888888888L};
    Object payload = new Object();
    Handler h = new Handler("probe-xdiff-" + g.name(), g.refs() + g.words() + 2);
    Pop pop = new Pop("probe-xdiff-pop-" + g.name());
    // Slow (typed) install.
    Fiber slow = fiber();
    slow.mask = Abi.MASKED_INTERRUPTIBLE;
    if (!pushWide(slow, g, caps, words, h.self, pop.self)) {
      fail("xdiff slow push refused");
    }
    slow.popR();
    slow.fuel = 1L;
    slow.raised = new HsException(HsException.USER, payload);
    int slowSt = CatchFrame.compiledLazyWideFrame().code.unwind(slow);
    if (slowSt != Abi.CONTINUE) {
      fail("xdiff slow status=" + slowSt);
    }
    // Direct (Pap) install.
    Fiber direct = fiber();
    direct.mask = Abi.MASKED_INTERRUPTIBLE;
    Handler h2 = h;
    Pop pop2 = new Pop("probe-xdiff-pop2-" + g.name());
    if (!pushWide(direct, g, caps, words, h2.self, pop2.self)) {
      fail("xdiff direct push refused");
    }
    direct.popR();
    direct.raised = new HsException(HsException.USER, payload);
    int directSt = CatchFrame.compiledLazyWideFrame().code.unwind(direct);
    if (directSt != Abi.CONTINUE) {
      fail("xdiff direct status=" + directSt);
    }
    for (int i = 0; i < g.words(); i++) {
      if (slow.w[i] != direct.w[i]) {
        fail("xdiff w" + i + " differs");
      }
    }
    for (int i = 0; i <= g.refs(); i++) {
      if (slow.r[i] != direct.r[i]) {
        fail("xdiff r" + i + " differs");
      }
    }
    if (slow.next != direct.next) {
      fail("xdiff next differs");
    }
    System.out.println("ok probe-xdiff-" + g.name());
  }

  /** Negative: mask/ref-count disagreement faults closed with the exact message. */
  private static void negFaultLeg() {
    Fiber f = fiber();
    f.mask = Abi.MASKED_INTERRUPTIBLE;
    Handler h = new Handler("probe-neg-handler", 5);
    Pop pop = new Pop("probe-neg-pop");
    Object[] caps = new Object[] {new Object(), new Object(), null, null};
    int packed = (Abi.MASKED_INTERRUPTIBLE & 0xFF) | (2 << 8) | (1 << 16) | (0b111 << 24);
    if (!CatchFrame.pushCompiledLazyWideWithPop(f, h.self, caps[0], caps[1], null, null, 7L,
        0L, packed, pop.self)) {
      fail("push refused the corrupt-mask probe frame");
    }
    // Raise-time dispatcher parity: consume the pop-catch return point first.
    f.popR();
    f.fuel = 1L;
    f.raised = new HsException(HsException.USER, new Object());
    int st = CatchFrame.compiledLazyWideFrame().code.unwind(f);
    if (st != Abi.FAULT) {
      fail("corrupt mask did not fault, st=" + st);
    }
    String msg = f.faultMessage();
    if (msg == null || !msg.contains("refCount 2") || !msg.contains("wordCount 1")) {
      fail("fault message mismatch: " + msg);
    }
    System.out.println("metric negfault-st=" + st);
    System.out.println("ok probe-negfault");
  }

  /** Negative: out-of-range counts and null entries refuse before mutation. */
  private static void negPushLeg() {
    Fiber f = fiber();
    Handler h = new Handler("probe-negpush-handler", 5);
    Pop pop = new Pop("probe-negpush-pop");
    int rsp0 = f.rsp;
    int badRef = (Abi.UNMASKED & 0xFF) | (5 << 8);
    if (CatchFrame.pushCompiledLazyWideWithPop(f, h.self, new Object(), null, null, null, 0L,
        0L, badRef, pop.self)) {
      fail("refcount 5 pushed");
    }
    int badWord = (Abi.UNMASKED & 0xFF) | (3 << 16);
    if (CatchFrame.pushCompiledLazyWideWithPop(f, h.self, null, null, null, null, 0L, 0L,
        badWord, pop.self)) {
      fail("wordcount 3 pushed");
    }
    int okWord = (Abi.UNMASKED & 0xFF) | (2 << 8) | (1 << 16) | (0b101 << 24);
    if (CatchFrame.pushCompiledLazyWideWithPop(f, null, new Object(), new Object(), null,
        null, 1L, 0L, okWord, pop.self)) {
      fail("null handler pushed");
    }
    if (f.rsp != rsp0 || f.raised != null) {
      fail("refused pushes mutated the fiber");
    }
    System.out.println("ok probe-negpush");
  }

  public static void main(String[] args) {
    if (args.length < 1) {
      System.out.println("usage: WideSyncProfileProbe <leg> ...");
      System.exit(2);
    }
    switch (args[0]) {
      case "state" -> {
        if (args.length != 3) {
          System.out.println("usage: state <after|before> <W1|W2|W3|W4|W1S>");
          System.exit(2);
        }
        boolean after = switch (args[1]) {
          case "after" -> true;
          case "before" -> false;
          default -> {
            System.out.println("unknown tree " + args[1]);
            System.exit(2);
            yield false;
          }
        };
        boolean overflow = args[2].equals("W1S");
        Geom g = geom(overflow ? "W1" : args[2]);
        if (g == null) {
          System.out.println("unknown geom " + args[2]);
          System.exit(2);
        }
        stateLeg(after, g, overflow);
      }
      case "direct" -> {
        if (args.length != 2) {
          System.out.println("usage: direct <W1|W2|W3|W4>");
          System.exit(2);
        }
        Geom g = geom(args[1]);
        if (g == null) {
          System.out.println("unknown geom " + args[1]);
          System.exit(2);
        }
        directLeg(g);
      }
      case "time" -> {
        if (args.length != 2) {
          System.out.println("usage: time <W1|W2|W3|W4>");
          System.exit(2);
        }
        Geom g = geom(args[1]);
        if (g == null) {
          System.out.println("unknown geom " + args[1]);
          System.exit(2);
        }
        timeLeg(g);
      }
      case "xdiff" -> {
        if (args.length != 2) {
          System.out.println("usage: xdiff <W1|W2|W3|W4>");
          System.exit(2);
        }
        Geom g = geom(args[1]);
        if (g == null) {
          System.out.println("unknown geom " + args[1]);
          System.exit(2);
        }
        xdiffLeg(g);
      }
      case "negfault" -> {
        if (args.length != 1) {
          System.out.println("usage: negfault");
          System.exit(2);
        }
        negFaultLeg();
      }
      case "negpush" -> {
        if (args.length != 1) {
          System.out.println("usage: negpush");
          System.exit(2);
        }
        negPushLeg();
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
    probe_src = tmp / "WideSyncProfileProbe.java"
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
           "-Dghcjvm.allowUserFfi=true", "-Dghcjvm.rts.counters=true",
           "-cp", str(classes), "ghcjvm.rts.WideSyncProfileProbe"]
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
        self.assertTrue(RTS_COUNTERS.is_file(), msg="missing RtsCounters.java")
        digest = hashlib.sha256(CATCH_FRAME.read_bytes()).hexdigest()
        self.assertRegex(digest, r"\A[0-9a-f]{64}\Z")
        print("catchframe sha256: " + digest)


class RegressionTests(unittest.TestCase):
    """Regression: the Wave 5a repair sites are present and general."""

    def test_shared_envelope(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn("private static boolean checkLazyWideEnvelope", src)
        # One verdict, two install callers: the Pap builder and the typed path
        # can never disagree on admissibility.
        self.assertGreaterEqual(src.count("checkLazyWideEnvelope("), 3,
                                msg="envelope must be defined + called twice")
        self.assertIn("refs == refCount", src)

    def test_typed_before_cold_order(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn("private static boolean tryInstallLazyWide(", src)
        self.assertIn("private static int installWidePapCold(", src)
        leg = _method_region(src, "private static int unwindLazyWide(Fiber f)",
                             "private static Object materializeLazyWidePap")
        self.assertIn("tryInstallLazyWide(", leg)
        self.assertIn("installWidePapCold(", leg)
        self.assertLess(leg.index("tryInstallLazyWide("),
                        leg.index("installWidePapCold("),
                        msg="typed install must precede the Pap fallback")
        self.assertIn("materializeLazyWidePap(", leg,
                      msg="direct leg must keep materializing")
        self.assertIn("directHandlerTransfer(", leg,
                      msg="direct leg must keep the direct transfer")
        self.assertIn("f.fuel > 1", leg,
                      msg="direct leg must keep the fuel gate")

    def test_narrow_path_untouched(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn("private static int installLazyNarrow(", src)
        self.assertIn("freeCount > 2", src)
        leg = _method_region(src, "private static int unwindLazy(Fiber f)",
                             "private static int unwindLazyWideRetryCold")
        self.assertIn("installLazyNarrow(", leg,
                      msg="narrow slow path must keep its typed install")

    def test_fail_closed_message_preserved(self) -> None:
        src = CATCH_FRAME.read_text()
        self.assertIn('"wide lazy catch frame carries refCount "', src)

    def test_frozen_files_unmodified(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "jvm/rts/src/ghcjvm/rts"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, msg="git status failed")
        touched = [ln for ln in (proc.stdout or "").splitlines()
                   if ln.strip() and not ln.startswith("??")]
        for line in touched:
            for frozen in FROZEN_FILES:
                self.assertFalse(line.strip().endswith(frozen),
                                 msg=f"frozen file touched: {line}")
        # The lane owns exactly one RTS source file.
        java_touched = [ln for ln in touched if ln.strip().endswith(".java")]
        self.assertLessEqual(len(java_touched), 1, msg=f"touched: {touched}")
        for line in java_touched:
            self.assertTrue(line.strip().endswith("CatchFrame.java"),
                            msg=f"unexpected RTS edit: {line}")

    def test_no_benchmark_special_casing(self) -> None:
        src = CATCH_FRAME.read_text()
        src = re.sub(r"/\*.*?\*/", "", src, flags=re.DOTALL)
        code = "\n".join(
            line.split("//")[0] for line in src.splitlines()).lower()
        for token in ("nofib", "criterion", "benchmark suite",
                      "exception-catch-unwind", "bracket_nev", "modifymvar_nev",
                      "microbenchmark", "sync-profile", "catch-sync",
                      "typed-transfer"):
            self.assertNotIn(token, code,
                             msg=f"benchmark-specific token: {token}")

    def test_no_new_flags(self) -> None:
        src = CATCH_FRAME.read_text()
        for token in ("ghcjvm." + "catchSync", "ghcjvm." + "syncProfile",
                      "ghcjvm." + "typed", "wave-5a", "wave5a"):
            self.assertNotIn(token.lower(), src.lower(), msg=f"new flag: {token}")
        if FLAG_REGISTRY.is_file():
            registry = FLAG_REGISTRY.read_text()
            self.assertNotIn("catch-sync", registry.lower())
            self.assertNotIn("sync-profile", registry.lower())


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
        tmpdir = tempfile.TemporaryDirectory(prefix="catch-sync-profile-")
        cls._tmpdirs.append(tmpdir)
        classes = _build_probe(Path(tmpdir.name))
        cls.classes = classes
        legs: list[list[str]] = []
        for geom in GEOMS:
            legs.append(["state", "after", geom])
        legs.append(["state", "after", "W1S"])
        for geom in GEOMS:
            legs.append(["direct", geom])
        for geom in GEOMS:
            legs.append(["xdiff", geom])
        for geom in GEOMS:
            legs.append(["time", geom])
        legs.append(["negfault"])
        legs.append(["negpush"])
        for leg in legs:
            proc = _run(classes, leg)
            key = "-".join(leg)
            assert proc.returncode == 0, (f"probe {key} failed:\n"
                                         + (proc.stdout or "")[-2000:]
                                         + (proc.stderr or "")[-1000:])
            cls.outs[key] = proc
        cls._ready = True


class PositiveTests(unittest.TestCase):
    """Positive (+): typed install state, xdiff image agreement, profiling."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_typed_install_zero_pap(self) -> None:
        for geom in GEOMS:
            proc = ProbeCache.outs[f"state-after-{geom}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-state-{geom}", proc.stdout or "")
            self.assertEqual(vals.get("state-pap-delta"), 0.0,
                             msg=f"{geom} allocated on the typed leg")
        proc = ProbeCache.outs["state-after-W1S"]
        vals = _metrics(proc.stdout or "")
        self.assertIn("ok probe-state-W1-overflow", proc.stdout or "")
        self.assertEqual(vals.get("state-pap-delta"), 0.0,
                         msg="W1S allocated on the typed leg")
        print("typed: W1/W2/W3/W4/W1S install with 0 Pap allocations")

    def test_direct_leg_still_materializes(self) -> None:
        for geom in GEOMS:
            proc = ProbeCache.outs[f"direct-{geom}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-direct-{geom}", proc.stdout or "")
            self.assertEqual(vals.get("direct-pap-delta"), 1.0,
                             msg=f"{geom} direct leg changed")
        print("direct: fuel-rich leg still materializes exactly one Pap")

    def test_xdiff_image_agreement(self) -> None:
        for geom in GEOMS:
            proc = ProbeCache.outs[f"xdiff-{geom}"]
            self.assertIn(f"ok probe-xdiff-{geom}", proc.stdout or "")
        print("xdiff: typed slow image == Pap direct image on W1-W4")

    def test_timing_reported_zero_pap_rate(self) -> None:
        for geom in GEOMS:
            proc = ProbeCache.outs[f"time-{geom}"]
            vals = _metrics(proc.stdout or "")
            self.assertIn(f"ok probe-time-{geom}", proc.stdout or "")
            ns = vals.get("time-ns-per-op", 0.0)
            self.assertGreater(ns, 0.0, msg=f"{geom} non-positive timing")
            self.assertEqual(vals.get("time-pap-per-op"), 0.0,
                             msg=f"{geom} Pap rate nonzero")
            print(f"{geom}: slow-path {ns:.1f} ns/op at "
                  f"{vals.get('time-pap-per-op'):.1f} Pap/op")


class NegativeTests(unittest.TestCase):
    """Negative (-): corrupt inputs fail closed, misuse is refused."""

    @classmethod
    def setUpClass(cls) -> None:
        ProbeCache.ensure(cls)

    def test_corrupt_mask_faults_closed(self) -> None:
        proc = ProbeCache.outs["negfault"]
        vals = _metrics(proc.stdout or "")
        self.assertEqual(vals.get("negfault-st"), 9.0,
                         msg=f"expected FAULT(9): {vals}")
        self.assertIn("ok probe-negfault", proc.stdout or "")
        print("negfault: mask/ref disagreement faults with the exact message")

    def test_corrupt_pushes_refuse(self) -> None:
        proc = ProbeCache.outs["negpush"]
        self.assertIn("ok probe-negpush", proc.stdout or "")
        print("negpush: out-of-range counts and null entries refuse cleanly")

    def test_probe_rejects_misuse(self) -> None:
        assert ProbeCache.classes is not None
        for argv in (["bogus"], ["state"], ["state", "after"],
                     ["state", "sideways", "W1"], ["direct", "W9"],
                     ["time"], ["xdiff", "W1", "extra"]):
            proc = _run(ProbeCache.classes, argv)
            self.assertNotEqual(proc.returncode, 0,
                                msg=f"probe accepted {argv}")


if __name__ == "__main__":
    unittest.main()
