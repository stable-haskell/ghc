// SPDX-License-Identifier: Apache-2.0
// W15-4 Truffle guest benchmark: higher-order `map`/`foldl'` PAP fusion.
// W18-2b extension: opt-in Truffle PE specialization tier for `eff/*`
// delimited-continuation / effect-handler kernels (`effStateLoop`,
// `effFreerReader`): specialized inline-cached PE-virtualized handler
// dispatch vs unspecialized megamorphic `Closure` apply, exact ns/op and
// allocation reduction on both Temurin 25 and GraalVM 25.
//
// Standalone main (`java -cp <out> jstg.guest.JstgGuestBench`): runs
// correctness self-checks, then unfused-vs-fused map/fold benchmarks plus
// the eff handler benchmarks with exact allocation (per-thread allocated
// bytes) and throughput, plus the engine's specialization counters. Runs
// on Temurin 25 (C2) and GraalVM 25 (partial escape analysis); the Wave 15
// and Wave 18 harnesses run this main on whichever VM is present and
// differentially check the same programs against `Dispatcher.run`.
package jstg.guest;

import java.util.ArrayList;
import java.util.List;

/** Benchmarks for the JSTG guest engine (unfused vs fused higher-order loops). */
public final class JstgGuestBench {
  private JstgGuestBench() {}

  static Object escape;

  private static long threadAllocatedBytes() {
    java.lang.management.ThreadMXBean bean =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (bean instanceof com.sun.management.ThreadMXBean sunBean) {
      if (!sunBean.isThreadAllocatedMemoryEnabled()) {
        sunBean.setThreadAllocatedMemoryEnabled(true);
      }
      return sunBean.getThreadAllocatedBytes(Thread.currentThread().threadId());
    }
    return -1L;
  }

  public static void main(String[] args) {
    long n = 200_000L;
    for (String arg : args) {
      if (arg.startsWith("--n=")) {
        n = Long.parseLong(arg.substring("--n=".length()));
      }
    }
    correctness();
    // Warmup: let C2/Graal compile the interpreter loops before measuring.
    benchUnfused(n / 10, false);
    benchFused(n / 10, false);
    benchPap(n / 10, false);
    benchFoldRange(n / 10, false);
    benchEffState(n / 10, false);
    benchEffStateMega(n / 10, false);
    benchEffFreer(n / 10, false);
    benchEffFreerMega(n / 10, false);
    benchUnfused(n, true);
    benchFused(n, true);
    benchPap(n, true);
    benchFoldRange(n, true);
    double stBytes = benchEffState(n, true);
    double stMegaBytes = benchEffStateMega(n, true);
    double frBytes = benchEffFreer(n, true);
    double frMegaBytes = benchEffFreerMega(n, true);
    System.out.printf("eff-reduction stateSpec=%.3f stateMega=%.3f stateSavedPct=%.1f "
        + "freerSpec=%.3f freerMega=%.3f freerSavedPct=%.1f vm=%s %s%n",
        stBytes, stMegaBytes, savedPct(stMegaBytes, stBytes),
        frBytes, frMegaBytes, savedPct(frMegaBytes, frBytes),
        vmTag(), JstgGuestEngine.TruffleHints.describe());
  }

  /** Allocation-reduction percent of the specialized leg vs the mega leg. */
  static double savedPct(double megaBytesPerOp, double specBytesPerOp) {
    if (!(megaBytesPerOp > 0)) {
      return 0.0;
    }
    return (megaBytesPerOp - specBytesPerOp) / megaBytesPerOp * 100.0;
  }

  /** Differential self-checks: closed forms every program must hit. */
  static void correctness() {
    JstgGuestEngine.Engine eng = new JstgGuestEngine.Engine();
    JstgGuestEngine.VirtualClosure fib = JstgGuestEngine.fibClosure(eng);
    JstgGuestEngine.AppNode site = JstgGuestEngine.AppNode.callSite(eng.stats);
    long fib25 = ((JstgGuestEngine.W) site.apply(fib, new JstgGuestEngine.Val[] {
        new JstgGuestEngine.W(25)})).v();
    check("fib25", fib25 == 75025L, "got " + fib25);
    long sum10 = runUnfused(eng, 10);
    check("unfused10", sum10 == 65L, "got " + sum10);
    long fused10 = runFused(eng, 10);
    check("fused10", fused10 == 65L, "got " + fused10);
    long pap10 = runPap(eng, 10);
    // sum (map (add 10) [1..10]) = (1+10)+...+(10+10) = 55 + 100 = 155.
    check("pap10", pap10 == 155L, "got " + pap10);
    long fold10 = runFoldRange(eng, 10);
    check("fold10", fold10 == 55L, "got " + fold10);
    check("fusion-agrees", sum10 == fused10, sum10 + " vs " + fused10);
    // W18-2b eff/* kernels: exact closed forms plus specialized-vs-mega parity.
    long effState10 = JstgGuestEngine.effStateLoop(eng, 10);
    check("effState10", effState10 == 10L, "got " + effState10);
    long effStateMega10 = JstgGuestEngine.effStateLoopMega(eng, 10);
    check("effStateMega10", effStateMega10 == 10L, "got " + effStateMega10);
    long effFreer10 = JstgGuestEngine.effFreerReader(eng, 10);
    check("effFreer10", effFreer10 == 10L * JstgGuestEngine.EFF_READER_ENV, "got " + effFreer10);
    long effFreerMega10 = JstgGuestEngine.effFreerReaderMega(eng, 10);
    check("effFreerMega10",
        effFreerMega10 == 10L * JstgGuestEngine.EFF_READER_ENV, "got " + effFreerMega10);
    check("effState-parity", effState10 == effStateMega10,
        effState10 + " vs " + effStateMega10);
    check("effFreer-parity", effFreer10 == effFreerMega10,
        effFreer10 + " vs " + effFreerMega10);
    System.out.println("guest-correctness ok"
        + " picMisses=" + eng.stats.picMisses
        + " specializations=" + eng.stats.specializations
        + " papAllocations=" + eng.stats.papAllocations);
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + "guest-" + name + (ok ? "" : ": " + detail));
    if (!ok) {
      throw new AssertionError("guest-" + name + ": " + detail);
    }
  }

  // sum (map inc [1..n]) = n(n+1)/2 + n
  static long closedUnfused(long n) {
    return n * (n + 1) / 2 + n;
  }

  static long runUnfused(JstgGuestEngine.Engine eng, long n) {
    JstgGuestEngine.VirtualClosure inc = JstgGuestEngine.incClosure(eng);
    JstgGuestEngine.VirtualClosure add = JstgGuestEngine.addClosure(eng);
    JstgGuestEngine.AppNode mapSite = JstgGuestEngine.AppNode.callSite(eng.stats);
    JstgGuestEngine.AppNode foldSite = JstgGuestEngine.AppNode.callSite(eng.stats);
    List<JstgGuestEngine.Val> elems =
        ((JstgGuestEngine.ListVal) new JstgGuestEngine.RangeNode(
            new JstgGuestEngine.LitNode(n)).execute(eng.top)).elems;
    List<JstgGuestEngine.Val> mapped = new ArrayList<>(elems.size());
    for (JstgGuestEngine.Val e : elems) {
      mapped.add((JstgGuestEngine.Val) mapSite.apply(inc,
          new JstgGuestEngine.Val[] {e}));
    }
    JstgGuestEngine.Val acc = new JstgGuestEngine.W(0);
    for (JstgGuestEngine.Val e : mapped) {
      acc = (JstgGuestEngine.Val) foldSite.apply(add,
          new JstgGuestEngine.Val[] {acc, e});
    }
    return ((JstgGuestEngine.W) acc).v();
  }

  static long runFused(JstgGuestEngine.Engine eng, long n) {
    JstgGuestEngine.VirtualClosure inc = JstgGuestEngine.incClosure(eng);
    JstgGuestEngine.VirtualClosure add = JstgGuestEngine.addClosure(eng);
    JstgGuestEngine.AppNode incSite = JstgGuestEngine.AppNode.callSite(eng.stats);
    JstgGuestEngine.AppNode addSite = JstgGuestEngine.AppNode.callSite(eng.stats);
    long acc = 0;
    for (long i = 1; i <= n; i++) {
      JstgGuestEngine.Val m = (JstgGuestEngine.Val) incSite.apply(inc,
          new JstgGuestEngine.Val[] {new JstgGuestEngine.W(i)});
      acc = ((JstgGuestEngine.W) addSite.apply(add,
          new JstgGuestEngine.Val[] {new JstgGuestEngine.W(acc), m})).v();
    }
    return acc;
  }

  // sum (map (add k) [1..n]) with k=10: exercises PapVal prefix saturation.
  static long runPap(JstgGuestEngine.Engine eng, long n) {
    JstgGuestEngine.VirtualClosure add = JstgGuestEngine.addClosure(eng);
    JstgGuestEngine.AppNode curry = JstgGuestEngine.AppNode.callSite(eng.stats);
    JstgGuestEngine.AppNode mapSite = JstgGuestEngine.AppNode.callSite(eng.stats);
    JstgGuestEngine.AppNode foldSite = JstgGuestEngine.AppNode.callSite(eng.stats);
    JstgGuestEngine.Val add10 = (JstgGuestEngine.Val) curry.apply(add,
        new JstgGuestEngine.Val[] {new JstgGuestEngine.W(10)});
    if (!(add10 instanceof JstgGuestEngine.PapVal)) {
      throw new AssertionError("curry did not allocate a PapVal");
    }
    long acc = 0;
    for (long i = 1; i <= n; i++) {
      JstgGuestEngine.Val m = (JstgGuestEngine.Val) mapSite.apply(add10,
          new JstgGuestEngine.Val[] {new JstgGuestEngine.W(i)});
      acc = ((JstgGuestEngine.W) foldSite.apply(add,
          new JstgGuestEngine.Val[] {new JstgGuestEngine.W(acc), m})).v();
    }
    return acc;
  }

  static long runFoldRange(JstgGuestEngine.Engine eng, long n) {
    JstgGuestEngine.VirtualClosure add = JstgGuestEngine.addClosure(eng);
    JstgGuestEngine.AppNode step = JstgGuestEngine.AppNode.callSite(eng.stats);
    JstgGuestEngine.Node loop = new JstgGuestEngine.CountedLoopNode(
        new JstgGuestEngine.LitNode(n), new JstgGuestEngine.LitNode(0),
        add, add, step, eng.stats);
    return ((JstgGuestEngine.W) loop.execute(eng.top)).v();
  }

  private static void benchUnfused(long n, boolean report) {
    JstgGuestEngine.Engine eng = new JstgGuestEngine.Engine();
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = runUnfused(eng, n);
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = Long.valueOf(acc);
    if (acc != closedUnfused(n)) {
      throw new AssertionError("unfused wrong: " + acc + " != " + closedUnfused(n));
    }
    if (report) {
      emit("mapFoldUnfused", n, t1 - t0, alloc1 - alloc0, acc, eng);
    }
  }

  private static void benchFused(long n, boolean report) {
    JstgGuestEngine.Engine eng = new JstgGuestEngine.Engine();
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = runFused(eng, n);
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = Long.valueOf(acc);
    if (acc != closedUnfused(n)) {
      throw new AssertionError("fused wrong: " + acc + " != " + closedUnfused(n));
    }
    if (report) {
      emit("mapFoldFused", n, t1 - t0, alloc1 - alloc0, acc, eng);
    }
  }

  private static void benchPap(long n, boolean report) {
    JstgGuestEngine.Engine eng = new JstgGuestEngine.Engine();
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = runPap(eng, n);
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = Long.valueOf(acc);
    long want = n * (n + 1) / 2 + 10 * n;
    if (acc != want) {
      throw new AssertionError("pap wrong: " + acc + " != " + want);
    }
    if (report) {
      emit("mapPapAdd10", n, t1 - t0, alloc1 - alloc0, acc, eng);
    }
  }

  private static void benchFoldRange(long n, boolean report) {
    JstgGuestEngine.Engine eng = new JstgGuestEngine.Engine();
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = runFoldRange(eng, n);
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = Long.valueOf(acc);
    long want = n * (n + 1) / 2;
    if (acc != want) {
      throw new AssertionError("foldRange wrong: " + acc + " != " + want);
    }
    if (report) {
      emit("foldRangeOsr", n, t1 - t0, alloc1 - alloc0, acc, eng);
    }
  }

  // W18-2b eff/* benchmarks: each returns bytes/op so `main` can report
  // the exact allocation reduction of the PE-virtualized leg vs the
  // megamorphic control on whichever VM runs this bench.

  private static double benchEffState(long n, boolean report) {
    JstgGuestEngine.Engine eng = new JstgGuestEngine.Engine();
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = JstgGuestEngine.effStateLoop(eng, n);
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = Long.valueOf(acc);
    if (acc != n) {
      throw new AssertionError("effStateLoop wrong: " + acc + " != " + n);
    }
    if (report) {
      emit("effStateLoop", n, t1 - t0, alloc1 - alloc0, acc, eng);
    }
    return (alloc1 - alloc0) / (double) n;
  }

  private static double benchEffStateMega(long n, boolean report) {
    JstgGuestEngine.Engine eng = new JstgGuestEngine.Engine();
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = JstgGuestEngine.effStateLoopMega(eng, n);
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = Long.valueOf(acc);
    if (acc != n) {
      throw new AssertionError("effStateLoopMega wrong: " + acc + " != " + n);
    }
    if (report) {
      emit("effStateLoopMega", n, t1 - t0, alloc1 - alloc0, acc, eng);
    }
    return (alloc1 - alloc0) / (double) n;
  }

  private static double benchEffFreer(long n, boolean report) {
    JstgGuestEngine.Engine eng = new JstgGuestEngine.Engine();
    long want = n * JstgGuestEngine.EFF_READER_ENV;
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = JstgGuestEngine.effFreerReader(eng, n);
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = Long.valueOf(acc);
    if (acc != want) {
      throw new AssertionError("effFreerReader wrong: " + acc + " != " + want);
    }
    if (report) {
      emit("effFreerReader", n, t1 - t0, alloc1 - alloc0, acc, eng);
    }
    return (alloc1 - alloc0) / (double) n;
  }

  private static double benchEffFreerMega(long n, boolean report) {
    JstgGuestEngine.Engine eng = new JstgGuestEngine.Engine();
    long want = n * JstgGuestEngine.EFF_READER_ENV;
    long t0 = System.nanoTime();
    long alloc0 = threadAllocatedBytes();
    long acc = JstgGuestEngine.effFreerReaderMega(eng, n);
    long alloc1 = threadAllocatedBytes();
    long t1 = System.nanoTime();
    escape = Long.valueOf(acc);
    if (acc != want) {
      throw new AssertionError("effFreerReaderMega wrong: " + acc + " != " + want);
    }
    if (report) {
      emit("effFreerReaderMega", n, t1 - t0, alloc1 - alloc0, acc, eng);
    }
    return (alloc1 - alloc0) / (double) n;
  }

  private static void emit(String name, long n, long wallNs, long allocBytes, long acc,
      JstgGuestEngine.Engine eng) {
    System.out.printf("bench %s n=%d ns/op=%.3f bytes/op=%.3f acc=%d"
        + " picMisses=%d specializations=%d osrTierUps=%d papAllocations=%d vm=%s%n",
        name, n, wallNs / (double) n, allocBytes / (double) n, acc,
        eng.stats.picMisses, eng.stats.specializations, eng.stats.osrTierUps,
        eng.stats.papAllocations, vmTag());
  }

  static String vmTag() {
    String vm = System.getProperty("java.vm.name", "unknown").replace(' ', '_');
    String graal = System.getProperty("jdk.graal.PartialEscapeAnalysis", "unset");
    return vm + "+PEA=" + graal;
  }
}
