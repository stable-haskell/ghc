// SPDX-License-Identifier: Apache-2.0
package ghcjvm.storage;

import java.lang.management.GarbageCollectorMXBean;
import java.lang.management.ManagementFactory;
import java.lang.management.RuntimeMXBean;
import java.util.List;

/**
 * STOR-001 storage microbenchmark harness.
 *
 * <p>This joint has NO pass criterion. The harness records numbers and the
 * conditions that produced them. It ranks nothing, recommends nothing, and
 * emits no verdict of its own.
 *
 * <p>JMH is absent from this repository and is not a pinned input, so this is
 * hand-rolled. What that costs and what is done about it is stated in
 * README.md and echoed into every results file: warmed and cold phases are
 * reported separately, a distribution is reported rather than a single number,
 * every timed loop's result is checked against an independently known value
 * and printed, and a scaling probe demonstrates the loop body is not elided.
 *
 * <p>Modes:
 * <ul>
 *   <li>{@code warmed} - all configurations, W warmup reps then M measured reps;
 *   <li>{@code cold ID} - one configuration in a fresh JVM with zero prior
 *       warmup, so the reported reps are genuinely interpreter/C1 timings;
 *   <li>{@code scaling} - median at 1x, 2x, 4x the frozen iteration count;
 *   <li>{@code footprint} - retained-heap estimate per node for each
 *       representation;
 *   <li>{@code env} - host and JVM configuration only.
 * </ul>
 */
public final class Bench {

  /** Consumed and printed, so no timed result can be proved unused. */
  public static volatile long SINK;

  static final int WARMUP_REPS = 30;
  static final int MEASURE_REPS = 100;
  static final int COLD_REPS = 5;
  static final int SCALE_WARMUP = 60;
  static final int SCALE_REPS = 31;

  private Bench() {}

  public static void main(String[] args) {
    int code = 1;
    try {
      code = run(args);
    } catch (Throwable t) {
      t.printStackTrace(System.err);
      System.err.println("HARNESS-ERROR=" + t.getClass().getName() + ": " + t.getMessage());
      code = 1;
    }
    System.exit(code);
  }

  /**
   * Honest E8 path returns 0: the joint is UNRESOLVED by construction (no
   * pass criterion), and a completed harness is not a semantic pass.
   * Injected {@code --fault=...} or a thrown case returns non-zero.
   */
  static int run(String[] args) throws Exception {
    if (args.length == 0) {
      throw new IllegalArgumentException("usage: Bench <mode> [config-id] --iterations=.. ...");
    }
    String mode = args[0];
    int firstParam = 1;
    String configId = null;
    if (mode.equals("cold")) {
      configId = args[1];
      firstParam = 2;
    }
    Params p = Params.fromArgs(args, firstParam);
    long t0 = System.nanoTime();

    header(mode, p);
    switch (mode) {
      case "warmed" -> warmed(p);
      case "cold" -> cold(p, configId);
      case "scaling" -> scaling(p);
      case "footprint" -> footprint(p);
      case "dce" -> dceControl(p);
      case "selftest" -> selfTest(p);
      case "env" -> { /* header only */ }
      default -> throw new IllegalArgumentException("unknown mode: " + mode);
    }

    double elapsed = (System.nanoTime() - t0) / 1e9;
    System.out.printf("%nSINK                  = %d%n", SINK);
    System.out.printf("jvm_invocation_wall_s = %.3f%n", elapsed);
    System.out.printf("wall_budget_s         = %d (frozen: thresholds.storage_wall_seconds_max)%n",
        p.wallSeconds());
    if (elapsed > p.wallSeconds()) {
      // A budget overrun is a RESULT to record, never a budget to raise.
      System.out.printf("WALL-BUDGET-EXCEEDED  = yes (%.3f s > %d s)%n", elapsed, p.wallSeconds());
    } else {
      System.out.println("WALL-BUDGET-EXCEEDED  = no");
    }
    System.out.println("joint=UNRESOLVED");
    System.out.println(
        "joint_reason=E8 has no pass criterion; measurements inform, they do not gate");
    if (p.harnessFault()) {
      System.out.println("HARNESS-FAULT=" + p.fault());
      System.out.println("HARNESS-FAULT-DETAIL=required measurement missing (injected as data)");
      return 2;
    }
    return 0;
  }

  // ------------------------------------------------------------------ modes

  private static void warmed(Params p) {
    Fixture fx = Fixture.of(p.iterations(), p.seed());
    System.out.printf("%n## warmed: %d warmup reps discarded, then %d measured reps%n",
        WARMUP_REPS, MEASURE_REPS);
    System.out.println("## ns/op, op = one node visited/allocated/written");
    System.out.println();
    for (Workload w : Workload.all(fx)) {
      w.setup();
      for (int i = 0; i < WARMUP_REPS; i++) {
        consume(w, fx);
      }
      Gc before = Gc.snapshot();
      long[] nanos = new long[MEASURE_REPS];
      for (int i = 0; i < MEASURE_REPS; i++) {
        long s = System.nanoTime();
        long checksum = w.timedRun();
        nanos[i] = System.nanoTime() - s;
        check(w, checksum, fx);
      }
      Gc after = Gc.snapshot();
      w.verify();
      System.out.println(Stats.of(nanos, p.iterations()).row(w.id()));
      System.out.printf("%-24s  gc_collections=%d  gc_ms=%d%n",
          "  during measured phase", after.count - before.count, after.millis - before.millis);
      System.out.printf("GC\t%s\t%d\t%d%n",
          w.id(), after.count - before.count, after.millis - before.millis);
      for (int i = 0; i < nanos.length; i++) {
        System.out.printf("RAW\twarmed\t%s\t%d\t%d%n", w.id(), i, nanos[i]);
      }
    }
  }

  private static void cold(Params p, String configId) {
    Fixture fx = Fixture.of(p.iterations(), p.seed());
    Workload w = Workload.byId(fx, configId);
    System.out.printf("%n## cold: fresh JVM, %s runs first, ZERO warmup reps%n", w.id());
    System.out.println("## rep 0 is the first execution of this loop in this JVM");
    System.out.println();
    w.setup();
    long[] nanos = new long[COLD_REPS];
    for (int i = 0; i < COLD_REPS; i++) {
      long s = System.nanoTime();
      long checksum = w.timedRun();
      nanos[i] = System.nanoTime() - s;
      check(w, checksum, fx);
      System.out.printf("COLD\t%s\t%d\t%d\t%.3f%n",
          w.id(), i, nanos[i], (double) nanos[i] / p.iterations());
    }
    w.verify();
    System.out.println();
    System.out.println(Stats.of(nanos, p.iterations()).row(w.id() + " [cold]"));
  }

  private static void scaling(Params p) {
    System.out.println();
    System.out.println("## scaling probe (dead-code-elimination evidence, NOT a headline result)");
    System.out.println("## a loop the JIT deleted does not get slower with more iterations");
    System.out.println();
    int[] factors = {1, 2, 4};
    for (String id : ids()) {
      double[] med = new double[factors.length];
      long[] gcColl = new long[factors.length];
      long[] gcMs = new long[factors.length];
      for (int f = 0; f < factors.length; f++) {
        int iters = p.iterations() * factors[f];
        Fixture fx = Fixture.of(iters, p.seed());
        Workload w = Workload.byId(fx, id);
        w.setup();
        for (int i = 0; i < SCALE_WARMUP; i++) {
          consume(w, fx);
        }
        Gc gcBefore = Gc.snapshot();
        long[] nanos = new long[SCALE_REPS];
        for (int i = 0; i < SCALE_REPS; i++) {
          long s = System.nanoTime();
          long checksum = w.timedRun();
          nanos[i] = System.nanoTime() - s;
          check(w, checksum, fx);
        }
        Gc gcAfter = Gc.snapshot();
        w.verify();
        long[] sorted = nanos.clone();
        java.util.Arrays.sort(sorted);
        med[f] = sorted[sorted.length / 2];
        gcColl[f] = gcAfter.count - gcBefore.count;
        gcMs[f] = gcAfter.millis - gcBefore.millis;
      }
      // ns/op at each size is the readable form: an eliminated loop keeps its
      // total time flat, so its ns/op falls by the scale factor. A surviving
      // loop holds ns/op roughly constant, or raises it once the working set
      // leaves cache.
      System.out.printf(
          "SCALE\t%-24s\t1x=%7.3f ns/op\t2x=%7.3f ns/op\t4x=%7.3f ns/op"
              + "\ttotal_2x/1x=%5.2f\ttotal_4x/1x=%5.2f%n",
          id,
          med[0] / p.iterations(),
          med[1] / (p.iterations() * 2.0),
          med[2] / (p.iterations() * 4.0),
          med[1] / med[0],
          med[2] / med[0]);
      // Collections during each measured phase, so a size-dependent change in
      // reclamation behaviour is visible in the data instead of inferred.
      System.out.printf("SCALEGC\t%-24s\t1x=%d coll/%d ms\t2x=%d coll/%d ms\t4x=%d coll/%d ms%n",
          id, gcColl[0], gcMs[0], gcColl[1], gcMs[1], gcColl[2], gcMs[2]);
    }
  }

  /**
   * Negative tests for the two guards the whole harness rests on. A guard that
   * has never been observed to fail is an assumption, not a check, so each one
   * is driven into failure here and required to throw.
   */
  private static void selfTest(Params p) {
    System.out.println();
    System.out.println("## self-test: the dead-code-elimination guards must actually fire");
    System.out.println();

    // 1. The per-rep checksum guard, exercised end to end through a real
    //    workload: same payloads, but the fixture's expected sum is off by one.
    Fixture good = Fixture.of(1000, p.seed());
    Fixture skewed = new Fixture(good.payload(), good.perm(), good.sum() + 1);
    boolean threw = false;
    try {
      Workload w = new Workload.HostAlloc(skewed);
      w.setup();
      check(w, w.timedRun(), skewed);
    } catch (AssertionError expected) {
      threw = true;
      System.out.println("SELFTEST\tchecksum-guard\tPASS\tthrew: " + expected.getMessage());
    }
    if (!threw) {
      throw new AssertionError("checksum guard did NOT fire on a wrong expected sum");
    }

    // 2. The structural walk, exercised against a workload that never ran: the
    //    chain it should have built is absent, so verify() must reject it.
    threw = false;
    try {
      Workload w = new Workload.HostAlloc(good);
      w.setup();
      w.verify();
    } catch (AssertionError expected) {
      threw = true;
      System.out.println("SELFTEST\tstructural-walk\tPASS\tthrew: " + expected.getMessage());
    }
    if (!threw) {
      throw new AssertionError("structural walk did NOT fire on an unbuilt chain");
    }

    // 3. The same for the slab, so neither representation's walk is unchecked.
    threw = false;
    try {
      Workload w = new Workload.SlabAlloc(good, false);
      w.setup();
      w.verify();
    } catch (AssertionError expected) {
      threw = true;
      System.out.println("SELFTEST\tslab-structural-walk\tPASS\tthrew: "
          + expected.getMessage());
    }
    if (!threw) {
      throw new AssertionError("slab structural walk did NOT fire on an unbuilt arena");
    }

    // 4. A positive control, so the tests above are not passing because every
    //    path throws: the real workload, run properly, must be accepted.
    Workload w = new Workload.HostAlloc(good);
    w.setup();
    check(w, w.timedRun(), good);
    w.verify();
    System.out.println("SELFTEST\tpositive-control\tPASS\ta correct run is accepted");
  }

  /**
   * A control experiment, not a result. Two loops of identical shape over the
   * same arena: one has its accumulator returned and checked, the other drops
   * it on the floor. If this JVM deletes an unconsumed loop, the dropped
   * variant collapses towards zero and the consumed one does not, which is
   * what makes the consumption discipline in {@link #check} load-bearing
   * rather than decorative.
   *
   * <p>Both loops are counted loops, deliberately: a counted, side-effect-free
   * loop is the shape a JIT can remove outright. The measured configurations
   * are chases and stores, which are harder to remove; this control therefore
   * demonstrates the harness's discipline, it does not stand in for the
   * per-rep checksum assertion that guards the real loops.
   */
  private static void dceControl(Params p) {
    Fixture fx = Fixture.of(p.iterations(), p.seed());
    Slab s = new Slab(fx.size());
    for (int i = 0; i < fx.size(); i++) {
      s.alloc(fx.payload()[i], Slab.NIL);
    }
    final int[] w = s.words;
    final int n = fx.size();
    System.out.println();
    System.out.println("## dead-code-elimination control (NOT a headline result)");
    System.out.println("## identical counted loops; one result consumed, one discarded");
    System.out.println();
    long[] sunk = new long[MEASURE_REPS];
    long[] dropped = new long[MEASURE_REPS];
    for (int rep = -WARMUP_REPS; rep < MEASURE_REPS; rep++) {
      long t0 = System.nanoTime();
      long acc = 0;
      for (int i = 0; i < n; i++) {
        acc += w[i * Slab.STRIDE];
      }
      long t1 = System.nanoTime();
      if (acc != fx.sum()) {
        throw new AssertionError("dce control checksum mismatch");
      }
      SINK += acc;

      long t2 = System.nanoTime();
      long unused = 0;
      for (int i = 0; i < n; i++) {
        unused += w[i * Slab.STRIDE];
      }
      long t3 = System.nanoTime();
      // 'unused' is deliberately never read. Nothing consumes it.

      if (rep >= 0) {
        sunk[rep] = t1 - t0;
        dropped[rep] = t3 - t2;
      }
    }
    System.out.println(Stats.of(sunk, p.iterations()).row("control/sum-consumed"));
    System.out.println(Stats.of(dropped, p.iterations()).row("control/sum-discarded"));
    long[] a = sunk.clone();
    long[] b = dropped.clone();
    java.util.Arrays.sort(a);
    java.util.Arrays.sort(b);
    System.out.printf("DCE\tconsumed_med_ns=%d\tdiscarded_med_ns=%d\tratio=%.2f%n",
        a[a.length / 2], b[b.length / 2], (double) a[a.length / 2] / Math.max(1, b[b.length / 2]));
  }

  private static void footprint(Params p) {
    System.out.println();
    System.out.println("## retained-heap estimate per node");
    System.out.println("## method: allocate N nodes, retain them, System.gc() (a HINT, not a");
    System.out.println("## guarantee), read Runtime used-heap delta; smallest of 5 trials.");
    System.out.println("## Reported at N and as the marginal cost between N and 2N, because the");
    System.out.println("## used-heap delta is quantised by the collector's own accounting.");
    System.out.println("## This is a heap-delta estimate, not an object-layout query. No Unsafe,");
    System.out.println("## no JOL, no private JVM API is used to obtain it.");
    System.out.println();
    // Measured at N and 2N. The marginal figure, (bytes(2N) - bytes(N)) / N,
    // cancels the fixed per-structure overhead and most of the collector's
    // accounting granularity, which is coarse enough to matter at these sizes.
    int n = p.iterations();
    long host1 = Long.MAX_VALUE;
    long host2 = Long.MAX_VALUE;
    long slab1 = Long.MAX_VALUE;
    long slab2 = Long.MAX_VALUE;
    for (int t = 0; t < 5; t++) {
      host1 = Math.min(host1, measureRetained(() -> buildHost(n)));
      host2 = Math.min(host2, measureRetained(() -> buildHost(2 * n)));
      slab1 = Math.min(slab1, measureRetained(() -> buildSlab(n)));
      slab2 = Math.min(slab2, measureRetained(() -> buildSlab(2 * n)));
    }
    System.out.printf("FOOTPRINT\thost\tN=%d:%d bytes\t2N=%d:%d bytes"
            + "\ttotal_at_N=%.2f B/node\tmarginal=%.2f B/node%n",
        n, host1, 2 * n, host2, (double) host1 / n, (double) (host2 - host1) / n);
    System.out.printf("FOOTPRINT\tslab\tN=%d:%d bytes\t2N=%d:%d bytes"
            + "\ttotal_at_N=%.2f B/node\tmarginal=%.2f B/node%n",
        n, slab1, 2 * n, slab2, (double) slab1 / n, (double) (slab2 - slab1) / n);
  }

  private static Object buildHost(int n) {
    HostNode prev = null;
    for (int i = 0; i < n; i++) {
      prev = new HostNode(i, prev);
    }
    return prev;
  }

  private static Object buildSlab(int n) {
    Slab s = new Slab(n);
    int prev = Slab.NIL;
    for (int i = 0; i < n; i++) {
      prev = s.alloc(i, prev);
    }
    return s;
  }

  private static long measureRetained(java.util.function.Supplier<Object> build) {
    Runtime rt = Runtime.getRuntime();
    settle();
    long before = rt.totalMemory() - rt.freeMemory();
    Object retained = build.get();
    settle();
    long after = rt.totalMemory() - rt.freeMemory();
    SINK += retained.hashCode();
    return after - before;
  }

  /**
   * Three collection hints. No sleep and no interruption is used, so nothing
   * on this path resembles Java interruption standing in for async delivery.
   */
  private static void settle() {
    for (int i = 0; i < 3; i++) {
      System.gc();
    }
  }

  // ------------------------------------------------------------------ shared

  private static String[] ids() {
    Fixture tiny = Fixture.of(4, 1);
    List<Workload> all = Workload.all(tiny);
    String[] out = new String[all.size()];
    for (int i = 0; i < out.length; i++) {
      out[i] = all.get(i).id();
    }
    return out;
  }

  private static void consume(Workload w, Fixture fx) {
    check(w, w.timedRun(), fx);
  }

  /**
   * Every rep's checksum is compared against a value the timed loop never
   * computes, and is folded into a volatile sink that is printed at exit.
   */
  private static void check(Workload w, long checksum, Fixture fx) {
    if (checksum != fx.sum()) {
      throw new AssertionError(w.id() + ": checksum " + checksum + " != expected " + fx.sum());
    }
    SINK += checksum;
  }

  private record Gc(long count, long millis) {
    static Gc snapshot() {
      long c = 0;
      long m = 0;
      for (GarbageCollectorMXBean b : ManagementFactory.getGarbageCollectorMXBeans()) {
        long bc = b.getCollectionCount();
        long bm = b.getCollectionTime();
        if (bc > 0) {
          c += bc;
        }
        if (bm > 0) {
          m += bm;
        }
      }
      return new Gc(c, m);
    }
  }

  private static void header(String mode, Params p) {
    RuntimeMXBean rt = ManagementFactory.getRuntimeMXBean();
    Runtime r = Runtime.getRuntime();
    StringBuilder gcs = new StringBuilder();
    for (GarbageCollectorMXBean b : ManagementFactory.getGarbageCollectorMXBeans()) {
      if (!gcs.isEmpty()) {
        gcs.append(", ");
      }
      gcs.append(b.getName());
    }
    System.out.println("# STOR-001 storage microbenchmark - RAW MEASUREMENTS ONLY");
    System.out.println("# This joint has NO pass criterion. These numbers rank nothing,");
    System.out.println("# select nothing, and waive nothing. See README.md.");
    System.out.println("#");
    System.out.println("mode                  = " + mode);
    System.out.println("frozen_params         = " + p);
    System.out.println("java_vm_name          = " + rt.getVmName());
    System.out.println("java_vm_version       = " + rt.getVmVersion());
    System.out.println("java_vm_vendor        = " + rt.getVmVendor());
    System.out.println("java_version          = " + System.getProperty("java.version"));
    System.out.println("java_runtime_version  = " + System.getProperty("java.runtime.version"));
    System.out.println("java_home             = " + System.getProperty("java.home"));
    System.out.println("jvm_input_arguments   = " + rt.getInputArguments());
    System.out.println("gc_beans              = " + gcs);
    System.out.println("max_memory_bytes      = " + r.maxMemory());
    System.out.println("total_memory_bytes    = " + r.totalMemory());
    System.out.println("available_processors  = " + r.availableProcessors());
    System.out.println("os_name               = " + System.getProperty("os.name"));
    System.out.println("os_version            = " + System.getProperty("os.version"));
    System.out.println("os_arch               = " + System.getProperty("os.arch"));
  }
}
