// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Wave 16 track W16-5b checks: $O(1)$ striped intrusive doubly-linked
 * {@code Weak} registry plus the no-finalizer {@code PlainForeignPtr} fast
 * path ({@code mkWeakNoFinalizer#} allocation/sweep).
 *
 * <p>Runs the full existing {@link WeakCheck} suite first (INV-TEST-003:
 * that file is untouched), then covers the new behavior: lazy (null until
 * {@code addC}) C-finalizer backing, seamless {@code addC} attach,
 * ephemeron {@code key -> value} reachability and {@code deRefWeak#}
 * {@code 1 -> 0} death transitions for no-finalizer weaks, a 50,000-dead /
 * 55,000-total sweep in $O(dead)$, a 4-thread contention stress, and a warm
 * {@code foreignptr-finalize} ns/op benchmark report.
 */
public final class Wave16IntrusiveWeakCheck {
  private Wave16IntrusiveWeakCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static final Info BOX_INFO =
      Info.constructor("Wave16.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "weak-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  private static final class FailCode extends Code {
    int calls;

    @Override
    public int run(int label, Fiber f) {
      calls++;
      return f.fault("entered during wave16 weak check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static Object readCBacking(Weak w) throws Exception {
    var fld = Weak.class.getDeclaredField("cFinalizers");
    fld.setAccessible(true);
    return fld.get(w);
  }

  public static void main(String[] args) throws Exception {
    System.out.println("wave16-intrusive-weak-check start");
    WeakCheck.main(new String[0]);
    Weak.resetForTest();
    lazyNoFinalizer();
    attachTransition();
    attachRefusals();
    ephemeronReachability();
    massSweep();
    contention();
    foreignPtrBenchmark();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave16-intrusive-weak-check-cases " + passed);
  }

  private static void lazyNoFinalizer() throws Exception {
    Weak.resetForTest();
    Fiber f = fresh();
    Object k = box("k");
    Object v = box("v");
    int st = Weak.mkNoFinalizer(f, k, v);
    check("w16.mkNoFin-return", st == Abi.RETURN && f.r[0] instanceof Weak,
        "status=" + st);
    Weak w = (Weak) f.r[0];
    check("w16.lazy-no-arraydeque", readCBacking(w) == null,
        "cFinalizers eagerly allocated");
    check("w16.lazy-count-zero", w.cFinalizerCount() == 0,
        "count=" + w.cFinalizerCount());
    check("w16.lazy-no-finalizer", !w.hasAnyFinalizer(), "reported a finalizer");
    check("w16.lazy-peek-empty", Weak.peekCFinalizers(w).isEmpty(), "non-empty peek");
    check("w16.stripes", Weak.stripeCount() == 16, "stripes=" + Weak.stripeCount());
    check("w16.stripe-in-range",
        w.stripeIndex() >= 0 && w.stripeIndex() < Weak.stripeCount(),
        "stripe=" + w.stripeIndex());
    check("w16.lazy-size", Weak.registrySize() == 1, "size=" + Weak.registrySize());
    check("w16.lazy-snapshot",
        Weak.snapshotRegistry().size() == 1 && Weak.snapshotRegistry().get(0) == w,
        "snapshot mismatch");
  }

  private static void attachTransition() throws Exception {
    Weak.resetForTest();
    Fiber f = fresh();
    Weak.mkNoFinalizer(f, box("k"), box("v"));
    Weak w = (Weak) f.r[0];
    Addr release = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    int a1 = Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("w16.attach-first", a1 == Abi.RETURN && f.w[0] == 1,
        "status=" + a1 + " w0=" + f.w[0]);
    // W29AN: the first attach stays scalar (no deque, no Object[16]
    // table); only the second attach spills into a newest-first deque.
    check("w16.attach-first-scalar",
        readCBacking(w) == null && w.cFinalizerCount() == 1,
        "count=" + w.cFinalizerCount());
    List<Weak.CFinalizer> first = Weak.peekCFinalizers(w);
    check("w16.attach-first-peek",
        first.size() == 1 && first.get(0).fp == release,
        "size=" + first.size());
    check("w16.attach-has-finalizer", w.hasAnyFinalizer(), "still finalizer-free");
    int a2 = Weak.addC(f, free, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("w16.attach-spills",
        readCBacking(w) != null && w.cFinalizerCount() == 2,
        "count=" + w.cFinalizerCount());
    List<Weak.CFinalizer> peek = Weak.peekCFinalizers(w);
    check("w16.attach-newest-first",
        a2 == Abi.RETURN && peek.size() == 2
            && peek.get(0).fp == free && peek.get(1).fp == release,
        "size=" + peek.size());

    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    WeakTrace.PassResult pr =
        WeakTrace.runPass(parked, new RootSnapshot.Builder().addFiber(parked).build());
    check("w16.attach-death", !pr.aborted && pr.deaths == 1,
        "aborted=" + pr.aborted + " deaths=" + pr.deaths);
    check("w16.attach-death-c",
        pr.deathRecords.size() == 1 && pr.deathRecords.get(0).cFinalizers.size() == 2
            && pr.deathRecords.get(0).cFinalizers.get(0).fp == free,
        "c-backing=" + pr.deathRecords.get(0).cFinalizers.size());
    check("w16.attach-swept", Weak.registrySize() == 0,
        "size=" + Weak.registrySize());
  }

  private static void attachRefusals() throws Exception {
    // (-) malformed attach fails closed: a non-Addr function refuses with
    // FAULT, publishes nothing, and must not allocate the lazy backing.
    Weak.resetForTest();
    Fiber f = fresh();
    Weak.mkNoFinalizer(f, box("k"), box("v"));
    Weak w = (Weak) f.r[0];
    int bad = Weak.addC(f, "not-an-addr", Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("w16.attach-refuses-nonaddr",
        bad == Abi.FAULT && w.cFinalizerCount() == 0,
        "status=" + bad + " count=" + w.cFinalizerCount());
    check("w16.attach-refusal-keeps-lazy", readCBacking(w) == null,
        "backing allocated by a refused attach");
    // (-) attach to a dead weak reports w[0]=0 without prepending.
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    WeakTrace.PassResult pr =
        WeakTrace.runPass(parked, new RootSnapshot.Builder().addFiber(parked).build());
    check("w16.attach-refusal-death", !pr.aborted && pr.deaths == 1,
        "aborted=" + pr.aborted + " deaths=" + pr.deaths);
    int before = w.cFinalizerCount();
    Addr release = LibdwDisabled.poolReleaseAddress();
    int st = Weak.addC(f, release, Addr.nullAddr(), 0L, Addr.nullAddr(), w);
    check("w16.attach-dead-no-prepend",
        st == Abi.RETURN && f.w[0] == 0 && w.cFinalizerCount() == before,
        "status=" + st + " w0=" + f.w[0]);
    Weak.resetForTest();
  }

  private static void ephemeronReachability() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    Fiber probe = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    Object k = box("k");
    Object v = box("v");
    Weak.mkNoFinalizer(mut, k, v);
    Weak w = (Weak) mut.r[0];
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("w16.ephemeron-live", !live.aborted && live.deaths == 0,
        "aborted=" + live.aborted + " deaths=" + live.deaths);
    int d = Weak.deRef(probe, w);
    check("w16.ephemeron-value",
        d == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == v,
        "w0=" + probe.w[0]);

    Weak.mkNoFinalizer(mut, k, k);
    Weak alias = (Weak) mut.r[0];
    RootSnapshot aliasSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k)).build();
    WeakTrace.PassResult aliasPass = WeakTrace.runPass(parked, aliasSnap);
    check("w16.alias-live", !aliasPass.aborted && aliasPass.deaths == 0,
        "deaths=" + aliasPass.deaths);
    check("w16.alias-deref",
        Weak.deRef(probe, alias) == Abi.RETURN && probe.w[0] == 1
            && probe.r[0] == k,
        "w0=" + probe.w[0]);

    RootSnapshot deadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    check("w16.ephemeron-death", !dead.aborted && dead.deaths == 2,
        "aborted=" + dead.aborted + " deaths=" + dead.deaths);
    check("w16.ephemeron-death-records",
        dead.deathRecords.size() == 2
            && dead.deathRecords.stream().allMatch(rec -> rec.cFinalizers.isEmpty()),
        "records=" + dead.deathRecords.size());
    check("w16.deref-dead",
        Weak.deRef(probe, w) == Abi.RETURN && probe.w[0] == 0
            && probe.r[0] == Weak.DUMMY
            && Weak.deRef(probe, alias) == Abi.RETURN && probe.w[0] == 0,
        "w0=" + probe.w[0]);
    check("w16.ephemeron-swept", Weak.registrySize() == 0,
        "size=" + Weak.registrySize());

    Weak.resetForTest();
    Object k1 = box("k1");
    Object k2 = box("k2");
    Object vv = box("vv");
    Weak.mkNoFinalizer(mut, k1, k2);
    Weak w1 = (Weak) mut.r[0];
    Weak.mkNoFinalizer(mut, k2, vv);
    Weak w2 = (Weak) mut.r[0];
    RootSnapshot chainSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(k1)).build();
    WeakTrace.PassResult chain = WeakTrace.runPass(parked, chainSnap);
    check("w16.chain-live", !chain.aborted && chain.deaths == 0,
        "aborted=" + chain.aborted + " deaths=" + chain.deaths);
    check("w16.chain-values",
        Weak.deRef(probe, w1) == Abi.RETURN && probe.w[0] == 1 && probe.r[0] == k2
            && Weak.deRef(probe, w2) == Abi.RETURN && probe.w[0] == 1
            && probe.r[0] == vv,
        "w0=" + probe.w[0]);
    Weak.resetForTest();
  }

  private static void massSweep() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    mut.next = ReEnter.frame();
    int total = 55_000;
    int keep = 5_000;
    List<Object> keys = new ArrayList<>(total);
    List<Object> vals = new ArrayList<>(total);
    List<Weak> all = new ArrayList<>(total);
    for (int i = 0; i < total; i++) {
      Object k = box("k" + i);
      Object v = box("v" + i);
      keys.add(k);
      vals.add(v);
      Weak.mkNoFinalizer(mut, k, v);
      all.add((Weak) mut.r[0]);
    }
    check("w16.mass-built", Weak.registrySize() == total,
        "size=" + Weak.registrySize());
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    RootSnapshot snap = new RootSnapshot.Builder()
        .addFiber(parked)
        .statics(new ArrayList<>(keys.subList(0, keep)))
        .build();
    long t0 = System.nanoTime();
    WeakTrace.PassResult pr = WeakTrace.runPass(parked, snap);
    long ms = (System.nanoTime() - t0) / 1_000_000L;
    System.out.println("w16-mass-sweep-ms " + ms);
    System.out.println("w16-mass-sweep-per-dead-ns "
        + (System.nanoTime() - t0) / Math.max(1, pr.deaths));
    check("w16.mass-death", !pr.aborted && pr.deaths == total - keep,
        "aborted=" + pr.aborted + " deaths=" + pr.deaths);
    check("w16.mass-swept", Weak.registrySize() == keep,
        "size=" + Weak.registrySize());
    check("w16.mass-no-c-backing",
        pr.deathRecords.stream().allMatch(rec -> rec.cFinalizers.isEmpty()),
        "finalizer-free deaths allocated C backing");
    Fiber probe = fresh();
    boolean survivorsLive = true;
    for (int i = 0; i < keep; i++) {
      survivorsLive &= Weak.deRef(probe, all.get(i)) == Abi.RETURN
          && probe.w[0] == 1 && probe.r[0] == vals.get(i);
      if (!survivorsLive) {
        break;
      }
    }
    check("w16.mass-survivors", survivorsLive, "a rooted survivor read DEAD");
    int[] samples = {keep, keep + 1_234, total - 1};
    boolean samplesDead = true;
    for (int i : samples) {
      samplesDead &= Weak.deRef(probe, all.get(i)) == Abi.RETURN
          && probe.w[0] == 0 && probe.r[0] == Weak.DUMMY;
    }
    check("w16.mass-samples-dead", samplesDead, "a swept weak read LIVE");
    Weak.resetForTest();
  }

  private static void contention() throws Exception {
    Weak.resetForTest();
    int threads = 4;
    int perThread = 2_000;
    AtomicInteger failures = new AtomicInteger(0);
    CountDownLatch ready = new CountDownLatch(threads);
    CountDownLatch go = new CountDownLatch(1);
    Thread[] ts = new Thread[threads];
    for (int t = 0; t < threads; t++) {
      ts[t] = new Thread(() -> {
        try {
          Fiber f = fresh();
          f.next = ReEnter.frame();
          ready.countDown();
          go.await();
          for (int i = 0; i < perThread; i++) {
            Object k = box("ck");
            Object v = box("cv");
            int st = Weak.mkNoFinalizer(f, k, v);
            if (st != Abi.RETURN && st != Abi.YIELD) {
              failures.incrementAndGet();
              return;
            }
            Weak w = (Weak) f.r[0];
            int d = Weak.deRef(f, w);
            if (d != Abi.RETURN || f.w[0] != 1 || f.r[0] != v) {
              failures.incrementAndGet();
              return;
            }
            if ((i & 1) == 0) {
              int fin = Weak.finalizeExplicit(f, w);
              if (fin != Abi.RETURN || f.w[0] != 0 || f.r[0] != Weak.DUMMY) {
                failures.incrementAndGet();
                return;
              }
            }
          }
        } catch (Throwable th) {
          failures.incrementAndGet();
        }
      });
      ts[t].start();
    }
    ready.await();
    go.countDown();
    for (Thread th : ts) {
      th.join();
    }
    int expected = threads * perThread / 2;
    check("w16.contention-clean", failures.get() == 0, "failures=" + failures.get());
    check("w16.contention-size", Weak.registrySize() == expected,
        "size=" + Weak.registrySize() + " expected=" + expected);
    check("w16.contention-snapshot",
        Weak.snapshotRegistry().size() == Weak.registrySize(),
        "snapshot=" + Weak.snapshotRegistry().size());
    Weak.resetForTest();
  }

  private static void foreignPtrBenchmark() {
    Weak.resetForTest();
    Fiber f = fresh();
    f.next = ReEnter.frame();
    Object k = box("k");
    Object v = box("v");
    for (int i = 0; i < 20_000; i++) {
      Weak.mkNoFinalizer(f, k, v);
      Weak.finalizeExplicit(f, f.r[0]);
    }
    check("w16.steady-clean",
        Weak.registrySize() == 0 && !Weak.isPendingPass(),
        "size=" + Weak.registrySize() + " pending=" + Weak.isPendingPass());
    int iters = 200_000;
    long t0 = System.nanoTime();
    for (int i = 0; i < iters; i++) {
      Weak.mkNoFinalizer(f, k, v);
      Weak.finalizeExplicit(f, f.r[0]);
    }
    long dt = System.nanoTime() - t0;
    System.out.println("foreignptr-finalize-ns-per-op " + (dt / iters));
    check("w16.bench-clean",
        Weak.registrySize() == 0 && !Weak.isPendingPass(),
        "size=" + Weak.registrySize() + " pending=" + Weak.isPendingPass());
    Weak.resetForTest();
  }
}
