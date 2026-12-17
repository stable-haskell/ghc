// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.MutableCallSite;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

/** W305 triad probe: spark steal order/accounting, NioWait credit+waiter
 * accounting, bootstrap sync-batch accounting, message null refusals. */
public final class SparkNioW305Check {
  private static int failures;

  private SparkNioW305Check() {}

  static void ck(String n, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + n);
    if (!ok) failures++;
  }

  static final class FailCode extends Code {
    public int run(int l, Fiber f) { return f.fault("entered in w305 check"); }
    public Info info(int l) { return null; }
  }

  static Thunk live(String n) { return new Thunk(Info.thunk(new FailCode(), 0, n)); }

  static boolean throwsType(Runnable r, Class<? extends Throwable> t, String msg) {
    try { r.run(); return false; }
    catch (Throwable e) { return t.isInstance(e) && (msg == null || msg.equals(e.getMessage())); }
  }

  @SuppressWarnings("unchecked")
  static <T> T field(Object o, String name) throws Exception {
    Field f = (o instanceof Class<?> cls ? cls : o.getClass()).getDeclaredField(name);
    f.setAccessible(true);
    return (T) f.get(o);
  }

  static void sparkLegs() {
    List<String> trace = new ArrayList<>();
    SparkPool pool = new SparkPool(2, trace);
    Thunk a = live("w305-a"), b = live("w305-b");
    SparkPrimopOps.par(pool, 1, a);
    SparkPrimopOps.par(pool, 1, b);
    // Regression: steal must take the OLDEST victim spark (FIFO victim
    // order, matching the local FIFO), not the newest (pollLast). Pre-fix: B.
    var s1 = SparkPrimopOps.getSpark(pool, 0);
    ck("reg-steal-oldest-first", s1 != null && s1.thunk == a);
    var s2 = SparkPrimopOps.getSpark(pool, 0);
    ck("pos-steal-second-oldest", s2 != null && s2.thunk == b);
    ck("pos-steal-accounting", pool.created == 2 && pool.converted == 2
        && pool.stolen == 2 && pool.fizzled == 0 && SparkPrimopOps.getSpark(pool, 0) == null);
    // Local FIFO preserved.
    SparkPool p2 = new SparkPool(1, new ArrayList<>());
    Thunk c = live("w305-c"), d = live("w305-d");
    p2.create(0, c); p2.create(0, d);
    ck("pos-local-fifo", p2.turn(0, 0, false).thunk == c && p2.turn(0, 0, false).thunk == d);
    // Turn-time fizzle accounting (steal-then-fizzle repaired exactly once).
    SparkPool p3 = new SparkPool(2, new ArrayList<>());
    Thunk stale = live("w305-stale");
    var sp = p3.create(0, stale);
    stale.publish("done");
    ck("pos-steal-fizzle-discarded", SparkPrimopOps.getSpark(p3, 1) == null
        && sp.status == SparkPool.Status.FIZZLED && p3.fizzled == 1 && p3.converted == 0);
    // Negatives: fail-closed construction/create, no half-mutation.
    ck("neg-pool-null-trace", throwsType(() -> new SparkPool(1, null),
        NullPointerException.class, "trace"));
    ck("neg-pool-zero-caps", throwsType(() -> new SparkPool(0, new ArrayList<>()),
        IllegalArgumentException.class, "ncaps"));
    ck("neg-pool-negative-caps", throwsType(() -> new SparkPool(-1, new ArrayList<>()),
        IllegalArgumentException.class, "ncaps"));
    SparkPool p4 = new SparkPool(1, new ArrayList<>());
    ck("neg-create-null-thunk", throwsType(() -> p4.create(0, null),
        NullPointerException.class, "spark payload"));
    ck("neg-create-null-no-mutation", p4.created == 0 && p4.pending(0) == 0);
    ck("neg-create-bad-cap", throwsType(() -> p4.create(7, live("w305-x")),
        IndexOutOfBoundsException.class, null) && p4.created == 0 && p4.pending(0) == 0);
  }

  static void nioLegs() throws Exception {
    // Regression: cancelling a never-linked (service-bound) registration
    // must not drive liveWaiters negative (it was never incremented).
    NioWait svc = new NioWait(new ArrayList<>());
    Fiber f = new Fiber(100000, 1024, false);
    WaitEdge e = new WaitEdge(WaitEdge.Kind.NIO, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, svc, f, 7L);
    var reg = new NioWait.Registration(svc, 7L, f, e);
    ck("reg-unlinked-cancel-returns", svc.cancel(reg));
    ck("reg-unlinked-cancel-no-underflow", svc.liveWaiterCount() == 0);
    ck("neg-unlinked-cancel-twice", !svc.cancel(reg) && svc.liveWaiterCount() == 0);
    svc.close();
    // Positive: linked reg increments once, cancel decrements once.
    NioWait svc2 = new NioWait(new ArrayList<>());
    Fiber f2 = new Fiber(100000, 1024, false);
    WaitEdge e2 = new WaitEdge(WaitEdge.Kind.NIO, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, svc2, f2, 8L);
    var reg2 = new NioWait.Registration(svc2, 8L, f2, e2);
    reg2.link(f2, e2);
    ck("pos-linked-count", svc2.liveWaiterCount() == 1);
    ck("pos-linked-cancel-counts", svc2.cancel(reg2) && svc2.liveWaiterCount() == 0);
    // Regression: signal credit saturates at MAX instead of wrapping negative
    // (a wrapped credit is clamped to a zero wake budget in poll: wake lost).
    AtomicInteger credits = field(svc2, "pendingSignals");
    credits.set(Integer.MAX_VALUE);
    svc2.signal();
    ck("reg-signal-credit-saturates", credits.get() == Integer.MAX_VALUE);
    credits.set(0);
    Thread.currentThread().interrupt();
    svc2.signal();
    ck("pos-signal-despite-interrupt-flag", credits.get() == 1 && Thread.interrupted());
    // No registration ever registered the source key, so the selector
    // observes nothing and poll retains the credit for a later park.
    ck("pos-poll-quiet-without-waiters", svc2.poll() == 0 && credits.get() == 1);
    credits.set(0);
    svc2.close();
    svc2.signal();
    ck("neg-signal-after-close-no-credit", credits.get() == 0);
    ck("neg-waitreadable-null-on-closed", throwsType(() -> {
      try { svc2.waitReadable(null); } catch (java.nio.channels.ClosedChannelException ex) {
        throw new AssertionError("masked as closed", ex);
      }
    }, NullPointerException.class, "fiber"));
  }

  static void bootstrapLegs() throws Exception {
    SpeculativeEvalBootstrap.v2Reset();
    AtomicInteger pending = field(SpeculativeEvalBootstrap.class, "PENDING_SYNCS");
    // field() via instance helper reads declared field on the class object;
    // PENDING_SYNCS is static, get returns the shared counter.
    MutableCallSite cs = new MutableCallSite(
        MethodHandles.constant(Object.class, null));
    SpeculativeEvalBootstrap.enqueueSync(cs);
    SpeculativeEvalBootstrap.enqueueSync(cs);
    int flushed = SpeculativeEvalBootstrap.flushSyncBatch();
    // Regression: duplicate enqueue polls both entries but dedups to one
    // site; pending must drop by the polled count (2), not batch size (1).
    ck("reg-flush-dedup-pending-zero", flushed == 1 && pending.get() == 0);
    MutableCallSite cs2 = new MutableCallSite(MethodHandles.constant(Object.class, null));
    SpeculativeEvalBootstrap.enqueueSync(cs);
    SpeculativeEvalBootstrap.enqueueSync(cs2);
    ck("pos-flush-two-distinct", SpeculativeEvalBootstrap.flushSyncBatch() == 2
        && pending.get() == 0);
    SpeculativeEvalBootstrap.v2Reset();
  }

  static void messageLegs() {
    Fiber f = new Fiber(100000, 1024, false);
    HsException ex = new HsException(HsException.RESOURCE_CLOSED, null);
    Object t1 = new Object(), t2 = new Object();
    var m1 = new MessageBlockedIndefinitely(f, ex, t1);
    ck("pos-blocked-token-identity", m1.token() == t1 && !m1.equals(new MessageBlockedIndefinitely(f, ex, t2))
        && m1.equals(new MessageBlockedIndefinitely(f, ex, t1)));
    ck("neg-blocked-null-target", throwsType(() -> new MessageBlockedIndefinitely(null, ex, t1),
        NullPointerException.class, "target"));
    ck("neg-blocked-null-exception", throwsType(() -> new MessageBlockedIndefinitely(f, null, t1),
        NullPointerException.class, "exception"));
    ck("neg-blackhole-null-token", throwsType(() -> new MessageBlackHoleWake(f, null),
        NullPointerException.class, "token"));
    ck("neg-blackhole-null-target", throwsType(() -> new MessageBlackHoleWake(null, t1),
        NullPointerException.class, "target"));
    ck("neg-shutdown-null-target", throwsType(() -> new MessageShutdown(null),
        NullPointerException.class, "target"));
    ck("pos-shutdown-shape", new MessageShutdown(f).target() == f
        && "MessageShutdown[target=".startsWith(new MessageShutdown(f).toString().substring(0, 17)));
  }

  public static void main(String[] args) throws Exception {
    sparkLegs();
    nioLegs();
    bootstrapLegs();
    messageLegs();
    System.out.println("spark-nio-w305 failures=" + failures);
    if (failures != 0) System.exit(1);
  }
}
