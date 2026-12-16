// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.util.ArrayDeque;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * W310 slot-08 triad check: bound-park settled-edge refusal, native-lease
 * use-after-release refusal, owner-activity markNormal guards, CAF-entry
 * lazy-proxy PAP resolution, eligibility search pinning, FiberState ordinal
 * totality. Regression legs fail pre-fix; positive/negative legs pin the
 * surrounding contract.
 */
public final class BoundParkLeaseW310Check {
  private BoundParkLeaseW310Check() {}

  private static int total;
  private static int failed;

  private static void check(String name, boolean ok, String detail) {
    total++;
    System.out.println((ok ? "ok " : "FAIL ") + name + " :: " + detail);
    if (!ok) failed++;
  }

  private static final class TestLane implements Blocker {
    @Override public Interruptibility interruptibility() { return Interruptibility.UNINTERRUPTIBLE; }
    @Override public void link(Fiber fiber, WaitEdge edge) {}
    @Override public CancelResult cancel(Fiber fiber, Object token) { return CancelResult.LOST; }
  }

  private static Fiber fiber(boolean osBound, FiberState state) {
    Fiber f = new Fiber(1000L, 64, false);
    f.osBound = osBound;
    f.state = state;
    return f;
  }

  private static WaitEdge edge(Fiber f, Object resource, WaitEdge.Kind kind) {
    return new WaitEdge(kind, WaitEdge.EdgeClass.RESOURCE_TO_WAITER, resource, f, 0L);
  }

  private static BoundTaskPark.Decision classify(TestLane lane, Fiber f, WaitEdge e, boolean active) {
    return BoundTaskPark.classify(
        new BoundTaskPark.ParkInput(lane, f, BoundTaskPark.Direction.READ, e, active));
  }

  // ---- BoundTaskPark: settled edge must not stay ALWAYS_LIVE ----------------

  private static void parkGroup() {
    TestLane lane = new TestLane();
    Fiber f = fiber(false, FiberState.BLOCKED);
    WaitEdge live = edge(f, lane, WaitEdge.Kind.FD_READ);
    check("pos-park-live", classify(lane, f, live, true) == BoundTaskPark.Decision.ALWAYS_LIVE, "refused");
    // Regression: an AWAKE (settled) edge is a completed wait; classifying it
    // ALWAYS_LIVE roots a fiber that is no longer parked (spurious liveness).
    WaitEdge awoke = edge(f, lane, WaitEdge.Kind.FD_READ);
    awoke.tryAwake();
    check("reg-park-awake-refused",
        classify(lane, f, awoke, true) == BoundTaskPark.Decision.REFUSE_UNPAIRED, "settled accepted");
    WaitEdge cancelled = edge(f, lane, WaitEdge.Kind.FD_READ);
    cancelled.tryCancel();
    check("neg-park-cancelled-refused",
        classify(lane, f, cancelled, true) == BoundTaskPark.Decision.REFUSE_UNPAIRED, "settled accepted");
    check("neg-park-no-request",
        classify(lane, f, edge(f, lane, WaitEdge.Kind.FD_READ), false)
            == BoundTaskPark.Decision.REFUSE_NO_REQUEST, "accepted without request");
  }

  // ---- NativeOpLease: use-after-release refusal -----------------------------

  private static void leaseGroup() {
    NativeSegment seg = new NativeSegment(64L);
    NativeOpLease span = NativeOpLease.acquireSpan(seg.addr(0), 8L);
    check("pos-lease-live", !span.isReleased() && span.count() == 8L && !span.hasFd(), "live shape");
    span.release();
    check("pos-lease-count-zero", NativeOpLease.leasedCount(seg) == 0 && span.isReleased(), "count");
    // Regression: accessors on a released lease silently handed back the
    // unpinned buffer/fd span. They must refuse loudly (REFUSED:).
    boolean bufRefused = false;
    try { span.buf(); } catch (IllegalStateException e) { bufRefused = e.getMessage().startsWith("REFUSED:"); }
    check("reg-lease-buf-after-release-refused", bufRefused, "buf() served after release");
    boolean countRefused = false;
    try { span.count(); } catch (IllegalStateException e) { countRefused = e.getMessage().startsWith("REFUSED:"); }
    check("reg-lease-count-after-release-refused", countRefused, "count() served after release");
    boolean fdRefused = false;
    try { span.fd(); } catch (IllegalStateException e) { fdRefused = e.getMessage().startsWith("REFUSED:"); }
    check("neg-lease-fd-on-span-refused", fdRefused, "span fd() not refused");
    span.release(); // idempotent double release: pinned no-op, never underflow
    check("pos-lease-double-release-idempotent",
        NativeOpLease.leasedCount(seg) == 0 && span.isReleased(), "underflow");

    NativeSegment seg2 = new NativeSegment(64L);
    NativeOpLease fdLease = NativeOpLease.acquire(3L, seg2.addr(0), 16L);
    check("pos-lease-fd-live", fdLease.hasFd() && fdLease.fd() == 3L, "fd lane");
    fdLease.release();
    boolean fdAfter = false;
    try { fdLease.fd(); } catch (IllegalStateException e) { fdAfter = true; }
    check("reg-lease-fd-after-release-refused", fdAfter, "fd() served after release");
  }

  // ---- OwnerActivity: markNormal guards -------------------------------------

  private static void ownerGroup() throws Exception {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    s.attachProgram(new Linker(Map.of()));
    s.bindCarrier(0);
    try {
      Capability cap = s.caps.get(0);
      OwnerActivity a = OwnerActivity.begin(s, cap);
      a.markNormal();
      a.close();
      check("pos-owner-normal-cycle", true, "");
      // Regression: markNormal on a closed token silently flipped the
      // (pooled, rearmed) outcome. It must refuse.
      boolean closedRefused = false;
      try { a.markNormal(); } catch (IllegalStateException e) { closedRefused = true; }
      check("reg-owner-mark-after-close-refused", closedRefused, "markNormal on closed token");
      OwnerActivity b = OwnerActivity.begin(s, cap);
      AtomicBoolean foreignRefused = new AtomicBoolean(false);
      Thread t = new Thread(() -> {
        try { b.markNormal(); } catch (IllegalStateException e) { foreignRefused.set(true); }
      });
      t.setDaemon(true);
      t.start();
      t.join(5000L);
      check("reg-owner-foreign-mark-refused", foreignRefused.get() && !t.isAlive(), "foreign markNormal");
      b.markNormal();
      b.close();
      check("pos-owner-second-cycle", true, "");
    } finally {
      try { s.unbindCarrier(0); } catch (RuntimeException ignored) {}
      Weak.resetForTest();
      System.clearProperty("ghcjvm.allowUserFfi");
    }
  }

  // ---- BoundTaskEligibility pinning ------------------------------------------

  private static void eligibilityGroup() {
    Thread carrier = new Thread("w310-carrier");
    Fiber bound = fiber(true, FiberState.READY);
    BoundTask task = new BoundTask();
    task.attach(bound, carrier);
    check("pos-elig-bound-eligible",
        BoundTaskEligibility.boundTaskVerdict(bound, task, carrier)
            == BoundTaskEligibility.Verdict.ELIGIBLE, "refused");
    Fiber unbound = fiber(false, FiberState.READY);
    ArrayDeque<Fiber> q = new ArrayDeque<>(List.of(unbound, bound));
    BoundTaskEligibility.SearchResult r =
        BoundTaskEligibility.search(q, BoundTaskEligibility.Site.BOUND_TASK, task, carrier);
    check("pos-elig-search-found-readonly",
        r.outcome() == BoundTaskEligibility.Outcome.FOUND && r.fiber() == bound && r.index() == 1
            && q.size() == 2 && q.peek() == unbound, "search " + r.outcome());
    ArrayDeque<Fiber> q2 = new ArrayDeque<>(List.of(unbound));
    BoundTaskEligibility.SearchResult r2 =
        BoundTaskEligibility.search(q2, BoundTaskEligibility.Site.HELPER, task, carrier);
    check("neg-elig-helper-from-bound-carrier",
        r2.outcome() == BoundTaskEligibility.Outcome.ALL_INELIGIBLE && q2.size() == 1, "released helper work");
    check("neg-elig-not-ready",
        BoundTaskEligibility.boundTaskVerdict(fiber(true, FiberState.BLOCKED), task, carrier)
            != BoundTaskEligibility.Verdict.ELIGIBLE, "blocked eligible");
  }

  // ---- FiberState ordinal projection ------------------------------------------

  private static void fiberStateGroup() {
    boolean totalOk = FiberState.fromOrdinal(0) == FiberState.RUNNING
        && FiberState.fromOrdinal(1) == FiberState.BLOCKED
        && FiberState.fromOrdinal(2) == FiberState.READY
        && FiberState.fromOrdinal(3) == FiberState.DONE;
    check("pos-fiberstate-total", totalOk, "projection");
    boolean wild = false;
    try { FiberState.fromOrdinal(99); } catch (IllegalArgumentException e) { wild = true; }
    boolean neg = false;
    try { FiberState.fromOrdinal(-1); } catch (IllegalArgumentException e) { neg = true; }
    check("neg-fiberstate-wild-ordinals", wild && neg, "wild ordinal accepted");
  }

  // ---- CafEntryOps: PAP over lazy proxy ---------------------------------------

  private static final class Fun extends Code {
    final Info self;
    final int[] runs;
    final Object value;
    Fun(String name, int w, int r, int formal, int[] runs, Object value) {
      this.runs = runs;
      this.value = value;
      this.self = Info.blockWithFormal(this, 0, Abi.FUNCTION, name, w, r, formal, 0, 0);
    }
    @Override public int run(int label, Fiber f) { runs[0]++; f.r[0] = value; return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }

  private static final class Val extends Code {
    final Info self;
    final Object value;
    Val(String name, Object value) {
      this.value = value;
      this.self = Info.thunk(this, 0, name);
    }
    @Override public int run(int label, Fiber f) { f.r[0] = value; return Abi.RETURN; }
    @Override public Info info(int label) { return self; }
  }

  private static Con con(long payload) {
    Info ci = Info.constructor("I#", 1, new byte[] {Abi.REP_INT});
    return Con.make(ci, new long[] {payload}, new Object[0]);
  }

  private static int runRoot(Info entry, Fiber[] holder) {
    Fiber f = new Fiber(1000L, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    f.next = entry;
    int st = Dispatcher.run(f);
    holder[0] = f;
    return st;
  }

  private static void cafMalformedGroup() {
    int[] runs = {0};
    Fun badFun = new Fun("w310-bad-fun", 1, 0, 2, runs, con(7));
    Pap badPap = Pap.ofN(Pap.descriptor("w310-bad/pap"), badFun.self,
        new long[0], new Object[0], new byte[0], 1);
    Thunk cell = new Thunk(new Val("w310-bad-thunk", badPap).self);
    Fiber[] holder = new Fiber[1];
    int st = runRoot(CafEntryOps.entry(cell, "w310-bad-root"), holder);
    String fault = holder[0].faultMessage();
    check("neg-caf-malformed-pap-faults",
        st == Abi.FAULT && runs[0] == 0 && fault != null && fault.contains("CAF root"),
        "st=" + st + " fault=" + fault);
  }

  private static void cafProxyGroup() throws Exception {
    int[] runs = {0};
    Con done = con(23);
    Fun real = new Fun("w310-real-action", 0, 0, 1, runs, done);
    Linker link = new Linker(Map.of());
    Field fastTable = Linker.class.getDeclaredField("fastTable");
    fastTable.setAccessible(true);
    fastTable.set(link, List.of("M"));
    Field fastCode = Linker.class.getDeclaredField("fastCode");
    fastCode.setAccessible(true);
    fastCode.set(link, new Code[] {real});
    Class<?> lazyCls = Class.forName("ghcjvm.rts.Linker$LazyImportCode");
    Constructor<?> ctor = lazyCls.getDeclaredConstructor(Linker.class, int.class, int.class);
    ctor.setAccessible(true);
    Object lazy = ctor.newInstance(link, 0, 0);
    // Proxy shape mirrors the linker: wordArgs carries the arity lanes the
    // real entry does not have (1 word lane vs real 0), formal 1.
    Info proxy = Info.blockWithFormal((Code) lazy, 0, Abi.FUNCTION, "w310-proxy", 1, 0, 1, 0, 0);
    lazyCls.getDeclaredMethod("bind", Info.class).invoke(lazy, proxy);
    Pap pap = Pap.ofN(Pap.descriptor("w310-proxy/pap"), proxy,
        new long[0], new Object[0], new byte[0], 1);
    check("pos-caf-pap-over-proxy-premat", pap.fun == proxy, "premature resolve");
    Fiber materialize = new Fiber(1000L, 64, false);
    materialize.pushInfo(Stop.frame(0, 1));
    ((Code) lazy).run(0, materialize);
    check("pos-caf-proxy-resolved", Linker.resolvedImportTarget(proxy) == real.self, "unresolved");
    runs[0] = 0; // materialization entered the real code once; count only root runs
    Thunk cell = new Thunk(new Val("w310-proxy-thunk", pap).self);
    Fiber[] holder = new Fiber[1];
    int st = runRoot(CafEntryOps.entry(cell, "w310-proxy-root"), holder);
    // Regression: the guard compared captured lanes against the proxy's
    // lanes instead of resolvedFun(), faulting a valid IO action.
    check("reg-caf-proxy-pap-accepted",
        st == Abi.DONE && runs[0] == 1 && holder[0].r[0] == done,
        "st=" + st + " fault=" + holder[0].faultMessage());
  }

  public static void main(String[] args) throws Exception {
    parkGroup();
    leaseGroup();
    ownerGroup();
    eligibilityGroup();
    fiberStateGroup();
    cafMalformedGroup();
    cafProxyGroup();
    System.out.println("total=" + total + " failed=" + failed);
    if (failed != 0) System.exit(1);
    System.out.println("w310-check PASS");
  }
}
