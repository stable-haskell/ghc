// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.Arrays; import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicInteger;
/** Safe adjustor calls run as child fibers on the caller scheduler: six-deep nesting (beyond the old four safe-io workers) completes with constant Java depth, each nested child truly bound via a distinct BoundTask on the current carrier (proven via isCurrentThreadBound, detached at publication), freed-while-pending completes on the settle root, and freed/wrong-shape requests refuse before park. Driven by Scheduler.step(), never a worker. */
public final class AdjFiber129Check {
  private AdjFiber129Check() {}
  private static int passed, failed;
  private static Scheduler s;
  private interface Case { void run() throws Throwable; }
  private static final Info WORD_INFO = Info.constructor("adjfiber129-word", 1, new byte[] {Abi.REP_WORD}, new String[] {"int"});
  private static long wordAt(Fiber f) { return f.r[0] instanceof Con.W1 w ? w.w0 : 0L; }
  private static final Set<String> THREADS = ConcurrentHashMap.newKeySet();
  private static final class Cont extends Code {
    private final Info self = Info.block(this, 0, Abi.RETURN_POINT, "adjfiber129-cont", 0, 1, 0, 0);
    @Override public int run(int label, Fiber f) {
      // Completion lands in w[0] (MessageSafeIoComplete apply), never r[0].
      long w = f.readHandoffWord0();
      f.popR();
      f.r[0] = new Con.W1(WORD_INFO, w + 1L);
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  private static final Cont CONT = new Cont();
  private static final class Nest extends Code {
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "adjfiber129-nest", 0, 1, 1, 0, 1);
    final AtomicInteger calls = new AtomicInteger();
    volatile Addr next; volatile boolean seenBound; volatile BoundTask seenTask; volatile Fiber seenFiber;
    @Override public int run(int label, Fiber f) {
      calls.incrementAndGet(); seenFiber = f; seenTask = s.boundTaskForTest(f); seenBound = seenTask != null && seenTask.isCurrentThreadBound(f, Thread.currentThread());
      THREADS.add(Thread.currentThread().getName());
      long w = wordAt(f);
      if (next == null) {
        f.r[0] = new Con.W1(WORD_INFO, w * 2L);
        return Abi.RETURN;
      }
      f.pushInfo(CONT.info(0));
      f.next = ContinueResume.frame();
      int rc = MallocOps.requestAdjustor(f, next, "int->int", new Object[] {w + 1L});
      return rc == Abi.BLOCK ? Abi.BLOCK : rc;
    }
    @Override public Info info(int label) { return self; }
  }
  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1);
    try {
      run("regression.nested-six-deep-completes", AdjFiber129Check::nestedSixDeep);
      run("positive.free-while-pending-completes", AdjFiber129Check::freeWhilePending);
      run("negative.refusals-before-park", AdjFiber129Check::refusalsBeforePark);
    } finally { s.shutdown(); }
    System.out.println("adjfiber129 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber parkable() { Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f; }
  private static int call(Fiber f, Addr stub, String sig, Object arg) {
    return MallocOps.requestAdjustor(f, stub, sig, new Object[] {arg});
  }
  private static Addr adjustor(Code code) {
    Pap pap = Pap.ofFunction(code.info(0));
    StableTable.StablePtr hptr = StableTable.RUNTIME.mkPtr(pap);
    byte[] bytes = new byte[] {(byte) 'L', (byte) 'L', 0};
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) seg.setByte(i, bytes[i]);
    Object stub = MallocOps.invokeForeign("createAdjustor", "addr,addr,addr->addr", new Object[] {hptr, 0L, Addr.nativeAddr(seg, 0)});
    req(stub instanceof Addr, "createAdjustor answered " + stub);
    return (Addr) stub;
  }
  private static void freeQuietly(Addr stub) { try { MallocOps.freeHaskellFunPtr(stub); } catch (RuntimeException ignored) {} }
  private static int live() { return StableTable.RUNTIME.livePtrs().size(); }
  private static void drive(Fiber f) {
    long deadline = System.nanoTime() + 15_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      req(System.nanoTime() - deadline < 0L, "never settled, state=" + f.state);
      s.step();
    }
  }
  private static void applied(Fiber f, long expect) {
    drive(f);
    req(f.faultMessage() == null, "fault=" + f.faultMessage());
    req(f.readHandoffWord0() == expect, "w0=" + f.readHandoffWord0());
  }
  private static void nestedSixDeep() {
    Nest[] codes = new Nest[6];
    Addr[] stubs = new Addr[6];
    for (int i = 0; i < 6; i++) { codes[i] = new Nest(); stubs[i] = adjustor(codes[i]); }
    for (int i = 0; i < 5; i++) codes[i].next = stubs[i + 1];
    THREADS.clear();
    int before = live();
    Fiber f = parkable();
    f.deviceErrno = 777;
    try {
      int rc = call(f, stubs[0], "int->int", 1L);
      req(rc == Abi.BLOCK && f.state == FiberState.BLOCKED, "rc=" + rc + " fault=" + f.faultMessage());
      req(f.blockedOn == MallocOps.ADJUSTOR_LANE, "blockedOn=" + f.blockedOn);
      applied(f, 17L);
      for (Nest c : codes) req(c.calls.get() == 1, "calls=" + c.calls.get());
      req(Arrays.stream(codes).allMatch(c -> c.seenBound && c.seenTask != null) && Arrays.stream(codes).map(c -> c.seenTask).distinct().count() == 6 && Arrays.stream(codes).allMatch(c -> s.boundTaskForTest(c.seenFiber) == null && !c.seenFiber.osBound), "nested children not distinctly bound/detached");
      req(!THREADS.isEmpty() && THREADS.stream().noneMatch(t -> t.startsWith("safeio-")),
          "callback threads=" + THREADS);
      req(f.deviceErrno == 777, "errno clobbered: " + f.deviceErrno);
      req(live() == before, "settle roots leaked: " + live() + "/" + before);
    } finally {
      for (Addr stub : stubs) freeQuietly(stub);
    }
  }
  private static void freeWhilePending() {
    int before = live();
    Nest code = new Nest();
    Addr stub = adjustor(code);
    Fiber f = parkable();
    try {
      req(call(f, stub, "int->int", 21L) == Abi.BLOCK, "rc fault=" + f.faultMessage());
      MallocOps.freeHaskellFunPtr(stub);
      applied(f, 42L);
      req(code.calls.get() == 1 && live() == before && code.seenBound, "calls/roots/bound: " + code.calls.get() + "/" + live() + "/" + before + "/" + code.seenBound);
    } finally { freeQuietly(stub); }
  }
  private static void refusalsBeforePark() {
    Nest code = new Nest();
    Addr stub = adjustor(code);
    Addr freed = adjustor(new Nest());
    freeQuietly(freed);
    try {
      Fiber f1 = parkable();
      req(call(f1, freed, "int->int", 1L) == Abi.FAULT, "freed rc=" + f1.faultMessage());
      req(f1.state != FiberState.BLOCKED && f1.faultMessage().contains("not a live"), "freed fault=" + f1.faultMessage());
      Fiber f2 = parkable();
      req(call(f2, stub, "addr->int", 1L) == Abi.FAULT, "sig rc=" + f2.faultMessage());
      req(f2.state != FiberState.BLOCKED && f2.faultMessage().contains("unsupported"), "sig fault=" + f2.faultMessage());
      Fiber f3 = parkable();
      req(call(f3, stub, "int->int", Integer.valueOf(1)) == Abi.FAULT, "arg rc=" + f3.faultMessage());
      req(f3.state != FiberState.BLOCKED && f3.faultMessage().contains("not a Long"), "arg fault=" + f3.faultMessage());
      req(code.calls.get() == 0, "refused request ran callback");
    } finally { freeQuietly(stub); }
  }
}
