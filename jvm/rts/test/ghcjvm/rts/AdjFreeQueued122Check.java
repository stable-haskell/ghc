// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.locks.LockSupport;
/** Accepted-then-freed adjustor calls finish (queued/running); freed-before-acceptance, stale and double-free refuse. Latches, never sleeps, gate the queued window; worker count is read from SafeIoOps at runtime. */
public final class AdjFreeQueued122Check {
  private AdjFreeQueued122Check() {}
  private static int passed, failed;
  private static Scheduler s;
  private static volatile String callThread;
  private interface Case { void run() throws Throwable; }
  private static final Info WORD_INFO = Info.constructor("adjfree122-word", 1, new byte[] {Abi.REP_WORD}, new String[] {"int"});
  private static final class Cb extends Code {
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "adjfree122-cb", 0, 1, 1, 0, 1);
    final AtomicInteger runs = new AtomicInteger();
    final CountDownLatch ran = new CountDownLatch(1);
    CountDownLatch entered, release;
    volatile Addr stub;
    @Override public int run(int label, Fiber f) {
      callThread = Thread.currentThread().getName();
      runs.incrementAndGet();
      if (entered != null) {
        entered.countDown();
        try {
          if (!release.await(30L, TimeUnit.SECONDS)) throw new IllegalStateException("blocker never released");
        } catch (InterruptedException e) { Thread.currentThread().interrupt(); throw new IllegalStateException("blocker interrupted", e); }
      }
      if (stub != null) MallocOps.freeHaskellFunPtr(stub);
      f.r[0] = new Con.W1(WORD_INFO, (f.r[0] instanceof Con.W1 w ? w.w0 : 0L) * 2L);
      ran.countDown();
      return Abi.RETURN;
    }
    @Override public Info info(int label) { return self; }
  }
  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1);
    try {
      run("regression.free-while-queued-completes", AdjFreeQueued122Check::freeWhileQueued);
      run("positive.free-while-running-completes", AdjFreeQueued122Check::freeWhileRunning);
      run("negative.freed-before-submit-refused", AdjFreeQueued122Check::freedBeforeSubmit);
    } finally { s.shutdown(); }
    System.out.println("adjfree122 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) {
    try { b.run(); passed++; System.out.println("ok " + n); }
    catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); }
  }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber parkable() { Fiber f = s.newFiber(0); f.next = ContinueResume.frame(); return f; }
  private static int call(Fiber f, Addr stub, long v) { return MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {v}); }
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
  private static void applied(Fiber f, long expect) {
    long deadline = System.nanoTime() + 10_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      req(System.nanoTime() - deadline < 0L, "never applied, state=" + f.state);
      s.caps.get(0).drainInbox();
      if (f.state == FiberState.BLOCKED) LockSupport.parkNanos(5_000_000L);
    }
    SafeIoOps.detach(s);
    synchronized (RtsLock.LOCK) { s.caps.get(0).inbox.removeIf(m -> m instanceof MessageSafeIoComplete); }
    req(f.faultMessage() == null, "fault=" + f.faultMessage());
    req(f.readHandoffWord0() == expect, "w0=" + f.readHandoffWord0());
    req(callThread != null && callThread.startsWith("safeio-"), "ran on " + callThread);
  }
  private static void faulted(Fiber f) {
    req(f.state != FiberState.BLOCKED, "parked on refusal");
    req(f.faultMessage() != null && f.faultMessage().contains("not a live registered adjustor"), "fault=" + f.faultMessage());
  }
  private static void stale(Addr stub) { Fiber f = parkable(); req(call(f, stub, 42L) == Abi.FAULT, "stale rc fault=" + f.faultMessage()); faulted(f); }
  private static void freeWhileQueued() throws Throwable {
    int baseline = live(), n = SafeIoOps.workersForTest().length;
    Cb blocker = new Cb(); blocker.entered = new CountDownLatch(n); blocker.release = new CountDownLatch(1);
    Addr blockerStub = adjustor(blocker);
    Cb target = new Cb();
    Addr targetStub = adjustor(target);
    try {
      Fiber[] blockers = new Fiber[n];
      for (int i = 0; i < n; i++) {
        blockers[i] = parkable();
        req(call(blockers[i], blockerStub, i + 1L) == Abi.BLOCK, "blocker rc fault=" + blockers[i].faultMessage());
      }
      req(blocker.entered.await(10L, TimeUnit.SECONDS), "workers never occupied");
      Fiber f = parkable();
      req(call(f, targetStub, 42L) == Abi.BLOCK && f.state == FiberState.BLOCKED, "target state=" + f.state);
      req(target.runs.get() == 0 && target.ran.getCount() == 1, "target ran while workers blocked");
      MallocOps.freeHaskellFunPtr(targetStub);
      blocker.release.countDown();
      req(target.ran.await(10L, TimeUnit.SECONDS), "queued-then-freed target never ran");
      applied(f, 84L);
      for (int i = 0; i < n; i++) applied(blockers[i], 2L * (i + 1));
      req(target.runs.get() == 1, "runs=" + target.runs.get());
      req(live() == baseline + 1, "job root leak/double-release: " + live() + "/" + baseline);
    } finally { blocker.release.countDown(); freeQuietly(blockerStub); freeQuietly(targetStub); }
    req(live() == baseline, "stub roots leaked: " + live());
    stale(targetStub);
    req(target.runs.get() == 1, "stale call re-ran callback");
  }
  private static void freeWhileRunning() {
    int baseline = live();
    Cb code = new Cb();
    Addr stub = adjustor(code); code.stub = stub;
    try {
      Fiber f = parkable();
      req(call(f, stub, 21L) == Abi.BLOCK, "rc fault=" + f.faultMessage());
      applied(f, 42L);
      req(code.runs.get() == 1 && live() == baseline, "runs/roots: " + code.runs.get() + "/" + live() + "/" + baseline);
    } finally { freeQuietly(stub); }
    stale(stub);
    req(code.runs.get() == 1, "stale re-ran callback");
  }
  private static void freedBeforeSubmit() {
    Cb code = new Cb();
    Addr stub = adjustor(code);
    freeQuietly(stub);
    Fiber f = parkable();
    req(call(f, stub, 42L) == Abi.FAULT, "rc fault=" + f.faultMessage());
    faulted(f);
    req(code.runs.get() == 0, "freed-before-submit callback ran");
    boolean refused = false;
    try { MallocOps.freeHaskellFunPtr(stub); }
    catch (IllegalStateException e) { refused = e.getMessage() != null && e.getMessage().contains("unknown FunPtr"); }
    req(refused, "double free must refuse loudly");
  }
}
