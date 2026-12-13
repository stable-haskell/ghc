// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;
import java.util.Arrays; import java.util.concurrent.atomic.AtomicInteger; import java.util.function.BooleanSupplier;
/** Safe adjustor settlement probe (fib129 followup): lock-held capture via the parked handoff slot, driven through stepCapability and the production batch path (never step()-only), completions read from w[0]; raised callbacks publish the ordered terminal request as scheduler work (incl. lazy payloads forcing through nested dynamic, a lazy ExitFailure field forced as scheduled work, and a second throw during terminal forcing re-handled by the retained terminal handler); callbacks run truly bound (distinct BoundTask on the current carrier, proven via isCurrentThreadBound, detached at publication/rollback/shutdown); mask/reserve/shutdown boundaries fail closed without leaking the accepted root. */
public final class AdjSettle129Check {
  private AdjSettle129Check() {}
  private static int passed, failed;
  private static Scheduler s;
  private interface Case { void run() throws Throwable; }
  private static final Info WORD_INFO = Info.constructor("adjsettle129-word", 1, new byte[] {Abi.REP_WORD}, new String[] {"int"});
  private static final Info FAIL_INFO = Info.constructor("GHC.Internal.IO.Exception.ExitFailure", 1, new byte[] {Abi.REP_REF}, new String[] {"r"});
  private static long wordAt(Fiber f) { return f.r[0] instanceof Con.W1 w ? w.w0 : 0L; }
  private static Con failCon(int n) { return new Con.R1(FAIL_INFO, new Con.W1(WORD_INFO, n)); }
  private static final class Echo extends Code {
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "adjsettle129-echo", 0, 1, 1, 0, 1);
    volatile int seenMask = -1; volatile boolean seenBound; volatile Fiber seenFiber; volatile BoundTask seenTask;
    @Override public int run(int label, Fiber f) {
      seenFiber = f; seenTask = s.boundTaskForTest(f); seenMask = f.mask; seenBound = seenTask != null && seenTask.isCurrentThreadBound(f, Thread.currentThread()); f.r[0] = new Con.W1(WORD_INFO, wordAt(f) * 2L); return Abi.RETURN;
    } @Override public Info info(int label) { return self; }
  }
  private static final class RaiseFail extends Code {
    private final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "adjsettle129-raise", 0, 1, 1, 0, 1);
    final AtomicInteger calls = new AtomicInteger(); volatile Object payload;
    @Override public int run(int label, Fiber f) {
      calls.incrementAndGet(); f.raised = new HsException(HsException.USER, payload); return Abi.RAISE;
    } @Override public Info info(int label) { return self; }
  }
  private static final class ContFail extends Code {
    private final Info self = Info.block(this, 0, Abi.RETURN_POINT, "adjsettle129-contfail", 0, 1, 0, 0);
    @Override public int run(int label, Fiber f) {
      req(f.readHandoffWord0() == 8L, "nested w0=" + f.readHandoffWord0()); f.popR(); f.r[0] = failCon(3); return Abi.RETURN;
    } @Override public Info info(int label) { return self; }
  }
  private static final class ThunkBody extends Code {
    private final Info self = Info.thunk(this, 0, "adjsettle129-thunkbody");
    volatile Addr inner;
    private final ContFail cont = new ContFail();
    @Override public int run(int label, Fiber f) {
      f.pushInfo(cont.info(0)); f.next = ContinueResume.frame(); int rc = MallocOps.requestAdjustor(f, inner, "int->int", new Object[] {4L}); return rc == Abi.BLOCK ? Abi.BLOCK : rc;
    } @Override public Info info(int label) { return self; }
  }
  private static final class IntThunk extends Code {
    private final Info self = Info.thunk(this, 0, "adjsettle129-intthunk"); private final long v; IntThunk(long v) { this.v = v; }
    @Override public int run(int label, Fiber f) { f.r[0] = new Con.W1(WORD_INFO, v); return Abi.RETURN; } @Override public Info info(int label) { return self; }
  }
  private static final class ThrowThunk extends Code {
    private final Info self = Info.thunk(this, 0, "adjsettle129-throwthunk"); private final int n; ThrowThunk(int n) { this.n = n; }
    @Override public int run(int label, Fiber f) { f.raised = new HsException(HsException.USER, failCon(n)); return Abi.RAISE; } @Override public Info info(int label) { return self; }
  }
  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1);
    try {
      run("regression.stepcapability-w0-unmasked", AdjSettle129Check::stepCapabilityW0); run("positive.batch-w0", AdjSettle129Check::batchW0); run("regression.raised-exitfailure-terminal", AdjSettle129Check::raisedExitFailure);
      run("positive.raised-lazy-nested-dynamic", AdjSettle129Check::raisedLazyNested); run("regression.lazy-exitfailure-field", () -> raisedWith(new Con.R1(FAIL_INFO, new Thunk(new IntThunk(9).info(0))), 9, "lazy ExitFailure field never published its code"));
      run("regression.nested-second-throw", () -> raisedWith(new Thunk(new ThrowThunk(9).info(0)), 9, "second throw during terminal forcing never published")); run("negative.arg31-ok-arg32-stack-refused", AdjSettle129Check::argBoundary); run("negative.shutdown-detaches-pending", AdjSettle129Check::shutdownDetach);
    } finally { s.shutdown(); }
    System.out.println("adjsettle129 passed=" + passed + " failed=" + failed);
    if (failed != 0) System.exit(1);
  }
  private static void run(String n, Case b) { try { b.run(); passed++; System.out.println("ok " + n); } catch (Throwable t) { failed++; System.out.println("FAIL " + n + " :: " + t); } }
  private static void req(boolean c, String d) { if (!c) throw new AssertionError(d); }
  private static Fiber parkable(Scheduler sch) { Fiber f = sch.newFiber(0); f.next = ContinueResume.frame(); return f; }
  private static Addr adjustor(Code code, int descArgs) {
    Pap pap = Pap.ofFunction(code.info(0));
    StableTable.StablePtr hptr = StableTable.RUNTIME.mkPtr(pap);
    byte[] bytes = new byte[descArgs + 2];
    Arrays.fill(bytes, 0, descArgs + 1, (byte) 'L');
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) seg.setByte(i, bytes[i]);
    Object stub = MallocOps.invokeForeign("createAdjustor", "addr,addr,addr->addr", new Object[] {hptr, 0L, Addr.nativeAddr(seg, 0)}); req(stub instanceof Addr, "createAdjustor answered " + stub);
    return (Addr) stub;
  }
  private static void freeQuietly(Addr stub) { try { MallocOps.freeHaskellFunPtr(stub); } catch (RuntimeException ignored) {} }
  private static int live() { return StableTable.RUNTIME.livePtrs().size(); }
  private static void stepCap(Scheduler sch, BooleanSupplier done, String what) { for (int i = 0; i < 10000 && !done.getAsBoolean(); i++) sch.stepCapability(0); req(done.getAsBoolean(), what); }
  private static void raisedWith(Object payload, int expect, String what) {
    RaiseFail code = new RaiseFail(); code.payload = payload; Addr stub = adjustor(code, 1);
    try { Fiber f = parkable(s); req(MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {1L}) == Abi.BLOCK, "not blocked"); stepCap(s, () -> s.exitRequest != null, what); req(s.exitRequest.value() == expect && s.exitRequest.kind() == RuntimeExitControl.Kind.EXIT && f.state == FiberState.BLOCKED, "exit=" + s.exitRequest); } finally { s.exitRequest = null; freeQuietly(stub); }
  }
  private static void stepCapabilityW0() {
    Echo code = new Echo(); Addr stub = adjustor(code, 1); int before = live();
    try {
      Fiber f = parkable(s); f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      req(MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {21L}) == Abi.BLOCK, "not blocked");
      stepCap(s, () -> f.state != FiberState.BLOCKED, "stepCapability never settled, state=" + f.state);
      req(f.faultMessage() == null && f.readHandoffWord0() == 42L, "fault=" + f.faultMessage() + " w0=" + f.readHandoffWord0());
      req(code.seenMask == Abi.UNMASKED && code.seenBound && code.seenTask != null, "callback mask/bound=" + code.seenMask + "/" + code.seenBound);
      req(s.boundTaskForTest(code.seenFiber) == null && !code.seenFiber.osBound, "bound task not detached at publication"); req(live() == before, "roots leaked " + live() + "/" + before);
    } finally { freeQuietly(stub); }
  }
  private static void batchW0() {
    Echo code = new Echo(); Addr stub = adjustor(code, 1);
    try {
      Fiber f = parkable(s); req(MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {11L}) == Abi.BLOCK, "not blocked");
      for (int round = 0; round < 1000 && f.state == FiberState.BLOCKED; round++) s.stepCapabilityBatch(0, f, false, 64);
      req(f.state != FiberState.BLOCKED && f.faultMessage() == null && f.readHandoffWord0() == 22L && code.seenBound, "fault=" + f.faultMessage() + " w0=" + f.readHandoffWord0() + " bound=" + code.seenBound);
    } finally { freeQuietly(stub); }
  }
  private static void raisedExitFailure() {
    RaiseFail code = new RaiseFail(); code.payload = failCon(7); Addr stub = adjustor(code, 1);
    try {
      Fiber f = parkable(s);
      req(MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {1L}) == Abi.BLOCK, "not blocked");
      stepCap(s, () -> s.exitRequest != null, "no terminal request published");
      req(s.exitRequest.value() == 7 && s.exitRequest.kind() == RuntimeExitControl.Kind.EXIT, "exit=" + s.exitRequest); req(f.state == FiberState.BLOCKED && code.calls.get() == 1, "caller woke/calls=" + f.state + "/" + code.calls.get());
    } finally { s.exitRequest = null; freeQuietly(stub); }
  }
  private static void raisedLazyNested() {
    Echo inner = new Echo(); Addr innerStub = adjustor(inner, 1); ThunkBody body = new ThunkBody(); body.inner = innerStub;
    RaiseFail code = new RaiseFail(); code.payload = new Thunk(body.info(0)); Addr stub = adjustor(code, 1);
    try {
      Fiber f = parkable(s);
      req(MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {1L}) == Abi.BLOCK, "not blocked");
      stepCap(s, () -> s.exitRequest != null, "lazy nested raise never published terminal request");
      req(s.exitRequest.value() == 3 && inner.seenMask == Abi.UNMASKED, "exit=" + s.exitRequest.value() + " innerMask=" + inner.seenMask);
    } finally { s.exitRequest = null; freeQuietly(stub); freeQuietly(innerStub); }
  }
  private static void argBoundary() {
    Echo code = new Echo(); Addr stub32 = adjustor(code, 32); int before = live();
    try {
      Fiber f = parkable(s);
      Object[] boxed = new Object[31]; for (int i = 0; i < boxed.length; i++) boxed[i] = new Con.W1(WORD_INFO, i);
      Fiber probe = s.prepareAdjustorChild(f, Pap.ofFunction(code.info(0)), boxed);
      req(probe != null && s.boundTaskForTest(probe) != null && probe.osBound, "31-arg child not bound-registered before enqueue"); s.rollbackAdjustorChild(probe);
      req(s.boundTaskForTest(probe) == null && !probe.osBound && probe.state == FiberState.DONE, "rollback left probe bound/registered");
      StringBuilder sig = new StringBuilder(); Object[] args = new Object[32];
      for (int i = 0; i < 32; i++) { if (i > 0) sig.append(','); sig.append("int"); args[i] = (long) i; }
      sig.append("->int");
      Fiber f2 = parkable(s); int rc = MallocOps.requestAdjustor(f2, stub32, sig.toString(), args);
      req(rc == Abi.FAULT && f2.state != FiberState.BLOCKED, "32 args rc=" + rc + " fault=" + f2.faultMessage());
      req(f2.faultMessage() != null && f2.faultMessage().contains("could not spawn"), "fault=" + f2.faultMessage());
      req(live() == before, "root leaked on prepare refusal " + live() + "/" + before);
    } finally { freeQuietly(stub32); }
  }
  private static void shutdownDetach() {
    Scheduler s2 = new Scheduler(1); Echo code = new Echo(); Addr stub = adjustor(code, 1); int before = live();
    try {
      Fiber f = parkable(s2);
      req(MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {5L}) == Abi.BLOCK, "not blocked");
      Fiber child = null; for (MallocOps.AdjustorSettle pending : MallocOps.ADJUSTOR_LANE.pending) if (pending.caller == f) child = pending.child;
      req(child != null && s2.boundTaskForTest(child) != null && child.osBound, "pending child not bound-registered before shutdown"); s2.shutdown();
      req(live() == before, "settle root leaked at shutdown " + live() + "/" + before);
      req(code.seenMask == -1 && s2.exitRequest == null, "callback ran or exit published at shutdown");
      boolean laneEmpty = true; for (MallocOps.AdjustorSettle pending : MallocOps.ADJUSTOR_LANE.pending) if (pending.caller == f) laneEmpty = false; req(laneEmpty, "settle left in lane after shutdown");
      req(child != null && s2.boundTaskForTest(child) == null && !child.osBound, "shutdown left pending child bound/registered");
      req(f.state == FiberState.DONE, "caller not swept DONE, state=" + f.state);
    } finally { freeQuietly(stub); }
  }
}
