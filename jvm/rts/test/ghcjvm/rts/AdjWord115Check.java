// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.concurrent.locks.LockSupport;

/**
 * {@code MallocOps.requestAdjustor} checks (adjword115), narrowed: only a
 * live registered adjustor whose descriptor is exactly {@code 'L'} per
 * signed 64-bit {@code Int} (result plus arguments), spelled
 * {@code int,int,...->int}, parks the caller while the callback runs as a
 * READY child on the caller's own {@code Scheduler} and settles its normal
 * {@code W1} result; no safe-I/O worker is consumed. The previous
 * safebridge111 shape accepted a
 * {@code "WW"} descriptor for {@code int->int}; that acceptance is the
 * regression case here (now refused), as are pointer, float, unsigned,
 * void, and tag/width-mismatched requests.
 */
public final class AdjWord115Check {
  private AdjWord115Check() {}

  private static int passed, failed;
  private static Scheduler s;
  private static volatile String callThread;

  private interface Case {
    void run() throws Throwable;
  }

  private static final Info WORD_INFO =
      Info.constructor("adjword115-word", 1, new byte[] {Abi.REP_WORD}, new String[] {"int"});

  private static long wordAt(Fiber f, int i) {
    return f.r[i] instanceof Con.W1 w ? w.w0 : 0L;
  }

  /** Synthetic {@code Int -> Int} doubling function. */
  private static final class DoubleCode extends Code {
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "adjword115-double", 0, 1, 1, 0, 1);

    @Override
    public int run(int label, Fiber f) {
      callThread = Thread.currentThread().getName();
      f.r[0] = new Con.W1(WORD_INFO, wordAt(f, 0) * 2L);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Synthetic {@code Int -> Int -> Int} adder. */
  private static final class AdderCode extends Code {
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "adjword115-adder", 0, 2, 2, 0, 2);

    @Override
    public int run(int label, Fiber f) {
      callThread = Thread.currentThread().getName();
      f.r[0] = new Con.W1(WORD_INFO, wordAt(f, 0) + wordAt(f, 1));
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Synthetic {@code IO Int} action with only an erased state argument. */
  private static final class ConstCode extends Code {
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "adjword115-const", 0, 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      callThread = Thread.currentThread().getName();
      f.r[0] = new Con.W1(WORD_INFO, 7L);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  public static void main(String[] args) throws Throwable {
    s = new Scheduler(1);
    try {
      run("regression.positive-ll-scheduler-apply", AdjWord115Check::positiveApply);
      run("positive.negative-result-preserves-errno", AdjWord115Check::negativeResult);
      run("positive.two-arg-wide-int", AdjWord115Check::twoArgWide);
      run("positive.zero-arg", AdjWord115Check::zeroArg);
      run("negative.ww-descriptor-refused", AdjWord115Check::wwRefused);
      run("negative.unsupported-reps-refused", AdjWord115Check::unsupportedRefused);
      run("negative.bad-arguments-refused", AdjWord115Check::badArgsRefused);
      run("negative.freed-and-unknown-refused", AdjWord115Check::freedUnknownRefused);
      run("negative.null-and-malformed-refused", AdjWord115Check::nullsRefused);
      run("negative.no-scheduler-fault", AdjWord115Check::noScheduler);
    } finally {
      s.shutdown();
    }
    System.out.println("adjword115 passed=" + passed + " failed=" + failed);
    if (failed != 0) {
      System.exit(1);
    }
  }

  private static void run(String n, Case b) {
    try {
      b.run();
      passed++;
      System.out.println("ok " + n);
    } catch (Throwable t) {
      failed++;
      System.out.println("FAIL " + n + " :: " + t);
    }
  }

  private static void req(boolean c, String d) {
    if (!c) {
      throw new AssertionError(d);
    }
  }

  private static Fiber parkable() {
    Fiber f = s.newFiber(0);
    f.next = ContinueResume.frame();
    return f;
  }

  private static Addr cString(String text) {
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
    return Addr.nativeAddr(seg, 0);
  }

  /** Register a fresh adjustor through the production createAdjustor leg. */
  private static Addr adjustor(Code code, String desc) {
    Pap pap = Pap.ofFunction(code.info(0));
    StableTable.StablePtr hptr = StableTable.RUNTIME.mkPtr(pap);
    Addr typeAddr = cString(desc);
    Object stub =
        MallocOps.invokeForeign(
            "createAdjustor", "addr,addr,addr->addr", new Object[] {hptr, 0L, typeAddr});
    req(stub instanceof Addr, "createAdjustor answered " + stub);
    return (Addr) stub;
  }

  private static void freeAdjustor(Addr stub) {
    try {
      MallocOps.freeHaskellFunPtr(stub);
    } catch (RuntimeException ignored) {
    }
  }

  private static void awaitApplied(Fiber f) {
    // Drive the caller's real Scheduler: the READY callback child runs on
    // cap 0 when stepped, and its settle wakes the parked caller. No
    // safe-I/O lane is involved; truly native calls keep that lane.
    long deadline = System.nanoTime() + 5_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      req(System.nanoTime() - deadline < 0L, "scheduler never applied, state=" + f.state);
      s.caps.get(0).drainInbox();
      s.stepCapability(0);
      if (f.state == FiberState.BLOCKED) {
        LockSupport.parkNanos(5_000_000L);
      }
    }
  }

  private static void faulted(Fiber f, int rc, String needle) {
    req(rc == Abi.FAULT, "rc=" + rc + " fault=" + f.faultMessage());
    req(f.state != FiberState.BLOCKED, "fiber parked on refusal");
    req(f.faultMessage() != null && f.faultMessage().contains(needle),
        "fault=" + f.faultMessage());
  }

  private static void applied(Fiber f, long expect) {
    awaitApplied(f);
    req(f.faultMessage() == null, "fault=" + f.faultMessage());
    req(f.readHandoffWord0() == expect, "w0=" + f.readHandoffWord0());
    req(callThread != null && !callThread.startsWith("safeio-"),
        "callback ran on native-lane thread " + callThread);
  }

  private static void positiveApply() {
    Addr stub = adjustor(new DoubleCode(), "LL");
    try {
      int before = StableTable.RUNTIME.livePtrs().size();
      Fiber f = parkable();
      f.deviceErrno = 777;
      callThread = null;
      int rc = MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {42L});
      req(rc == Abi.BLOCK && f.state == FiberState.BLOCKED,
          "rc=" + rc + " fault=" + f.faultMessage());
      req(callThread == null, "callback ran inline instead of READY on Scheduler");
      applied(f, 84L);
      req(StableTable.RUNTIME.livePtrs().size() == before, "leaked callback root");
      req(f.deviceErrno == 777, "errno clobbered: " + f.deviceErrno);
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void negativeResult() {
    Addr stub = adjustor(new DoubleCode(), "LL");
    try {
      Fiber f = parkable();
      f.deviceErrno = 777;
      callThread = null;
      int rc = MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {-21L});
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, -42L);
      req(f.deviceErrno == 777, "negative result clobbered errno: " + f.deviceErrno);
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void twoArgWide() {
    Addr stub = adjustor(new AdderCode(), "LLL");
    try {
      Fiber f = parkable();
      callThread = null;
      int rc = MallocOps.requestAdjustor(
          f, stub, "int,int->int", new Object[] {4_000_000_000L, 2_000_000_000L});
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, 6_000_000_000L);
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void zeroArg() {
    Addr stub = adjustor(new ConstCode(), "L");
    try {
      Fiber f = parkable();
      callThread = null;
      int rc = MallocOps.requestAdjustor(f, stub, "->int", new Object[0]);
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, 7L);
    } finally {
      freeAdjustor(stub);
    }
  }

  /** Regression: safebridge111 accepted "WW" for int->int; adjword115 refuses it. */
  private static void wwRefused() {
    Addr stub = adjustor(new DoubleCode(), "WW");
    try {
      Fiber f = parkable();
      faulted(f, MallocOps.requestAdjustor(f, stub, "int->int", new Object[] {42L}),
          "incompatible");
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void unsupportedRefused() {
    Addr stub = adjustor(new DoubleCode(), "LL");
    try {
      String[] sigs = {
        "int->void", "addr->int", "word64->int", "int32->int",
        "double->double", "int->float", "int->addr", "unlifted->int"
      };
      for (String sig : sigs) {
        Fiber f = parkable();
        faulted(f, MallocOps.requestAdjustor(f, stub, sig, new Object[] {42L}), "unsupported");
      }
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void badArgsRefused() {
    Addr stub = adjustor(new DoubleCode(), "LL");
    try {
      Fiber f1 = parkable();
      faulted(f1, MallocOps.requestAdjustor(f1, stub, "int->int",
          new Object[] {Integer.valueOf(42)}), "not a Long");
      Fiber f2 = parkable();
      faulted(f2, MallocOps.requestAdjustor(f2, stub, "int->int",
          new Object[] {Addr.nullAddr()}), "not a Long");
      Fiber f3 = parkable();
      faulted(f3, MallocOps.requestAdjustor(f3, stub, "int->int",
          new Object[] {null}), "not a Long");
      Fiber f4 = parkable();
      faulted(f4, MallocOps.requestAdjustor(f4, stub, "int->int", new Object[0]),
          "were passed");
      Fiber f5 = parkable();
      faulted(f5, MallocOps.requestAdjustor(f5, stub, "int,int->int",
          new Object[] {42L, 1L}), "incompatible");
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void freedUnknownRefused() {
    Addr freed = adjustor(new DoubleCode(), "LL");
    freeAdjustor(freed);
    Fiber f1 = parkable();
    faulted(f1, MallocOps.requestAdjustor(f1, freed, "int->int", new Object[] {42L}),
        "not a live registered adjustor");
    NativeSegment seg = new NativeSegment(16);
    try {
      Fiber f2 = parkable();
      faulted(f2, MallocOps.requestAdjustor(f2, seg.addr(0), "int->int",
          new Object[] {42L}), "not a live registered adjustor");
    } finally {
      seg.close();
    }
  }

  private static void nullsRefused() {
    Addr stub = adjustor(new DoubleCode(), "LL");
    try {
      Fiber f1 = parkable();
      faulted(f1, MallocOps.requestAdjustor(f1, null, "int->int", new Object[] {42L}),
          "null FunPtr");
      Fiber f2 = parkable();
      faulted(f2, MallocOps.requestAdjustor(f2, Addr.nullAddr(), "int->int",
          new Object[] {42L}), "null FunPtr");
      Fiber f3 = parkable();
      faulted(f3, MallocOps.requestAdjustor(f3, stub, null, new Object[] {42L}),
          "null signature");
      Fiber f4 = parkable();
      faulted(f4, MallocOps.requestAdjustor(f4, stub, "int", new Object[] {42L}),
          "malformed signature");
      Fiber f5 = parkable();
      faulted(f5, MallocOps.requestAdjustor(f5, stub, "int->int->int",
          new Object[] {42L}), "malformed signature");
      boolean npe = false;
      try {
        MallocOps.requestAdjustor(null, stub, "int->int", new Object[] {42L});
      } catch (NullPointerException e) {
        npe = true;
      }
      req(npe, "null fiber must NPE");
    } finally {
      freeAdjustor(stub);
    }
  }

  private static void noScheduler() {
    Addr stub = adjustor(new DoubleCode(), "LL");
    try {
      int before = StableTable.RUNTIME.livePtrs().size();
      Fiber solo = new Fiber(128L, 128, false);
      faulted(solo, MallocOps.requestAdjustor(solo, stub, "int->int", new Object[] {42L}),
          "scheduler");
      req(StableTable.RUNTIME.livePtrs().size() == before, "leaked rejected request root");
    } finally {
      freeAdjustor(stub);
    }
  }
}
