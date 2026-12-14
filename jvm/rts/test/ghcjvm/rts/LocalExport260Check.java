// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.util.concurrent.locks.LockSupport;

/**
 * {@code MallocOps.requestLocalExport} checks (localexport260, ffi016):
 * a checked same-module {@code Ptr a -> Ptr b -> IO ()} foreign export
 * parks the caller while the binder closure runs as a READY child on the
 * caller's own Scheduler, receiving the exact {@code Addr} instances
 * boxed as {@code Ptr} ({@code Con.R1} under the pinned Ptr info), and
 * settles only on the real unit constructor. No native lookup, no FFM
 * upcall, and no safe-io worker participate. The shared park refactor
 * must preserve the pre-existing adjustor void lane byte-for-byte.
 *
 * <p>Negative: null/wrong-launch closures (including StablePtr/Addr
 * handle escalation and the unit constructor itself passed as the
 * binder, which must never false-complete without running), thunk and
 * ApStack carriers, wrong-arity and partially applied Paps, null,
 * pure, inert (a reboxed inert zero keeps its inert sentinel owner at
 * token zero and refuses as inert, never as the pure null), managed,
 * closed, out-of-span static, and scheduler-less calls all fault
 * before any park with no root leak; a non-unit or forged-arity unit
 * result faults at settlement.
 */
public final class LocalExport260Check {
  private LocalExport260Check() {}

  private static int passed, failed;
  private static Scheduler s;
  private static volatile Object seen0, seen1;
  private static volatile String seenInfo0;

  private interface Case {
    void run() throws Throwable;
  }

  private static final Info UNIT_INFO =
      Info.constructor("ghc-internal:GHC.Internal.Tuple.()", 1, new byte[0], new String[0]);
  private static final Info WORD_INFO =
      Info.constructor("localexport260-word", 1, new byte[] {Abi.REP_WORD}, new String[] {"int"});

  /** Synthetic two-arg export: records both boxed payloads, returns a preset result. */
  private static final class PtrCode extends Code {
    private final Info self;
    private final Object result;

    PtrCode(String name, Object result) {
      this(name, result, 2);
    }

    PtrCode(String name, Object result, int formalArity) {
      this.self =
          Info.blockWithFormal(
              this, 0, Abi.FUNCTION, name, 0, formalArity, formalArity, 0, formalArity);
      this.result = result;
    }

    @Override
    public int run(int label, Fiber f) {
      seen0 = f.r[0] instanceof Con.R1 r ? r.r0 : f.r[0];
      seenInfo0 = f.r[0] instanceof Con ? ((Con) f.r[0]).info.name : null;
      seen1 = f.r[1] instanceof Con.R1 r ? r.r0 : f.r[1];
      f.r[0] = result;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Synthetic nullary void callback for the preserved adjustor lane. */
  private static final class VoidCode extends Code {
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "localexport260-void", 0, 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = new Con.C0(UNIT_INFO);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  /** Synthetic thunk carrier: records entry if (wrongly) run as a binder. */
  private static final class ThunkCode extends Code {
    private final Info self;

    ThunkCode(String name) {
      this.self = Info.thunk(this, 0, name);
    }

    @Override
    public int run(int label, Fiber f) {
      seen0 = "thunk-ran";
      f.r[0] = new Con.C0(UNIT_INFO);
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
      run("regression.positive-local-export-unit", LocalExport260Check::localExportUnit);
      run("regression.adjustor-void-preserved", LocalExport260Check::adjustorVoidPreserved);
      run("positive.static-pointers", LocalExport260Check::staticPointers);
      run("negative.malformed-result-refused", LocalExport260Check::malformedResult);
      run("regression.fake-unit-binder-refused", LocalExport260Check::fakeUnitBinder);
      run(
          "negative.nonfunction-and-wrong-arity-refused",
          LocalExport260Check::nonFunctionAndWrongArity);
      run("negative.null-and-wrong-launch-refused", LocalExport260Check::nullAndWrongLaunch);
      run("negative.inert-and-reboxed-zero-refused", LocalExport260Check::inertAndReboxed);
      run("negative.closed-refused", LocalExport260Check::closedRefused);
      run("negative.no-scheduler-fault", LocalExport260Check::noScheduler);
    } finally {
      s.shutdown();
    }
    System.out.println("localexport260 passed=" + passed + " failed=" + failed);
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

  private static Addr cell(long value) {
    Addr a = MallocOps.malloc(8L);
    a.writeInt64Off(0L, value);
    return a;
  }

  private static Addr inertOfBits(long bits) {
    ByteArray carrier = new ByteArray(8);
    carrier.writeInt64(0, bits);
    return ByteArrayPointerOps.readAddrArray(carrier, 0);
  }

  private static void awaitSettled(Fiber f) {
    long deadline = System.nanoTime() + 5_000_000_000L;
    while (f.state == FiberState.BLOCKED) {
      req(System.nanoTime() - deadline < 0L, "scheduler never settled, state=" + f.state);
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
    awaitSettled(f);
    req(f.faultMessage() == null, "fault=" + f.faultMessage());
    req(f.readHandoffWord0() == expect, "w0=" + f.readHandoffWord0());
  }

  private static void settledFault(Fiber f, String needle) {
    awaitSettled(f);
    req(f.faultMessage() != null && f.faultMessage().contains(needle),
        "fault=" + f.faultMessage());
  }

  private static void noLeak(int before) {
    req(StableTable.RUNTIME.livePtrs().size() == before,
        "leaked root: before=" + before + " now=" + StableTable.RUNTIME.livePtrs().size());
  }

  /** Regression/positive: ffi016 shape — unit settles, exact Addr instances boxed as Ptr. */
  private static void localExportUnit() {
    Addr env = cell(66L);
    Addr arg = cell(55L);
    try {
      Pap binder = Pap.ofFunction(new PtrCode("localexport260-fin", new Con.C0(UNIT_INFO)).info(0));
      seen0 = seen1 = null;
      seenInfo0 = null;
      int before = StableTable.RUNTIME.livePtrs().size();
      Fiber f = parkable();
      f.deviceErrno = 777;
      int rc = MallocOps.requestLocalExport(f, binder, env, arg);
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, 0L);
      req(seen0 == env && seen1 == arg, "payloads not the exact Addr instances");
      req(seenInfo0 != null && seenInfo0.contains("GHC.Internal.Ptr.Ptr"),
          "arg not boxed Ptr: " + seenInfo0);
      req(f.deviceErrno == 777, "unit settlement clobbered errno: " + f.deviceErrno);
      noLeak(before);
    } finally {
      MallocOps.free(env);
      MallocOps.free(arg);
    }
  }

  /** Regression: the shared park refactor preserves the adjustor void lane. */
  private static void adjustorVoidPreserved() {
    Pap pap = Pap.ofFunction(new VoidCode().info(0));
    StableTable.StablePtr hptr = StableTable.RUNTIME.mkPtr(pap);
    byte[] desc = "v\0".getBytes(StandardCharsets.UTF_8);
    Addr stub =
        (Addr)
            MallocOps.invokeForeign(
                "createAdjustor", "addr,addr,addr->addr", new Object[] {hptr, 0L,
                    Addr.staticBytes(desc)});
    try {
      Fiber f = parkable();
      int rc = MallocOps.requestAdjustor(f, stub, "->void", new Object[0]);
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      applied(f, 0L);
    } finally {
      try {
        MallocOps.freeHaskellFunPtr(stub);
      } catch (RuntimeException ignored) {
      }
    }
  }

  private static void staticPointers() {
    Addr env = Addr.staticBytes("env\0".getBytes(StandardCharsets.UTF_8));
    Addr arg = Addr.staticBytes("arg\0".getBytes(StandardCharsets.UTF_8));
    Pap binder =
        Pap.ofFunction(new PtrCode("localexport260-static", new Con.C0(UNIT_INFO)).info(0));
    seen0 = seen1 = null;
    Fiber f = parkable();
    int rc = MallocOps.requestLocalExport(f, binder, env, arg);
    req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
    applied(f, 0L);
    req(seen0 == env && seen1 == arg, "static payloads not the exact Addr instances");
  }

  private static void malformedResult() {
    Addr env = cell(1L);
    Addr arg = cell(2L);
    try {
      Pap binder =
          Pap.ofFunction(new PtrCode("localexport260-w1", new Con.W1(WORD_INFO, 7L)).info(0));
      Fiber f = parkable();
      int rc = MallocOps.requestLocalExport(f, binder, env, arg);
      req(rc == Abi.BLOCK, "rc=" + rc + " fault=" + f.faultMessage());
      settledFault(f, "requestLocalExport callback result is not the unit constructor");
      // Forged unit arity: unit-named () descriptor declaring one word
      // field, on the physically able C0 carrier, refuses at settlement.
      Info forgedUnit =
          Info.constructor(
              "ghc-internal:GHC.Internal.Tuple.()", 1, new byte[] {Abi.REP_WORD},
              new String[] {"int"});
      Pap forgedBinder =
          Pap.ofFunction(new PtrCode("localexport260-forgedunit", new Con.C0(forgedUnit)).info(0));
      Fiber f2 = parkable();
      int rc2 = MallocOps.requestLocalExport(f2, forgedBinder, env, arg);
      req(rc2 == Abi.BLOCK, "rc=" + rc2 + " fault=" + f2.faultMessage());
      settledFault(f2, "requestLocalExport callback result is not the unit constructor");
    } finally {
      MallocOps.free(env);
      MallocOps.free(arg);
    }
  }

  /**
   * Regression: the unit constructor itself as the binder must refuse
   * before any park — accepting it false-completes the void settlement
   * without ever running a binder body.
   */
  private static void fakeUnitBinder() {
    Addr env = cell(66L);
    Addr arg = cell(55L);
    try {
      seen0 = seen1 = null;
      int before = StableTable.RUNTIME.livePtrs().size();
      Fiber f = parkable();
      faulted(
          f,
          MallocOps.requestLocalExport(f, new Con.C0(UNIT_INFO), env, arg),
          "not a launchable");
      req(seen0 == null && seen1 == null, "fake unit binder ran");
      noLeak(before);
    } finally {
      MallocOps.free(env);
      MallocOps.free(arg);
    }
  }

  /** Negative: thunk/ApStack carriers, wrong-arity and supplied-arg Paps refuse pre-park. */
  private static void nonFunctionAndWrongArity() {
    Addr env = cell(66L);
    Addr arg = cell(55L);
    try {
      seen0 = seen1 = null;
      int before = StableTable.RUNTIME.livePtrs().size();
      Fiber f1 = parkable();
      faulted(
          f1,
          MallocOps.requestLocalExport(
              f1, new Thunk(new ThunkCode("localexport260-thunk").info(0)), env, arg),
          "not a launchable");
      Fiber f2 = parkable();
      faulted(
          f2,
          MallocOps.requestLocalExport(f2, new ApStack(java.util.List.of()), env, arg),
          "not a launchable");
      Fiber f3 = parkable();
      faulted(
          f3,
          MallocOps.requestLocalExport(
              f3,
              Pap.ofFunction(
                  new PtrCode("localexport260-arity1", new Con.C0(UNIT_INFO), 1).info(0)),
              env,
              arg),
          "not a launchable");
      Fiber f4 = parkable();
      faulted(
          f4,
          MallocOps.requestLocalExport(
              f4,
              Pap.ofFunction(
                  new PtrCode("localexport260-arity3", new Con.C0(UNIT_INFO), 3).info(0)),
              env,
              arg),
          "not a launchable");
      Pap partial =
          (Pap)
              Pap.ofFunction(new PtrCode("localexport260-partial", new Con.C0(UNIT_INFO)).info(0))
                  .applyRef(new Object());
      Fiber f5 = parkable();
      faulted(f5, MallocOps.requestLocalExport(f5, partial, env, arg), "not a launchable");
      req(seen0 == null && seen1 == null, "non-function binder ran");
      noLeak(before);
    } finally {
      MallocOps.free(env);
      MallocOps.free(arg);
    }
  }

  private static void nullAndWrongLaunch() {
    Addr env = cell(66L);
    Addr arg = cell(55L);
    Pap binder =
        Pap.ofFunction(new PtrCode("localexport260-neg", new Con.C0(UNIT_INFO)).info(0));
    Object handle = StablePtrOps.make(binder);
    try {
      int before = StableTable.RUNTIME.livePtrs().size();
      Fiber f1 = parkable();
      faulted(f1, MallocOps.requestLocalExport(f1, null, env, arg), "null closure");
      Fiber f2 = parkable();
      faulted(f2, MallocOps.requestLocalExport(f2, "fin", env, arg), "not a launchable");
      Fiber f3 = parkable();
      faulted(f3, MallocOps.requestLocalExport(f3, handle, env, arg), "not a launchable");
      Fiber f4 = parkable();
      faulted(f4, MallocOps.requestLocalExport(f4, env, env, arg), "not a launchable");
      Fiber f5 = parkable();
      faulted(f5, MallocOps.requestLocalExport(f5, binder, null, arg), "env pointer is null");
      Fiber f6 = parkable();
      faulted(f6, MallocOps.requestLocalExport(f6, binder, env, null), "arg pointer is null");
      Fiber f7 = parkable();
      faulted(f7, MallocOps.requestLocalExport(f7, binder, Addr.nullAddr(), arg), "pure/null");
      Fiber f8 = parkable();
      faulted(
          f8, MallocOps.requestLocalExport(f8, binder, Addr.pure(123L), arg), "pure/null");
      Fiber f9 = parkable();
      faulted(
          f9,
          MallocOps.requestLocalExport(f9, binder, Addr.managedAddr(new Object()), arg),
          "managed identity");
      Addr stat = Addr.staticBytes("hi\0".getBytes(StandardCharsets.UTF_8));
      Fiber f10 = parkable();
      faulted(
          f10,
          MallocOps.requestLocalExport(f10, binder, stat.plus(99L), arg),
          "outside its static payload");
      boolean npe = false;
      try {
        MallocOps.requestLocalExport(null, binder, env, arg);
      } catch (NullPointerException e) {
        npe = true;
      }
      req(npe, "null caller must NPE");
      noLeak(before);
      req(env.readInt64Off(0L) == 66L && arg.readInt64Off(0L) == 55L, "payloads mutated");
    } finally {
      StablePtrOps.free(handle);
      MallocOps.free(env);
      MallocOps.free(arg);
    }
  }

  private static void inertAndReboxed() {
    Addr env = cell(66L);
    Addr arg = cell(55L);
    try {
      Pap binder =
          Pap.ofFunction(new PtrCode("localexport260-inert", new Con.C0(UNIT_INFO)).info(0));
      long bits = MallocOps.toNativeAddress(env).address();
      Addr inert = inertOfBits(bits);
      req(inert.isInertWord() && inert.token == bits, "inert shape");
      Addr reboxed = Addr.box(inert.owner, inert.token);
      // Reboxing an inert lane at token zero keeps the inert sentinel
      // owner (Addr.box never collapses it to the pure null word), so
      // the zero case refuses as inert exactly like the nonzero case.
      Addr reboxedZero = Addr.box(inert.owner, 0L);
      req(reboxedZero.isInertWord() && reboxedZero.token == 0L, "reboxed zero lost inert");
      Addr inertZero = inert.plus(-bits);
      int before = StableTable.RUNTIME.livePtrs().size();
      Fiber f1 = parkable();
      faulted(f1, MallocOps.requestLocalExport(f1, binder, inert, arg), "inert");
      Fiber f2 = parkable();
      faulted(f2, MallocOps.requestLocalExport(f2, binder, env, reboxed), "inert");
      Fiber f3 = parkable();
      faulted(f3, MallocOps.requestLocalExport(f3, binder, reboxedZero, arg), "inert");
      Fiber f4 = parkable();
      faulted(f4, MallocOps.requestLocalExport(f4, binder, env, inertZero), "inert");
      noLeak(before);
      req(env.readInt64Off(0L) == 66L, "live payload touched by inert attempts");
    } finally {
      MallocOps.free(env);
      MallocOps.free(arg);
    }
  }

  private static void closedRefused() {
    Addr arg = cell(55L);
    NativeSegment seg = new NativeSegment(8L);
    Addr closed = Addr.nativeAddr(seg, 0L);
    seg.close();
    try {
      Pap binder =
          Pap.ofFunction(new PtrCode("localexport260-closed", new Con.C0(UNIT_INFO)).info(0));
      int before = StableTable.RUNTIME.livePtrs().size();
      Fiber f = parkable();
      faulted(f, MallocOps.requestLocalExport(f, binder, closed, arg), "owner is closed");
      noLeak(before);
    } finally {
      MallocOps.free(arg);
    }
  }

  private static void noScheduler() {
    Addr env = cell(66L);
    Addr arg = cell(55L);
    try {
      Pap binder =
          Pap.ofFunction(new PtrCode("localexport260-solo", new Con.C0(UNIT_INFO)).info(0));
      int before = StableTable.RUNTIME.livePtrs().size();
      Fiber solo = new Fiber(128L, 128, false);
      faulted(solo, MallocOps.requestLocalExport(solo, binder, env, arg), "scheduler");
      noLeak(before);
    } finally {
      MallocOps.free(env);
      MallocOps.free(arg);
    }
  }
}
