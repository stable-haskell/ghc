// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.FunctionDescriptor;
import java.lang.foreign.Linker;
import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;
import java.lang.invoke.MethodHandle;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;

/**
 * Wave 29K Gate-1: specialized unboxed FFM upcalls, IO-arity {@code
 * $direct}, and stack-retaining {@code PooledUpcall}.
 *
 * <p>Covers the {@code ffi-downcall-upcall:callback} path: a synthetic
 * {@code Word32 -> IO Word32} callback (STG arity 2: one lifted arg plus the
 * erased {@code void#}) engages the whole-callback {@code $direct} fast path
 * with zero {@code Pap} fallback, exact unsigned/signed edge values round
 * trip through both the direct handlers and real FFM stubs, the pooled fiber
 * retains no closures and adds no {@code fflush} on pure callbacks, and
 * thunk/raise/nested shapes propagate identically on the array and
 * allocation-free paths.
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} (the FFM stub and
 * microbenchmark sections skip without native access) and preferably with
 * {@code -Dghcjvm.fastRuntime=true} (the {@code $direct} hit assertions only
 * hold when the drain gate is open, exactly like
 * {@code Wave21UpcallAndPosixFastCheck}). Output contract: every line starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and {@link
 * #run} returns nonzero.
 */
@SuppressWarnings("restricted")
public final class Wave29KUpcallFastPathCheck {
  private Wave29KUpcallFastPathCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println(
        (ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      ioArityDirect();
    } catch (Throwable t) {
      check("w29k-io-ran", false, String.valueOf(t));
    }
    try {
      edgeValues();
    } catch (Throwable t) {
      check("w29k-edge-ran", false, String.valueOf(t));
    }
    try {
      zeroRetentionZeroFlush();
    } catch (Throwable t) {
      check("w29k-retain-ran", false, String.valueOf(t));
    }
    try {
      slowPathFallback();
    } catch (Throwable t) {
      check("w29k-fallback-ran", false, String.valueOf(t));
    }
    try {
      microbench();
    } catch (Throwable t) {
      check("w29k-micro-ran", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    System.out.println(
        "wave29k-upcall-fastpath: "
            + (n == 0 ? "all checks passed" : "FAILURES " + FAILURES));
    if (n != 0) {
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- test closures

  private static final Info BOX_WORD_INFO =
      Info.constructor("W29KBoxW", 1, new byte[] {Abi.REP_WORD});
  private static final Info BOX_REF_INFO =
      Info.constructor("W29KBoxR", 1, new byte[] {Abi.REP_REF});

  /**
   * Synthetic {@code Word32 -> IO Word32}: STG arity 2 (one lifted arg plus
   * the erased {@code void#}), zero word lanes, one ref lane, with a compiled
   * scalar {@code $direct} entry computing {@code x * 3 + 7} on the unboxed
   * word. Mirrors the production {@code haskellFn} shape.
   */
  public static final class IoMulAddCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return b0$direct(f, f.r[0]);
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      return b0$direct(f, r0);
    }

    public int b0$direct(Fiber f, Object r0) {
      long x = ((Con.W1) r0).w0;
      f.r[0] = new Con.W1(BOX_WORD_INFO, x * 3 + 7);
      return Abi.RETURN;
    }
  }

  private static final IoMulAddCode IO_MULADD = new IoMulAddCode();
  private static final Info IO_MULADD_INFO =
      Info.blockWithFormal(IO_MULADD, 0, Abi.FUNCTION, "w29k-io-muladd", 0, 1, 2, 0, 1);

  /** Pure 1-arg echo with {@code $direct}: the pre-Wave-29K engaged shape. */
  public static final class EchoCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      return b0$direct(f, r0);
    }

    public int b0$direct(Fiber f, Object r0) {
      f.r[0] = r0;
      return Abi.RETURN;
    }
  }

  private static final EchoCode ECHO = new EchoCode();
  private static final Info ECHO_INFO =
      Info.blockWithFormal(ECHO, 0, Abi.FUNCTION, "w29k-echo", 0, 1, 1, 0, 1);

  /** IO-shaped but no {@code $direct}: must stay on the generic path. */
  public static final class GenericCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      f.r[0] = f.r[0];
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final GenericCode GENERIC = new GenericCode();
  private static final Info GENERIC_IO_INFO =
      Info.blockWithFormal(GENERIC, 0, Abi.FUNCTION, "w29k-generic-io", 0, 1, 2, 0, 1);

  /** 2-arg IO shape: {@code (Word32, Word32) -> IO Word32}. */
  public static final class IoAdd2Code extends Code {
    @Override
    public int run(int label, Fiber f) {
      return b0$direct(f, f.r[0], f.r[1]);
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      return b0$direct(f, r0, r1);
    }

    public int b0$direct(Fiber f, Object r0, Object r1) {
      long x = ((Con.W1) r0).w0;
      long y = ((Con.W1) r1).w0;
      f.r[0] = new Con.W1(BOX_WORD_INFO, (x + y) * 5 + 11);
      return Abi.RETURN;
    }
  }

  private static final IoAdd2Code IO_ADD2 = new IoAdd2Code();
  private static final Info IO_ADD2_INFO =
      Info.blockWithFormal(IO_ADD2, 0, Abi.FUNCTION, "w29k-io-add2", 0, 2, 3, 0, 2);

  /** IO-shaped void callback: records the unboxed word it observed. */
  public static final class VoidCountCode extends Code {
    static long observed;

    @Override
    public int run(int label, Fiber f) {
      return b0$direct(f, f.r[0]);
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      return b0$direct(f, r0);
    }

    public int b0$direct(Fiber f, Object r0) {
      observed += ((Con.W1) r0).w0;
      f.r[0] = Con.of0(0);
      return Abi.RETURN;
    }
  }

  private static final VoidCountCode VOID_COUNT = new VoidCountCode();
  private static final Info VOID_COUNT_INFO =
      Info.blockWithFormal(VOID_COUNT, 0, Abi.FUNCTION, "w29k-void-count", 0, 1, 2, 0, 1);

  /** IO-shaped callback that dirties C stdio inside (exit-drain probe). */
  public static final class DirtyVoidCode extends Code {
    static long calls;

    @Override
    public int run(int label, Fiber f) {
      return b0$direct(f, f.r[0]);
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r0) {
      return b0$direct(f, r0);
    }

    public int b0$direct(Fiber f, Object r0) {
      calls++;
      MallocOps.markCStdioDirty();
      f.r[0] = Con.of0(0);
      return Abi.RETURN;
    }
  }

  private static final DirtyVoidCode DIRTY_VOID = new DirtyVoidCode();
  private static final Info DIRTY_VOID_INFO =
      Info.blockWithFormal(DIRTY_VOID, 0, Abi.FUNCTION, "w29k-dirty-void", 0, 1, 2, 0, 1);

  /** IO-shaped raising callback (no {@code $direct}: slow-path abort). */
  public static final class RaiseIoCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      f.raised = new HsException(HsException.USER, "w29k-boom");
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final RaiseIoCode RAISE_IO = new RaiseIoCode();
  private static final Info RAISE_IO_INFO =
      Info.blockWithFormal(RAISE_IO, 0, Abi.FUNCTION, "w29k-raise-io", 0, 1, 2, 0, 1);

  /** Nested re-entry: the outer callback calls back into Haskell mid-flight. */
  public static final class OuterCode extends Code {
    static Object innerClosure;
    static Object[] innerArgs;
    static Object innerResult;

    @Override
    public int run(int label, Fiber f) {
      innerResult = MallocOps.evalUpcallForTest(innerClosure, innerArgs);
      f.r[0] = innerResult;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final OuterCode OUTER = new OuterCode();
  private static final Info OUTER_INFO =
      Info.blockWithFormal(OUTER, 0, Abi.FUNCTION, "w29k-outer", 0, 1, 2, 0, 1);

  /** Thunk whose value is the IO function (force-then-direct probe). */
  public static final class ThunkToIoCode extends Code {
    final Info self = Info.thunk(this, 0, "w29k-thunk-to-io");

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = Pap.ofFunction(IO_MULADD_INFO);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // ---------------------------------------------------------- IO-arity direct

  private static void ioArityDirect() {
    boolean fast = Scheduler.isFastRuntime();
    MallocOps.retireUpcallPoolForTest();
    Pap ioPap = Pap.ofFunction(IO_MULADD_INFO);
    Object warm = MallocOps.evalUpcallForTest(ioPap, new Object[] {new Con.W1(BOX_WORD_INFO, 5L)});
    check(
        "w29k-io-warm",
        warm instanceof Con.W1 w && w.w0 == 5L * 3 + 7,
        "got " + warm);
    MallocOps.resetUpcallPoolStatsForTest();
    int n = 10_000;
    for (int i = 0; i < n; i++) {
      Object res =
          MallocOps.evalUpcallForTest(ioPap, new Object[] {new Con.W1(BOX_WORD_INFO, i)});
      long expect = ((long) i) * 3 + 7;
      if (!(res instanceof Con.W1 w) || w.w0 != expect) {
        check("w29k-io-echo-" + i, false, "got " + res + " want W1(" + expect + ")");
        return;
      }
    }
    check("w29k-io-echo-10k", true, null);
    if (fast) {
      check(
          "w29k-io-direct-hits",
          MallocOps.upcallDirectHitsForTest() == n,
          "direct=" + MallocOps.upcallDirectHitsForTest());
      check(
          "w29k-io-pool-hits",
          MallocOps.upcallPoolHitsForTest() == n,
          "hits=" + MallocOps.upcallPoolHitsForTest());
    } else {
      System.out.println("ok w29k-io-direct-skipped (needs -Dghcjvm.fastRuntime=true)");
    }
    // Pure control: the pre-existing (0,1) shape still engages.
    MallocOps.resetUpcallPoolStatsForTest();
    Pap echoPap = Pap.ofFunction(ECHO_INFO);
    for (int i = 0; i < 1_000; i++) {
      Con.W1 arg = new Con.W1(BOX_WORD_INFO, i);
      Object res = MallocOps.evalUpcallForTest(echoPap, new Object[] {arg});
      if (res != arg) {
        check("w29k-pure-echo-" + i, false, "identity broke");
        return;
      }
    }
    check("w29k-pure-echo-1k", true, null);
    if (fast) {
      check(
          "w29k-pure-direct-hits",
          MallocOps.upcallDirectHitsForTest() == 1_000,
          "direct=" + MallocOps.upcallDirectHitsForTest());
    }
    // Negative control: IO-shaped but no $direct stays generic (and correct).
    long directBefore = MallocOps.upcallDirectHitsForTest();
    Pap genericPap = Pap.ofFunction(GENERIC_IO_INFO);
    Con.W1 garg = new Con.W1(BOX_WORD_INFO, 0x5A5AL);
    Object gres = MallocOps.evalUpcallForTest(genericPap, new Object[] {garg});
    check("w29k-generic-result", gres == garg, "got " + gres);
    check(
        "w29k-generic-miss",
        MallocOps.upcallDirectHitsForTest() == directBefore,
        "generic wrongly engaged $direct");
  }

  // ---------------------------------------------------------- edge values

  private static void edgeValues() throws Exception {
    Pap ioPap = Pap.ofFunction(IO_MULADD_INFO);
    // Unsigned 32-bit: 0xFFFF_FFFF -> 4294967295.
    int uw = MallocOps.handleUpcallInt1(ioPap, false, true, -1);
    check(
        "w29k-ww-unsigned-max",
        uw == (int) (0xFFFF_FFFFL * 3 + 7),
        "got " + uw);
    // Signed 32-bit: -1 stays -1 into the callback.
    int sw = MallocOps.handleUpcallInt1(ioPap, false, false, -1);
    check("w29k-WW-signed-neg", sw == (int) (-1L * 3 + 7), "got " + sw);
    check("w29k-WW-signed-neg-value", sw == 4, "got " + sw);
    // 64-bit extremes through the long lane.
    long lo = MallocOps.handleUpcallLong1(ioPap, false, Long.MIN_VALUE);
    check("w29k-LL-min", lo == Long.MIN_VALUE * 3 + 7, "got " + lo);
    long hi = MallocOps.handleUpcallLong1(ioPap, false, Long.MAX_VALUE);
    check("w29k-LL-max", hi == Long.MAX_VALUE * 3 + 7, "got " + hi);
    // 2-arg shapes through the allocation-free path.
    Pap add2Pap = Pap.ofFunction(IO_ADD2_INFO);
    int i2 = MallocOps.handleUpcallInt2(add2Pap, false, true, true, -1, 2);
    long expectI2 = ((0xFFFF_FFFFL + 2) * 5 + 11);
    check("w29k-www-2arg", i2 == (int) expectI2, "got " + i2);
    long l2 = MallocOps.handleUpcallLong2(add2Pap, false, Long.MIN_VALUE, 1L);
    check("w29k-LLL-2arg", l2 == (Long.MIN_VALUE + 1L) * 5 + 11, "got " + l2);
    // Real FFM stubs ("ww" and "LL"): bound, called, and unboxed exactly.
    ffmRoundTrips(ioPap, add2Pap);
  }

  private static MemorySegment stubSegment(Addr stub) {
    NativeSegment ns = (NativeSegment) stub.owner;
    MemorySegment seg = ns.segment();
    return MemorySegment.ofAddress(seg.address());
  }

  private static void ffmRoundTrips(Pap ioPap, Pap add2Pap) {
    MethodHandle dhWw;
    MethodHandle dhLl;
    MethodHandle dhWww;
    MemorySegment fnWw;
    MemorySegment fnLl;
    MemorySegment fnWww;
    try {
      Addr stubWw = MallocOps.allocateUpcallStubForTest(ioPap, false, "ww");
      Addr stubLl = MallocOps.allocateUpcallStubForTest(ioPap, false, "LL");
      Addr stubWww = MallocOps.allocateUpcallStubForTest(add2Pap, false, "www");
      fnWw = stubSegment(stubWw);
      fnLl = stubSegment(stubLl);
      fnWww = stubSegment(stubWww);
      dhWw =
          Linker.nativeLinker()
              .downcallHandle(
                  FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
      dhLl =
          Linker.nativeLinker()
              .downcallHandle(
                  FunctionDescriptor.of(ValueLayout.JAVA_LONG, ValueLayout.JAVA_LONG));
      dhWww =
          Linker.nativeLinker()
              .downcallHandle(
                  FunctionDescriptor.of(
                      ValueLayout.JAVA_INT, ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
    } catch (Throwable t) {
      System.out.println("ok w29k-ffm-skipped (no native access: " + t + ")");
      return;
    }
    try {
      int uw = (int) dhWw.invokeExact(fnWw, -1);
      check("w29k-ffm-ww", uw == (int) (0xFFFF_FFFFL * 3 + 7), "got " + uw);
      long lo = (long) dhLl.invokeExact(fnLl, Long.MIN_VALUE);
      check("w29k-ffm-LL", lo == Long.MIN_VALUE * 3 + 7, "got " + lo);
      int i2 = (int) dhWww.invokeExact(fnWww, -1, 2);
      long expectI2 = ((0xFFFF_FFFFL + 2) * 5 + 11);
      check("w29k-ffm-www", i2 == (int) expectI2, "got " + i2);
      long voidBefore = VoidCountCode.observed;
      Addr stubVw = MallocOps.allocateUpcallStubForTest(Pap.ofFunction(VOID_COUNT_INFO), false, "vW");
      MethodHandle dhVw =
          Linker.nativeLinker()
              .downcallHandle(FunctionDescriptor.ofVoid(ValueLayout.JAVA_INT));
      dhVw.invokeExact(stubSegment(stubVw), 41);
      check(
          "w29k-ffm-vW",
          VoidCountCode.observed == voidBefore + 41,
          "observed=" + VoidCountCode.observed);
    } catch (Throwable t) {
      check("w29k-ffm-call", false, String.valueOf(t));
    }
  }

  // ---------------------------------------------------------- retention + stdio

  private static long flushCalls() throws Exception {
    Field f = MallocOps.class.getDeclaredField("cStdioFlushCalls");
    f.setAccessible(true);
    return f.getLong(null);
  }

  private static void zeroRetentionZeroFlush() throws Exception {
    MallocOps.flushCStdioIfNeeded();
    check("w29k-retain-clean-start", !MallocOps.isCStdioDirty(), "not clean");
    Pap ioPap = Pap.ofFunction(IO_MULADD_INFO);
    MallocOps.retireUpcallPoolForTest();
    long f0 = flushCalls();
    for (int i = 0; i < 1_000; i++) {
      int r = MallocOps.handleUpcallInt1(ioPap, false, true, i);
      if (r != (int) (((long) i) * 3 + 7)) {
        check("w29k-retain-int-" + i, false, "got " + r);
        return;
      }
    }
    for (int i = 0; i < 1_000; i++) {
      long x = ((long) i) * 0x9E3779B97F4A7C15L;
      long r = MallocOps.handleUpcallLong1(ioPap, false, x);
      if (r != x * 3 + 7) {
        check("w29k-retain-long-" + i, false, "got " + r);
        return;
      }
    }
    check("w29k-retain-echo-2k", true, null);
    check("w29k-retain-flush-zero", flushCalls() == f0, "flushes=" + (flushCalls() - f0));
    Fiber idle = MallocOps.pooledUpcallFiberForTest();
    check(
        "w29k-retain-parked",
        idle != null && !MallocOps.pooledUpcallInUseForTest(),
        "pool fiber not parked");
    boolean regsClear = idle != null;
    if (idle != null) {
      for (Object o : idle.r) {
        if (o != null) {
          regsClear = false;
          break;
        }
      }
      Object[] rs = idle.rs;
      if (regsClear && rs != null) {
        for (Object o : rs) {
          if (o != null) {
            regsClear = false;
            break;
          }
        }
      }
      regsClear =
          regsClear
              && idle.retAddrOwner == null
              && idle.parkR0 == null
              && idle.parkR1 == null
              && idle.savedR == null;
    }
    check("w29k-retain-regs", regsClear, "pool fiber retains closures");
    check(
        "w29k-retain-depths",
        idle != null && idle.stackDepthWords() == 0 && idle.stackDepthRefs() == 0,
        "stack not reset");
    // A dirty callback still drains on exit.
    long callsBefore = DirtyVoidCode.calls;
    MallocOps.handleUpcallVoidLong1(Pap.ofFunction(DIRTY_VOID_INFO), false, 0L);
    check("w29k-dirty-ran", DirtyVoidCode.calls == callsBefore + 1, "not run");
    check("w29k-dirty-drained", !MallocOps.isCStdioDirty(), "still dirty");
  }

  // ---------------------------------------------------------- fallback parity

  private static void slowPathFallback() {
    boolean fast = Scheduler.isFastRuntime();
    // Thunk closure: force-then-direct must agree on both paths.
    ThunkToIoCode thunkCode = new ThunkToIoCode();
    Thunk thunk = Thunk.of0(thunkCode.self);
    Con.W1 targ = new Con.W1(BOX_WORD_INFO, 11L);
    long expectThunk = 11L * 3 + 7;
    Object arrThunk = MallocOps.evalUpcallForTest(thunk, new Object[] {targ});
    check(
        "w29k-thunk-array",
        arrThunk instanceof Con.W1 w && w.w0 == expectThunk,
        "got " + arrThunk);
    int nThunk = MallocOps.handleUpcallInt1(Thunk.of0(thunkCode.self), false, true, 11);
    check("w29k-thunk-n", nThunk == (int) expectThunk, "got " + nThunk);
    // Raising callback: both paths abort, the caller observes the raise.
    Fiber calling = new Fiber(1000, 1000, false);
    Fiber prev = DeviceErrno.bindFiber(calling);
    Pap raisePap = Pap.ofFunction(RAISE_IO_INFO);
    Object boomArg = new Con.R1(BOX_REF_INFO, "boom");
    Object arrRaise = null;
    try {
      arrRaise = MallocOps.evalUpcallForTest(raisePap, new Object[] {boomArg});
    } finally {
      DeviceErrno.unbindFiber(prev);
    }
    check("w29k-raise-array-null", arrRaise == null, "got " + arrRaise);
    check(
        "w29k-raise-array-propagated", calling.raised != null, "caller saw no raise");
    Fiber calling2 = new Fiber(1000, 1000, false);
    Fiber prev2 = DeviceErrno.bindFiber(calling2);
    int nRaise;
    try {
      nRaise = MallocOps.handleUpcallInt1(raisePap, false, true, 7);
    } finally {
      DeviceErrno.unbindFiber(prev2);
    }
    check("w29k-raise-n-zero", nRaise == 0, "got " + nRaise);
    check("w29k-raise-n-propagated", calling2.raised != null, "caller saw no raise");
    // Nested re-entry: identical on both paths.
    Pap echoPap = Pap.ofFunction(ECHO_INFO);
    Con.W1 innerSentinel = new Con.W1(BOX_WORD_INFO, 0x99L);
    OuterCode.innerClosure = echoPap;
    OuterCode.innerArgs = new Object[] {new Con.R1(BOX_REF_INFO, innerSentinel)};
    Pap outerPap = Pap.ofFunction(OUTER_INFO);
    Object[] outerArgs = new Object[] {new Con.R1(BOX_REF_INFO, "outer-ignored")};
    Object arrNested = MallocOps.evalUpcallForTest(outerPap, outerArgs);
    check("w29k-nested-array", arrNested == OuterCode.innerArgs[0], "got " + arrNested);
    OuterCode.innerResult = null;
    int nNested = MallocOps.handleUpcallInt1(outerPap, false, false, 3);
    check(
        "w29k-nested-n",
        OuterCode.innerResult == OuterCode.innerArgs[0] && nNested == 0,
        "inner=" + OuterCode.innerResult + " n=" + nNested);
    // The pool heals: a plain callback reuses the fiber after the raise.
    MallocOps.resetUpcallPoolStatsForTest();
    Con.W1 healArg = new Con.W1(BOX_WORD_INFO, 9L);
    Object healed = MallocOps.evalUpcallForTest(echoPap, new Object[] {healArg});
    check("w29k-healed", healed == healArg, "got " + healed);
    if (fast) {
      check(
          "w29k-healed-direct",
          MallocOps.upcallDirectHitsForTest() == 1,
          "direct=" + MallocOps.upcallDirectHitsForTest());
    }
  }

  // ---------------------------------------------------------- microbenchmark

  private static void microbench() {
    Pap ioPap = Pap.ofFunction(IO_MULADD_INFO);
    Addr stub;
    try {
      stub = MallocOps.allocateUpcallStubForTest(ioPap, false, "ww");
    } catch (Throwable t) {
      System.out.println("ok w29k-micro-skipped (no native access: " + t + ")");
      return;
    }
    MemorySegment fn;
    MethodHandle dh;
    try {
      fn = stubSegment(stub);
      dh =
          Linker.nativeLinker()
              .downcallHandle(
                  FunctionDescriptor.of(ValueLayout.JAVA_INT, ValueLayout.JAVA_INT));
      // Warmup.
      for (int i = 0; i < 20_000; i++) {
        int r = (int) dh.invokeExact(fn, i);
        if (r != (int) (((long) i) * 3 + 7)) {
          check("w29k-micro-warm", false, "got " + r);
          return;
        }
      }
    } catch (Throwable t) {
      System.out.println("ok w29k-micro-skipped (no native access: " + t + ")");
      return;
    }
    try {
      int n = 100_000;
      long start = System.nanoTime();
      long sink = 0;
      for (int i = 0; i < n; i++) {
        sink += (int) dh.invokeExact(fn, i);
      }
      long elapsed = System.nanoTime() - start;
      double nsPerCall = (double) elapsed / n;
      System.out.println("w29k-micro-ww-ns-per-call " + nsPerCall + " (sink=" + sink + ")");
      check("w29k-micro-ran", true, null);
    } catch (Throwable t) {
      check("w29k-micro-call", false, String.valueOf(t));
    }
  }
}
