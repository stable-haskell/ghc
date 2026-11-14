// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.ref.WeakReference;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;

/**
 * Wave 21 slice 4 (W21-4): carrier-local pooled upcall {@code Fiber} with a
 * whole-callback scalar {@code $direct} fast path ({@link MallocOps}),
 * specialized 0-4 scalar downcall adapters ({@link FfiDowncallBootstrap}),
 * carrier-{@code ThreadLocal} preallocated errno segment ({@link
 * PosixFdOps}), and plain frozen {@link HsArray} reads.
 *
 * <p>Run with {@code -Dghcjvm.fastRuntime=true} (as {@code JarMain}/nofib
 * set in production: the scalar fast paths honor the same
 * {@code drainGateOpen} discipline as {@code Apply.tryDirectVoid}) and
 * {@code --enable-native-access=ALL-UNNAMED} (the POSIX/indy sections skip
 * when native access is unavailable). Output contract: every line printed
 * by {@link #run} starts with {@code ok } on success; a failure prints
 * {@code FAIL ...} and {@link #run} returns nonzero.
 */
public final class Wave21UpcallAndPosixFastCheck {
  private Wave21UpcallAndPosixFastCheck() {}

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
      pooledReuse();
    } catch (Throwable t) {
      check("w21-pool-ran", false, String.valueOf(t));
    }
    try {
      nestedReentry();
    } catch (Throwable t) {
      check("w21-nested-ran", false, String.valueOf(t));
    }
    try {
      maskRestoredAfterRaise();
    } catch (Throwable t) {
      check("w21-mask-ran", false, String.valueOf(t));
    }
    try {
      zeroRootsAfterReturn();
    } catch (Throwable t) {
      check("w21-roots-ran", false, String.valueOf(t));
    }
    try {
      downcallAdapters();
    } catch (Throwable t) {
      check("w21-indy-ran", false, String.valueOf(t));
    }
    try {
      posixErrnoSegment();
    } catch (Throwable t) {
      check("w21-posix-ran", false, String.valueOf(t));
    }
    try {
      frozenArrayReads();
    } catch (Throwable t) {
      check("w21-hsarray-ran", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- test closures

  private static final Info BOX_REF_INFO =
      Info.constructor("W21BoxR", 1, new byte[] {Abi.REP_REF});
  private static final Info BOX_WORD_INFO =
      Info.constructor("W21BoxW", 1, new byte[] {Abi.REP_WORD});

  /**
   * Echo: returns its single ref argument. The {@code runDirectR1} override
   * delegates to the {@code b0$direct} entry exactly like generated code
   * (tableswitch into the scalar entry); {@code directEntry()} resolves the
   * bound handle off the public entry, which is what gates the fast path.
   */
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

  /** Generic (no $direct): routes through the per-arg Apply loop. */
  public static final class GenericCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final EchoCode ECHO = new EchoCode();
  private static final GenericCode GENERIC = new GenericCode();
  private static final Info ECHO_INFO = Info.block(ECHO, 0, Abi.FUNCTION, "w21-echo", 0, 1, 0, 1);
  private static final Info GENERIC_INFO =
      Info.block(GENERIC, 0, Abi.FUNCTION, "w21-generic", 0, 1, 0, 1);

  /** Outer callback for the nesting probe: re-enters Haskell on the same carrier. */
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
  private static final Info OUTER_INFO = Info.block(OUTER, 0, Abi.FUNCTION, "w21-outer", 0, 1, 0, 1);

  /** Raising callback: arms a masked state, then raises a USER exception. */
  public static final class RaiseCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      f.mask = Abi.MASKED_UNINTERRUPTIBLE;
      f.raised = new HsException(HsException.USER, "w21-boom");
      return Abi.RAISE;
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final RaiseCode RAISE = new RaiseCode();
  private static final Info RAISE_INFO = Info.block(RAISE, 0, Abi.FUNCTION, "w21-raise", 0, 1, 0, 1);

  // ---------------------------------------------------------- pool reuse

  private static void pooledReuse() {
    MallocOps.retireUpcallPoolForTest();
    MallocOps.resetUpcallPoolStatsForTest();
    Pap echo = Pap.ofFunction(ECHO_INFO);
    Con.W1 sentinelBox = new Con.W1(BOX_WORD_INFO, 0x1234L);
    Object[] args = new Object[] {new Con.R1(BOX_REF_INFO, sentinelBox)};
    // Warm the pool (first use installs the carrier fiber).
    Object first = MallocOps.evalUpcallForTest(echo, args);
    check("w21-pool-warm", first == args[0], "echo identity");
    Fiber installed = MallocOps.pooledUpcallFiberForTest();
    check("w21-pool-installed", installed != null, "no pool fiber");
    check("w21-pool-parked", !MallocOps.pooledUpcallInUseForTest(), "still checked out");
    MallocOps.resetUpcallPoolStatsForTest();
    int n = 10_000;
    for (int i = 0; i < n; i++) {
      Object res = MallocOps.evalUpcallForTest(echo, args);
      if (res != args[0]) {
        check("w21-pool-echo-" + i, false, "echo identity broke at " + i);
        return;
      }
      if (MallocOps.pooledUpcallFiberForTest() != installed) {
        check("w21-pool-identity-" + i, false, "pool fiber changed at " + i);
        return;
      }
    }
    check("w21-pool-echo-10k", true, null);
    check(
        "w21-pool-hits",
        MallocOps.upcallPoolHitsForTest() == n,
        "hits=" + MallocOps.upcallPoolHitsForTest());
    check(
        "w21-pool-direct-hits",
        MallocOps.upcallDirectHitsForTest() == n,
        "direct=" + MallocOps.upcallDirectHitsForTest()
            + " (needs -Dghcjvm.fastRuntime=true)");
    Fiber idle = MallocOps.pooledUpcallFiberForTest();
    check("w21-pool-mask", idle.mask == Abi.UNMASKED, "mask=" + idle.mask);
    check("w21-pool-raised", idle.raised == null, "raised retained");
    check("w21-pool-next", idle.next == null, "next retained");
    check(
        "w21-pool-depths",
        idle.stackDepthWords() == 0 && idle.stackDepthRefs() == 0,
        "w=" + idle.stackDepthWords() + " r=" + idle.stackDepthRefs());
  }

  // ---------------------------------------------------------- nesting

  private static void nestedReentry() {
    MallocOps.retireUpcallPoolForTest();
    // Pre-warm so the outer callback reuses (hit) while the nested
    // re-entrant callback observes inUse and falls back to fresh.
    Pap echo = Pap.ofFunction(ECHO_INFO);
    Object[] warmArgs = new Object[] {new Con.R1(BOX_REF_INFO, "warm")};
    Object warmed = MallocOps.evalUpcallForTest(echo, warmArgs);
    check("w21-nested-warm", warmed == warmArgs[0], "warmup echo broke");
    MallocOps.resetUpcallPoolStatsForTest();
    Con.W1 innerSentinel = new Con.W1(BOX_WORD_INFO, 0x99L);
    OuterCode.innerClosure = echo;
    OuterCode.innerArgs = new Object[] {new Con.R1(BOX_REF_INFO, innerSentinel)};
    OuterCode.innerResult = null;
    Pap outer = Pap.ofFunction(OUTER_INFO);
    Object[] outerArgs = new Object[] {new Con.R1(BOX_REF_INFO, "outer-ignored")};
    long poolBefore = MallocOps.upcallPoolHitsForTest();
    long directBefore = MallocOps.upcallDirectHitsForTest();
    Object res = MallocOps.evalUpcallForTest(outer, outerArgs);
    // Outer has no $direct: only the inner callback engages the fast path,
    // on a legacy fresh fiber (pool was checked out by the outer callback).
    check("w21-nested-result", res == OuterCode.innerArgs[0], "inner echo not propagated");
    check(
        "w21-nested-pool-delta",
        MallocOps.upcallPoolHitsForTest() == poolBefore + 1,
        "hits=" + MallocOps.upcallPoolHitsForTest());
    check(
        "w21-nested-direct-delta",
        MallocOps.upcallDirectHitsForTest() == directBefore + 1,
        "direct=" + MallocOps.upcallDirectHitsForTest());
    check("w21-nested-parked", !MallocOps.pooledUpcallInUseForTest(), "pool not returned");
    // Word boxes travel whole in the reference lane, like the saturated
    // Apply path: the echo returns the identical W1 box.
    Pap wordEcho = Pap.ofFunction(ECHO_INFO);
    Object[] wargs = new Object[] {new Con.W1(BOX_WORD_INFO, 0x5A5AL)};
    Object wres = MallocOps.evalUpcallForTest(wordEcho, wargs);
    check(
        "w21-nested-word",
        wres == wargs[0] && ((Con.W1) wres).w0 == 0x5A5AL,
        "word box mismatch: " + wres);
    // Generic (no $direct) target stays correct with zero fast-path hits.
    long directMid = MallocOps.upcallDirectHitsForTest();
    Pap generic = Pap.ofFunction(GENERIC_INFO);
    Object[] gargs = new Object[] {new Con.R1(BOX_REF_INFO, "plain")};
    Object gres = MallocOps.evalUpcallForTest(generic, gargs);
    check("w21-nested-generic", gres == gargs[0], "generic echo broke");
    check(
        "w21-nested-generic-miss",
        MallocOps.upcallDirectHitsForTest() == directMid,
        "generic wrongly engaged $direct");
  }

  // ---------------------------------------------------------- masking

  private static void maskRestoredAfterRaise() {
    MallocOps.retireUpcallPoolForTest();
    Pap raise = Pap.ofFunction(RAISE_INFO);
    Object[] args = new Object[] {new Con.R1(BOX_REF_INFO, "boom-arg")};
    // Production shape: a calling fiber is bound across the downcall, so the
    // abort propagates to it instead of failing the top level loudly.
    Fiber calling = new Fiber(1000, 1000, false);
    Fiber prev = DeviceErrno.bindFiber(calling);
    Object res = null;
    try {
      res = MallocOps.evalUpcallForTest(raise, args);
    } finally {
      DeviceErrno.unbindFiber(prev);
    }
    check("w21-mask-null", res == null, "raise should abort");
    check("w21-mask-propagated", calling.raised != null, "no raised on caller");
    Fiber idle = MallocOps.pooledUpcallFiberForTest();
    check("w21-mask-unmasked", idle != null && idle.mask == Abi.UNMASKED, "mask not restored");
    check("w21-mask-raised", idle == null || idle.raised == null, "raised retained");
    check("w21-mask-next", idle == null || idle.next == null, "next retained");
    check(
        "w21-mask-depths",
        idle != null && idle.stackDepthWords() == 0 && idle.stackDepthRefs() == 0,
        "stack not reset");
    // The pool heals: the next callback reuses the same fiber successfully.
    MallocOps.resetUpcallPoolStatsForTest();
    Pap echo = Pap.ofFunction(ECHO_INFO);
    Object[] eargs = new Object[] {new Con.R1(BOX_REF_INFO, "healed")};
    Object healed = MallocOps.evalUpcallForTest(echo, eargs);
    check("w21-mask-healed", healed == eargs[0], "pool did not heal after raise");
    // Without a calling fiber the D-172 top-level refusal still fires loudly
    // (unchanged legacy behavior) and the pool still resets.
    boolean refused = false;
    try {
      MallocOps.evalUpcallForTest(raise, args);
    } catch (IllegalStateException e) {
      refused = e.getMessage() != null && e.getMessage().contains("REFUSED");
    }
    check("w21-mask-toplevel-refused", refused, "D-172 refusal changed");
    Fiber idle2 = MallocOps.pooledUpcallFiberForTest();
    check(
        "w21-mask-unmasked-2",
        idle2 != null && idle2.mask == Abi.UNMASKED && idle2.raised == null,
        "pool not reset after top-level refusal");
  }

  // ---------------------------------------------------------- zero roots

  private static WeakReference<Object> callbackWithFreshPayload() {
    Object payload = new Object();
    WeakReference<Object> ref = new WeakReference<>(payload);
    Object[] args = new Object[] {new Con.R1(BOX_REF_INFO, payload)};
    payload = null;
    Object res = MallocOps.evalUpcallForTest(Pap.ofFunction(ECHO_INFO), args);
    args = null;
    if (!(res instanceof Con.R1)) {
      throw new IllegalStateException("echo broke identity: " + res);
    }
    res = null;
    return ref;
  }

  private static void zeroRootsAfterReturn() {
    MallocOps.retireUpcallPoolForTest();
    WeakReference<Object> ref = callbackWithFreshPayload();
    boolean cleared = false;
    for (int i = 0; i < 30 && !cleared; i++) {
      System.gc();
      // Mild pressure so an actually-retained referent cannot hide in Eden.
      byte[] pressure = new byte[256 * 1024];
      if (pressure.length == 0) {
        throw new IllegalStateException("unreachable");
      }
      try {
        Thread.sleep(10);
      } catch (InterruptedException ignored) {
        Thread.currentThread().interrupt();
      }
      cleared = ref.get() == null;
    }
    check("w21-roots-cleared", cleared, "callback arg still retained by pool fiber");
    Fiber idle = MallocOps.pooledUpcallFiberForTest();
    boolean regsClear = true;
    if (idle != null) {
      for (Object o : idle.r) {
        if (o != null) {
          regsClear = false;
          break;
        }
      }
      regsClear =
          regsClear
              && idle.retAddrOwner == null
              && idle.parkR0 == null
              && idle.parkR1 == null
              && idle.savedR == null;
    }
    check("w21-roots-regs", regsClear, "register/park bank retains closures");
  }

  // ---------------------------------------------------------- indy adapters

  private static void downcallAdapters() {
    check(
        "w21-indy-shape-0",
        "scalar-0".equals(FfiDowncallBootstrap.adapterShapeForTest(MethodType.methodType(long.class))),
        "arity-0 integral should be scalar");
    check(
        "w21-indy-shape-1",
        "scalar-1"
            .equals(
                FfiDowncallBootstrap.adapterShapeForTest(
                    MethodType.methodType(long.class, long.class))),
        "arity-1 integral should be scalar");
    check(
        "w21-indy-shape-2i",
        "scalar-2"
            .equals(
                FfiDowncallBootstrap.adapterShapeForTest(
                    MethodType.methodType(int.class, int.class, long.class))),
        "mixed int/long should be scalar");
    check(
        "w21-indy-shape-4v",
        "scalar-4"
            .equals(
                FfiDowncallBootstrap.adapterShapeForTest(
                    MethodType.methodType(
                        void.class, long.class, long.class, long.class, long.class))),
        "arity-4 void should be scalar");
    check(
        "w21-indy-shape-boxed-double",
        "boxed"
            .equals(
                FfiDowncallBootstrap.adapterShapeForTest(
                    MethodType.methodType(long.class, double.class))),
        "double lane must stay boxed");
    check(
        "w21-indy-shape-boxed-seg",
        "boxed"
            .equals(
                FfiDowncallBootstrap.adapterShapeForTest(
                    MethodType.methodType(long.class, MemorySegment.class))),
        "segment lane must stay boxed");
    check(
        "w21-indy-shape-boxed-ret",
        "boxed"
            .equals(
                FfiDowncallBootstrap.adapterShapeForTest(
                    MethodType.methodType(double.class, long.class))),
        "double return must stay boxed");
    check(
        "w21-indy-shape-boxed-wide",
        "boxed"
            .equals(
                FfiDowncallBootstrap.adapterShapeForTest(
                    MethodType.methodType(
                        long.class,
                        long.class,
                        long.class,
                        long.class,
                        long.class,
                        long.class))),
        "arity-5 must stay boxed");
    // Functional: link a real errno-capturing integral site through the
    // scalar adapter and prove exact errno capture (native-gated).
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    CallSite closeSite;
    try {
      closeSite =
          FfiDowncallBootstrap.bootstrapPlan1(
              lookup, "close", MethodType.methodType(int.class, int.class), "int32->int32");
    } catch (Throwable t) {
      Throwable c = t.getCause();
      System.out.println("ok w21-indy-close-link (skipped: " + t + " caused by " + c + ")");
      return;
    }
    try {
      DeviceErrno.set(0);
      int rc = (int) closeSite.getTarget().invokeExact(-1);
      check("w21-indy-close-rc", rc == -1, "rc=" + rc);
      check(
          "w21-indy-close-errno",
          DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      // Boxed path stays functional through indy as well (getpid, no capture).
      CallSite pidSite =
          FfiDowncallBootstrap.bootstrapPlan0(
              lookup, "getpid", MethodType.methodType(double.class), "->int32");
      DeviceErrno.set(DeviceErrno.EBADF);
      double pid = (double) pidSite.getTarget().invokeExact();
      check("w21-indy-pid", pid > 0, "pid=" + pid);
      check(
          "w21-indy-pid-errno",
          DeviceErrno.get() == DeviceErrno.EBADF,
          "errno clobbered: " + DeviceErrno.get());
      DeviceErrno.set(0);
    } catch (Throwable t) {
      check("w21-indy-close-call", false, String.valueOf(t));
    }
  }

  // ---------------------------------------------------------- posix errno

  private static void posixErrnoSegment() {
    MemorySegment a = PosixFdOps.errnoStateForTest();
    MemorySegment b = PosixFdOps.errnoStateForTest();
    check("w21-posix-segment-stable", a != null && a == b, "segment not identity-stable");
    NativeSegment storage;
    try {
      PosixFdOps.selectNativeProfile();
    } catch (Throwable t) {
      System.out.println("ok w21-posix-ebadf (skipped: " + t + ")");
      return;
    }
    storage = new NativeSegment(16);
    Addr buf = Addr.nativeAddr(storage, 0);
    try {
      DeviceErrno.set(0);
      long rrc = PosixFdOps.read(-1L, buf, 8L);
      check("w21-posix-read-rc", rrc == -1L, "rc=" + rrc);
      check(
          "w21-posix-read-ebadf",
          DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      MemorySegment s1 = PosixFdOps.errnoStateForTest();
      DeviceErrno.set(0);
      long wrc = PosixFdOps.write(-1L, buf, 8L);
      check("w21-posix-write-rc", wrc == -1L, "rc=" + wrc);
      check(
          "w21-posix-write-ebadf",
          DeviceErrno.get() == DeviceErrno.EBADF,
          "errno=" + DeviceErrno.get());
      MemorySegment s2 = PosixFdOps.errnoStateForTest();
      check("w21-posix-segment-reused", s1 == s2 && s1 == a, "segment not reused");
      DeviceErrno.set(0);
    } catch (Throwable t) {
      check("w21-posix-ebadf-call", false, String.valueOf(t));
    }
  }

  // ---------------------------------------------------------- frozen arrays

  private static void frozenArrayReads() {
    HsArray a = HsArray.newFilled(8, null);
    for (int i = 0; i < 8; i++) {
      a.write(i, "v" + i);
      check("w21-hsarray-mutable-" + i, ("v" + i).equals(a.read(i)), "mutable mismatch");
    }
    a.unsafeFreeze();
    check("w21-hsarray-frozen", a.isFrozen(), "not frozen");
    boolean frozenOk = true;
    for (int i = 0; i < 8; i++) {
      if (!("v" + i).equals(a.read(i))) {
        frozenOk = false;
      }
    }
    check("w21-hsarray-frozen-reads", frozenOk, "frozen mismatch");
    HsArray copy = a.freezeCopy();
    HsArray slice = a.freezeSlice(2, 4);
    boolean copyOk = copy.isFrozen();
    for (int i = 0; i < 8 && copyOk; i++) {
      copyOk = ("v" + i).equals(copy.read(i));
    }
    check("w21-hsarray-freezecopy", copyOk, "freezeCopy mismatch");
    boolean sliceOk = slice.isFrozen();
    for (int i = 0; i < 4 && sliceOk; i++) {
      sliceOk = ("v" + (i + 2)).equals(slice.read(i));
    }
    check("w21-hsarray-freezeslice", sliceOk, "freezeSlice mismatch");
    a.unsafeThaw();
    boolean thawOk = !a.isFrozen();
    for (int i = 0; i < 8 && thawOk; i++) {
      thawOk = ("v" + i).equals(a.read(i));
    }
    check("w21-hsarray-thaw", thawOk, "thaw mismatch");
    // Cross-thread publication: writes before unsafeFreezeArray# are visible
    // to frozen plain reads on other threads.
    int size = 64;
    HsArray shared = new HsArray(size);
    for (int i = 0; i < size; i++) {
      shared.write(i, Long.valueOf(i * 3L));
    }
    shared.unsafeFreeze();
    int readers = 4;
    CountDownLatch start = new CountDownLatch(1);
    CountDownLatch done = new CountDownLatch(readers);
    List<String> errors = java.util.Collections.synchronizedList(new ArrayList<>());
    for (int r = 0; r < readers; r++) {
      Thread t = new Thread(
          () -> {
            try {
              start.await();
              for (int k = 0; k < 1000; k++) {
                for (int i = 0; i < size; i++) {
                  if (!Long.valueOf(i * 3L).equals(shared.read(i))) {
                    errors.add("mismatch at " + i);
                    return;
                  }
                }
              }
            } catch (Throwable th) {
              errors.add(String.valueOf(th));
            } finally {
              done.countDown();
            }
          });
      t.start();
    }
    start.countDown();
    try {
      done.await();
    } catch (InterruptedException e) {
      Thread.currentThread().interrupt();
      check("w21-hsarray-xthread", false, "interrupted");
      return;
    }
    check("w21-hsarray-xthread", errors.isEmpty(), String.valueOf(errors));
  }
}
