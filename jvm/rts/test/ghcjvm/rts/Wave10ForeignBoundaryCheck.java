// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Wave 10-5: foreign-boundary fast context and zero-downcall {@code errno}
 * sync.
 *
 * <p>Covers the single per-carrier FFI context ({@code CarrierFfiState} in
 * {@link MallocOps}): {@link MallocOps#invokeForeignPlan1L}, {@link
 * MallocOps#invokeForeignPlan2L}, and {@link MallocOps#invokeForeignPlan}
 * (the {@code executePlan} boxed path for 0, 1, 2, 3, and 4 arguments;
 * {@code openat} instead exercises its deliberate pre-plan intercept
 * through the null-plan fallback, beside the planned arity-4
 * {@code utimensat})
 * across the signed/unsigned narrow rep matrix, with exact {@code errno}
 * propagation (Haskell pre visible to C, C post captured into {@link
 * DeviceErrno} and preserved in the native OS {@code errno} cell), genuine
 * C -&gt; Haskell upcall -&gt; C re-entrancy with distinct errnos,
 * platform-thread versus virtual-thread isolation under concurrency, and
 * fd-ordering stdio tracking with the bound-symbol fallback.
 *
 * <p>The native {@code errno} oracle below ({@link #nativeErrnoDirect})
 * resolves {@code __error()}/{@code __errno_location()} independently of
 * {@code MallocOps}, so every consistency check compares two independent
 * cells rather than one cell against itself.
 *
 * <p>Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link
 * #run} returns nonzero, so a standalone {@code java ...} run exits 1.
 */
@SuppressWarnings("restricted")
public final class Wave10ForeignBoundaryCheck {
  private Wave10ForeignBoundaryCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + (detail == null ? "" : ": " + detail)));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      planArityAndWidths();
    } catch (Throwable t) {
      check("w10fb-arity-ran", false, t.toString());
    }
    try {
      unboxedPaths();
    } catch (Throwable t) {
      check("w10fb-unboxed-ran", false, t.toString());
    }
    try {
      errnoPropagation();
    } catch (Throwable t) {
      check("w10fb-errno-ran", false, t.toString());
    }
    try {
      nestedReentrancy();
    } catch (Throwable t) {
      check("w10fb-nested-ran", false, t.toString());
    }
    try {
      threadIsolation();
    } catch (Throwable t) {
      check("w10fb-threads-ran", false, t.toString());
    }
    try {
      stdioAndFallback();
    } catch (Throwable t) {
      check("w10fb-stdio-ran", false, t.toString());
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

  // ---------------------------------------------------------- helpers

  private static final int EBADF = DeviceErrno.EBADF;
  private static final int ENOENT = 2;
  private static final String MISSING = "/ghcjvm-ffi-missing/x";

  private static Addr cString(String text) {
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
    return Addr.nativeAddr(seg, 0);
  }

  private static void closeOwner(Addr a) {
    if (a != null && a.owner instanceof NativeSegment seg) {
      try {
        seg.close();
      } catch (RuntimeException ignored) {
      }
    }
  }

  /** Independent native errno oracle: resolves the cell fresh every call. */
  private static final java.lang.invoke.MethodHandle TEST_ERRNO_LOC = initTestErrnoLoc();

  private static java.lang.invoke.MethodHandle initTestErrnoLoc() {
    for (String sym : new String[] {"__error", "__errno_location"}) {
      try {
        java.util.Optional<java.lang.foreign.MemorySegment> fn =
            java.lang.foreign.Linker.nativeLinker().defaultLookup().find(sym);
        if (fn.isEmpty()) {
          continue;
        }
        return java.lang.foreign.Linker.nativeLinker()
            .downcallHandle(
                fn.get(),
                java.lang.foreign.FunctionDescriptor.of(
                    java.lang.foreign.ValueLayout.ADDRESS));
      } catch (Throwable ignored) {
      }
    }
    return null;
  }

  private static int nativeErrnoDirect() {
    try {
      java.lang.foreign.MemorySegment raw =
          (java.lang.foreign.MemorySegment) TEST_ERRNO_LOC.invokeExact();
      return raw
          .reinterpret(java.lang.foreign.ValueLayout.JAVA_INT.byteSize())
          .get(java.lang.foreign.ValueLayout.JAVA_INT_UNALIGNED, 0L);
    } catch (Throwable t) {
      return Integer.MIN_VALUE;
    }
  }

  private static void drainStdio() {
    for (int i = 0; i < 10 && MallocOps.isCStdioDirty(); i++) {
      MallocOps.flushCStdioIfNeeded();
    }
  }

  private static long flushCalls() {
    try {
      Field f = MallocOps.class.getDeclaredField("cStdioFlushCalls");
      f.setAccessible(true);
      return f.getLong(null);
    } catch (Throwable t) {
      return -1L;
    }
  }

  private static long dirtySeq() {
    try {
      Field f = MallocOps.class.getDeclaredField("CSTDIO_DIRTY_SEQ");
      f.setAccessible(true);
      return ((java.util.concurrent.atomic.AtomicLong) f.get(null)).get();
    } catch (Throwable t) {
      return -1L;
    }
  }

  private static boolean bothErrno(int expected) {
    int dev = DeviceErrno.get();
    int nat = nativeErrnoDirect();
    return dev == expected && nat == expected;
  }

  /** Counts a thread-isolation failure and retains only the first detail. */
  private static void recordThreadFailure(
      AtomicInteger failures,
      java.util.concurrent.atomic.AtomicReference<String> firstFailure,
      String detail) {
    failures.incrementAndGet();
    firstFailure.compareAndSet(null, detail);
  }

  // ---------------------------------------------------------- executePlan arity + width matrix

  private static Object boxed(String symbol, String sig, Object[] args) {
    return MallocOps.invokeForeign(symbol, sig, args.clone());
  }

  private static void planArityAndWidths() {
    Addr hello = cString("hello");
    Addr missing = cString(MISSING);
    try {
      // int64/word64 results through a 1-pointer-arg call.
      checkBoxed("w10fb-strlen-i64", "strlen", "addr->int64", new Object[] {hello}, 5L);
      checkBoxed("w10fb-strlen-w64", "strlen", "addr->word64", new Object[] {hello}, 5L);
      // Signed narrow results: close(-1) is -1 (EBADF), sign-extended.
      DeviceErrno.set(0);
      checkBoxed("w10fb-close-i8", "close", "int32->int8", new Object[] {-1L}, -1L);
      check("w10fb-close-i8-errno", bothErrno(EBADF), "dev=" + DeviceErrno.get());
      DeviceErrno.set(0);
      checkBoxed("w10fb-close-i16", "close", "int32->int16", new Object[] {-1L}, -1L);
      check(
          "w10fb-close-i16-errno", bothErrno(EBADF), "dev=" + DeviceErrno.get());
      DeviceErrno.set(0);
      checkBoxed("w10fb-close-i32", "close", "int32->int32", new Object[] {-1L}, -1L);
      check(
          "w10fb-close-i32-errno", bothErrno(EBADF), "dev=" + DeviceErrno.get());
      // Unsigned narrow results: zero extension, never sign extension.
      checkBoxed("w10fb-abs-w8", "abs", "int32->word8", new Object[] {-200L}, 200L);
      checkBoxed("w10fb-htons-w16", "htons", "word16->word16", new Object[] {0x00ffL}, 65280L);
      checkBoxed(
          "w10fb-htonl-w32",
          "htonl",
          "word32->word32",
          new Object[] {0xffffffffL},
          4294967295L);
      // void result answers null and still captures errno.
      DeviceErrno.set(0);
      Object voidPlan = MallocOps.resolveDowncallPlan("close", "int32->void");
      check("w10fb-void-plan", voidPlan != null, "no plan");
      Object voidRes =
          MallocOps.invokeForeignPlan(voidPlan, "close", "int32->void", new Object[] {-1L});
      check("w10fb-void-null", voidRes == null, "got " + voidRes);
      check("w10fb-void-errno", bothErrno(EBADF), "dev=" + DeviceErrno.get());
      // Pointer result: strerror(EBADF) is a non-null static string (never freed).
      Object strPlan = MallocOps.resolveDowncallPlan("strerror", "int32->addr");
      check("w10fb-strerror-plan", strPlan != null, "no plan");
      DeviceErrno.set(0);
      Object strRes =
          MallocOps.invokeForeignPlan(strPlan, "strerror", "int32->addr", new Object[] {9L});
      check("w10fb-strerror-ptr", strRes instanceof Addr, "got " + strRes);
      // Arity ladder through executePlan: 0, 1, 2, 3, and 4 arguments.
      DeviceErrno.set(0);
      checkBoxed("w10fb-arity0-getpid", "getpid", "->int32", new Object[0], null);
      DeviceErrno.set(0);
      checkBoxed("w10fb-arity1-close", "close", "int32->int32", new Object[] {-1L}, -1L);
      check("w10fb-arity1-errno", bothErrno(EBADF), "dev=" + DeviceErrno.get());
      DeviceErrno.set(0);
      checkBoxed(
          "w10fb-arity2-dup2",
          "dup2",
          "int32,int32->int32",
          new Object[] {999991L, 999992L},
          -1L);
      check("w10fb-arity2-errno", bothErrno(EBADF), "dev=" + DeviceErrno.get());
      DeviceErrno.set(0);
      checkBoxed(
          "w10fb-arity3-lseek",
          "lseek",
          "int32,int64,int32->int64",
          new Object[] {-1L, 0L, 0L},
          -1L);
      check("w10fb-arity3-errno", bothErrno(EBADF), "dev=" + DeviceErrno.get());
      // Arity 4, leg 1: pinned unix `c_openat :: CInt -> CString -> CInt ->
      // CMode -> IO CInt` is deliberately pre-plan intercepted (libc openat
      // is variadic): resolveDowncallPlan yields null by design and the
      // null-plan fallback in invokeForeignPlan routes through
      // PosixFdOps.openat. The -1/ENOENT assertions are the same as a
      // planned call would carry, exercised through BOTH the null-plan and
      // boxed entries so neither path can drift from the other.
      DeviceErrno.set(0);
      PosixFdOps.selectNativeProfile();
      String openatSig = "int32,addr,int32,int32->int32";
      Object openatPlan = MallocOps.resolveDowncallPlan("openat", openatSig);
      check(
          "w10fb-arity4-openat-intercepted",
          openatPlan == null,
          "openat unexpectedly planned: " + openatPlan);
      Object[] openatArgs = new Object[] {-100L, missing, 0L, 0L};
      DeviceErrno.set(0);
      Object openatRes =
          MallocOps.invokeForeignPlan(openatPlan, "openat", openatSig, openatArgs.clone());
      check(
          "w10fb-arity4-openat-nullplan",
          openatRes instanceof Number n && n.longValue() == -1L,
          "got " + openatRes);
      check(
          "w10fb-arity4-openat-errno",
          bothErrno(ENOENT),
          "dev=" + DeviceErrno.get() + " nat=" + nativeErrnoDirect());
      DeviceErrno.set(0);
      Object openatBoxed = boxed("openat", openatSig, openatArgs);
      check(
          "w10fb-arity4-openat",
          sameResult(openatBoxed, openatRes)
              && openatBoxed instanceof Number m
              && m.longValue() == -1L,
          "boxed=" + openatBoxed + " plan=" + openatRes);
      check(
          "w10fb-arity4-openat-boxed-errno",
          bothErrno(ENOENT),
          "dev=" + DeviceErrno.get() + " nat=" + nativeErrnoDirect());
      // Malformed intercepted call (path arg is a Number, not an Addr)
      // refuses deterministically before any native call, leaving the
      // published DeviceErrno sentinel untouched.
      drainStdio();
      DeviceErrno.set(77);
      String refusal = null;
      try {
        MallocOps.invokeForeignPlan(
            openatPlan, "openat", openatSig, new Object[] {-100L, 0L, 0L, 0L});
      } catch (Throwable t) {
        refusal = t.getClass().getSimpleName() + ": " + t.getMessage();
      }
      check(
          "w10fb-arity4-openat-malformed",
          refusal != null && refusal.startsWith("IllegalStateException: REFUSED: openat needs"),
          "got " + refusal);
      check(
          "w10fb-arity4-openat-malformed-errno-untouched",
          DeviceErrno.get() == 77,
          "dev=" + DeviceErrno.get());
      DeviceErrno.set(0);
      // Arity 4, leg 2: a genuine planned 4-argument symbol. Pinned unix
      // `c_utimensat :: CInt -> CString -> Ptr CTimeSpec -> CInt -> IO CInt`
      // is neither intercepted nor switch-routed, so it takes the generic
      // executePlan path; null timespec (never dereferenced for a missing
      // path) keeps this portable across macOS and Linux ({-100 AT_FDCWD,
      // missing, null, 0} -> -1/ENOENT on both).
      checkBoxed(
          "w10fb-arity4-utimensat",
          "utimensat",
          "int32,addr,addr,int32->int32",
          new Object[] {-100L, missing, Addr.nullAddr(), 0L},
          -1L);
      check(
          "w10fb-arity4-errno",
          bothErrno(ENOENT),
          "dev=" + DeviceErrno.get() + " nat=" + nativeErrnoDirect());
      DeviceErrno.set(0);
    } finally {
      closeOwner(hello);
      closeOwner(missing);
    }
  }

  /**
   * The plan path answers exactly like the boxed path: resolve once, then
   * compare {@code invokeForeign} against {@code invokeForeignPlan} on the
   * same symbol/signature/arguments, plus the absolute expected value
   * ({@code null} expected skips the absolute leg, e.g. getpid).
   */
  private static void checkBoxed(String name, String symbol, String sig, Object[] args, Object expected) {
    Object plan = MallocOps.resolveDowncallPlan(symbol, sig);
    if (!checkPlan(name + "-plan", plan)) {
      return;
    }
    Object viaBoxed;
    Object viaPlan;
    try {
      DeviceErrno.set(0);
      viaBoxed = boxed(symbol, sig, args);
    } catch (Throwable t) {
      check(name + "-boxed", false, "boxed threw: " + t);
      return;
    }
    try {
      DeviceErrno.set(0);
      viaPlan = MallocOps.invokeForeignPlan(plan, symbol, sig, args.clone());
    } catch (Throwable t) {
      check(name + "-plan-call", false, "plan threw: " + t);
      return;
    }
    check(
        name,
        sameResult(viaBoxed, viaPlan) && (expected == null || sameResult(viaBoxed, expected)),
        "boxed=" + viaBoxed + " plan=" + viaPlan + " expected=" + expected);
  }

  private static boolean checkPlan(String name, Object plan) {
    check(name, plan != null, "no plan resolved");
    return plan != null;
  }

  // ---------------------------------------------------------- unboxed 1L/2L paths

  private static void unboxedPaths() {
    Object absW8 = MallocOps.resolveDowncallPlan("abs", "int32->word8");
    Object htonsP = MallocOps.resolveDowncallPlan("htons", "word16->word16");
    Object htonlP = MallocOps.resolveDowncallPlan("htonl", "word32->word32");
    Object closeI8 = MallocOps.resolveDowncallPlan("close", "int32->int8");
    Object closeI16 = MallocOps.resolveDowncallPlan("close", "int32->int16");
    Object closeVoid = MallocOps.resolveDowncallPlan("close", "int32->void");
    Object dupW32 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->word32");
    Object dupI16 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int16");
    check(
        "w10fb-unboxed-plans",
        absW8 != null
            && htonsP != null
            && htonlP != null
            && closeI8 != null
            && closeI16 != null
            && closeVoid != null
            && dupW32 != null
            && dupI16 != null,
        "a pure-int plan did not resolve");
    check(
        "w10fb-unboxed-fast",
        MallocOps.hasUnboxed1L(absW8)
            && MallocOps.hasUnboxed1L(htonsP)
            && MallocOps.hasUnboxed1L(htonlP)
            && MallocOps.hasUnboxed1L(closeI8)
            && MallocOps.hasUnboxed1L(closeI16)
            && MallocOps.hasUnboxed1L(closeVoid)
            && MallocOps.hasUnboxed2L(dupW32)
            && MallocOps.hasUnboxed2L(dupI16),
        "a pure-int plan missed its mh1L/mh2L fast path");
    // Unsigned narrow zero-extension and signed sign-extension.
    check(
        "w10fb-1l-word8",
        MallocOps.invokeForeignPlan1L(absW8, "abs", "int32->word8", -255L) == 0xffL,
        "word8 0xff mismatch");
    check(
        "w10fb-1l-word16",
        MallocOps.invokeForeignPlan1L(htonsP, "htons", "word16->word16", 0x0080L)
            == 0x8000L,
        "word16 0x8000 mismatch");
    check(
        "w10fb-1l-word32",
        MallocOps.invokeForeignPlan1L(htonlP, "htonl", "word32->word32", 128L)
            == 0x80000000L,
        "word32 0x80000000 mismatch");
    DeviceErrno.set(0);
    check(
        "w10fb-1l-int8",
        MallocOps.invokeForeignPlan1L(closeI8, "close", "int32->int8", -1L) == -1L,
        "int8 -1 mismatch");
    DeviceErrno.set(0);
    check(
        "w10fb-1l-int16",
        MallocOps.invokeForeignPlan1L(closeI16, "close", "int32->int16", -1L) == -1L,
        "int16 -1 mismatch");
    DeviceErrno.set(0);
    // A void 1L call answers 0 and still captures errno in both cells.
    check(
        "w10fb-1l-void",
        MallocOps.invokeForeignPlan1L(closeVoid, "close", "int32->void", -1L) == 0L,
        "void 1L mismatch");
    check(
        "w10fb-1l-void-errno", bothErrno(EBADF), "dev=" + DeviceErrno.get());
    // Two-argument unboxed path with errno capture in both cells.
    DeviceErrno.set(0);
    check(
        "w10fb-2l-word32",
        MallocOps.invokeForeignPlan2L(dupW32, "dup2", "int32,int32->word32", 999991L, 999992L)
            == 0xffffffffL,
        "2L word32 mismatch");
    check("w10fb-2l-errno", bothErrno(EBADF), "dev=" + DeviceErrno.get());
    DeviceErrno.set(0);
    check(
        "w10fb-2l-int16",
        MallocOps.invokeForeignPlan2L(dupI16, "dup2", "int32,int32->int16", 999991L, 999992L)
            == -1L,
        "2L int16 mismatch");
    DeviceErrno.set(0);
  }

  // ---------------------------------------------------------- errno propagation

  private static void errnoPropagation() {
    Object getpidPlan = MallocOps.resolveDowncallPlan("getpid", "->int32");
    Object closePlan = MallocOps.resolveDowncallPlan("close", "int32->int32");
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object dup2Plan = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
    check(
        "w10fb-errno-plans",
        getpidPlan != null && closePlan != null && absPlan != null && dup2Plan != null,
        "a plan did not resolve");
    if (getpidPlan == null || closePlan == null || absPlan == null || dup2Plan == null) {
      return;
    }
    // Poison the native cell first: a later preserving call must overwrite
    // it with the published pre-errno, proving the pre reached C.
    DeviceErrno.set(0);
    MallocOps.invokeForeignPlan(closePlan, "close", "int32->int32", new Object[] {-1L});
    check("w10fb-errno-poisoned", bothErrno(EBADF), "dev=" + DeviceErrno.get());
    // A successful call preserves the published pre-errno in both cells.
    DeviceErrno.set(77);
    Object pid =
        MallocOps.invokeForeignPlan(getpidPlan, "getpid", "->int32", new Object[0]);
    check(
        "w10fb-errno-preserve-pid",
        pid instanceof Number n && n.longValue() > 0L,
        "got " + pid);
    check("w10fb-errno-preserve", bothErrno(77), "dev=" + DeviceErrno.get());
    // A failing call captures the post-errno in both cells.
    DeviceErrno.set(77);
    Object rc =
        MallocOps.invokeForeignPlan(closePlan, "close", "int32->int32", new Object[] {-1L});
    check(
        "w10fb-errno-capture-rc",
        rc instanceof Number n && n.longValue() == -1L,
        "got " + rc);
    check("w10fb-errno-capture", bothErrno(EBADF), "dev=" + DeviceErrno.get());
    // The 1L path preserves and captures identically.
    DeviceErrno.set(55);
    long av = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -7L);
    check("w10fb-errno-1l-value", av == 7L, "got " + av);
    check("w10fb-errno-1l-preserve", bothErrno(55), "dev=" + DeviceErrno.get());
    // The 2L path preserves a non-zero pre-errno on success too: dup2(1, 1)
    // is a no-op success (same fd, still open), so C leaves errno alone and
    // both cells must keep the published pre-errno.
    DeviceErrno.set(91);
    long dv =
        MallocOps.invokeForeignPlan2L(dup2Plan, "dup2", "int32,int32->int32", 1L, 1L);
    check("w10fb-errno-2l-value", dv == 1L, "got " + dv);
    check("w10fb-errno-2l-preserve", bothErrno(91), "dev=" + DeviceErrno.get());
    DeviceErrno.set(55);
    long cv = MallocOps.invokeForeignPlan1L(closePlan, "close", "int32->int32", -1L);
    check("w10fb-errno-1l-fail", cv == -1L, "got " + cv);
    check("w10fb-errno-1l-capture", bothErrno(EBADF), "dev=" + DeviceErrno.get());
    DeviceErrno.set(0);
  }

  private static boolean sameResult(Object a, Object b) {
    if (a == null || b == null) {
      return a == null && b == null;
    }
    if (a instanceof Number na && b instanceof Number nb) {
      return na.longValue() == nb.longValue();
    }
    if (a instanceof Addr && b instanceof Addr) {
      return true;
    }
    return a.equals(b);
  }

  // ---------------------------------------------------------- nested C -> Haskell -> C re-entrancy

  /**
   * Upcall body executed by C (via {@code qsort}) on the same OS thread
   * between the outer publish and the outer capture. It performs a full
   * inner downcall with its own pre-errno, so the shared capture segment
   * and the native cell are exercised in the exact interleaving a
   * Haskell callback produces: outer publish, inner publish, inner C
   * call, inner capture, inner restore, outer C return, outer capture.
   */
  private static final Info INNER_WORD_INFO =
      Info.constructor("wave10-inner-word", 0, new byte[0], new String[0]);

  private static final AtomicInteger INNER_CALLS = new AtomicInteger();
  private static volatile int innerMode;
  private static volatile long innerResult;
  private static volatile int innerObservedDevice = Integer.MIN_VALUE;
  private static volatile int innerObservedNative = Integer.MIN_VALUE;
  private static volatile int innerEntryFiberCell = Integer.MIN_VALUE;
  private static volatile boolean innerSawPointerArgs;
  private static volatile Object innerClosePlan;
  private static volatile Object innerGetpidPlan;

  /**
   * Comparator body for the {@code qsort} round trip: a genuine 2-argument
   * function matching the C ABI {@code int (*)(const void *, const void
   * *)}. The two element pointers arrive in {@code f.r[0]} and {@code
   * f.r[1]} (boxed as {@code R1} address closures by the {@code "Wpp"}
   * stub). The body ignores them and always answers 0 (equal), so the
   * array is never reordered while every comparator invocation still runs
   * the full inner-downcall errno exercise below. A FUNCTION value (not a
   * thunk) re-enters on every call, so every comparison runs the body
   * afresh with no update-frame protocol involved.
   */
  private static final class InnerErrnoCode extends Code {
    private final Info self =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "wave10-inner", 0, 2, 2, 0, 1);

    Info entry() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      // The comparator ABI delivered both element pointers.
      innerSawPointerArgs = f.r[0] instanceof Con.R1 && f.r[1] instanceof Con.R1;
      INNER_CALLS.incrementAndGet();
      try {
        // The fresh upcall fiber observes its own zero cell, not the
        // outer thread's pre-errno (per-fiber DeviceErrno isolation).
        innerEntryFiberCell = DeviceErrno.get();
        if (innerMode == 0) {
          DeviceErrno.set(222);
          innerResult =
              MallocOps.invokeForeignPlan1L(innerClosePlan, "close", "int32->int32", -1L);
        } else {
          DeviceErrno.set(222);
          Object pid =
              MallocOps.invokeForeignPlan(
                  innerGetpidPlan, "getpid", "->int32", new Object[0]);
          innerResult = pid instanceof Number n ? n.longValue() : Long.MIN_VALUE;
        }
        innerObservedDevice = DeviceErrno.get();
        innerObservedNative = nativeErrnoDirect();
      } catch (Throwable t) {
        innerResult = Long.MIN_VALUE;
        innerObservedDevice = Integer.MIN_VALUE;
        innerObservedNative = Integer.MIN_VALUE;
      }
      // RETURN (not DONE) answers the comparator result through the Stop
      // frame the upcall driver pushed; unboxed as int32 by the "W" return
      // descriptor, so C observes a genuine 0 (equal).
      f.r[0] = new Con.W1(INNER_WORD_INFO, 0L);
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static void nestedReentrancy() {
    Object qsortPlan = MallocOps.resolveDowncallPlan("qsort", "addr,word64,word64,addr->void");
    innerClosePlan = MallocOps.resolveDowncallPlan("close", "int32->int32");
    innerGetpidPlan = MallocOps.resolveDowncallPlan("getpid", "->int32");
    check(
        "w10fb-nested-plans",
        qsortPlan != null && innerClosePlan != null && innerGetpidPlan != null,
        "a plan did not resolve");
    if (qsortPlan == null || innerClosePlan == null || innerGetpidPlan == null) {
      return;
    }
    NativeSegment arraySeg = new NativeSegment(24);
    try {
      // Round 1: the inner call fails (EBADF) while the outer call is in
      // flight. The thread state after the outer call is the inner errno;
      // both cells must agree with each other and with the inner reading.
      // The fresh upcall fiber starts from its own zero cell.
      runQsortRound(qsortPlan, arraySeg, 0, 111);
      check("w10fb-nested-inner-ran", INNER_CALLS.get() >= 1, "upcall never ran");
      check(
          "w10fb-nested-comparator-args",
          innerSawPointerArgs,
          "comparator did not observe two pointer arguments");
      check("w10fb-nested-inner-rc", innerResult == -1L, "got " + innerResult);
      check(
          "w10fb-nested-inner-device",
          innerObservedDevice == EBADF,
          "got " + innerObservedDevice);
      check(
          "w10fb-nested-inner-native",
          innerObservedNative == EBADF,
          "got " + innerObservedNative);
      check(
          "w10fb-nested-outer-device",
          DeviceErrno.get() == EBADF,
          "got " + DeviceErrno.get());
      check(
          "w10fb-nested-outer-native",
          nativeErrnoDirect() == EBADF,
          "got " + nativeErrnoDirect());
      check("w10fb-nested-entry-fiber", innerEntryFiberCell == 0, "got " + innerEntryFiberCell);
      // Round 2: the inner call succeeds, preserving its own pre-errno
      // across the nesting; the outer call observes it consistently.
      runQsortRound(qsortPlan, arraySeg, 1, 111);
      check("w10fb-nested-keep-ran", INNER_CALLS.get() >= 1, "upcall never ran");
      check("w10fb-nested-keep-inner", innerObservedDevice == 222, "got " + innerObservedDevice);
      check(
          "w10fb-nested-keep-native", innerObservedNative == 222, "got " + innerObservedNative);
      check(
          "w10fb-nested-keep-outer",
          DeviceErrno.get() == 222 && nativeErrnoDirect() == 222,
          "dev=" + DeviceErrno.get());
      DeviceErrno.set(0);
    } finally {
      try {
        arraySeg.close();
      } catch (RuntimeException ignored) {
      }
    }
  }

  /**
   * One genuine C -&gt; Haskell -&gt; C round trip through {@code qsort}
   * with a fresh comparator stub. The stub descriptor is the exact
   * comparator ABI {@code int (*)(const void *, const void *)}: {@code
   * "Wpp"} (signed int32 result, two pointer arguments). A fresh function
   * value per round keeps the rounds independent; unlike a one-shot thunk,
   * a FUNCTION value re-enters on every call, so every comparison runs the
   * inner body afresh either way.
   */
  private static void runQsortRound(
      Object qsortPlan, NativeSegment arraySeg, int mode, int outerPre) {
    long[] vals = {30L, 10L, 20L};
    for (int i = 0; i < 3; i++) {
      arraySeg.setLong(i * 8, vals[i]);
    }
    Addr typeAddr = cString("Wpp");
    InnerErrnoCode code = new InnerErrnoCode();
    Pap comparator = Pap.ofFunction(code.entry());
    StableTable.StablePtr hptr = StableTable.RUNTIME.mkPtr(comparator);
    boolean hptrLive = true;
    Addr stubAddr = null;
    try {
      Object stub =
          MallocOps.invokeForeign(
              "createAdjustor", "addr,addr,addr->addr", new Object[] {hptr, 0L, typeAddr});
      check("w10fb-nested-stub", stub instanceof Addr, "got " + stub);
      if (!(stub instanceof Addr sa)) {
        return;
      }
      stubAddr = sa;
      hptrLive = false;
      innerMode = mode;
      INNER_CALLS.set(0);
      innerSawPointerArgs = false;
      innerResult = Long.MIN_VALUE;
      DeviceErrno.set(outerPre);
      Object rc =
          MallocOps.invokeForeignPlan(
              qsortPlan,
              "qsort",
              "addr,word64,word64,addr->void",
              new Object[] {arraySeg.addr(0), 3L, 8L, stubAddr});
      if (rc != null) {
        check("w10fb-nested-void", false, "qsort answered " + rc);
      }
    } finally {
      if (stubAddr != null) {
        try {
          MallocOps.invokeForeign(
              "freeHaskellFunctionPtr", "addr->void", new Object[] {stubAddr});
        } catch (RuntimeException ignored) {
        }
      } else if (hptrLive) {
        try {
          StableTable.RUNTIME.free(hptr.id);
        } catch (RuntimeException ignored) {
        }
      }
      closeOwner(typeAddr);
    }
  }

  // ---------------------------------------------------------- platform vs virtual threads

  private static void threadIsolation() throws Exception {
    Object getpidPlan = MallocOps.resolveDowncallPlan("getpid", "->int32");
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object dupPlan = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
    check(
        "w10fb-threads-plans",
        getpidPlan != null && absPlan != null && dupPlan != null,
        "a plan did not resolve");
    if (getpidPlan == null || absPlan == null || dupPlan == null) {
      return;
    }
    AtomicInteger failures = new AtomicInteger();
    // First-failure detail per measurement lane (id, virtual-vs-platform,
    // leg, iteration, pre-errno, both cells, result/throwable), captured
    // atomically so a rare mismatch is diagnosable from the aggregate
    // counter alone. Count and assertions are unchanged; this only
    // records evidence, it never relaxes a leg.
    java.util.concurrent.atomic.AtomicReference<String> firstFailure =
        new java.util.concurrent.atomic.AtomicReference<>();
    java.util.List<Thread> threads = new java.util.ArrayList<>();
    // Four platform carriers plus four virtual threads hammer the three
    // paths concurrently; each thread owns a distinct pre-errno lane, so
    // any cross-talk (shared capture segment, aliased native cell, racy
    // publish/restore) surfaces as a mismatch.
    for (int t = 0; t < 8; t++) {
      final int id = t;
      final boolean virtual = (t % 2) == 1;
      Runnable work =
          () -> {
            int curI = -1;
            int curPre = 0;
            String curLeg = "startup";
            try {
              for (int i = 0; i < 200; i++) {
                if (virtual) {
                  // Unmount/remount across carrier threads every iteration
                  // so errno isolation is proven across migration, not on
                  // one pinned carrier.
                  Thread.yield();
                  java.util.concurrent.locks.LockSupport.parkNanos(1_000L);
                }
                int pre = 1000 + id * 50 + (i % 50);
                curI = i;
                curPre = pre;
                curLeg = "getpid";
                DeviceErrno.set(pre);
                Object pid =
                    MallocOps.invokeForeignPlan(
                        getpidPlan, "getpid", "->int32", new Object[0]);
                int pidDev = DeviceErrno.get();
                int pidNat = nativeErrnoDirect();
                if (!(pid instanceof Number) || pidDev != pre || pidNat != pre) {
                  recordThreadFailure(
                      failures,
                      firstFailure,
                      "id=" + id + " virtual=" + virtual + " leg=" + curLeg
                          + " i=" + i + " pre=" + pre + " dev=" + pidDev
                          + " nat=" + pidNat + " result=" + pid);
                }
                curLeg = "abs-1l";
                DeviceErrno.set(pre);
                long av =
                    MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -7L);
                int absDev = DeviceErrno.get();
                int absNat = nativeErrnoDirect();
                if (av != 7L || absDev != pre || absNat != pre) {
                  recordThreadFailure(
                      failures,
                      firstFailure,
                      "id=" + id + " virtual=" + virtual + " leg=" + curLeg
                          + " i=" + i + " pre=" + pre + " dev=" + absDev
                          + " nat=" + absNat + " result=" + av);
                }
                curLeg = "dup2-2l";
                DeviceErrno.set(pre);
                long dv =
                    MallocOps.invokeForeignPlan2L(
                        dupPlan, "dup2", "int32,int32->int32", 999991L, 999992L);
                int dupDev = DeviceErrno.get();
                int dupNat = nativeErrnoDirect();
                if (dv != -1L || dupDev != EBADF || dupNat != EBADF) {
                  recordThreadFailure(
                      failures,
                      firstFailure,
                      "id=" + id + " virtual=" + virtual + " leg=" + curLeg
                          + " i=" + i + " pre=" + pre + " dev=" + dupDev
                          + " nat=" + dupNat + " result=" + dv);
                }
              }
            } catch (Throwable th) {
              recordThreadFailure(
                  failures,
                  firstFailure,
                  "id=" + id + " virtual=" + virtual + " leg=" + curLeg
                      + " i=" + curI + " pre=" + curPre + " throwable=" + th);
            } finally {
              DeviceErrno.set(0);
            }
          };
      Thread th =
          virtual ? Thread.ofVirtual().unstarted(work) : Thread.ofPlatform().unstarted(work);
      threads.add(th);
    }
    for (Thread th : threads) {
      th.start();
    }
    for (Thread th : threads) {
      th.join(120_000L);
    }
    boolean alive = false;
    for (Thread th : threads) {
      alive |= th.isAlive();
    }
    check("w10fb-threads-joined", !alive, "a worker did not finish");
    check(
        "w10fb-threads-isolated",
        failures.get() == 0,
        failures.get() + " mismatches; first: " + firstFailure.get());
    DeviceErrno.set(0);
  }

  // ---------------------------------------------------------- fd ordering + bound-symbol fallback

  private static void stdioAndFallback() {
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object closePlan = MallocOps.resolveDowncallPlan("close", "int32->int32");
    Object writePlan =
        MallocOps.resolveDowncallPlan("write", "int32,addr,word64->int64");
    check(
        "w10fb-stdio-plans",
        absPlan != null && closePlan != null && writePlan != null,
        "a plan did not resolve");
    if (absPlan == null || closePlan == null || writePlan == null) {
      return;
    }
    // Plan-time classification: only genuine fd operations order stdio.
    check("w10fb-fd-write", MallocOps.planFdOrdering(writePlan), "write not fd-ordering");
    check("w10fb-fd-abs", !MallocOps.planFdOrdering(absPlan), "abs claims fd-ordering");
    check(
        "w10fb-fd-close", MallocOps.planFdOrdering(closePlan), "close not fd-ordering");
    check(
        "w10fb-bound-symbol",
        "abs".equals(MallocOps.planBoundSymbol(absPlan))
            && "abs".equals(MallocOps.planCleanSymbol(absPlan)),
        "bound=" + MallocOps.planBoundSymbol(absPlan));
    // A clean cell is dirty after a pure downcall (pre and post marks).
    drainStdio();
    check("w10fb-stdio-drained", !MallocOps.isCStdioDirty(), "still dirty");
    MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -3L);
    check("w10fb-stdio-marked", MallocOps.isCStdioDirty(), "mark missing");
    // The pre-call mark bumps the epoch even when the cell is already
    // dirty: a concurrent flusher that snapshotted the old sequence must
    // not publish over this call's bytes (P1 interleaving). One downcall
    // contributes exactly its pre and post marks.
    MallocOps.markCStdioDirty();
    long d0 = dirtySeq();
    MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -3L);
    check(
        "w10fb-stdio-pre-advances",
        dirtySeq() == d0 + 2,
        "seq advanced by " + (dirtySeq() - d0) + ", want 2");
    drainStdio();
    // An fd-ordering call flushes exactly once before running; a pure call
    // never flushes. write(-1, ...) fails EBADF with no side effects.
    Addr hello = cString("hello");
    try {
      MallocOps.markCStdioDirty();
      long flush0 = flushCalls();
      DeviceErrno.set(0);
      Object wrc =
          MallocOps.invokeForeignPlan(
              writePlan,
              "write",
              "int32,addr,word64->int64",
              new Object[] {-1L, hello, 5L});
      long flush1 = flushCalls();
      check(
          "w10fb-fd-flushed-once",
          wrc instanceof Number n && n.longValue() == -1L && flush1 == flush0 + 1,
          "rc=" + wrc + " flushes=" + (flush1 - flush0));
      check(
          "w10fb-fd-write-errno",
          bothErrno(EBADF),
          "dev=" + DeviceErrno.get() + " nat=" + nativeErrnoDirect());
      drainStdio();
      MallocOps.markCStdioDirty();
      long flush2 = flushCalls();
      DeviceErrno.set(0);
      MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -3L);
      long flush3 = flushCalls();
      check("w10fb-pure-no-flush", flush3 == flush2, "flushes=" + (flush3 - flush2));
      drainStdio();
      // A different symbol string takes the per-call fallback path with the
      // same answer: surrounding whitespace defeats both the reference and
      // the content match, so the fallback recomputes the clean symbol, and
      // a genuinely different symbol recomputes the classification.
      long bound = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
      long spaced =
          MallocOps.invokeForeignPlan1L(absPlan, new String(" abs "), "int32->int32", -12345L);
      check("w10fb-fallback-equal", bound == 12345L && spaced == 12345L,
          "bound=" + bound + " spaced=" + spaced);
      MallocOps.markCStdioDirty();
      long flush4 = flushCalls();
      DeviceErrno.set(0);
      long fdFallback =
          MallocOps.invokeForeignPlan1L(absPlan, "close", "int32->int32", -12345L);
      long flush5 = flushCalls();
      check(
          "w10fb-fallback-fd-flushes",
          fdFallback == 12345L && flush5 == flush4 + 1,
          "rc=" + fdFallback + " flushes=" + (flush5 - flush4));
      drainStdio();
      DeviceErrno.set(0);
    } finally {
      closeOwner(hello);
    }
  }
}
