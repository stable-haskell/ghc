// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Wave 11-3: zero-allocation unboxed arities {@code 0..6} (Catalog #18) and
 * JDK 25 FFM {@code Linker.Option.critical(false)} leaf downcalls in {@link
 * MallocOps}.
 *
 * <p>Covers the pre-adapted {@code (MemorySegment, long x arity) -> long}
 * handles for every arity {@code 0..6} ({@code invokeForeignPlan0L} ..
 * {@code invokeForeignPlan6L} execute {@code invokeExact} with no caller-side
 * {@code Object[]} when the plan is unboxed-eligible, falling back to the
 * boxed path otherwise), exact errno publish/capture, {@code wordResMask}
 * narrowing, {@code void} results, the strict sound critical-leaf allowlist
 * (pure non-blocking leaf symbols only; blocking/callback/allocating and
 * fd-ordering symbols never critical), and a live upcall smoke test proving
 * callbacks still work.
 *
 * <p>Arity notes: libc offers portable pure-integer C functions only up to
 * three arguments ({@code getpid}, {@code abs}, {@code dup2}, {@code lseek},
 * {@code socket}). Arities {@code 0..3} exercise those libc leaves (including
 * the {@code critical} fast path where allowlisted); arities {@code 4..6}
 * additionally construct real native targets via {@code
 * Linker.nativeLinker().upcallStub(...)} over pure static Java methods whose
 * return values weight EVERY parameter with distinct primes, so swapping,
 * dropping, or narrowing any argument {@code 0..5} fails loudly. The stub
 * addresses are invoked through the non-critical {@code <dynamic>} boxed path
 * and through direct unboxed {@code invokeExact} handles mirroring {@code
 * mh4L}/{@code mh5L}/{@code mh6L}, and both must agree with the Java
 * reference formula and with each other (plus narrow
 * {@code int}/{@code short}/{@code byte} sign/zero-extension checks).
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts with
 * {@code ok } on success; a failure prints {@code FAIL ...} and {@link #run}
 * returns nonzero.
 */
@SuppressWarnings("restricted")
public final class Wave11FfiCriticalCheck {
  private Wave11FfiCriticalCheck() {}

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
      criticalClassification();
    } catch (Throwable t) {
      check("w11crit-class-ran", false, t.toString());
    }
    try {
      planCriticalBits();
    } catch (Throwable t) {
      check("w11crit-plan-ran", false, t.toString());
    }
    try {
      unboxedHandlesPresent();
    } catch (Throwable t) {
      check("w11crit-handles-ran", false, t.toString());
    }
    try {
      resultsMatchBoxed();
    } catch (Throwable t) {
      check("w11crit-results-ran", false, t.toString());
    }
    try {
      arity456PrimeWeighted();
    } catch (Throwable t) {
      check("w11crit-prime-ran", false, t.toString());
    }
    try {
      errnoPreserved();
    } catch (Throwable t) {
      check("w11crit-errno-ran", false, t.toString());
    }
    try {
      callbacksNonCriticalAndWorking();
    } catch (Throwable t) {
      check("w11crit-callback-ran", false, t.toString());
    }
    try {
      allocation();
    } catch (Throwable t) {
      check("w11crit-alloc-ran", false, t.toString());
    }
    try {
      criticalBenchmark();
    } catch (Throwable t) {
      check("w11crit-bench-ran", false, t.toString());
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

  private static Addr cString(String text) {
    byte[] bytes = (text + "\0").getBytes(java.nio.charset.StandardCharsets.UTF_8);
    NativeSegment seg = new NativeSegment(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      seg.setByte(i, bytes[i]);
    }
    return Addr.nativeAddr(seg, 0);
  }

  private static NativeSegment ownerOf(Addr a) {
    if (a.owner instanceof NativeSegment seg) {
      return seg;
    }
    throw new IllegalStateException("expected NativeSegment owner, got " + a.owner);
  }

  // ---------------------------------------------------------- W11-8 (P2-5) prime-weighted stub targets
  //
  // Pure static Java methods behind the arity 4/5/6 upcall stubs. Each return
  // weights EVERY parameter with a distinct prime, so swapping, dropping, or
  // narrowing any argument 0..5 changes the result. Test-only helpers: they
  // live in this check class and never become MallocOps$* production classes.

  public static int weightedSum4(int a0, int a1, int a2, int a3) {
    return (int) (a0 * 3L + a1 * 5L + a2 * 7L + a3 * 11L);
  }

  public static int weightedSum5(int a0, int a1, int a2, int a3, int a4) {
    return (int) (a0 * 3L + a1 * 5L + a2 * 7L + a3 * 11L + a4 * 13L);
  }

  public static int weightedSum6(int a0, int a1, int a2, int a3, int a4, int a5) {
    return (int) (a0 * 3L + a1 * 5L + a2 * 7L + a3 * 11L + a4 * 13L + a5 * 17L);
  }

  /** Narrow signed lanes: byte/short/int sign-extension is observable. */
  public static int weightedNarrow4(byte b0, short s1, int i2, byte b3) {
    return (int) (b0 * 3L + s1 * 5L + i2 * 7L + b3 * 11L);
  }

  /**
   * Narrow unsigned lanes: char carriers (word8/word16 zero-extension) are
   * observable. {@code word8} maps to {@code JAVA_CHAR} in GP registers (see
   * {@code layoutForRep}), so the stub takes chars and the reference weights
   * the zero-extended values.
   */
  public static int weightedUnsigned4(char u0, char u1, int i2, char u3) {
    return (int) (u0 * 3L + u1 * 5L + i2 * 7L + u3 * 11L);
  }

  // ---------------------------------------------------------- critical allowlist

  private static void criticalClassification() {
    // W11-8 (P1-1): only guaranteed O(1) bounded scalar/byte-order/math
    // leaves are critical-eligible. Length-dependent routines and benchmark
    // helper names are never allowlisted.
    String[] leaves = {
      "abs", "labs", "llabs", "imaxabs", "htonl", "htons", "ntohl", "ntohs",
      "fabs", "sin", "cos", "tan", "asin", "acos", "atan", "atan2",
      "sinh", "cosh", "tanh", "asinh", "acosh", "atanh",
      "exp", "exp2", "expm1", "log", "log2", "log10", "log1p",
      "pow", "sqrt", "cbrt", "hypot",
      "ceil", "floor", "trunc", "round", "rint", "nearbyint", "fmod",
      "remainder", "copysign", "fmax", "fmin", "fdim", "fma", "ldexp", "scalbn",
      "ilogb", "logb", "erf", "erfc", "lgamma", "tgamma", "j0", "j1", "y0", "y1"
    };
    boolean allLeaves = true;
    StringBuilder leafBad = new StringBuilder();
    for (String s : leaves) {
      if (!MallocOps.isCriticalLeafSymbol(s)) {
        allLeaves = false;
        leafBad.append(s).append(',');
      }
    }
    check("w11crit-class-leaves", allLeaves, leafBad.toString());
    // Deny-first: blocking, callback, allocating, and lifecycle symbols never qualify.
    String[] denied = {
      "bench_call_cb", "qsort", "my_callback_fn", "do_upcall", "reenter_me",
      "sleep", "nanosleep", "test_wait", "reader", "writer", "opener", "closer",
      "flusher", "printfoo", "printf", "fprintf", "malloc_wrapper", "myfree",
      "realloc_test", "calloct", "mmaptest", "munmapx", "forker", "execve",
      "killer", "raised", "aborter", "exiter", "socket", "lseek", "getpid",
      "abs_extra_callback", "read", "write", "open", "close", "dup2", "ftruncate",
      "fsync", "exit", "_exit", "malloc", "calloc", "realloc", "free", "strdup"
    };
    boolean allDenied = true;
    StringBuilder denyBad = new StringBuilder();
    for (String s : denied) {
      if (MallocOps.isCriticalLeafSymbol(s)) {
        allDenied = false;
        denyBad.append(s).append(',');
      }
    }
    check("w11crit-class-denied", allDenied, denyBad.toString());
    // W11-8 (P1-1): length-dependent routines take unbounded time on large
    // buffers/strings and must never be critical; benchmark helper names are
    // never hardcoded in the production RTS.
    String[] unbounded = {
      "strlen", "memcmp", "memcpy", "memmove", "memset", "memchr",
      "strcmp", "strncmp", "bench_transform", "bench_noop"
    };
    boolean allUnboundedDenied = true;
    StringBuilder unboundedBad = new StringBuilder();
    for (String s : unbounded) {
      if (MallocOps.isCriticalLeafSymbol(s)) {
        allUnboundedDenied = false;
        unboundedBad.append(s).append(',');
      }
    }
    check("w11crit-class-unbounded", allUnboundedDenied, unboundedBad.toString());
    check("w11crit-class-null", !MallocOps.isCriticalLeafSymbol(null), "null critical");
    check("w11crit-class-empty", !MallocOps.isCriticalLeafSymbol(""), "empty critical");
    check("w11crit-class-plan-null", !MallocOps.planIsCritical(null), "null plan critical");
  }

  // ---------------------------------------------------------- plan critical bits

  private static void planCriticalBits() {
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object llabsPlan = MallocOps.resolveDowncallPlan("llabs", "int64->int64");
    Object labsPlan = MallocOps.resolveDowncallPlan("labs", "int64->int64");
    Object fmaPlan =
        MallocOps.resolveDowncallPlan("fma", "double,double,double->double");
    Object htonlPlan = MallocOps.resolveDowncallPlan("htonl", "word32->word32");
    Object memcmpPlan =
        MallocOps.resolveDowncallPlan("memcmp", "addr,addr,word64->int32");
    Object strlenPlan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
    Object memcpyPlan =
        MallocOps.resolveDowncallPlan("memcpy", "addr,addr,word64->addr");
    Object closePlan = MallocOps.resolveDowncallPlan("close", "int32->int32");
    Object dupPlan = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
    Object lseekPlan =
        MallocOps.resolveDowncallPlan("lseek", "int32,int64,int32->int64");
    Object socketPlan =
        MallocOps.resolveDowncallPlan("socket", "int32,int32,int32->int32");
    Object getpidPlan = MallocOps.resolveDowncallPlan("getpid", "->int32");
    Object qsortPlan =
        MallocOps.resolveDowncallPlan("qsort", "addr,word64,word64,addr->void");
    check("w11crit-plan-resolved",
        absPlan != null && llabsPlan != null && labsPlan != null && fmaPlan != null
            && htonlPlan != null && memcmpPlan != null
            && strlenPlan != null && memcpyPlan != null && closePlan != null
            && dupPlan != null
            && lseekPlan != null && socketPlan != null && getpidPlan != null
            && qsortPlan != null,
        "a C plan did not resolve");
    if (absPlan == null || memcmpPlan == null || closePlan == null) {
      return;
    }
    // W11-8 (P1-1/P1-2): O(1) system libc/libm leaves resolved from the
    // unshadowed system defaultLookup keep CAPTURE_ERRNO *and* take the
    // critical fast path.
    check("w11crit-plan-abs", MallocOps.planIsCritical(absPlan), "abs not critical");
    check("w11crit-plan-llabs",
        MallocOps.planIsCritical(llabsPlan), "llabs not critical");
    check("w11crit-plan-labs",
        labsPlan != null && MallocOps.planIsCritical(labsPlan), "labs not critical");
    check("w11crit-plan-fma",
        fmaPlan != null && MallocOps.planIsCritical(fmaPlan), "fma not critical");
    check("w11crit-plan-htonl",
        htonlPlan != null && MallocOps.planIsCritical(htonlPlan), "htonl not critical");
    // W11-8 (P1-1): length-dependent routines take unbounded time and are
    // never critical, even though they resolve to real libc symbols.
    check("w11crit-plan-memcmp",
        !MallocOps.planIsCritical(memcmpPlan), "memcmp critical");
    check("w11crit-plan-strlen",
        !MallocOps.planIsCritical(strlenPlan), "strlen critical");
    check("w11crit-plan-memcpy",
        !MallocOps.planIsCritical(memcpyPlan), "memcpy critical");
    check("w11crit-plan-strcmp-noncritical",
        !MallocOps.isCriticalLeafSymbol("strcmp"), "strcmp critical");
    check("w11crit-plan-bench-noncritical",
        !MallocOps.isCriticalLeafSymbol("bench_transform")
            && !MallocOps.isCriticalLeafSymbol("bench_noop"),
        "bench helper critical");
    // Everything else stays on the plain transition, including fd-ordering
    // symbols and the callback-taking qsort.
    check("w11crit-plan-close", !MallocOps.planIsCritical(closePlan), "close critical");
    check("w11crit-plan-dup2", !MallocOps.planIsCritical(dupPlan), "dup2 critical");
    check("w11crit-plan-lseek", !MallocOps.planIsCritical(lseekPlan), "lseek critical");
    check("w11crit-plan-socket",
        !MallocOps.planIsCritical(socketPlan), "socket critical");
    check("w11crit-plan-getpid",
        !MallocOps.planIsCritical(getpidPlan), "getpid critical");
    check("w11crit-plan-qsort", !MallocOps.planIsCritical(qsortPlan), "qsort critical");
    // The benchmark callback trampoline has no local plan (its library is
    // not linked here) and is deny-listed regardless.
    check("w11crit-plan-benchcb-unresolved",
        MallocOps.resolveDowncallPlan("bench_call_cb", "addr,word32->word32") == null,
        "bench_call_cb resolved without its library");
    check("w11crit-plan-benchcb-denied",
        !MallocOps.isCriticalLeafSymbol("bench_call_cb"), "bench_call_cb critical");
    // W11-8 (P1-2) provenance: dynamic function-pointer plans (<dynamic>,
    // upcall stubs, raw addresses) never take the critical path, and a
    // shadowed allowlisted name (found in a non-default lookup ahead of the
    // system defaultLookup) must not be critical either.
    Object dynamicPlan =
        MallocOps.resolveDowncallPlan("<dynamic>", "addr,int32->int32");
    check("w11crit-plan-dynamic-noncritical",
        dynamicPlan == null && !MallocOps.planIsCritical(dynamicPlan),
        "dynamic plan critical");
  }

  // ---------------------------------------------------------- unboxed handles 0..6

  private static void unboxedHandlesPresent() {
    Object p0 = MallocOps.resolveDowncallPlan("getpid", "->int32");
    Object p1 = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object p2 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
    Object p3 = MallocOps.resolveDowncallPlan("lseek", "int32,int64,int32->int64");
    Object p3b = MallocOps.resolveDowncallPlan("socket", "int32,int32,int32->int32");
    Object p4 = MallocOps.resolveDowncallPlan("abs", "int32,int32,int32,int32->int32");
    Object p5 =
        MallocOps.resolveDowncallPlan("abs", "int32,int32,int32,int32,int32->int32");
    Object p6 = MallocOps.resolveDowncallPlan(
        "abs", "int32,int32,int32,int32,int32,int32->int32");
    check("w11crit-handles-resolved",
        p0 != null && p1 != null && p2 != null && p3 != null && p3b != null
            && p4 != null && p5 != null && p6 != null,
        "an arity plan did not resolve");
    check("w11crit-has0", p0 != null && MallocOps.hasUnboxed0L(p0), "no mh0L");
    check("w11crit-has1", p1 != null && MallocOps.hasUnboxed1L(p1), "no mh1L");
    check("w11crit-has2", p2 != null && MallocOps.hasUnboxed2L(p2), "no mh2L");
    check("w11crit-has3", p3 != null && MallocOps.hasUnboxed3L(p3), "no mh3L");
    check("w11crit-has3-socket",
        p3b != null && MallocOps.hasUnboxed3L(p3b), "socket no mh3L");
    check("w11crit-has4", p4 != null && MallocOps.hasUnboxed4L(p4), "no mh4L");
    check("w11crit-has5", p5 != null && MallocOps.hasUnboxed5L(p5), "no mh5L");
    check("w11crit-has6", p6 != null && MallocOps.hasUnboxed6L(p6), "no mh6L");
    // Pointer results/args stay boxed: strlen takes an Addr and answers an
    // Addr-sized word through the generic path.
    Object strlenWord = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
    Object memcmpPlan =
        MallocOps.resolveDowncallPlan("memcmp", "addr,addr,word64->int32");
    check("w11crit-no-unboxed-addr",
        strlenWord != null && !MallocOps.hasUnboxed1L(strlenWord)
            && memcmpPlan != null && !MallocOps.hasUnboxed3L(memcmpPlan),
        "addr plan wrongly unboxed");
    // Non-plan and unknown symbols fall back to the boxed path everywhere.
    check("w11crit-null-no-unboxed",
        !MallocOps.hasUnboxed0L(null) && !MallocOps.hasUnboxed3L(null)
            && !MallocOps.hasUnboxed4L(null) && !MallocOps.hasUnboxed5L(null)
            && !MallocOps.hasUnboxed6L(null),
        "null plan reports unboxed");
  }

  // ---------------------------------------------------------- results, masks, void

  private static long boxed(String symbol, String sig, Object[] args) {
    Object res = MallocOps.invokeForeign(symbol, sig, args);
    if (res == null) {
      return 0L;
    }
    return ((Number) res).longValue();
  }

  private static void resultsMatchBoxed() {
    Object p0 = MallocOps.resolveDowncallPlan("getpid", "->int32");
    Object p1 = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object p2 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
    Object p3 = MallocOps.resolveDowncallPlan("lseek", "int32,int64,int32->int64");
    Object p4 = MallocOps.resolveDowncallPlan("abs", "int32,int32,int32,int32->int32");
    Object p5 =
        MallocOps.resolveDowncallPlan("abs", "int32,int32,int32,int32,int32->int32");
    Object p6 = MallocOps.resolveDowncallPlan(
        "abs", "int32,int32,int32,int32,int32,int32->int32");
    if (p0 == null || p1 == null || p2 == null || p3 == null || p4 == null
        || p5 == null || p6 == null) {
      check("w11crit-results-plans", false, "an arity plan did not resolve");
      return;
    }
    long pidBoxed = boxed("getpid", "->int32", new Object[0]);
    long pidFast = MallocOps.invokeForeignPlan0L(p0, "getpid", "->int32");
    check("w11crit-0l-getpid",
        pidBoxed > 0L && pidFast == pidBoxed, "boxed=" + pidBoxed + " fast=" + pidFast);
    long absBoxed = boxed("abs", "int32->int32", new Object[] {-12345L});
    long absFast = MallocOps.invokeForeignPlan1L(p1, "abs", "int32->int32", -12345L);
    check("w11crit-1l-abs",
        absBoxed == 12345L && absFast == 12345L, "boxed=" + absBoxed + " fast=" + absFast);
    DeviceErrno.set(0);
    long dupBoxed =
        boxed("dup2", "int32,int32->int32", new Object[] {999991L, 999992L});
    DeviceErrno.set(0);
    long dupFast = MallocOps.invokeForeignPlan2L(
        p2, "dup2", "int32,int32->int32", 999991L, 999992L);
    DeviceErrno.set(0);
    check("w11crit-2l-dup2",
        dupBoxed == -1L && dupFast == -1L, "boxed=" + dupBoxed + " fast=" + dupFast);
    DeviceErrno.set(0);
    long lseekBoxed =
        boxed("lseek", "int32,int64,int32->int64", new Object[] {-1L, 0L, 0L});
    DeviceErrno.set(0);
    long lseekFast =
        MallocOps.invokeForeignPlan3L(p3, "lseek", "int32,int64,int32->int64", -1L, 0L, 0L);
    DeviceErrno.set(0);
    check("w11crit-3l-lseek",
        lseekBoxed == -1L && lseekFast == -1L,
        "boxed=" + lseekBoxed + " fast=" + lseekFast);
    long a4b = boxed("abs", "int32,int32,int32,int32->int32",
        new Object[] {-7L, 11L, 22L, 33L});
    long a4f = MallocOps.invokeForeignPlan4L(
        p4, "abs", "int32,int32,int32,int32->int32", -7L, 11L, 22L, 33L);
    check("w11crit-4l-abs", a4b == 7L && a4f == 7L, "boxed=" + a4b + " fast=" + a4f);
    long a5b = boxed("abs", "int32,int32,int32,int32,int32->int32",
        new Object[] {-8L, 1L, 2L, 3L, 4L});
    long a5f = MallocOps.invokeForeignPlan5L(
        p5, "abs", "int32,int32,int32,int32,int32->int32", -8L, 1L, 2L, 3L, 4L);
    check("w11crit-5l-abs", a5b == 8L && a5f == 8L, "boxed=" + a5b + " fast=" + a5f);
    long a6b = boxed("abs", "int32,int32,int32,int32,int32,int32->int32",
        new Object[] {-9L, 1L, 2L, 3L, 4L, 5L});
    long a6f = MallocOps.invokeForeignPlan6L(
        p6, "abs", "int32,int32,int32,int32,int32,int32->int32",
        -9L, 1L, 2L, 3L, 4L, 5L);
    check("w11crit-6l-abs", a6b == 9L && a6f == 9L, "boxed=" + a6b + " fast=" + a6f);
    // wordResMask narrowing across the lanes.
    Object absW8 = MallocOps.resolveDowncallPlan("abs", "int32->word8");
    Object htonsW16 = MallocOps.resolveDowncallPlan("htons", "word16->word16");
    Object htonlW32 = MallocOps.resolveDowncallPlan("htonl", "word32->word32");
    Object closeI32 = MallocOps.resolveDowncallPlan("close", "int32->int32");
    Object dupW32 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->word32");
    Object lseekW32 =
        MallocOps.resolveDowncallPlan("lseek", "int32,int64,int32->word32");
    Object abs4W8 = MallocOps.resolveDowncallPlan(
        "abs", "int32,int32,int32,int32->word8");
    if (absW8 == null || htonsW16 == null || htonlW32 == null || closeI32 == null
        || dupW32 == null || lseekW32 == null || abs4W8 == null) {
      check("w11crit-masks-plans", false, "a narrowing plan did not resolve");
      return;
    }
    check("w11crit-mask-1l-word8",
        MallocOps.invokeForeignPlan1L(absW8, "abs", "int32->word8", -128L) == 0x80L,
        "word8 mismatch");
    check("w11crit-mask-1l-word16",
        MallocOps.invokeForeignPlan1L(htonsW16, "htons", "word16->word16", 0x00ffL)
            == 0xff00L,
        "word16 mismatch");
    check("w11crit-mask-1l-word32",
        MallocOps.invokeForeignPlan1L(htonlW32, "htonl", "word32->word32", 128L)
            == 0x80000000L,
        "word32 mismatch");
    DeviceErrno.set(0);
    check("w11crit-mask-1l-int32",
        MallocOps.invokeForeignPlan1L(closeI32, "close", "int32->int32", -1L) == -1L,
        "int32 sign mismatch");
    DeviceErrno.set(0);
    check("w11crit-mask-2l-word32",
        MallocOps.invokeForeignPlan2L(
                dupW32, "dup2", "int32,int32->word32", 999991L, 999992L)
            == 0xffffffffL,
        "2L word32 mismatch");
    DeviceErrno.set(0);
    check("w11crit-mask-3l-word32",
        MallocOps.invokeForeignPlan3L(
                lseekW32, "lseek", "int32,int64,int32->word32", -1L, 0L, 0L)
            == 0xffffffffL,
        "3L word32 mismatch");
    DeviceErrno.set(0);
    check("w11crit-mask-4l-word8",
        MallocOps.invokeForeignPlan4L(
                abs4W8, "abs", "int32,int32,int32,int32->word8", -128L, 0L, 0L, 0L)
            == 0x80L,
        "4L word8 mismatch");
    DeviceErrno.set(0);
    // void answers 0L on the fast path and null on the boxed path.
    Object srandVoid = MallocOps.resolveDowncallPlan("srand", "word32->void");
    check("w11crit-void-plan", srandVoid != null, "srand plan did not resolve");
    if (srandVoid != null) {
      long voidFast =
          MallocOps.invokeForeignPlan1L(srandVoid, "srand", "word32->void", 42L);
      Object voidBoxed =
          MallocOps.invokeForeign("srand", "word32->void", new Object[] {42L});
      check("w11crit-void", voidFast == 0L && voidBoxed == null,
          "fast=" + voidFast + " boxed=" + voidBoxed);
    }
    // Null plans fall back to the boxed path with identical semantics.
    check("w11crit-fallback-0l",
        MallocOps.invokeForeignPlan0L(null, "getpid", "->int32") > 0L, "0L fallback");
    check("w11crit-fallback-3l",
        MallocOps.invokeForeignPlan3L(
                null, "lseek", "int32,int64,int32->int64", -1L, 0L, 0L)
            == -1L,
        "3L fallback");
    DeviceErrno.set(0);
    check("w11crit-fallback-4l",
        MallocOps.invokeForeignPlan4L(
                null, "abs", "int32,int32,int32,int32->int32", -7L, 1L, 2L, 3L)
            == 7L,
        "4L fallback");
    check("w11crit-fallback-5l",
        MallocOps.invokeForeignPlan5L(
                null, "abs", "int32,int32,int32,int32,int32->int32",
                -8L, 1L, 2L, 3L, 4L)
            == 8L,
        "5L fallback");
    check("w11crit-fallback-6l",
        MallocOps.invokeForeignPlan6L(
                null, "abs", "int32,int32,int32,int32,int32,int32->int32",
                -9L, 1L, 2L, 3L, 4L, 5L)
            == 9L,
        "6L fallback");
    DeviceErrno.set(0);
  }

  // ---------------------------------------------------------- W11-8 (P2-5) arity 4..6 prime-weighted stubs
  //
  // Real native targets for arities 4, 5, and 6 via JDK 25
  // Linker.nativeLinker().upcallStub(...) in a confined Arena over the pure
  // static Java methods above. Every return weights EVERY parameter with a
  // distinct prime (3, 5, 7, 11, 13, 17), so swapping, dropping, or
  // narrowing any argument 0..5 changes the result. Each stub address is
  // invoked through the non-critical <dynamic> boxed path and through a
  // direct unboxed invokeExact downcall handle mirroring mh4L/mh5L/mh6L;
  // both must agree exactly with the Java reference formula.

  private static void arity456PrimeWeighted() throws Throwable {
    java.lang.foreign.Linker linker = java.lang.foreign.Linker.nativeLinker();
    try (java.lang.foreign.Arena arena = java.lang.foreign.Arena.ofConfined()) {
      // --- arity 4: (int,int,int,int)->int, primes 3/5/7/11 ---
      java.lang.invoke.MethodHandle w4 =
          java.lang.invoke.MethodHandles.lookup().findStatic(
              Wave11FfiCriticalCheck.class,
              "weightedSum4",
              java.lang.invoke.MethodType.methodType(
                  int.class, int.class, int.class, int.class, int.class));
      java.lang.foreign.FunctionDescriptor fd4 =
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT);
      java.lang.foreign.MemorySegment stub4 = linker.upcallStub(w4, fd4, arena);
      java.lang.invoke.MethodHandle dc4 =
          linker.downcallHandle(stub4, fd4);
      int[] a4sets = {-7, 11, -22, 33};
      long ref4 = a4sets[0] * 3L + a4sets[1] * 5L + a4sets[2] * 7L + a4sets[3] * 11L;
      int unboxed4 =
          (int) dc4.invokeExact(a4sets[0], a4sets[1], a4sets[2], a4sets[3]);
      Addr stubAddr4 =
          NativeSegment.borrowExternal(stub4.reinterpret(Long.MAX_VALUE)).addr(0);
      Object boxed4 =
          MallocOps.invokeForeign(
              "<dynamic>",
              "addr,int32,int32,int32,int32->int32",
              new Object[] {
                stubAddr4, (long) a4sets[0], (long) a4sets[1], (long) a4sets[2],
                (long) a4sets[3]
              });
      long boxed4L = boxed4 instanceof Number n ? n.longValue() : Long.MIN_VALUE;
      check("w11crit-prime-4l-unboxed",
          unboxed4 == (int) ref4, "unboxed=" + unboxed4 + " ref=" + ref4);
      check("w11crit-prime-4l-boxed",
          boxed4L == (int) ref4, "boxed=" + boxed4L + " ref=" + ref4);
      // Swapping two args must change the result (sensitivity proof).
      long ref4swap =
          a4sets[1] * 3L + a4sets[0] * 5L + a4sets[2] * 7L + a4sets[3] * 11L;
      check("w11crit-prime-4l-swap-sensitive",
          ref4swap != ref4, "swap did not change ref");
      int unboxed4swap =
          (int) dc4.invokeExact(a4sets[1], a4sets[0], a4sets[2], a4sets[3]);
      check("w11crit-prime-4l-swap",
          unboxed4swap == (int) ref4swap && unboxed4swap != unboxed4,
          "swap unboxed=" + unboxed4swap);

      // --- arity 5: primes 3/5/7/11/13 ---
      java.lang.invoke.MethodHandle w5 =
          java.lang.invoke.MethodHandles.lookup().findStatic(
              Wave11FfiCriticalCheck.class,
              "weightedSum5",
              java.lang.invoke.MethodType.methodType(
                  int.class, int.class, int.class, int.class, int.class, int.class));
      java.lang.foreign.FunctionDescriptor fd5 =
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT);
      java.lang.foreign.MemorySegment stub5 = linker.upcallStub(w5, fd5, arena);
      java.lang.invoke.MethodHandle dc5 =
          linker.downcallHandle(stub5, fd5);
      int[] a5sets = {-8, 1, -2, 3, -4};
      long ref5 =
          a5sets[0] * 3L + a5sets[1] * 5L + a5sets[2] * 7L + a5sets[3] * 11L
              + a5sets[4] * 13L;
      int unboxed5 =
          (int) dc5.invokeExact(a5sets[0], a5sets[1], a5sets[2], a5sets[3], a5sets[4]);
      Addr stubAddr5 =
          NativeSegment.borrowExternal(stub5.reinterpret(Long.MAX_VALUE)).addr(0);
      Object boxed5 =
          MallocOps.invokeForeign(
              "<dynamic>",
              "addr,int32,int32,int32,int32,int32->int32",
              new Object[] {
                stubAddr5, (long) a5sets[0], (long) a5sets[1], (long) a5sets[2],
                (long) a5sets[3], (long) a5sets[4]
              });
      long boxed5L = boxed5 instanceof Number n ? n.longValue() : Long.MIN_VALUE;
      check("w11crit-prime-5l-unboxed",
          unboxed5 == (int) ref5, "unboxed=" + unboxed5 + " ref=" + ref5);
      check("w11crit-prime-5l-boxed",
          boxed5L == (int) ref5, "boxed=" + boxed5L + " ref=" + ref5);
      // Dropping the last arg (zeroing a4) must change the result.
      long ref5drop =
          a5sets[0] * 3L + a5sets[1] * 5L + a5sets[2] * 7L + a5sets[3] * 11L;
      check("w11crit-prime-5l-drop-sensitive",
          ref5drop != ref5, "drop did not change ref");
      int unboxed5drop =
          (int) dc5.invokeExact(a5sets[0], a5sets[1], a5sets[2], a5sets[3], 0);
      check("w11crit-prime-5l-drop",
          unboxed5drop == (int) ref5drop && unboxed5drop != unboxed5,
          "drop unboxed=" + unboxed5drop);

      // --- arity 6: primes 3/5/7/11/13/17 ---
      java.lang.invoke.MethodHandle w6 =
          java.lang.invoke.MethodHandles.lookup().findStatic(
              Wave11FfiCriticalCheck.class,
              "weightedSum6",
              java.lang.invoke.MethodType.methodType(
                  int.class, int.class, int.class, int.class, int.class, int.class,
                  int.class));
      java.lang.foreign.FunctionDescriptor fd6 =
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_INT);
      java.lang.foreign.MemorySegment stub6 = linker.upcallStub(w6, fd6, arena);
      java.lang.invoke.MethodHandle dc6 =
          linker.downcallHandle(stub6, fd6);
      int[] a6sets = {-9, 1, -2, 3, -4, 0x105};
      long ref6 =
          a6sets[0] * 3L + a6sets[1] * 5L + a6sets[2] * 7L + a6sets[3] * 11L
              + a6sets[4] * 13L + a6sets[5] * 17L;
      int unboxed6 =
          (int) dc6.invokeExact(
              a6sets[0], a6sets[1], a6sets[2], a6sets[3], a6sets[4], a6sets[5]);
      Addr stubAddr6 =
          NativeSegment.borrowExternal(stub6.reinterpret(Long.MAX_VALUE)).addr(0);
      Object boxed6 =
          MallocOps.invokeForeign(
              "<dynamic>",
              "addr,int32,int32,int32,int32,int32,int32->int32",
              new Object[] {
                stubAddr6, (long) a6sets[0], (long) a6sets[1], (long) a6sets[2],
                (long) a6sets[3], (long) a6sets[4], (long) a6sets[5]
              });
      long boxed6L = boxed6 instanceof Number n ? n.longValue() : Long.MIN_VALUE;
      check("w11crit-prime-6l-unboxed",
          unboxed6 == (int) ref6, "unboxed=" + unboxed6 + " ref=" + ref6);
      check("w11crit-prime-6l-boxed",
          boxed6L == (int) ref6, "boxed=" + boxed6L + " ref=" + ref6);
      // Narrowing corruption check: truncating a5 (0x105 = 261 -> 5) to a byte MUST differ.
      int narrowA5 = (byte) a6sets[5];
      long ref6narrow =
          a6sets[0] * 3L + a6sets[1] * 5L + a6sets[2] * 7L + a6sets[3] * 11L
              + a6sets[4] * 13L + narrowA5 * 17L;
      check("w11crit-prime-6l-narrow-sensitive",
          a6sets[5] != narrowA5 && (int) ref6narrow != (int) ref6,
          "narrow fixture degenerate");

      // --- narrow signed: (byte,short,int,byte) sign-extension ---
      java.lang.invoke.MethodHandle wn =
          java.lang.invoke.MethodHandles.lookup().findStatic(
              Wave11FfiCriticalCheck.class,
              "weightedNarrow4",
              java.lang.invoke.MethodType.methodType(
                  int.class, byte.class, short.class, int.class, byte.class));
      java.lang.foreign.FunctionDescriptor fdn =
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_BYTE,
              java.lang.foreign.ValueLayout.JAVA_SHORT,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_BYTE);
      java.lang.foreign.MemorySegment stubN = linker.upcallStub(wn, fdn, arena);
      java.lang.invoke.MethodHandle dcN =
          linker.downcallHandle(stubN, fdn);
      byte nb0 = (byte) -128;
      short ns1 = (short) -1;
      int ni2 = 100;
      byte nb3 = (byte) -1;
      long refN = nb0 * 3L + ns1 * 5L + ni2 * 7L + nb3 * 11L;
      int unboxedN = (int) dcN.invokeExact(nb0, ns1, ni2, nb3);
      Addr stubAddrN =
          NativeSegment.borrowExternal(stubN.reinterpret(Long.MAX_VALUE)).addr(0);
      Object boxedN =
          MallocOps.invokeForeign(
              "<dynamic>",
              "addr,int8,int16,int32,int8->int32",
              new Object[] {stubAddrN, (long) nb0, (long) ns1, (long) ni2, (long) nb3});
      long boxedNL = boxedN instanceof Number n ? n.longValue() : Long.MIN_VALUE;
      check("w11crit-prime-narrow4-unboxed",
          unboxedN == (int) refN, "unboxed=" + unboxedN + " ref=" + refN);
      check("w11crit-prime-narrow4-boxed",
          boxedNL == (int) refN, "boxed=" + boxedNL + " ref=" + refN);

      // --- narrow unsigned: (char,char,int,char) zero-extension ---
      java.lang.invoke.MethodHandle wu =
          java.lang.invoke.MethodHandles.lookup().findStatic(
              Wave11FfiCriticalCheck.class,
              "weightedUnsigned4",
              java.lang.invoke.MethodType.methodType(
                  int.class, char.class, char.class, int.class, char.class));
      java.lang.foreign.FunctionDescriptor fdu =
          java.lang.foreign.FunctionDescriptor.of(
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_CHAR,
              java.lang.foreign.ValueLayout.JAVA_CHAR,
              java.lang.foreign.ValueLayout.JAVA_INT,
              java.lang.foreign.ValueLayout.JAVA_CHAR);
      java.lang.foreign.MemorySegment stubU = linker.upcallStub(wu, fdu, arena);
      java.lang.invoke.MethodHandle dcU =
          linker.downcallHandle(stubU, fdu);
      char uu0 = (char) 0xff;
      char uu1 = (char) 0x8000;
      int ui2 = 7;
      char uu3 = (char) 0xabcd;
      long refU = uu0 * 3L + uu1 * 5L + ui2 * 7L + uu3 * 11L;
      int unboxedU = (int) dcU.invokeExact(uu0, uu1, ui2, uu3);
      Addr stubAddrU =
          NativeSegment.borrowExternal(stubU.reinterpret(Long.MAX_VALUE)).addr(0);
      Object boxedU =
          MallocOps.invokeForeign(
              "<dynamic>",
              "addr,word8,word16,int32,word16->int32",
              new Object[] {
                stubAddrU, (long) uu0, (long) uu1, (long) ui2, (long) uu3
              });
      long boxedUL = boxedU instanceof Number n ? n.longValue() : Long.MIN_VALUE;
      check("w11crit-prime-unsigned4-unboxed",
          unboxedU == (int) refU, "unboxed=" + unboxedU + " ref=" + refU);
      check("w11crit-prime-unsigned4-boxed",
          boxedUL == (int) refU, "boxed=" + boxedUL + " ref=" + refU);

      // Route stubs through real MallocOps.resolveDowncallPlan + invokeForeignPlan4L/5L/6L
      // and verify embedded shadow of "abs" forces planIsCritical == false.
      java.lang.foreign.SymbolLookup testLookup =
          name ->
              switch (name) {
                case "w11_sum4" -> java.util.Optional.of(stub4);
                case "w11_sum5" -> java.util.Optional.of(stub5);
                case "w11_sum6" -> java.util.Optional.of(stub6);
                case "w11_narrow4" -> java.util.Optional.of(stubN);
                case "w11_unsigned4" -> java.util.Optional.of(stubU);
                case "abs" -> java.util.Optional.of(stub4);
                default -> java.util.Optional.empty();
              };
      MallocOps.addTestLookupForCheck(testLookup);
      try {
        Object plan4 = MallocOps.resolveDowncallPlan("w11_sum4", "int32,int32,int32,int32->int32");
        Object plan5 = MallocOps.resolveDowncallPlan("w11_sum5", "int32,int32,int32,int32,int32->int32");
        Object plan6 = MallocOps.resolveDowncallPlan("w11_sum6", "int32,int32,int32,int32,int32,int32->int32");
        Object planN = MallocOps.resolveDowncallPlan("w11_narrow4", "int8,int16,int32,int8->int32");
        Object planU = MallocOps.resolveDowncallPlan("w11_unsigned4", "word8,word16,int32,word16->int32");
        Object shadowedAbs = MallocOps.resolveDowncallPlan("abs", "int32->int32");
        check("w11crit-shadow-abs-noncritical",
            shadowedAbs != null && !MallocOps.planIsCritical(shadowedAbs),
            "shadowed abs remained critical");
        check("w11crit-prodplan-unboxed-present",
            MallocOps.hasUnboxed4L(plan4) && MallocOps.hasUnboxed5L(plan5)
                && MallocOps.hasUnboxed6L(plan6) && MallocOps.hasUnboxed4L(planN)
                && MallocOps.hasUnboxed4L(planU)
                && !MallocOps.planIsCritical(plan4) && !MallocOps.planIsCritical(plan6),
            "prod plan unboxed/critical mismatch");
        long got4 = MallocOps.invokeForeignPlan4L(plan4, "w11_sum4", "int32,int32,int32,int32->int32",
            a4sets[0], a4sets[1], a4sets[2], a4sets[3]);
        long got4s = MallocOps.invokeForeignPlan4L(plan4, "w11_sum4", "int32,int32,int32,int32->int32",
            a4sets[1], a4sets[0], a4sets[2], a4sets[3]);
        long got5 = MallocOps.invokeForeignPlan5L(plan5, "w11_sum5", "int32,int32,int32,int32,int32->int32",
            a5sets[0], a5sets[1], a5sets[2], a5sets[3], a5sets[4]);
        long got6 = MallocOps.invokeForeignPlan6L(plan6, "w11_sum6", "int32,int32,int32,int32,int32,int32->int32",
            a6sets[0], a6sets[1], a6sets[2], a6sets[3], a6sets[4], a6sets[5]);
        long gotN = MallocOps.invokeForeignPlan4L(planN, "w11_narrow4", "int8,int16,int32,int8->int32",
            0x280L /* (byte)-128 */, 0x1ffffL /* (short)-1 */, ni2, 0x3ffL /* (byte)-1 */);
        long gotU = MallocOps.invokeForeignPlan4L(planU, "w11_unsigned4", "word8,word16,int32,word16->int32",
            0x1ffL /* (word8)0xff */, 0x28000L /* (word16)0x8000 */, ui2, 0x3abcdL /* (word16)0xabcd */);
        check("w11crit-prodplan-4l", got4 == (int) ref4 && got4s == (int) ref4swap && got4 != got4s,
            "got4=" + got4 + " got4s=" + got4s);
        check("w11crit-prodplan-5l", got5 == (int) ref5, "got5=" + got5 + " ref=" + (int) ref5);
        check("w11crit-prodplan-6l", got6 == (int) ref6, "got6=" + got6 + " ref=" + (int) ref6);
        check("w11crit-prodplan-narrow4", gotN == (int) refN, "gotN=" + gotN + " ref=" + (int) refN);
        check("w11crit-prodplan-unsigned4", gotU == (int) refU, "gotU=" + gotU + " ref=" + (int) refU);
      } finally {
        MallocOps.removeTestLookupForCheck(testLookup);
      }
      Object restoredAbs = MallocOps.resolveDowncallPlan("abs", "int32->int32");
      check("w11crit-restored-abs-critical",
          restoredAbs != null && MallocOps.planIsCritical(restoredAbs),
          "restored abs not critical");
      DeviceErrno.set(0);
    }
  }

  // ---------------------------------------------------------- errno

  private static void errnoPreserved() {
    Object p0 = MallocOps.resolveDowncallPlan("getpid", "->int32");
    Object p1 = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object p4 = MallocOps.resolveDowncallPlan("abs", "int32,int32,int32,int32->int32");
    Object p6 = MallocOps.resolveDowncallPlan(
        "abs", "int32,int32,int32,int32,int32,int32->int32");
    Object llabsPlan = MallocOps.resolveDowncallPlan("llabs", "int64->int64");
    Object closePlan = MallocOps.resolveDowncallPlan("close", "int32->int32");
    if (p0 == null || p1 == null || p4 == null || p6 == null || llabsPlan == null
        || closePlan == null) {
      check("w11crit-errno-plans", false, "a plan did not resolve");
      return;
    }
    // A seeded errno round-trips through successful leaf calls on every
    // arity, including the critical unboxed path.
    DeviceErrno.set(7);
    long pid = MallocOps.invokeForeignPlan0L(p0, "getpid", "->int32");
    check("w11crit-errno-0l",
        pid > 0L && DeviceErrno.get() == 7, "pid=" + pid + " errno=" + DeviceErrno.get());
    DeviceErrno.set(7);
    long a1 = MallocOps.invokeForeignPlan1L(p1, "abs", "int32->int32", -3L);
    check("w11crit-errno-1l",
        a1 == 3L && DeviceErrno.get() == 7, "r=" + a1 + " errno=" + DeviceErrno.get());
    DeviceErrno.set(7);
    long ll = MallocOps.invokeForeignPlan1L(llabsPlan, "llabs", "int64->int64", -5L);
    check("w11crit-errno-critical-llabs",
        ll == 5L && DeviceErrno.get() == 7, "r=" + ll + " errno=" + DeviceErrno.get());
    DeviceErrno.set(7);
    long a4 = MallocOps.invokeForeignPlan4L(
        p4, "abs", "int32,int32,int32,int32->int32", -3L, 0L, 0L, 0L);
    check("w11crit-errno-4l",
        a4 == 3L && DeviceErrno.get() == 7, "r=" + a4 + " errno=" + DeviceErrno.get());
    DeviceErrno.set(7);
    long a6 = MallocOps.invokeForeignPlan6L(
        p6, "abs", "int32,int32,int32,int32,int32,int32->int32",
        -3L, 0L, 0L, 0L, 0L, 0L);
    check("w11crit-errno-6l",
        a6 == 3L && DeviceErrno.get() == 7, "r=" + a6 + " errno=" + DeviceErrno.get());
    // A failing downcall captures real C errno on the fast path too.
    DeviceErrno.set(0);
    long rc = MallocOps.invokeForeignPlan1L(closePlan, "close", "int32->int32", -1L);
    check("w11crit-errno-captured",
        rc == -1L && DeviceErrno.get() != 0,
        "rc=" + rc + " errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
    // The critical boxed path (memcmp over Addr args) preserves errno as well.
    Object memcmpPlan =
        MallocOps.resolveDowncallPlan("memcmp", "addr,addr,word64->int32");
    Addr ab = cString("abc");
    Addr abd = cString("abd");
    try {
      DeviceErrno.set(7);
      Object eq = MallocOps.invokeForeignPlan(
          memcmpPlan, "memcmp", "addr,addr,word64->int32",
          new Object[] {ab, ab, 3L});
      check("w11crit-errno-critical-memcmp",
          eq instanceof Number n && n.longValue() == 0L && DeviceErrno.get() == 7,
          "eq=" + eq + " errno=" + DeviceErrno.get());
      Object lt = MallocOps.invokeForeignPlan(
          memcmpPlan, "memcmp", "addr,addr,word64->int32",
          new Object[] {ab, abd, 3L});
      check("w11crit-memcmp-order",
          lt instanceof Number n && n.longValue() < 0L, "got " + lt);
    } finally {
      ownerOf(ab).close();
      ownerOf(abd).close();
    }
    DeviceErrno.set(0);
  }

  // ---------------------------------------------------------- callbacks stay non-critical and work

  private static void callbacksNonCriticalAndWorking() {
    check("w11crit-cb-qsort", !MallocOps.isCriticalLeafSymbol("qsort"), "qsort critical");
    check("w11crit-cb-bench",
        !MallocOps.isCriticalLeafSymbol("bench_call_cb"), "bench_call_cb critical");
    // A live upcall stub still round-trips: createAdjustor wraps a Haskell
    // closure, <dynamic> invokes it from C, and freeing releases it. This is
    // exactly the path that must never run under critical(false).
    Info answerInfo =
        Info.constructor("ghcjvm-rts:Wave11FfiCriticalCheck.answer", 0, new byte[0],
            new String[0]);
    StableTable.StablePtr hptr =
        StableTable.RUNTIME.mkPtr(new Con.W1(answerInfo, 42L));
    Addr typeAddr = cString("l");
    boolean hptrLive = true;
    try {
      Object stub =
          MallocOps.invokeForeign(
              "createAdjustor", "addr,addr,addr->addr",
              new Object[] {hptr, 0L, typeAddr});
      check("w11crit-cb-created", stub instanceof Addr, "got " + stub);
      if (stub instanceof Addr stubAddr) {
        Object stubRes =
            MallocOps.invokeForeign("<dynamic>", "addr->int64", new Object[] {stubAddr});
        check("w11crit-cb-called",
            stubRes instanceof Number n && n.longValue() == 42L, "got " + stubRes);
        Object freed =
            MallocOps.invokeForeign(
                "freeHaskellFunctionPtr", "addr->void", new Object[] {stubAddr});
        check("w11crit-cb-freed", freed == null, "got " + freed);
        hptrLive = false;
      }
    } finally {
      ownerOf(typeAddr).close();
      if (hptrLive) {
        try {
          StableTable.RUNTIME.free(hptr.id);
        } catch (RuntimeException ignored) {
        }
      }
    }
  }

  // ---------------------------------------------------------- allocation

  private static void allocation() {
    Object p0 = MallocOps.resolveDowncallPlan("getpid", "->int32");
    Object p1 = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object p2 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
    Object p3 = MallocOps.resolveDowncallPlan("lseek", "int32,int64,int32->int64");
    Object p4 = MallocOps.resolveDowncallPlan("abs", "int32,int32,int32,int32->int32");
    Object p5 =
        MallocOps.resolveDowncallPlan("abs", "int32,int32,int32,int32,int32->int32");
    Object p6 = MallocOps.resolveDowncallPlan(
        "abs", "int32,int32,int32,int32,int32,int32->int32");
    if (p0 == null || p1 == null || p2 == null || p3 == null || p4 == null
        || p5 == null || p6 == null) {
      check("w11crit-alloc-plans", false, "a plan did not resolve");
      return;
    }
    for (int i = 0; i < 5_000; i++) {
      MallocOps.invokeForeignPlan0L(p0, "getpid", "->int32");
      MallocOps.invokeForeignPlan1L(p1, "abs", "int32->int32", -12345L);
      DeviceErrno.set(0);
      MallocOps.invokeForeignPlan2L(p2, "dup2", "int32,int32->int32", 999991L, 999992L);
      DeviceErrno.set(0);
      MallocOps.invokeForeignPlan3L(
          p3, "lseek", "int32,int64,int32->int64", -1L, 0L, 0L);
      DeviceErrno.set(0);
      MallocOps.invokeForeignPlan4L(
          p4, "abs", "int32,int32,int32,int32->int32", -7L, 1L, 2L, 3L);
      MallocOps.invokeForeignPlan5L(
          p5, "abs", "int32,int32,int32,int32,int32->int32", -8L, 1L, 2L, 3L, 4L);
      MallocOps.invokeForeignPlan6L(
          p6, "abs", "int32,int32,int32,int32,int32,int32->int32",
          -9L, 1L, 2L, 3L, 4L, 5L);
    }
    DeviceErrno.set(0);
    java.lang.management.ThreadMXBean mx =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (!(mx instanceof com.sun.management.ThreadMXBean bean)
        || !bean.isThreadAllocatedMemorySupported()) {
      check("w11crit-alloc-supported", false, "allocated bytes not supported");
      return;
    }
    try {
      if (!bean.isThreadAllocatedMemoryEnabled()) {
        bean.setThreadAllocatedMemoryEnabled(true);
      }
    } catch (Throwable ignored) {
    }
    int calls = 20_000;
    check("w11crit-alloc-0l",
        allocPerCall(bean, calls, () -> MallocOps.invokeForeignPlan0L(p0, "getpid",
            "->int32"))
            <= 64.0,
        "0L allocates");
    check("w11crit-alloc-1l",
        allocPerCall(bean, calls,
                () -> MallocOps.invokeForeignPlan1L(p1, "abs", "int32->int32", -12345L))
            <= 64.0,
        "1L allocates");
    DeviceErrno.set(0);
    check("w11crit-alloc-2l",
        allocPerCall(bean, calls, () -> {
              DeviceErrno.set(0);
              return MallocOps.invokeForeignPlan2L(
                  p2, "dup2", "int32,int32->int32", 999991L, 999992L);
            })
            <= 64.0,
        "2L allocates");
    DeviceErrno.set(0);
    check("w11crit-alloc-3l",
        allocPerCall(bean, calls, () -> {
              DeviceErrno.set(0);
              return MallocOps.invokeForeignPlan3L(
                  p3, "lseek", "int32,int64,int32->int64", -1L, 0L, 0L);
            })
            <= 64.0,
        "3L allocates");
    DeviceErrno.set(0);
    check("w11crit-alloc-4l",
        allocPerCall(bean, calls,
                () -> MallocOps.invokeForeignPlan4L(p4, "abs",
                    "int32,int32,int32,int32->int32", -7L, 1L, 2L, 3L))
            <= 64.0,
        "4L allocates");
    check("w11crit-alloc-5l",
        allocPerCall(bean, calls,
                () -> MallocOps.invokeForeignPlan5L(p5, "abs",
                    "int32,int32,int32,int32,int32->int32", -8L, 1L, 2L, 3L, 4L))
            <= 64.0,
        "5L allocates");
    check("w11crit-alloc-6l",
        allocPerCall(bean, calls,
                () -> MallocOps.invokeForeignPlan6L(p6, "abs",
                    "int32,int32,int32,int32,int32,int32->int32",
                    -9L, 1L, 2L, 3L, 4L, 5L))
            <= 64.0,
        "6L allocates");
    DeviceErrno.set(0);
  }

  private interface LongCall {
    long call();
  }

  private static double allocPerCall(
      com.sun.management.ThreadMXBean bean, int calls, LongCall call) {
    long start = bean.getCurrentThreadAllocatedBytes();
    for (int i = 0; i < calls; i++) {
      call.call();
    }
    long end = bean.getCurrentThreadAllocatedBytes();
    double per = (double) (end - start) / (double) calls;
    System.out.println("ok w11crit-alloc-sample bytes/call=" + per + " calls=" + calls);
    return per;
  }

  // ---------------------------------------------------------- critical handle benchmark

  private static void criticalBenchmark() {
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object closePlan = MallocOps.resolveDowncallPlan("close", "int32->int32");
    if (absPlan == null || closePlan == null) {
      check("w11crit-bench-plans", false, "a plan did not resolve");
      return;
    }
    check("w11crit-bench-critical",
        MallocOps.planIsCritical(absPlan) && !MallocOps.planIsCritical(closePlan),
        "abs=" + MallocOps.planIsCritical(absPlan)
            + " close=" + MallocOps.planIsCritical(closePlan));
    for (int i = 0; i < 100_000; i++) {
      MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
    }
    int calls = 200_000;
    long sink = 0L;
    long start = System.nanoTime();
    for (int i = 0; i < calls; i++) {
      sink += MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
    }
    long ns = System.nanoTime() - start;
    check("w11crit-bench-correct", sink == (long) calls * 12345L, "sink=" + sink);
    System.out.println("ok w11crit-bench-critical-1l ns/op=" + ns / calls
        + " calls=" + calls);
    DeviceErrno.set(0);
  }
}
