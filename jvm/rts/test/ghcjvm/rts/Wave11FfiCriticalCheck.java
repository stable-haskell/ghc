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
 * {@code socket}); arities {@code 4..6} reuse {@code abs} with extra trailing
 * integer arguments, which the callee ignores in its argument registers on
 * every supported ABI (System V AMD64, AArch64, Windows x64) while the
 * adapter width, errno protocol, masking, and allocation behavior are
 * exercised exactly.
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

  // ---------------------------------------------------------- critical allowlist

  private static void criticalClassification() {
    // Every allowlisted pure leaf symbol is critical-eligible.
    String[] leaves = {
      "abs", "labs", "llabs", "imaxabs", "strlen", "memcmp", "memcpy", "memmove",
      "memset", "memchr", "strcmp", "strncmp", "htonl", "htons", "ntohl", "ntohs",
      "sin", "cos", "tan", "asin", "acos", "atan", "atan2", "sinh", "cosh", "tanh",
      "exp", "exp2", "expm1", "log", "log2", "log10", "log1p", "pow", "sqrt", "cbrt",
      "hypot", "ceil", "floor", "trunc", "round", "rint", "nearbyint", "fmod",
      "remainder", "copysign", "fmax", "fmin", "fdim", "fma", "ldexp", "scalbn",
      "ilogb", "logb", "erf", "erfc", "lgamma", "tgamma", "j0", "j1", "y0", "y1",
      "bench_transform", "bench_noop"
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
    check("w11crit-class-null", !MallocOps.isCriticalLeafSymbol(null), "null critical");
    check("w11crit-class-empty", !MallocOps.isCriticalLeafSymbol(""), "empty critical");
    check("w11crit-class-plan-null", !MallocOps.planIsCritical(null), "null plan critical");
  }

  // ---------------------------------------------------------- plan critical bits

  private static void planCriticalBits() {
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object llabsPlan = MallocOps.resolveDowncallPlan("llabs", "int64->int64");
    Object memcmpPlan =
        MallocOps.resolveDowncallPlan("memcmp", "addr,addr,word64->int32");
    Object strlenPlan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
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
        absPlan != null && llabsPlan != null && memcmpPlan != null
            && strlenPlan != null && closePlan != null && dupPlan != null
            && lseekPlan != null && socketPlan != null && getpidPlan != null
            && qsortPlan != null,
        "a C plan did not resolve");
    if (absPlan == null || memcmpPlan == null || closePlan == null) {
      return;
    }
    // Pure leaves keep CAPTURE_ERRNO *and* take the critical fast path.
    check("w11crit-plan-abs", MallocOps.planIsCritical(absPlan), "abs not critical");
    check("w11crit-plan-llabs",
        MallocOps.planIsCritical(llabsPlan), "llabs not critical");
    check("w11crit-plan-memcmp",
        MallocOps.planIsCritical(memcmpPlan), "memcmp not critical");
    check("w11crit-plan-strlen",
        MallocOps.planIsCritical(strlenPlan), "strlen not critical");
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
