// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;

/**
 * WT-8-5: precomputed static-symbol classification in {@link MallocOps}
 * {@code DowncallPlan}.
 *
 * <p>Covers the plan-time {@code boundSymbol}/{@code cleanSymbol}/
 * {@code fdOrdering} fields, the bound-symbol fast paths in {@link
 * MallocOps#invokeForeignPlan}, {@link MallocOps#invokeForeignPlan1L}, and
 * {@link MallocOps#invokeForeignPlan2L} (zero per-call normalization or
 * collection allocation), and the conservative fallback when the call-site
 * symbol differs from the bound symbol. All FFI invariants hold on both
 * paths: exact errno publish/capture, pre-call C-stdio flush on fd-ordering
 * symbols, pre- AND post-call C-stdio dirty marks, {@code wordResMask}
 * zero-extension, and identical results/masks.
 *
 * <p>Run with {@code --enable-native-access=ALL-UNNAMED} like the other RTS
 * FFI checks. Output contract: every line printed by {@link #run} starts
 * with {@code ok } on success; a failure prints {@code FAIL ...} and {@link
 * #run} returns nonzero.
 */
public final class Wave8FfiPlanCheck {
  private Wave8FfiPlanCheck() {}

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
      classification();
    } catch (Throwable t) {
      check("w8plan-classification-ran", false, t.toString());
    }
    try {
      resultsIdentical();
    } catch (Throwable t) {
      check("w8plan-results-ran", false, t.toString());
    }
    try {
      fallbackAccuracy();
    } catch (Throwable t) {
      check("w8plan-fallback-ran", false, t.toString());
    }
    try {
      errnoStdio();
    } catch (Throwable t) {
      check("w8plan-errno-ran", false, t.toString());
    }
    try {
      carrierCosts();
    } catch (Throwable t) {
      check("w8plan-carriers-ran", false, t.toString());
    }
    try {
      allocationAndLatency();
    } catch (Throwable t) {
      check("w8plan-perf-ran", false, t.toString());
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
    byte[] bytes = (text + "\0").getBytes(StandardCharsets.UTF_8);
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

  private static long flushCalls() throws Exception {
    Field f = MallocOps.class.getDeclaredField("cStdioFlushCalls");
    f.setAccessible(true);
    return f.getLong(null);
  }

  private static void drainStdio() {
    MallocOps.flushCStdioIfNeeded();
  }

  // ---------------------------------------------------------- plan-time classification

  private static void classification() {
    Object writePlan =
        MallocOps.resolveDowncallPlan("write", "int32,addr,word64->word64");
    Object readPlan =
        MallocOps.resolveDowncallPlan("read", "int32,addr,word64->word64");
    Object closePlan = MallocOps.resolveDowncallPlan("close", "int32->int32");
    Object dupPlan = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
    Object ftruncatePlan =
        MallocOps.resolveDowncallPlan("ftruncate", "int32,int64->int32");
    Object htruncatePlan =
        MallocOps.resolveDowncallPlan("__hscore_ftruncate", "int32,int64->int32");
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object strlenPlan = MallocOps.resolveDowncallPlan("strlen", "addr->word64");
    Object openPlan =
        MallocOps.resolveDowncallPlan("open", "addr,int32->int32");
    Object hopenPlan =
        MallocOps.resolveDowncallPlan("__hscore_open", "addr,int32->int32");
    Object hfstatPlan =
        MallocOps.resolveDowncallPlan("__hscore_fstat", "int32,addr->int32");
    check("w8plan-class-resolved",
        writePlan != null && readPlan != null && closePlan != null && dupPlan != null
            && ftruncatePlan != null && htruncatePlan != null && absPlan != null
            && strlenPlan != null && openPlan != null && hopenPlan != null
            && hfstatPlan != null,
        "a static C plan did not resolve");
    if (writePlan == null || absPlan == null || hopenPlan == null) {
      return;
    }
    // Fd-ordering symbols precompute true; pure C symbols precompute false.
    check("w8plan-class-fd-write", MallocOps.planFdOrdering(writePlan), "false");
    check("w8plan-class-fd-read", MallocOps.planFdOrdering(readPlan), "false");
    check("w8plan-class-fd-close", MallocOps.planFdOrdering(closePlan), "false");
    check("w8plan-class-fd-dup2", MallocOps.planFdOrdering(dupPlan), "false");
    check("w8plan-class-fd-ftruncate",
        MallocOps.planFdOrdering(ftruncatePlan), "false");
    check("w8plan-class-fd-hftruncate",
        MallocOps.planFdOrdering(htruncatePlan), "false");
    check("w8plan-class-pure-abs", !MallocOps.planFdOrdering(absPlan), "true");
    check("w8plan-class-pure-strlen", !MallocOps.planFdOrdering(strlenPlan), "true");
    check("w8plan-class-pure-open", !MallocOps.planFdOrdering(openPlan), "true");
    // open(2) is not a P2-3 fd-ordering op: __hscore_open classifies false,
    // exactly like the per-call isFdOrderingSymbol it replaces.
    check("w8plan-class-hopen-false",
        !MallocOps.planFdOrdering(hopenPlan), "expected false, got true");
    check("w8plan-class-hopen-matches-fallback",
        MallocOps.planFdOrdering(hopenPlan) == isFdOrdering("__hscore_open"),
        "plan bit diverges from isFdOrderingSymbol");
    // Bound/clean symbols: post-rename values, computed once.
    check("w8plan-class-bound-close",
        "close".equals(MallocOps.planBoundSymbol(closePlan)),
        "got " + MallocOps.planBoundSymbol(closePlan));
    check("w8plan-class-clean-close",
        "close".equals(MallocOps.planCleanSymbol(closePlan)),
        "got " + MallocOps.planCleanSymbol(closePlan));
    check("w8plan-class-bound-hopen",
        "open".equals(MallocOps.planBoundSymbol(hopenPlan)),
        "got " + MallocOps.planBoundSymbol(hopenPlan));
    check("w8plan-class-clean-hopen",
        "open".equals(MallocOps.planCleanSymbol(hopenPlan)),
        "got " + MallocOps.planCleanSymbol(hopenPlan));
    check("w8plan-class-bound-hfstat",
        "fstat".equals(MallocOps.planBoundSymbol(hfstatPlan)),
        "got " + MallocOps.planBoundSymbol(hfstatPlan));
    // The __hscore_open rename shares the cached open plan (existing
    // contract); the shared plan stays bound to the post-rename symbol, so
    // an "__hscore_open" call-site symbol takes the conservative fallback.
    check("w8plan-class-hopen-shared", hopenPlan == openPlan, "plans differ");
    check("w8plan-class-null-plan",
        MallocOps.planBoundSymbol(null) == null
            && MallocOps.planCleanSymbol(null) == null
            && !MallocOps.planFdOrdering(null),
        "non-plan classification leaked");
    check("w8plan-class-dynamic-null",
        MallocOps.resolveDowncallPlan("<dynamic>", "addr->int32") == null,
        "got a plan");
    check("w8plan-class-null-args",
        MallocOps.resolveDowncallPlan(null, "int32->int32") == null
            && MallocOps.resolveDowncallPlan("abs", null) == null,
        "got a plan");
    check("w8plan-class-unknown-null",
        MallocOps.resolveDowncallPlan("ghcjvm_no_such_symbol_zz", "int32->int32")
            == null,
        "got a plan");
  }

  private static boolean isFdOrdering(String sym) {
    try {
      Method m =
          MallocOps.class.getDeclaredMethod("isFdOrderingSymbol", String.class);
      m.setAccessible(true);
      return (boolean) m.invoke(null, sym);
    } catch (ReflectiveOperationException e) {
      throw new IllegalStateException(e);
    }
  }

  // ---------------------------------------------------------- identical results and masks

  private static void resultsIdentical() {
    // 1L zero-extension boundaries through the bound-symbol fast path.
    Object absW8 = MallocOps.resolveDowncallPlan("abs", "int32->word8");
    Object htonsP = MallocOps.resolveDowncallPlan("htons", "word16->word16");
    Object htonlP = MallocOps.resolveDowncallPlan("htonl", "word32->word32");
    Object absW64 = MallocOps.resolveDowncallPlan("abs", "int32->word64");
    Object srandVoid = MallocOps.resolveDowncallPlan("srand", "word32->void");
    check("w8plan-masks-plans",
        absW8 != null && htonsP != null && htonlP != null && absW64 != null
            && srandVoid != null,
        "a mask plan did not resolve");
    if (absW8 == null || htonsP == null || htonlP == null || srandVoid == null) {
      return;
    }
    check("w8plan-1l-word8",
        MallocOps.invokeForeignPlan1L(absW8, "abs", "int32->word8", -128L) == 0x80L,
        "word8 mismatch");
    check("w8plan-1l-word16",
        MallocOps.invokeForeignPlan1L(htonsP, "htons", "word16->word16", 0x00ffL)
            == 0xff00L,
        "word16 mismatch");
    check("w8plan-1l-word32",
        MallocOps.invokeForeignPlan1L(htonlP, "htonl", "word32->word32", 128L)
            == 0x80000000L,
        "word32 mismatch");
    check("w8plan-1l-word64",
        MallocOps.invokeForeignPlan1L(absW64, "abs", "int32->word64", -12345L)
            == 12345L,
        "word64 mismatch");
    check("w8plan-1l-void",
        MallocOps.invokeForeignPlan1L(srandVoid, "srand", "word32->void", 42L) == 0L,
        "void must answer 0L");
    // 2L boundaries through the bound-symbol fast path.
    Object dupW8 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->word8");
    Object dupW32 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->word32");
    Object dupI32 = MallocOps.resolveDowncallPlan("dup2", "int32,int32->int32");
    if (dupW8 == null || dupW32 == null || dupI32 == null) {
      check("w8plan-2l-plans", false, "a 2L plan did not resolve");
      return;
    }
    DeviceErrno.set(0);
    check("w8plan-2l-word8",
        MallocOps.invokeForeignPlan2L(dupW8, "dup2", "int32,int32->word8", 999991L,
                999992L)
            == 0xffL,
        "2L word8 mismatch");
    DeviceErrno.set(0);
    check("w8plan-2l-word32",
        MallocOps.invokeForeignPlan2L(dupW32, "dup2", "int32,int32->word32", 999991L,
                999992L)
            == 0xffffffffL,
        "2L word32 mismatch");
    DeviceErrno.set(0);
    check("w8plan-2l-int32",
        MallocOps.invokeForeignPlan2L(dupI32, "dup2", "int32,int32->int32", 999991L,
                999992L)
            == -1L,
        "2L int32 mismatch");
    DeviceErrno.set(0);
    // Boxed plan path answers identically to the direct downcall.
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object viaInvoke =
        MallocOps.invokeForeign("abs", "int32->int32", new Object[] {-12345L});
    Object viaPlan = MallocOps.invokeForeignPlan(
        absPlan, "abs", "int32->int32", new Object[] {-12345L});
    check("w8plan-boxed-identical",
        viaPlan instanceof Number n && viaInvoke instanceof Number m
            && n.longValue() == 12345L && m.longValue() == 12345L,
        "invoke=" + viaInvoke + " plan=" + viaPlan);
    Addr hello = cString("hello");
    try {
      Object lenPlan = MallocOps.invokeForeignPlan(
          MallocOps.resolveDowncallPlan("strlen", "addr->word64"),
          "strlen",
          "addr->word64",
          new Object[] {hello});
      check("w8plan-boxed-strlen",
          lenPlan instanceof Number n && n.longValue() == 5L, "got " + lenPlan);
    } finally {
      ownerOf(hello).close();
    }
    // Null plan falls back to the boxed path with identical semantics.
    Object fb = MallocOps.invokeForeignPlan(
        null, "abs", "int32->int32", new Object[] {-7L});
    check("w8plan-null-plan-fallback",
        fb instanceof Number n && n.longValue() == 7L, "got " + fb);
    long fb1L =
        MallocOps.invokeForeignPlan1L(null, "abs", "int32->int32", -7L);
    check("w8plan-null-plan-1l", fb1L == 7L, "got " + fb1L);
  }

  // ---------------------------------------------------------- fallback accuracy

  private static void fallbackAccuracy() {
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("w8plan-fallback-plan", absPlan != null, "abs plan did not resolve");
    if (absPlan == null) {
      return;
    }
    // A content-equal but non-identical symbol takes the equals leg and
    // answers identically to the bound (reference-equal) symbol.
    String dynamicAbs = new String("abs");
    check("w8plan-fallback-not-identical", dynamicAbs != "abs", "interned?");
    long bound = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -999L);
    long viaEquals = MallocOps.invokeForeignPlan1L(
        absPlan, dynamicAbs, "int32->int32", -999L);
    check("w8plan-fallback-equals-leg",
        bound == 999L && viaEquals == 999L, bound + "/" + viaEquals);
    Object boundBoxed = MallocOps.invokeForeignPlan(
        absPlan, "abs", "int32->int32", new Object[] {-999L});
    Object equalsBoxed = MallocOps.invokeForeignPlan(
        absPlan, dynamicAbs, "int32->int32", new Object[] {-999L});
    check("w8plan-fallback-boxed-equals-leg",
        boundBoxed instanceof Number b && equalsBoxed instanceof Number e
            && b.longValue() == 999L && e.longValue() == 999L,
        boundBoxed + "/" + equalsBoxed);
    // A genuinely different symbol keeps the plan's handle (abs) while the
    // per-call classification recomputes: the answer still matches abs.
    Object viaOther = MallocOps.invokeForeignPlan(
        absPlan, "labs", "int32->int32", new Object[] {-5L});
    check("w8plan-fallback-other-symbol",
        viaOther instanceof Number n && n.longValue() == 5L, "got " + viaOther);
    // Whitespace-decorated symbols normalize identically through fallback.
    Object viaSpaced = MallocOps.invokeForeignPlan(
        absPlan, " abs ", "int32->int32", new Object[] {-6L});
    check("w8plan-fallback-spaced-symbol",
        viaSpaced instanceof Number n && n.longValue() == 6L, "got " + viaSpaced);
    // The __hscore_open rename still resolves through the fallback path:
    // the shared plan is bound to "open", so "__hscore_open" recomputes.
    Addr missing = cString("/ghcjvm-w8plan-missing/x");
    try {
      Object hopenPlan =
          MallocOps.resolveDowncallPlan("__hscore_open", "addr,int32,int32->int32");
      DeviceErrno.set(0);
      Object rcFallback = MallocOps.invokeForeignPlan(hopenPlan, "__hscore_open",
          "addr,int32,int32->int32", new Object[] {missing, 0L, 0L});
      int errFallback = DeviceErrno.get();
      DeviceErrno.set(0);
      Object rcBound = MallocOps.invokeForeignPlan(
          hopenPlan, "open", "addr,int32,int32->int32",
          new Object[] {missing, 0L, 0L});
      int errBound = DeviceErrno.get();
      DeviceErrno.set(0);
      check("w8plan-fallback-hopen",
        rcFallback instanceof Number f && f.longValue() == -1L && errFallback == 2
            && rcBound instanceof Number c && c.longValue() == -1L && errBound == 2,
        "fallback=" + rcFallback + "/" + errFallback
            + " bound=" + rcBound + "/" + errBound);
    } finally {
      ownerOf(missing).close();
    }
  }

  // ---------------------------------------------------------- errno and C-stdio invariants

  private static void errnoStdio() throws Exception {
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    Object closePlan = MallocOps.resolveDowncallPlan("close", "int32->int32");
    Object closeI8 = MallocOps.resolveDowncallPlan("close", "int32->int8");
    if (absPlan == null || closePlan == null || closeI8 == null) {
      check("w8plan-stdio-plans", false, "a plan did not resolve");
      return;
    }
    // Seeded errno round-trips through a downcall that leaves errno alone:
    // the pre-call seed reaches native errno and the capture republishes it.
    DeviceErrno.set(7);
    long r = MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -3L);
    check("w8plan-errno-seed-roundtrip",
        r == 3L && DeviceErrno.get() == 7, "r=" + r + " errno=" + DeviceErrno.get());
    // A failing downcall captures C errno and publishes it to DeviceErrno.
    DeviceErrno.set(0);
    long rc =
        MallocOps.invokeForeignPlan1L(closePlan, "close", "int32->int32", -1L);
    check("w8plan-errno-captured",
        rc == -1L && DeviceErrno.get() != 0, "rc=" + rc + " errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
    Object rcBoxed = MallocOps.invokeForeignPlan(
        closePlan, "close", "int32->int32", new Object[] {-1L});
    check("w8plan-errno-captured-boxed",
        rcBoxed instanceof Number n && n.longValue() == -1L && DeviceErrno.get() != 0,
        "rc=" + rcBoxed + " errno=" + DeviceErrno.get());
    DeviceErrno.set(0);
    // Pre- AND post-call dirty marks: a clean cell is dirty after a
    // non-fd plan downcall (no flush in between to clear it).
    drainStdio();
    check("w8plan-stdio-drained", !MallocOps.isCStdioDirty(), "still dirty");
    MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -3L);
    check("w8plan-stdio-marked", MallocOps.isCStdioDirty(), "mark missing");
    // An fd-ordering plan downcall flushes exactly once before running.
    MallocOps.markCStdioDirty();
    long flush0 = flushCalls();
    DeviceErrno.set(0);
    long rcFd =
        MallocOps.invokeForeignPlan1L(closeI8, "close", "int32->int8", -1L);
    long flush1 = flushCalls();
    DeviceErrno.set(0);
    check("w8plan-stdio-fd-flushed-once",
        rcFd == -1L && flush1 == flush0 + 1,
        "rc=" + rcFd + " flushes=" + (flush1 - flush0));
    // A pure plan downcall never flushes.
    drainStdio();
    MallocOps.markCStdioDirty();
    long flush2 = flushCalls();
    MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -3L);
    long flush3 = flushCalls();
    check("w8plan-stdio-pure-no-flush", flush3 == flush2,
        "flushes=" + (flush3 - flush2));
    drainStdio();
    // The fallback path consults the per-call classification: an
    // fd-ordering symbol on a pure plan still flushes exactly once, while
    // the bound pure symbol does not flush.
    MallocOps.markCStdioDirty();
    long flush4 = flushCalls();
    MallocOps.invokeForeignPlan1L(absPlan, "close", "int32->int32", -12345L);
    long flush5 = flushCalls();
    check("w8plan-stdio-fallback-fd-flushes", flush5 == flush4 + 1,
        "flushes=" + (flush5 - flush4));
    MallocOps.markCStdioDirty();
    long flush6 = flushCalls();
    MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
    long flush7 = flushCalls();
    check("w8plan-stdio-bound-pure-no-flush", flush7 == flush6,
        "flushes=" + (flush7 - flush6));
    drainStdio();
  }

  // ---------------------------------------------------------- errno-carrier micro-costs

  private static void carrierCosts() throws Exception {
    // (b) Per-call cost of the errno capture carriers. These stay as-is:
    // CAPTURE_STATE_SEGMENT is thread-confined native memory for the F4
    // capture state and DeviceErrno is the per-fiber errno cell; merging
    // them into one ThreadLocal would couple the device-shim errno
    // contract (read by many non-FFI call sites) to FFI capture state.
    for (int i = 0; i < 200_000; i++) {
      DeviceErrno.get();
    }
    long start = System.nanoTime();
    for (int i = 0; i < 1_000_000; i++) {
      DeviceErrno.get();
    }
    long deviceNs = System.nanoTime() - start;
    System.out.println("ok w8plan-cost-device-errno ns/op="
        + deviceNs / 1_000_000L + " calls=1000000");
    Field segField =
        MallocOps.class.getDeclaredField("CAPTURE_STATE_SEGMENT");
    segField.setAccessible(true);
    @SuppressWarnings("unchecked")
    ThreadLocal<java.lang.foreign.MemorySegment> segTl =
        (ThreadLocal<java.lang.foreign.MemorySegment>) segField.get(null);
    for (int i = 0; i < 200_000; i++) {
      segTl.get();
    }
    start = System.nanoTime();
    for (int i = 0; i < 1_000_000; i++) {
      segTl.get();
    }
    long segNs = System.nanoTime() - start;
    System.out.println("ok w8plan-cost-capture-segment ns/op="
        + segNs / 1_000_000L + " calls=1000000");
    // (c) Per-call cost of publishing native errno. Unconditional
    // (including zero) by INV-FFI: the native cell must mirror the Haskell
    // cell after every set, so no skip-when-zero shortcut is taken.
    Method setNative = MallocOps.class.getDeclaredMethod("setNativeErrno", int.class);
    setNative.setAccessible(true);
    for (int i = 0; i < 200_000; i++) {
      setNative.invoke(null, 0);
    }
    start = System.nanoTime();
    for (int i = 0; i < 1_000_000; i++) {
      setNative.invoke(null, 0);
    }
    long setNs = System.nanoTime() - start;
    System.out.println("ok w8plan-cost-set-native-errno ns/op="
        + setNs / 1_000_000L + " calls=1000000");
    check("w8plan-carriers-ran", true, null);
  }

  // ---------------------------------------------------------- latency and allocation

  private static void allocationAndLatency() {
    Object absPlan = MallocOps.resolveDowncallPlan("abs", "int32->int32");
    check("w8plan-perf-plan", absPlan != null, "abs plan did not resolve");
    if (absPlan == null) {
      return;
    }
    // Warm both legs equally: the bound fast path and the fallback leg
    // (a non-equal symbol recomputes cleanSymbolName + isFdOrderingSymbol
    // per call, exactly the pre-optimization work).
    for (int i = 0; i < 100_000; i++) {
      MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
      MallocOps.invokeForeignPlan1L(absPlan, "abs ", "int32->int32", -12345L);
    }
    long sink = 0L;
    long start = System.nanoTime();
    for (int i = 0; i < 100_000; i++) {
      sink +=
          MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
    }
    long boundNs = System.nanoTime() - start;
    long sink2 = 0L;
    start = System.nanoTime();
    for (int i = 0; i < 100_000; i++) {
      sink2 +=
          MallocOps.invokeForeignPlan1L(absPlan, "abs ", "int32->int32", -12345L);
    }
    long fallbackNs = System.nanoTime() - start;
    check("w8plan-perf-correct",
        sink == 100_000L * 12345L && sink2 == 100_000L * 12345L,
        "sink=" + sink + " sink2=" + sink2);
    System.out.println("ok w8plan-perf-1l bound-ns/op=" + boundNs / 100_000L
        + " fallback-ns/op=" + fallbackNs / 100_000L + " calls=100000");
    // Allocation: the bound leg must stay near zero (no per-call
    // normalization or collection allocation); the fallback leg shows the
    // removed per-call cost.
    java.lang.management.ThreadMXBean mx =
        java.lang.management.ManagementFactory.getThreadMXBean();
    if (!(mx instanceof com.sun.management.ThreadMXBean bean)
        || !bean.isThreadAllocatedMemorySupported()) {
      check("w8plan-perf-alloc", false, "allocated bytes not supported");
      return;
    }
    try {
      if (!bean.isThreadAllocatedMemoryEnabled()) {
        bean.setThreadAllocatedMemoryEnabled(true);
      }
    } catch (Throwable ignored) {
    }
    long a0 = bean.getCurrentThreadAllocatedBytes();
    for (int i = 0; i < 100_000; i++) {
      MallocOps.invokeForeignPlan1L(absPlan, "abs", "int32->int32", -12345L);
    }
    long a1 = bean.getCurrentThreadAllocatedBytes();
    long b0 = bean.getCurrentThreadAllocatedBytes();
    for (int i = 0; i < 100_000; i++) {
      MallocOps.invokeForeignPlan1L(absPlan, "abs ", "int32->int32", -12345L);
    }
    long b1 = bean.getCurrentThreadAllocatedBytes();
    double boundBytes = (double) (a1 - a0) / 100_000.0;
    double fallbackBytes = (double) (b1 - b0) / 100_000.0;
    System.out.println("ok w8plan-perf-alloc bound-bytes/call=" + boundBytes
        + " fallback-bytes/call=" + fallbackBytes);
    check("w8plan-perf-alloc-near-zero", boundBytes <= 64.0,
        "bytes/call=" + boundBytes);
    DeviceErrno.set(0);
  }
}
