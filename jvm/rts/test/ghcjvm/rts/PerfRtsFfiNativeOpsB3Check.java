// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS FFI bootstrap, native
 * segments, and IO/math fast-path inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface ({@code FfiDowncallBootstrap},
 * {@code Json}, {@code KeepAlive}, {@code LibcStdioOps}, {@code
 * LocaleIconvOwner}, {@code NativeAssets}, {@code NativeBootstrap},
 * {@code NativeMath}, {@code NativeOpLease}, {@code NioWait}, {@code
 * SafeIoOps}, {@code SavedTermiosStore}): cold
 * refusal/diagnostic string concatenations move out of the hot entries
 * into small cold {@code cold*} builders, over-budget bodies split below
 * 325 B ({@code Json#renderTo}, {@code Json$Parser#string}, {@code
 * NativeAssets#bindPackagedAssetsCore}, {@code
 * NativeAssets#createExclusiveDir}, {@code NativeAssets#parseIndex},
 * {@code NativeAssets$Parser#parseString}, {@code NioWait#poll}, {@code
 * SafeIoOps#submit}, {@code SafeIoOps#workerDied}), shared
 * descriptors/tables hoist to {@code static final} (FFI scalar names,
 * libc stdio descriptors, JSON/NativeAssets hex tables, hoisted index
 * key sets, the NIO signal byte), and per-call temporaries fold away
 * (indexed {@code parameterType} lane checks, unboxed lease fd lanes,
 * lazy winner lists, iterator unlink loops, thread-local drain buffers,
 * substring-free unicode escapes). Every bound/refusal check keeps its
 * exact order, class, and byte-identical message; VarHandle/JMM
 * ordering, FFM span semantics, and lock disciplines are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every
 *   method in the owned classes is {@code <= 325} bytes of bytecode,
 *   except {@code <clinit>} which the blanket skips by convention; every
 *   hot entry carries zero {@code invokedynamic} string concats);</li>
 *   <li>positive (+): JSON canonical render/parse rows, FFI adapter
 *   shape rows, lease acquire/release rows, math symbol-table rows,
 *   NIO poll/signal/close rows, KeepAlive apply rows, bootstrap
 *   unselected rows, termios slot rows, locale/iconv producer rows,
 *   asset index/sha rows, and safe-io lane-shape rows;</li>
 *   <li>negative (-): null/wrong-profile/overrun/out-of-range/closed/
 *   malformed inputs refuse fail-closed with the exact pre-B3 refusal
 *   classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose: synthetic buffers, segments, and index documents
 * only, no workload identity. Pure-profile legs (no native selection)
 * run identically in every ambient mode.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsFfiNativeOpsB3Check}. Exit nonzero on failure.
 */
public final class PerfRtsFfiNativeOpsB3Check {
  private PerfRtsFfiNativeOpsB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed = 0;

  private static void check(String name, boolean ok, String detail) {
    if (ok) {
      passed++;
      System.out.println("ok b3-" + name);
    } else {
      FAILURES.add(name);
      System.out.println("FAIL b3-" + name + ": " + detail);
    }
  }

  private static void check(String name, boolean ok) {
    check(name, ok, "");
  }

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure), "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  /** Action that may throw checked failures (JSON refusals, NIO closes). */
  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void refusesChecked(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure)
          && (cause == null
              || (failure.getMessage() != null && failure.getMessage().contains(cause))),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  private static void refusesMsg(
      String name, Class<? extends Throwable> type, String cause, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure)
          && failure.getMessage() != null && failure.getMessage().contains(cause),
          "threw " + failure);
      return;
    }
    check(name, false, "admitted");
  }

  // --- Regression: real-.class C2 budget oracle. ---

  /**
   * Hot entries: every method on the JIT-observed synchronous fast path
   * (or the link/startup path the budget pins) must carry zero {@code
   * invokedynamic} string concats (all rendering lives in the cold
   * builders and the cold sort/naming lanes). Cold {@code cold*} builders,
   * the cold sort/naming lanes ({@code sortedKeys}, {@code cacheEntryWhat},
   * {@code stagePath}), the cold {@code refuse} builder, link-time
   * binders, and record-generated methods are not hot entries; they still
   * satisfy the size bound.
   */
  private static final Set<String> HOT_ENTRIES = Set.of(
      "FfiDowncallBootstrap#bootstrapPlan0", "FfiDowncallBootstrap#bootstrapPlan1",
      "FfiDowncallBootstrap#bootstrapPlan2", "FfiDowncallBootstrap#bootstrapPlan3",
      "FfiDowncallBootstrap#bootstrapPlan4", "FfiDowncallBootstrap#bootstrapPlan5",
      "FfiDowncallBootstrap#bootstrapPlan6",
      "FfiDowncallBootstrap#planSite", "FfiDowncallBootstrap#adaptVerifiedLeaf",
      "FfiDowncallBootstrap#bootstrapIsVerifiedLeaf", "FfiDowncallBootstrap#adapterFor",
      "FfiDowncallBootstrap#unboxedAdapterFor", "FfiDowncallBootstrap#scalarAdapter",
      "FfiDowncallBootstrap#isIntegralLane", "FfiDowncallBootstrap#adapterShapeForTest",
      "Json#parse", "Json#parsePrefix", "Json#decodePrefix",
      "Json#render", "Json#renderTo", "Json#renderString", "Json#renderMap",
      "Json#compareCodePoints",
      "Json#obj", "Json#arr", "Json#str", "Json#num", "Json#bool", "Json#get",
      "Json$Parser#value", "Json$Parser#literal", "Json$Parser#number",
      "Json$Parser#string", "Json$Parser#finishString",
      "Json$Parser#isLowerHex", "Json$Parser#hexVal",
      "Json$Parser#array", "Json$Parser#object", "Json$Parser#enter", "Json$Parser#peek",
      "KeepAlive#apply", "KeepAlive#run", "KeepAlive#info",
      "LibcStdioOps#descriptor", "LibcStdioOps#selectNativeProfile",
      "LibcStdioOps#isNativeProfile", "LibcStdioOps#putchar",
      "LibcStdioOps#flushAllForProcessExit", "LibcStdioOps#handle",
      "LibcStdioOps#capturedErrno",
      "LocaleIconvOwner#localeEncodingAddr",
      "LocaleIconvOwner$PointerCells#produce", "LocaleIconvOwner$PointerCells#requirePointee",
      "LocaleIconvOwner$PointerCells#inCell", "LocaleIconvOwner$PointerCells#outCell",
      "LocaleIconvOwner$PointerCells#inPointee", "LocaleIconvOwner$PointerCells#outPointee",
      "LocaleIconvOwner$PointerCells#close",
      "NativeAssets#platformKeyOf", "NativeAssets#fileNameOf", "NativeAssets#stripPrefix",
      "NativeAssets#validateFileName", "NativeAssets#sha256Hex", "NativeAssets#isLowerHex64",
      "NativeAssets#isPlainNameChar",
      "NativeAssets#selectLayout", "NativeAssets#parseIndex", "NativeAssets#requireKeys",
      "NativeAssets#readUtf8", "NativeAssets#readBytes",
      "NativeAssets#bindPackagedAssets", "NativeAssets#bindPackagedAssetsCore",
      "NativeAssets#stageFromLazy", "NativeAssets#stageOneLazy",
      "NativeAssets#stageFromJar", "NativeAssets#stageOneJar",
      "NativeAssets#verifyStagedSha", "NativeAssets#populateDir", "NativeAssets#populateOne",
      "NativeAssets#verifyExisting", "NativeAssets#verifyWritten",
      "NativeAssets#releasePackagedAssets",
      "NativeAssets#validateParent", "NativeAssets#createExclusiveDir",
      "NativeAssets#mkdirExclusive",
      "NativeAssets#linkOrStoreCached", "NativeAssets#cachedFileForBytes",
      "NativeAssets$Parser#expectEnd", "NativeAssets$Parser#parseObject",
      "NativeAssets$Parser#parseValue", "NativeAssets$Parser#parseArray",
      "NativeAssets$Parser#parseNumber", "NativeAssets$Parser#parseString",
      "NativeAssets$Parser#appendUnicode", "NativeAssets$Parser#hexNibble",
      "NativeAssets$Parser#skipWs", "NativeAssets$Parser#peek", "NativeAssets$Parser#expect",
      "NativeBootstrap#selectNative", "NativeBootstrap#selectNativeCritical",
      "NativeBootstrap#selectNativeAuxiliary", "NativeBootstrap#isNativeSelected",
      "NativeBootstrap#selectSignalNative", "NativeBootstrap#isSignalSelected",
      "NativeMath#symbolTable", "NativeMath#isNativeProfile",
      "NativeMath#selectNativeProfile", "NativeMath#requireNativeAccess",
      "NativeMath#symbolAddress", "NativeMath#handle",
      "NativeMath#callDouble", "NativeMath#callFloat", "NativeMath#callPow",
      "NativeMath#expDouble", "NativeMath#expFloat",
      "NativeMath#expm1Double", "NativeMath#expm1Float",
      "NativeMath#logDouble", "NativeMath#logFloat",
      "NativeMath#log1pDouble", "NativeMath#log1pFloat",
      "NativeMath#powerDouble", "NativeMath#powerFloat",
      "NativeMath#sinDouble", "NativeMath#sinFloat",
      "NativeMath#cosDouble", "NativeMath#cosFloat",
      "NativeMath#tanDouble", "NativeMath#tanFloat",
      "NativeMath#asinDouble", "NativeMath#asinFloat",
      "NativeMath#acosDouble", "NativeMath#acosFloat",
      "NativeMath#atanDouble", "NativeMath#atanFloat",
      "NativeMath#sinhDouble", "NativeMath#sinhFloat",
      "NativeMath#coshDouble", "NativeMath#coshFloat",
      "NativeMath#tanhDouble", "NativeMath#tanhFloat",
      "NativeMath#asinhDouble", "NativeMath#asinhFloat",
      "NativeMath#acoshDouble", "NativeMath#acoshFloat",
      "NativeMath#atanhDouble", "NativeMath#atanhFloat",
      "NativeOpLease#acquire", "NativeOpLease#acquireSpan", "NativeOpLease#acquireCommon",
      "NativeOpLease#release", "NativeOpLease#leasedCount",
      "NativeOpLease#hasFd", "NativeOpLease#fd", "NativeOpLease#buf", "NativeOpLease#count",
      "NativeOpLease$ErrnoFailure#errno",
      "NioWait#refuseForeignCarrier", "NioWait#refuseForeign",
      "NioWait#waitReadable", "NioWait#signal", "NioWait#poll", "NioWait#selectAndPost",
      "NioWait#drainSource", "NioWait#selectNowTransport",
      "NioWait#markSettledLocked", "NioWait#selectNowCalls", "NioWait#liveWaiterCount",
      "NioWait#failClosedTransport", "NioWait#cancel", "NioWait#postWake", "NioWait#postClosed",
      "NioWait#waitEdges", "NioWait#pruneEdgeLocked",
      "NioWait#close", "NioWait#teardownLocked", "NioWait#closeInto",
      "NioWait$Registration#link", "NioWait$Registration#cancel",
      "NioWait$Registration#afterWake", "NioWait$Registration#cancelSelf",
      "NioWait$Registration#interruptibility",
      "SafeIoOps#readSafe", "SafeIoOps#writeSafe", "SafeIoOps#isReadOnlyTarget",
      "SafeIoOps#submit", "SafeIoOps#enqueueLocked",
      "SafeIoOps#hasRequest", "SafeIoOps#detach", "SafeIoOps#hasPendingFor",
      "SafeIoOps#workerDied", "SafeIoOps#settleDeathFailures",
      "SafeIoOps#runWorker", "SafeIoOps#runRequest", "SafeIoOps#complete",
      "SafeIoOps$Request#owner", "SafeIoOps$Request#fiber",
      "SafeIoOps$Request#token", "SafeIoOps$Request#lease",
      "SafeIoOps$Request#settled", "SafeIoOps$Request#trySettle",
      "SafeIoOps$SafeIoLane#link", "SafeIoOps$SafeIoLane#cancel",
      "SafeIoOps$SafeIoLane#afterWake", "SafeIoOps$SafeIoLane#interruptibility",
      "SavedTermiosStore#getSavedTermios", "SavedTermiosStore#setSavedTermios",
      "SavedTermiosStore#resetQuiescent");

  /**
   * Owned classes under the blanket {@code <= 325} B size bound.
   * {@code <clinit>} is skipped by convention (class-init tables), and
   * record-generated {@code toString}/{@code hashCode}/{@code equals} are
   * skipped via {@link #RECORD_CLASSES}.
   */
  private static final List<String> OWNED_CLASSES = List.of(
      "FfiDowncallBootstrap",
      "Json", "Json$Parser", "Json$Refused",
      "KeepAlive",
      "LibcStdioOps", "LibcStdioOps$Binding",
      "LocaleIconvOwner", "LocaleIconvOwner$PointerCells",
      "NativeAssets", "NativeAssets$Parser", "NativeAssets$Asset",
      "NativeBootstrap",
      "NativeMath", "NativeMath$Binding",
      "NativeOpLease", "NativeOpLease$ErrnoFailure",
      "NioWait", "NioWait$Registration",
      "SafeIoOps", "SafeIoOps$Request", "SafeIoOps$SafeIoLane",
      "SavedTermiosStore");

  /** Record-generated carriers whose synthesized bodies stay tiny. */
  private static final Set<String> RECORD_CLASSES = Set.of("NativeMath$LinkResult");

  private static Path classFile(String simple) throws Exception {
    URL base = PerfRtsFfiNativeOpsB3Check.class.getResource("Json.class");
    if (base == null || !"file".equals(base.getProtocol())) {
      throw new AssertionError("cannot locate real .class files (need file: cp, got " + base + ")");
    }
    Path dir = Path.of(base.toURI()).getParent();
    return dir.resolve(simple + ".class");
  }

  private static void sizeOracle() throws Exception {
    Map<String, List<String>> over = new HashMap<>();
    Map<String, List<String>> hotIndy = new HashMap<>();
    for (String simple : OWNED_CLASSES) {
      checkClass(simple, over, hotIndy);
    }
    check("budget-no-over-325B", over.isEmpty(), over.toString());
    check("budget-hot-zero-indy", hotIndy.isEmpty(), hotIndy.toString());
  }

  private static void checkClass(
      String simple, Map<String, List<String>> over,
      Map<String, List<String>> hotIndy) throws Exception {
    ClassModel cm = ClassFile.of().parse(classFile(simple));
    String owner = simple;
    for (MethodModel mm : cm.methods()) {
      String name = mm.methodName().stringValue();
      if (name.equals("<clinit>")) {
        continue;
      }
      if (RECORD_CLASSES.contains(simple)
          && (name.equals("toString") || name.equals("hashCode") || name.equals("equals"))) {
        continue;
      }
      final int[] size = {0};
      final int[] indy = {0};
      mm.code().ifPresent((CodeModel code) -> {
        for (CodeElement e : code.elementList()) {
          if (e instanceof Instruction ic) {
            size[0] += ic.sizeInBytes();
            if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
              indy[0]++;
            }
          }
        }
      });
      if (mm.code().isEmpty()) {
        continue;
      }
      String key = owner + "#" + name;
      if (size[0] > 325) {
        over.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + "=" + size[0]);
      }
      if (HOT_ENTRIES.contains(key) && indy[0] != 0) {
        hotIndy.computeIfAbsent(owner, k -> new ArrayList<>()).add(key + " indy=" + indy[0]);
      }
    }
  }

  // --- Shared fixtures. ---

  private static NativeSegment segment(long bytes) {
    return new NativeSegment(bytes);
  }

  private static byte[] utf8(String s) {
    return s.getBytes(StandardCharsets.UTF_8);
  }

  // --- Positive (+): JSON canonical rows. ---

  private static void jsonRenderRows() throws Exception {
    Map<String, Object> doc = new LinkedHashMap<>();
    doc.put("a", 1);
    doc.put("b", Boolean.TRUE);
    check("json-render-canonical", Json.render(doc).equals("{\"a\":1,\"b\":true}"));
    check("json-escape-roundtrip",
        Json.parse(utf8(Json.render("A\"B\\C\u0007"))).equals("A\"B\\C\u0007"));
    Map<String, Object> unsorted = new LinkedHashMap<>();
    unsorted.put("b", 1);
    unsorted.put("a", 2);
    check("json-sorted-render", Json.render(unsorted).equals("{\"a\":2,\"b\":1}"));
    check("json-number-limits",
        Json.parse(utf8("2147483647")).equals(2147483647)
            && Json.parse(utf8("0")).equals(0));
    check("json-compare-codepoints",
        Json.compareCodePoints("a", "b") < 0
            && Json.compareCodePoints("a", "a") == 0
            && Json.compareCodePoints("", "a") < 0
            && Json.compareCodePoints("𠀋", "z") > 0);
  }

  private static void jsonParseRows() throws Exception {
    Object v = Json.parse(utf8("{\"a\":1,\"b\":[true,\"x\"]}"));
    Map<String, Object> m = Json.obj(v, "doc");
    check("json-parse-canonical",
        Json.num(Json.get(m, "a", "doc"), "a") == 1
            && Json.bool(Json.arr(Json.get(m, "b", "doc"), "b").get(0), "b0")
            && Json.str(Json.arr(Json.get(m, "b", "doc"), "b").get(1), "b1").equals("x"));
    Map<String, Object> acc = new LinkedHashMap<>();
    acc.put("s", "v");
    check("json-accessors",
        Json.str(Json.get(Json.obj(acc, "w"), "s", "w"), "s").equals("v"));
    StringBuilder deep = new StringBuilder();
    for (int i = 0; i < 10; i++) {
      deep.append('[');
    }
    deep.append('1');
    for (int i = 0; i < 10; i++) {
      deep.append(']');
    }
    byte[] deepBytes = utf8(deep.toString());
    check("json-depth-bound",
        Json.parse(deepBytes, 32).equals(Json.parse(deepBytes, Integer.MAX_VALUE)));
  }

  private static void jsonNegativeRows() {
    refusesChecked("neg-json-trailing", Json.Refused.class, "trailing",
        () -> Json.parse(utf8("\"a\" ")));
    refusesChecked("neg-json-bom", Json.Refused.class, "byte-order mark",
        () -> Json.parse(new byte[] {(byte) 0xEF, (byte) 0xBB, (byte) 0xBF, '"', 'a', '"'}));
    StringBuilder deep10 = new StringBuilder();
    for (int i = 0; i < 10; i++) {
      deep10.append('[');
    }
    deep10.append('1');
    for (int i = 0; i < 10; i++) {
      deep10.append(']');
    }
    byte[] deepBytes = utf8(deep10.toString());
    refusesChecked("neg-json-depth", Json.Refused.class, "nesting deeper",
        () -> Json.parse(deepBytes, 8));
    refusesChecked("neg-json-bad-literal", Json.Refused.class, "bad literal",
        () -> Json.parse(utf8("tru")));
    refusesChecked("neg-json-dup-key", Json.Refused.class, "duplicate key",
        () -> Json.parse(utf8("{\"a\":1,\"a\":2}")));
    refusesChecked("neg-json-unsorted-key", Json.Refused.class, "keys not sorted",
        () -> Json.parse(utf8("{\"b\":1,\"a\":2}")));
    refusesChecked("neg-json-bad-number", Json.Refused.class, "leading zero",
        () -> Json.parse(utf8("01")));
    refusesChecked("neg-json-accessor", Json.Refused.class, "expected a number",
        () -> Json.num("x", "w"));
    refusesChecked("neg-json-missing-key", Json.Refused.class, "missing key",
        () -> Json.get(new LinkedHashMap<>(), "k", "w"));
  }

  // --- Positive (+): FFI downcall bootstrap rows. ---

  private static void ffiRows() {
    check("ffi-bootstrap-names",
        FfiDowncallBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrapPlan0")
            && FfiDowncallBootstrap.ALLOWED_BOOTSTRAPS.contains("bootstrapIsVerifiedLeaf")
            && FfiDowncallBootstrap.ALLOWED_BOOTSTRAPS.size() == 8);
    check("ffi-bootstrap-desc",
        FfiDowncallBootstrap.BOOTSTRAP_DESC.equals(
            "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;"
                + "Ljava/lang/invoke/MethodType;Ljava/lang/String;)Ljava/lang/invoke/CallSite;"));
    check("ffi-plan-shape",
        FfiDowncallBootstrap.adapterShapeForTest(
                java.lang.invoke.MethodType.methodType(long.class, long.class, long.class))
            .equals("scalar-2")
            && FfiDowncallBootstrap.adapterShapeForTest(
                java.lang.invoke.MethodType.methodType(int.class, int.class))
                .equals("scalar-1")
            && FfiDowncallBootstrap.adapterShapeForTest(
                    java.lang.invoke.MethodType.methodType(
                        float.class, float.class, float.class))
                .equals("boxed")
            && FfiDowncallBootstrap.adapterShapeForTest(
                    java.lang.invoke.MethodType.methodType(
                        long.class, long.class, long.class, long.class,
                        long.class, long.class, long.class))
                .equals("boxed"));
    check("ffi-plan-bases",
        FfiDowncallBootstrap.hasCachedBasesForTest()
            && FfiDowncallBootstrap.unboxedCachedBaseForTest(0) != null
            && FfiDowncallBootstrap.unboxedCachedBaseForTest(6) != null
            && FfiDowncallBootstrap.unboxedCachedBaseForTest(7) == null
            && FfiDowncallBootstrap.unboxedCachedBaseForTest(-1) == null);
    refusesMsg("neg-ffi-malformed", IllegalArgumentException.class, "malformed",
        () -> FfiDowncallBootstrap.bootstrapPlan0(null, null, null, null));
  }

  // --- Positive (+): native lease rows. ---

  private static void leaseRows() {
    NativeSegment seg = segment(32);
    Addr buf = Addr.nativeAddr(seg, 4);
    check("lease-leased-count", NativeOpLease.leasedCount(seg) == 0);
    NativeOpLease lease = NativeOpLease.acquire(3, buf, 8);
    try {
      check("lease-acquire-release",
          lease.buf() == buf && lease.count() == 8L && NativeOpLease.leasedCount(seg) == 1);
      check("lease-fd-lane", lease.hasFd() && lease.fd() == 3L);
    } finally {
      lease.release();
    }
    check("lease-release-idempotent", NativeOpLease.leasedCount(seg) == 0);
    lease.release();
    check("lease-release-twice", NativeOpLease.leasedCount(seg) == 0);
    NativeOpLease span = NativeOpLease.acquireSpan(buf, 8);
    try {
      check("lease-span-only",
          !span.hasFd() && span.buf() == buf && span.count() == 8L
              && NativeOpLease.leasedCount(seg) == 1);
    } finally {
      span.release();
    }
    refusesMsg("neg-lease-null", IllegalStateException.class, "null Addr",
        () -> NativeOpLease.acquire(1, null, 1));
    refusesMsg("neg-lease-profile", IllegalStateException.class, "not a NATIVE Addr",
        () -> NativeOpLease.acquire(1, Addr.pure(0L), 1));
    refusesMsg("neg-lease-overrun", IllegalStateException.class, "over segment",
        () -> NativeOpLease.acquire(1, buf, 100));
    refusesMsg("neg-lease-fd-lane", IllegalStateException.class, "int32 lane",
        () -> NativeOpLease.acquire(1L << 40, buf, 1));
    NativeOpLease spanOnly = NativeOpLease.acquireSpan(buf, 1);
    try {
      refusesMsg("neg-lease-span-fd", IllegalStateException.class, "span-only lease",
          spanOnly::fd);
    } finally {
      spanOnly.release();
    }
  }

  // --- Positive (+): native math rows. ---

  private static void mathRows() {
    check("math-symbol-table",
        NativeMath.symbolTable().size() == 34
            && NativeMath.symbolTable().get(0).equals("exp:f64:1")
            && NativeMath.symbolTable().get(33).equals("atanhf:f32:1")
            && NativeMath.symbolTable().contains("pow:f64:2")
            && NativeMath.symbolTable().contains("powf:f32:2"));
    check("math-pure-profile", !NativeMath.isNativeProfile());
    refusesMsg("neg-math-pure-facade", IllegalStateException.class, "pure profile",
        () -> NativeMath.expDouble(Double.doubleToRawLongBits(1.0)));
    refusesMsg("neg-math-pure-address", IllegalStateException.class, "pure profile",
        () -> NativeMath.symbolAddress("exp"));
  }

  // --- Positive (+): libc stdio rows. ---

  private static void stdioRows() {
    check("stdio-pure-default", !LibcStdioOps.isNativeProfile());
    refusesMsg("neg-stdio-range", IllegalStateException.class, "signed C char range",
        () -> LibcStdioOps.putchar(1000));
    refusesMsg("neg-stdio-pure", IllegalStateException.class, "native profile",
        () -> LibcStdioOps.putchar(65));
    refusesMsg("neg-stdio-flush-pure", IllegalStateException.class, "native profile",
        LibcStdioOps::flushAllForProcessExit);
  }

  // --- Positive (+): NIO wait rows. ---

  private static void nioRows() throws Exception {
    List<String> trace = new ArrayList<>();
    NioWait svc = new NioWait(trace);
    try {
      check("nio-empty-poll",
          svc.poll() == 0 && svc.selectNowCalls() == 0L && svc.liveWaiterCount() == 0
              && svc.waitEdges().isEmpty());
      svc.signal();
      check("nio-signal-poll",
          svc.poll() == 0 && svc.selectNowCalls() == 1L && svc.liveWaiterCount() == 0);
    } finally {
      svc.close();
    }
    svc.close();
    check("nio-close-idempotent", svc.poll() == 0 && svc.waitEdges().isEmpty());
    NioWait closed = new NioWait(new ArrayList<>());
    closed.close();
    refusesChecked("neg-nio-closed-wait",
        java.nio.channels.ClosedChannelException.class, null,
        () -> closed.waitReadable(null));
    NioWait open = new NioWait(new ArrayList<>());
    try {
      refusesChecked("neg-nio-null-fiber", NullPointerException.class, null,
          () -> open.waitReadable(null));
    } finally {
      open.close();
    }
  }

  // --- Positive (+): safe-io lane rows. ---

  private static void safeIoRows() {
    check("safeio-worker-shape",
        SafeIoOps.WORKERS.length == 4
            && SafeIoOps.WORKERS[0] != null
            && SafeIoOps.WORKERS[0].isDaemon()
            && SafeIoOps.WORKERS[0].getName().startsWith("safeio-"));
    check("safeio-lane-shape", SafeIoOps.CAPACITY == 64 && SafeIoOps.POOL_SIZE == 4);
    refuses("neg-safeio-null-read", NullPointerException.class,
        () -> SafeIoOps.readSafe(null, 0, Addr.pure(0L), 1));
    refuses("neg-safeio-null-write", NullPointerException.class,
        () -> SafeIoOps.writeSafe(null, 0, Addr.pure(0L), 1));
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 128, true);
    NativeSegment ro = NativeSegment.readOnlyCString(new byte[] {1});
    check("neg-safeio-readonly",
        SafeIoOps.readSafe(f, 0, Addr.nativeAddr(ro, 0), 1) == Abi.FAULT);
  }

  // --- Positive (+): KeepAlive rows. ---

  private static final class KeepAction extends Code {
    int calls;
    final Info self = Info.blockWithFormal(this, 0, Abi.FUNCTION, "b3-action", 0, 0, 1, 0, 0);

    @Override
    public int run(int label, Fiber f) {
      calls++;
      f.r[0] = "result";
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static Fiber plainFiber(int limit) {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, limit, true);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static void keepAliveRows() {
    Object kept = new Object();
    KeepAction action = new KeepAction();
    Fiber f = plainFiber(128);
    check("keepalive-apply-continue",
        KeepAlive.apply(f, kept, action.self) == Abi.CONTINUE);
    Info frame = f.topInfo();
    boolean rooted = frame.refArgs == 1 && frame.refSlots == 1;
    f.r[0] = "result";
    check("keepalive-keeper-return",
        rooted && frame.code.run(frame.label, f) == Abi.RETURN);
    Fiber small = plainFiber(2);
    check("keepalive-reserve-refusal",
        KeepAlive.apply(small, kept, action.self) == Abi.RAISE);
    Fiber bad = plainFiber(8);
    check("neg-keepalive-fault",
        KeepAlive.apply(bad, kept, new Object()) == Abi.FAULT);
  }

  // --- Positive (+): bootstrap / termios rows. ---

  private static void bootstrapRows() {
    check("bootstrap-native-unselected", !NativeBootstrap.isNativeSelected());
    check("bootstrap-signal-unselected", !NativeBootstrap.isSignalSelected());
  }

  private static void termiosRows() {
    NativeSegment seg = segment(16);
    Addr termios = Addr.nativeAddr(seg, 0);
    SavedTermiosStore.setSavedTermios(1, termios);
    check("termios-set-get", SavedTermiosStore.getSavedTermios(1) == termios);
    check("termios-out-of-range",
        SavedTermiosStore.getSavedTermios(9) == Addr.nullAddr());
    SavedTermiosStore.setSavedTermios(9, termios);
    check("termios-out-of-range-ignored",
        SavedTermiosStore.getSavedTermios(9) == Addr.nullAddr());
    SavedTermiosStore.resetQuiescent();
    check("termios-reset", SavedTermiosStore.getSavedTermios(1) == Addr.nullAddr());
  }

  // --- Positive (+): locale/iconv rows. ---

  private static void localeRows() {
    Addr enc = LocaleIconvOwner.localeEncodingAddr();
    check("locale-encoding-addr",
        enc != null && enc.profile() == Addr.Profile.NATIVE && !((NativeSegment) enc.owner).isClosed());
    NativeSegment inSeg = segment(16);
    NativeSegment outSeg = segment(16);
    Addr inAddr = Addr.nativeAddr(inSeg, 0);
    Addr outAddr = Addr.nativeAddr(outSeg, 8);
    LocaleIconvOwner.PointerCells cells =
        LocaleIconvOwner.PointerCells.produce(inAddr, outAddr);
    try {
      check("locale-pointer-cells",
          cells.inCell() != null && cells.outCell() != null
              && cells.inPointee() == inAddr && cells.outPointee() == outAddr);
    } finally {
      cells.close();
    }
    refusesMsg("neg-locale-null", IllegalStateException.class, "null Addr",
        () -> LocaleIconvOwner.PointerCells.produce(null, outAddr));
    refusesMsg("neg-locale-profile", IllegalStateException.class, "must be NATIVE",
        () -> LocaleIconvOwner.PointerCells.produce(Addr.pure(0L), Addr.pure(0L)));
  }

  // --- Positive (+): native asset index rows. ---

  private static final String B3_ZERO_SHA =
      "0000000000000000000000000000000000000000000000000000000000000000";

  private static String b3IndexJson() {
    return "{\"schema\":1,\"assets\":[{\"path\":\"native/linux-x64/libfoo.so\","
        + "\"sha256\":\"" + B3_ZERO_SHA + "\",\"role\":\"foo\"}]}";
  }

  /** Reads one package-private index-row field by reflection (test-only). */
  private static Object assetField(Object row, String field) {
    try {
      java.lang.reflect.Field f = row.getClass().getDeclaredField(field);
      f.setAccessible(true);
      return f.get(row);
    } catch (ReflectiveOperationException e) {
      throw new AssertionError(e);
    }
  }

  private static void assetsRows() {
    check("assets-sha-vector",
        NativeAssets.sha256Hex("abc".getBytes(StandardCharsets.UTF_8)).equals(
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"));
    check("assets-hex64-rows",
        NativeAssets.isLowerHex64(B3_ZERO_SHA)
            && NativeAssets.isLowerHex64("0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef")
            && !NativeAssets.isLowerHex64("abc")
            && !NativeAssets.isLowerHex64(null)
            && !NativeAssets.isLowerHex64(B3_ZERO_SHA.substring(0, 63))
            && !NativeAssets.isLowerHex64(
                "ABCDEFABCDEFABCDEFABCDEFABCDEFABCDEFABCDEFABCDEFABCDEFABCDEFABCD")
            && !NativeAssets.isLowerHex64(B3_ZERO_SHA + "0"));
    List<?> rows = NativeAssets.parseIndex(b3IndexJson());
    check("assets-parse-index",
        rows.size() == 1
            && assetField(rows.get(0), "path").equals("native/linux-x64/libfoo.so")
            && assetField(rows.get(0), "role").equals("foo")
            && assetField(rows.get(0), "sha256").equals(B3_ZERO_SHA));
    refusesMsg("neg-assets-bad-schema", IllegalStateException.class, "unknown schema",
        () -> NativeAssets.parseIndex("{\"schema\":2,\"assets\":[]}"));
    refusesMsg("neg-assets-unknown-key", IllegalStateException.class, "unknown key",
        () -> NativeAssets.parseIndex("{\"schema\":1,\"assets\":[],\"zzz\":1}"));
    refusesMsg("neg-assets-bad-sha", IllegalStateException.class, "not 64 lowercase hex",
        () -> NativeAssets.parseIndex(
            "{\"schema\":1,\"assets\":[{\"path\":\"native/linux-x64/libfoo.so\","
                + "\"sha256\":\"xyz\",\"role\":\"foo\"}]}"));
    refusesMsg("neg-assets-empty-role", IllegalStateException.class, "role is empty",
        () -> NativeAssets.parseIndex(
            "{\"schema\":1,\"assets\":[{\"path\":\"native/linux-x64/libfoo.so\","
                + "\"sha256\":\"" + B3_ZERO_SHA + "\",\"role\":\"\"}]}"));
    refusesMsg("neg-assets-trailing", IllegalStateException.class, "trailing bytes",
        () -> NativeAssets.parseIndex(b3IndexJson() + "x"));
    refusesMsg("neg-assets-bad-escape", IllegalStateException.class, "bad escape",
        () -> NativeAssets.parseIndex("{\"schema\":1,\"assets\":[],\"x\":\"\\q\"}"));
  }

  private static void run() throws Exception {
    sizeOracle();
    jsonRenderRows();
    jsonParseRows();
    jsonNegativeRows();
    ffiRows();
    leaseRows();
    mathRows();
    stdioRows();
    nioRows();
    safeIoRows();
    keepAliveRows();
    bootstrapRows();
    termiosRows();
    localeRows();
    assetsRows();
    System.out.println("b3-ff nativeops checks done passed=" + passed);
    if (!FAILURES.isEmpty()) {
      System.out.println("FAILURES: " + FAILURES);
      System.exit(1);
    }
  }

  public static void main(String[] args) throws Exception {
    run();
  }
}
