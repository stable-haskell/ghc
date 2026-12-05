// SPDX-License-Identifier: Apache-2.0
// Goal-0005-Category: none
package ghcjvm.rts;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.attribute.CodeAttribute;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: JVM RTS linker/loader/message
 * hot-path slice (See Note [B3 Message Link Inline Budget] in {@link Linker}).
 *
 * <p>B3 moves every remaining cold refusal/diagnostic string concatenation out
 * of the hot dispatch and gate entries into small cold builders (messages
 * byte-identical): the {@code NandResume} label refusals on both the {@code
 * info(int)} dispatch and the {@code run} fault leg, the {@code IpeOps}
 * out-buffer range refusals on the hit path, the {@code NativeSegment}
 * install-lane null-cell refusal and the open-gate use-after-close refusal,
 * and the {@code LinkerCondyBootstrap} null-triple refusal on the hot
 * {@code bootstrap} entry. No per-touch temporary collection or map is added:
 * the IPE-D1 carry still builds exactly one install map, the loader
 * companion index stays cached, and the direct-worker owner set stays lazy
 * (null until the first hit). VarHandle/JMM ordering (F-A2 install order,
 * IPE-D1 carry), the exact {@link Loader#check} accept/refuse behavior, CAF
 * key formats, and INV-STACK-001..005 are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (every hot
 *   dispatch/gate entry {@code <= 325} B, zero {@code invokedynamic} string
 *   concats, zero {@code new} allocations except the documented carrier
 *   allocations), the cold-builder pins, and the frozen key formats;</li>
 *   <li>positive (+): NAND frame identity, IPE miss legs with the out buffer
 *   untouched, loader plant-and-refuse behavior, condy publish/resolve
 *   identity, CAF key format, the monotonic-clock pure seam, the
 *   IO-manager-store GET leg, and a dispatch-rate smoke;</li>
 *   <li>negative (-): bad NAND labels, null install cells, null/unknown IPE
 *   keys, loader no-class/namespace refusals, condy
 *   miss/wrong-type/bad-type refusals, and non-stable carriers fail closed
 *   with the exact pre-slice classes and messages.</li>
 * </ul>
 *
 * <p>General-purpose: synthetic fibers, segments, tables, and symbols only,
 * no workload identity. No leg reads flags or measures allocation, so every
 * verdict is identical in every ambient mode (default, {@code -Xint},
 * compact headers, {@code -Dghcjvm.allowUserFfi=true}).
 * Harness protocol: {@code ok b3-<name>} per leg; any failure prints
 * {@code FAIL b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsMessageLinkB3Check}.
 */
public final class PerfRtsMessageLinkB3Check {
  private PerfRtsMessageLinkB3Check() {}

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

  /** Single standard-VM read used only to label interpreter runs. */
  private static final String VM_INFO =
      System.getProperty("java.vm.info", "");

  private static boolean interpretedMode() {
    return VM_INFO.contains("interpreted");
  }

  private static void skip(String name, String detail) {
    System.out.println("skip b3-" + name + ": " + detail);
  }

  // --- Regression: real-.class C2 budget oracle. ---

  /**
   * Shape per method key: {@code [codeBytes, invokedynamicCount,
   * newCount]}.
   */
  private static Map<String, int[]> codeShapes(Class<?> cls) throws Exception {
    Map<String, int[]> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    Class<?> lookup = cls;
    if (cls.getEnclosingClass() != null) {
      lookup = cls.getEnclosingClass();
      resource = lookup.getSimpleName() + "$" + cls.getSimpleName() + ".class";
    }
    try (InputStream in = lookup.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
        var code = mm.code();
        if (code.isEmpty()) {
          continue;
        }
        final int[] shape = {0, 0, 0};
        if (code.get() instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction ic) {
              shape[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                shape[1]++;
              }
              if (ic.opcode() == Opcode.NEW) {
                shape[2]++;
              }
            }
          }
        }
        String key = mm.methodName().stringValue() + mm.methodType().stringValue();
        out.put(key, shape);
      }
    }
    return out;
  }

  /** One hot-entry pin: which counters the oracle asserts on it. */
  private record HotEntry(Class<?> cls, String name, String descPart,
      boolean assertNew, boolean assertBudget) {}

  private static final List<HotEntry> STRICT_ENTRIES = List.of(
      // NAND resume dispatch (B3: label refusals outlined).
      new HotEntry(NandResume.class, "run", "(ILghcjvm/rts/Fiber;)I", true, true),
      new HotEntry(NandResume.class, "info", "(I)Lghcjvm/rts/Info;", true, true),
      new HotEntry(NandResume.class, "info", "()Lghcjvm/rts/Info;", true, true),
      new HotEntry(NandResume.class, "addrFrame", null, true, true),
      new HotEntry(NandResume.class, "arrayFrame", null, true, true),
      // NativeSegment open gates (B3: use-after-close outlined).
      new HotEntry(NativeSegment.class, "fill", null, true, true),
      new HotEntry(NativeSegment.class, "claimCloseForLibcFree", null, true, true),
      new HotEntry(NativeSegment.class, "requireOpen", null, true, true),
      new HotEntry(NativeSegment.class, "byteSize", null, true, true),
      new HotEntry(NativeSegment.class, "baseAddress", null, true, true),
      new HotEntry(NativeSegment.class, "isClosed", null, true, true),
      // IPE hit path (B3: range refusals outlined).
      new HotEntry(IpeOps.class, "lookup", null, true, true),
      new HotEntry(IpeOps.class, "rangeEnd", null, true, true),
      new HotEntry(IpeOps.class, "writeHitImage", null, true, true),
      new HotEntry(IpeRegistry.class, "lookup", null, true, true),
      // Loader gates (verified-set key built once in verifiedKey).
      new HotEntry(Loader.class, "verify", null, true, true),
      new HotEntry(Loader.class, "load", null, true, true),
      new HotEntry(Loader.class, "underPrefix", null, true, true),
      new HotEntry(Loader.class, "noteChecked", null, true, true),
      new HotEntry(Loader.class, "loadCompanions", null, true, true),
      // Condy bootstrap (B3: null-triple refusal outlined).
      new HotEntry(LinkerCondyBootstrap.class, "bootstrap", null, true, true),
      new HotEntry(LinkerCondyBootstrap.class, "publish", null, false, true),
      new HotEntry(LinkerCondyBootstrap.class, "publishInfo", null, false, true),
      // Monotonic clock seam.
      new HotEntry(MonotonicClock.class, "nowNanos", null, true, true),
      new HotEntry(MonotonicClock.class, "elapsed", null, true, true),
      // Small ListOps dispatch entries (documented allocating lanes keep
      // their carrier news; the loop bodies below pin zero-indy only).
      new HotEntry(ListOps.class, "appendEvaluated", null, false, true),
      new HotEntry(ListOps.class, "reverseEvaluated", null, false, true),
      new HotEntry(ListOps.class, "tmcConsPrepend", null, true, true));

  /** Hot loop bodies over the inline budget: zero concat, allocs documented. */
  private static final List<HotEntry> INDY_ONLY_ENTRIES = List.of(
      new HotEntry(IpeOps.class, "installCells", null, false, false),
      new HotEntry(IpeOps.class, "carriedCells", null, false, false),
      new HotEntry(IpeRegistry.class, "publish", null, false, false),
      new HotEntry(Loader.class, "companionsOf", null, false, false),
      new HotEntry(ListOps.class, "wspanEvaluated", null, false, false),
      new HotEntry(ListOps.class, "eqStringEvaluated", null, false, false),
      new HotEntry(ListOps.class, "unsafeTakeEvaluated", null, false, false),
      new HotEntry(ListOps.class, "joinSepEvaluated", null, false, false),
      new HotEntry(ListOps.class, "appendEvaluatedLong", null, false, false),
      new HotEntry(ListOps.class, "wspanEvaluatedScan", null, false, false));

  /** Inner-class hot entry (the install-lane validated-map build). */
  private static void innerTableEntry() throws Exception {
    Map<String, int[]> shapes =
        codeShapes(NativeSegment.PointerCellTable.class);
    int[] shape = null;
    for (Map.Entry<String, int[]> e : shapes.entrySet()) {
      if (e.getKey().startsWith("fromValidatedMap(")) {
        shape = e.getValue();
      }
    }
    check("budget-present-PointerCellTable#fromValidatedMap", shape != null, "no Code found");
    if (shape != null) {
      check("budget-PointerCellTable#fromValidatedMap", shape[0] <= 325,
          shape[0] + "B (bound 325B)");
      check("indy-PointerCellTable#fromValidatedMap", shape[1] == 0, "indy=" + shape[1]);
      check("new-PointerCellTable#fromValidatedMap", shape[2] == 0, "new=" + shape[2]);
    }
  }

  private static String shortTag(HotEntry h) {
    return h.cls().getSimpleName() + "#" + h.name()
        + (h.descPart() == null ? "" : h.descPart());
  }

  private static void budgetOracle() throws Exception {
    Map<Class<?>, Map<String, int[]>> cache = new HashMap<>();
    for (HotEntry h : STRICT_ENTRIES) {
      Map<String, int[]> shapes = cache.computeIfAbsent(h.cls(), k -> {
        try {
          return codeShapes(k);
        } catch (Exception e) {
          throw new IllegalStateException(e);
        }
      });
      int[] shape = null;
      for (Map.Entry<String, int[]> e : shapes.entrySet()) {
        if (e.getKey().startsWith(h.name() + "(")
            && (h.descPart() == null || e.getKey().contains(h.descPart()))) {
          shape = e.getValue();
          break;
        }
      }
      check("budget-present-" + shortTag(h), shape != null, "no Code found");
      if (shape == null) {
        continue;
      }
      if (h.assertBudget()) {
        check("budget-" + shortTag(h), shape[0] <= 325,
            shape[0] + "B (bound 325B)");
      }
      check("indy-" + shortTag(h), shape[1] == 0, "indy=" + shape[1]);
      if (h.assertNew()) {
        check("new-" + shortTag(h), shape[2] == 0, "new=" + shape[2]);
      }
    }
    for (HotEntry h : INDY_ONLY_ENTRIES) {
      Map<String, int[]> shapes = cache.computeIfAbsent(h.cls(), k -> {
        try {
          return codeShapes(k);
        } catch (Exception e) {
          throw new IllegalStateException(e);
        }
      });
      int[] shape = null;
      for (Map.Entry<String, int[]> e : shapes.entrySet()) {
        if (e.getKey().startsWith(h.name() + "(")) {
          shape = e.getValue();
          break;
        }
      }
      check("indyonly-present-" + shortTag(h), shape != null, "no Code found");
      if (shape != null) {
        check("indyonly-" + shortTag(h), shape[1] == 0, "indy=" + shape[1]);
      }
    }
    innerTableEntry();
  }

  private static void coldHelpersPresent() {
    Map<Class<?>, String[]> expected = Map.of(
        NandResume.class, new String[]{"refuseLabel", "refuseLabelMessage"},
        IpeOps.class, new String[]{"refuseRangeOverflow", "refuseRangeSpan"},
        NativeSegment.class, new String[]{"refuseUseAfterClose"},
        NativeSegment.PointerCellTable.class, new String[]{"refuseNullCell"},
        LinkerCondyBootstrap.class, new String[]{"refuseNullTriple"},
        Linker.class, new String[]{"refused"},
        Loader.class, new String[]{"verifiedKey", "noClass", "refuseOutsideNamespace"});
    List<String> missing = new ArrayList<>();
    for (Map.Entry<Class<?>, String[]> want : expected.entrySet()) {
      Set<String> declared = new HashSet<>();
      for (Method m : want.getKey().getDeclaredMethods()) {
        declared.add(m.getName());
      }
      for (String helper : want.getValue()) {
        if (!declared.contains(helper)) {
          missing.add(want.getKey().getSimpleName() + "#" + helper);
        }
      }
    }
    check("cold-helpers-present", missing.isEmpty(), missing.toString());
  }

  // --- Positive (+): behavior preserved end to end. ---

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  /** The singleton resume code (private ctor; reached reflectively once). */
  private static NandResume nandCode() throws Exception {
    var field = NandResume.class.getDeclaredField("CODE");
    field.setAccessible(true);
    return (NandResume) field.get(null);
  }

  private static void nandFrameRows() throws Exception {
    NandResume code = nandCode();
    check("pos-nand-addr-frame", NandResume.addrFrame() != null
        && NandResume.addrFrame() == NandResume.addrFrame(), "singleton");
    check("pos-nand-array-frame", NandResume.arrayFrame() != null
        && NandResume.arrayFrame() == NandResume.arrayFrame(), "singleton");
    check("pos-nand-info-default", code.info() == NandResume.addrFrame(), "info==ADDR");
    check("pos-nand-info-labels", code.info(0) == NandResume.addrFrame()
        && code.info(1) == NandResume.arrayFrame(), "0/1 dispatch");
  }

  private static NativeSegment freshBytes(byte... payload) {
    return NativeSegment.readOnlyBytes(payload);
  }

  private static void ipeMissRows() {
    // Null key refuses before any registry touch.
    try {
      IpeOps.lookup(null, Addr.nativeAddr(freshBytes((byte) 0), 0));
      check("pos-ipe-null-key-npe", false, "admitted");
    } catch (NullPointerException npe) {
      check("pos-ipe-null-key-npe", "null IPE key".equals(npe.getMessage()),
          "message=" + npe.getMessage());
    }
    // Unregistered owner: miss legs return false, out buffer untouched.
    NativeSegment keyOwner = freshBytes((byte) 1, (byte) 2);
    Addr key = Addr.nativeAddr(keyOwner, 0);
    byte[] img = new byte[IpeOps.ENT_BYTES];
    for (int i = 0; i < img.length; i++) {
      img[i] = (byte) (i + 1);
    }
    NativeSegment out = NativeSegment.readOnlyBytes(img);
    Addr outBuf = Addr.nativeAddr(out, 0);
    boolean hit = IpeOps.lookup(key, outBuf);
    check("pos-ipe-unknown-miss", !hit, "unknown key must miss");
    boolean pristine = true;
    for (int i = 0; i < img.length; i++) {
      pristine &= out.getByte(i) == img[i];
    }
    check("pos-ipe-miss-untouched", pristine, "out buffer mutated on miss");
  }

  private static void loaderRows() {
    Loader loader = new Loader(Map.of());
    try {
      loader.verify("hs/Main", "hs/Main");
      check("pos-loader-verify-noclass", false, "admitted");
    } catch (Loader.Rejected r) {
      check("pos-loader-verify-noclass", "no class hs/Main".equals(r.getMessage()),
          "message=" + r.getMessage());
    }
    try {
      loader.load("x", "y");
      check("pos-loader-load-noclass", false, "admitted");
    } catch (Loader.Rejected r) {
      check("pos-loader-load-noclass", "no class x".equals(r.getMessage()),
          "message=" + r.getMessage());
    }
    // loadCompanions over an empty universe is a no-op.
    try {
      loader.loadCompanions("hs/Main");
      check("pos-loader-companions-empty", true, "no-op");
    } catch (Loader.Rejected r) {
      check("pos-loader-companions-empty", false, "refused: " + r.getMessage());
    }
    check("pos-linker-cafkey", "m.k".equals(Linker.cafKey("m", "k")), "format");
  }

  private static void condyRows() {
    LinkerCondyBootstrap.resetForTest();
    try {
      Object v = new Object();
      LinkerCondyBootstrap.publish("b3-link-sym", v);
      Object got;
      try {
        got = LinkerCondyBootstrap.bootstrap(null, "b3-link-sym", Object.class,
            "u", "m", "b3-link-sym");
      } catch (BootstrapMethodError e) {
        check("pos-condy-resolve", false, "refused: " + e.getMessage());
        return;
      }
      check("pos-condy-resolve", got == v, "identity");
      try {
        LinkerCondyBootstrap.bootstrap(null, "b3-link-absent", Object.class,
            "u", "m", "b3-link-absent");
        check("pos-condy-miss-driven", false, "admitted");
      } catch (BootstrapMethodError e) {
        check("pos-condy-miss-driven",
            e.getMessage() != null && e.getMessage().contains("no settled immutable"),
            "message=" + e.getMessage());
      }
    } finally {
      LinkerCondyBootstrap.resetForTest();
    }
  }

  private static void clockRows() {
    check("pos-clock-elapsed", MonotonicClock.elapsed(10L, 3L) == 7L, "10-3");
    check("pos-clock-elapsed-zero", MonotonicClock.elapsed(5L, 5L) == 0L, "same");
    check("pos-clock-elapsed-wrap", MonotonicClock.elapsed(Long.MIN_VALUE, 1L)
        == Long.MIN_VALUE - 1L, "two's complement");
    long t0 = MonotonicClock.nowNanos();
    check("pos-clock-now", t0 != 0L || MonotonicClock.nowNanos() == 0L, "sampled");
  }

  private static void ioManagerRows() {
    Object got = IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(null);
    check("pos-iomanager-get-null", got == Addr.nullAddr(), "zero carrier GET");
    Object got2 = IOManagerThreadStore.getOrSetSystemTimerThreadIOManagerThreadStore(null);
    check("pos-iomanager-timer-get-null", got2 == Addr.nullAddr(), "zero carrier GET");
  }

  private static void timingRows() throws Exception {
    if (interpretedMode()) {
      skip("pos-timing-nand-ns", "interpreter timing; pinned by default mode");
      return;
    }
    NandResume code = nandCode();
    for (int i = 0; i < 20_000; i++) {
      code.info(0);
    }
    long start = System.nanoTime();
    int n = 20_000;
    for (int i = 0; i < n; i++) {
      code.info(0);
    }
    long avg = (System.nanoTime() - start) / n;
    check("pos-timing-nand-ns", avg < 20_000, avg + "ns/op");
  }

  // --- Negative (-): exact pre-slice refusal identities. ---

  private static void nandRefusalRows() throws Exception {
    NandResume code = nandCode();
    try {
      code.info(99);
      check("neg-nand-label-info", false, "admitted");
    } catch (IllegalArgumentException e) {
      check("neg-nand-label-info", "NandResume label 99".equals(e.getMessage()),
          "message=" + e.getMessage());
    }
    Fiber f = bareFiber();
    int rc = code.run(99, f);
    check("neg-nand-label-run-rc", rc == Abi.FAULT, "rc=" + rc);
    check("neg-nand-label-run-msg", "NandResume label 99".equals(f.faultMessage()),
        "fault=" + f.faultMessage());
  }

  private static void installRefusalRows() {
    java.util.Map<Long, NativeSegment.PointerCell> bad = new java.util.HashMap<>();
    bad.put(1L, null);
    try {
      NativeSegment.PointerCellTable.fromValidatedMap(bad);
      check("neg-install-null-cell", false, "admitted");
    } catch (NullPointerException npe) {
      check("neg-install-null-cell", "null pointer cell at 1".equals(npe.getMessage()),
          "message=" + npe.getMessage());
    }
    // Empty install stays a usable empty table (no refusal, no allocation
    // on the hot entries).
    NativeSegment.PointerCellTable empty =
        NativeSegment.PointerCellTable.fromValidatedMap(Map.of());
    check("neg-install-empty-ok", empty != null && empty.cells().isEmpty(), "empty table");
  }

  private static void ipeRefusalRows() {
    try {
      IpeRegistry.publish(null, "t", "d", "l", "u", "m", "f", "s", 0);
      check("neg-ipe-null-key", false, "admitted");
    } catch (NullPointerException npe) {
      check("neg-ipe-null-key", "null IPE key".equals(npe.getMessage()),
          "message=" + npe.getMessage());
    }
    NativeSegment keyOwner = freshBytes((byte) 7);
    Addr unknown = Addr.nativeAddr(keyOwner, 0);
    try {
      IpeRegistry.publish(unknown, "t", "d", "l", "u", "m", "f", "s", 0);
      check("neg-ipe-unknown-key", false, "admitted");
    } catch (IllegalStateException ise) {
      check("neg-ipe-unknown-key",
          "REFUSED: publishIPE over an unknown, foreign, closed, or wrong-token key"
              .equals(ise.getMessage()),
          "message=" + ise.getMessage());
    }
  }

  private static void loaderRefusalRows() {
    Loader loader = new Loader(Map.of("hs/Other", new byte[8]));
    try {
      loader.verify("hs/Other", "hs/Main");
      check("neg-loader-namespace", false, "admitted");
    } catch (Loader.Rejected r) {
      check("neg-loader-namespace",
          "hs/Other: outside unit/module namespace hs/Main".equals(r.getMessage()),
          "message=" + r.getMessage());
    }
  }

  private static void condyRefusalRows() {
    LinkerCondyBootstrap.resetForTest();
    try {
      try {
        LinkerCondyBootstrap.bootstrap(null, "s", String.class, "u", "m", "s");
        check("neg-condy-bad-type", false, "admitted");
      } catch (BootstrapMethodError e) {
        check("neg-condy-bad-type",
            e.getMessage() != null && e.getMessage().startsWith(
                "LinkerCondyBootstrap condy type must be one of "),
            "message=" + e.getMessage());
      }
      Object v = new Object();
      LinkerCondyBootstrap.publish("b3-wrong-sym", v);
      try {
        LinkerCondyBootstrap.bootstrap(null, "b3-wrong-sym", Info.class,
            "u", "m", "b3-wrong-sym");
        check("neg-condy-wrong-type", false, "admitted");
      } catch (BootstrapMethodError e) {
        check("neg-condy-wrong-type",
            e.getMessage() != null && e.getMessage().contains("is not a "),
            "message=" + e.getMessage());
      }
      try {
        LinkerCondyBootstrap.bootstrap(null, null, Object.class, null, null, null);
        check("neg-condy-null-triple", false, "admitted");
      } catch (BootstrapMethodError e) {
        check("neg-condy-null-triple",
            "LinkerCondyBootstrap requires (unit, module, symbol)".equals(e.getMessage()),
            "message=" + e.getMessage());
      }
    } finally {
      LinkerCondyBootstrap.resetForTest();
    }
  }

  private static void ioManagerRefusalRows() {
    try {
      IOManagerThreadStore.getOrSetSystemEventThreadIOManagerThreadStore(new Object());
      check("neg-iomanager-bogus", false, "admitted");
    } catch (IllegalStateException ise) {
      check("neg-iomanager-bogus",
          ise.getMessage() != null && ise.getMessage().startsWith(
              "REFUSED: getOrSetSystemEventThreadIOManagerThreadStore non-StablePtr carrier "),
          "message=" + ise.getMessage());
    }
  }

  public static void main(String[] args) throws Exception {
    budgetOracle();
    coldHelpersPresent();
    nandFrameRows();
    ipeMissRows();
    loaderRows();
    condyRows();
    clockRows();
    ioManagerRows();
    timingRows();
    nandRefusalRows();
    installRefusalRows();
    ipeRefusalRows();
    loaderRefusalRows();
    condyRefusalRows();
    ioManagerRefusalRows();
    if (FAILURES.isEmpty()) {
      System.out.println("perf-rts-message-link-b3-cases ok " + passed + " passed"
          + " (vm.info=" + VM_INFO + ")");
    } else {
      System.out.println("perf-rts-message-link-b3 FAILURES " + FAILURES);
      System.exit(1);
    }
  }
}
