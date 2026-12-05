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
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * P0 {@code perf-parity-100pct} B3 triad check: RTS heap-misc fast-path
 * (identity addresses, closure sizes, overflow reports, ForeignPtr installs,
 * float/double classifiers, Integer fast paths, bytestring pack/index) C2
 * inline-budget optimization.
 *
 * <p>B3 reshapes only the owned surface: the three duplicated magnitude-scan
 * loops in {@link IntegerFastOps} ({@code evalDivMagShort},
 * {@code evalPairShort}, {@code evalGcdFast}) share one {@code
 * compareEqualLimbs} scan, and the over-budget {@code evalPairShort} /
 * {@code evalGcdFast} tails move to small cold-by-shape outlines ({@code
 * evalPairShortMag}, {@code evalGcdFastUnit}, {@code evalGcdFastEqual},
 * {@code evalGcdFastWord}). Every refusal contract, status code, message,
 * and packed value is bit-identical; VarHandle/JMM ordering, FFM emission,
 * freeze publication, and INV-STACK-001..005 / INV-HEAP-002 are intact.
 *
 * <ul>
 *   <li>regression: the real-{@code .class} C2 budget oracle (touched hot
 *   entries fit {@code FreqInlineSize}, cold helpers present, hot entries
 *   carry zero {@code invokedynamic} string concats);</li>
 *   <li>positive (+): identity-address round-trips, closure-size
 *   measurement, overflow-report bytes and never-throw emission, ForeignPtr
 *   single-install sharing, float/double boundary lattices, Integer
 *   binary/compare/convert/unary/pair/gcd rows, bytestring pack/index
 *   round-trips;</li>
 *   <li>negative (-): exact refusal messages, decline-null/false contracts,
 *   and untouched-register FALLBACK/NO_PROGRESS verdicts.</li>
 * </ul>
 *
 * <p>General-purpose and mode-agnostic: synthetic constructors, fibers, and
 * tables only, no workload identity, one standard {@code java.vm.info}
 * read for the interpreter label (zero flag-sprawl surface). Harness
 * protocol: {@code ok b3-<name>} per leg; any failure prints {@code FAIL
 * b3-<name>} and exits nonzero.
 *
 * <p>Run (all modes):
 * {@code java -Xmx384m -Xverify:all --enable-native-access=ALL-UNNAMED -cp
 * <rts>:<rts-test> ghcjvm.rts.PerfRtsHeapMiscB3Check}, plus the
 * {@code -Xint}, compact-headers, and user-FFI variants.
 */
public final class PerfRtsHeapMiscB3Check {
  private PerfRtsHeapMiscB3Check() {}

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

  @SuppressWarnings("unused")
  private static boolean interpretedMode() {
    return VM_INFO.contains("interpreted");
  }

  private static Fiber bareFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  // --- Regression: real-.class C2 budget oracle. ---

  private static Map<String, int[]> codeShapes(Class<?> cls) throws Exception {
    Map<String, int[]> out = new HashMap<>();
    String resource = cls.getSimpleName() + ".class";
    try (InputStream in = cls.getResourceAsStream(resource)) {
      if (in == null) {
        throw new IllegalStateException(cls.getSimpleName() + ".class bytes unavailable");
      }
      byte[] bytes = in.readAllBytes();
      for (MethodModel mm : ClassFile.of().parse(bytes).methods()) {
        var code = mm.code();
        if (code.isEmpty()) {
          continue;
        }
        final int[] shape = {0, 0};
        if (code.get() instanceof CodeAttribute attr) {
          for (CodeElement e : attr.elementList()) {
            if (e instanceof Instruction ic) {
              shape[0] += ic.sizeInBytes();
              if (ic.opcode() == Opcode.INVOKEDYNAMIC) {
                shape[1]++;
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

  private static void budget(Map<String, int[]> shapes, String name, String tag, int bound) {
    boolean found = false;
    for (Map.Entry<String, int[]> e : shapes.entrySet()) {
      if (!e.getKey().startsWith(name + "(")) {
        continue;
      }
      found = true;
      check("budget-present-" + tag, true);
      check("budget-" + tag, e.getValue()[0] <= bound,
          e.getKey() + "=" + e.getValue()[0] + "B (bound " + bound + "B)");
    }
    if (!found) {
      check("budget-present-" + tag, false, "no Code for " + name);
    }
  }

  private static void inlineBudgets() throws Exception {
    Map<String, int[]> addr = codeShapes(HeapAddrOps.class);
    Map<String, int[]> closure = codeShapes(HeapClosureOps.class);
    Map<String, int[]> overflow = codeShapes(HeapOverflowReportOps.class);
    Map<String, int[]> fptr = codeShapes(ForeignPtrOps.class);
    Map<String, int[]> f32 = codeShapes(FloatClassifyOps.class);
    Map<String, int[]> f64 = codeShapes(DoubleClassifyOps.class);
    Map<String, int[]> ints = codeShapes(IntegerFastOps.class);
    Map<String, int[]> bs = codeShapes(ByteStringOps.class);
    Map<String, int[]> pack = codeShapes(ByteStringPackOps.class);
    // B3 hot core: every outlined hot entry fits HotSpot C2 FreqInlineSize.
    budget(addr, "fromValue", "heapaddr-fromvalue", 325);
    budget(addr, "toValue", "heapaddr-tovalue", 325);
    budget(addr, "anyToAddr", "heapaddr-anytoaddr", 325);
    budget(addr, "addrToAny", "heapaddr-addrtoany", 325);
    budget(closure, "refField", "heapclosure-reffield", 325);
    budget(closure, "wordField", "heapclosure-wordfield", 325);
    budget(closure, "closureSize", "heapclosure-closuresize", 325);
    budget(closure, "constructorSizeWords", "heapclosure-ctorwords", 325);
    budget(overflow, "reportBytes", "overflow-reportbytes", 325);
    budget(overflow, "reportOverflow", "overflow-report", 325);
    budget(fptr, "addConcFinalizer", "foreignptr-install", 325);
    budget(fptr, "addConcFinalizersChained", "foreignptr-chained", 325);
    budget(f32, "isFloatNaN", "float-nan-budget", 325);
    budget(f32, "isFloatInfinite", "float-inf-budget", 325);
    budget(f32, "isFloatDenormalized", "float-denorm-budget", 325);
    budget(f32, "isFloatNegativeZero", "float-negzero-budget", 325);
    budget(f32, "isFloatFinite", "float-finite-budget", 325);
    budget(f64, "isDoubleNaN", "double-nan-budget", 325);
    budget(f64, "isDoubleInfinite", "double-inf-budget", 325);
    budget(f64, "isDoubleDenormalized", "double-denorm-budget", 325);
    budget(f64, "isDoubleNegativeZero", "double-negzero-budget", 325);
    budget(f64, "isDoubleFinite", "double-finite-budget", 325);
    budget(ints, "evalBinaryOrNull", "int-binary", 325);
    budget(ints, "evalBinarySmall", "int-binarysmall", 325);
    budget(ints, "evalCompare", "int-compare", 325);
    budget(ints, "evalToWord", "int-toword", 325);
    budget(ints, "evalUnaryOrNull", "int-unary", 325);
    budget(ints, "evalPairToScratch", "int-pair", 325);
    budget(ints, "evalPairShort", "int-pairshort", 325);
    budget(ints, "evalGcdOrNull", "int-gcd", 325);
    budget(ints, "evalGcdFast", "int-gcdfast", 325);
    budget(ints, "evalFromWord", "int-fromword", 325);
    budget(bs, "tryIndexByte", "bytestring-index", 325);
    budget(pack, "tryPackShort", "bytestring-pack", 325);
    budget(pack, "stageSpine", "bytestring-stage", 325);
  }

  private static void hotZeroIndy() throws Exception {
    Map<String, Map<String, int[]>> owners = Map.of(
        "HeapAddrOps", codeShapes(HeapAddrOps.class),
        "HeapClosureOps", codeShapes(HeapClosureOps.class),
        "HeapOverflowReportOps", codeShapes(HeapOverflowReportOps.class),
        "ForeignPtrOps", codeShapes(ForeignPtrOps.class),
        "FloatClassifyOps", codeShapes(FloatClassifyOps.class),
        "DoubleClassifyOps", codeShapes(DoubleClassifyOps.class),
        "IntegerFastOps", codeShapes(IntegerFastOps.class),
        "ByteStringOps", codeShapes(ByteStringOps.class),
        "ByteStringPackOps", codeShapes(ByteStringPackOps.class));
    String[] hot = {"fromValue", "toValue", "anyToAddr", "addrToAny",
        "refField", "wordField", "closureSize", "constructorSizeWords",
        "reportBytes", "reportOverflow",
        "addConcFinalizer", "addConcFinalizersChained",
        "isFloatNaN", "isFloatInfinite", "isFloatDenormalized",
        "isFloatNegativeZero", "isFloatFinite",
        "isDoubleNaN", "isDoubleInfinite", "isDoubleDenormalized",
        "isDoubleNegativeZero", "isDoubleFinite",
        "evalBinaryOrNull", "evalBinarySmall", "evalCompare", "evalToWord",
        "evalUnaryOrNull", "evalPairToScratch", "evalPairShort",
        "evalGcdOrNull", "evalGcdFast", "evalFromWord",
        "tryIndexByte", "tryPackShort", "stageSpine"};
    List<String> offenders = new ArrayList<>();
    for (Map.Entry<String, Map<String, int[]>> owner : owners.entrySet()) {
      for (Map.Entry<String, int[]> e : owner.getValue().entrySet()) {
        for (String name : hot) {
          if (e.getKey().startsWith(name + "(") && e.getValue()[1] != 0) {
            offenders.add(owner.getKey() + "#" + e.getKey() + " indy=" + e.getValue()[1]);
          }
        }
      }
    }
    check("hot-zero-indy", offenders.isEmpty(), offenders.toString());
  }

  private static void coldHelpersPresent() {
    String[] helpers = {"HeapAddrOps#failFromValue", "HeapAddrOps#failProfile",
        "HeapAddrOps#failToken", "HeapAddrOps#faultNotAddr",
        "HeapClosureOps#refIndexFailure", "HeapClosureOps#wordIndexFailure",
        "HeapClosureOps#captureBankFailure", "HeapClosureOps#capturePrefixFailure",
        "HeapClosureOps#unknownLaneFailure",
        "ForeignPtrOps#installArgsValid", "ForeignPtrOps#chainedArgsValid",
        "ForeignPtrOps#resolveContents", "ForeignPtrOps#findContentsInN",
        "ForeignPtrOps#resolveOldList",
        "ForeignPtrOps$DrainCode#drainCFin", "ForeignPtrOps$SeqCode#coldBadResumeLabel",
        "IntegerFastOps#compareEqualLimbs", "IntegerFastOps#evalPairShortMag",
        "IntegerFastOps#evalGcdFastUnit", "IntegerFastOps#evalGcdFastEqual",
        "IntegerFastOps#evalGcdFastWord"};
    List<String> missing = new ArrayList<>();
    for (String helper : helpers) {
      String cls = helper.substring(0, helper.indexOf('#'));
      String method = helper.substring(helper.indexOf('#') + 1);
      boolean found = false;
      try {
        Class<?> c = Class.forName("ghcjvm.rts." + cls);
        for (java.lang.reflect.Method m : c.getDeclaredMethods()) {
          if (m.getName().equals(method)) {
            found = true;
            break;
          }
        }
      } catch (ClassNotFoundException e) {
        found = false;
      }
      if (!found) {
        missing.add(helper);
      }
    }
    check("cold-helpers-present", missing.isEmpty(), missing.toString());
  }

  // --- Positive (+): identity-address round-trips. ---

  private static final Info BOX_INFO = Info.constructor("B3Misc.Box", 1,
      new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final class NeverEntered extends Code {
    static boolean entered;

    @Override
    public int run(int label, Fiber f) {
      entered = true;
      throw new AssertionError("b3-heapmisc thunk entered");
    }

    @Override
    public Info info(int label) {
      entered = true;
      throw new AssertionError("b3-heapmisc thunk info read");
    }
  }

  private static Thunk probeThunk() {
    return new Thunk(Info.thunk(new NeverEntered(), 0, "b3misc-probe"));
  }

  private static final Info FUN_INFO = Info.blockWithFormal(
      new NeverEntered(), 0, Abi.FUNCTION, "b3misc-fun", 0, 0, 1, 0, 0);

  private static void addrRoundTrip(String name, Object original) {
    NeverEntered.entered = false;
    Addr m = HeapAddrOps.fromValue(original);
    check(name, m.profile() == Addr.Profile.MANAGED && m.token == 0L, "shape");
    check(name + "-inverse", HeapAddrOps.toValue(m) == original, "identity");
    check(name + "-never-entered", !NeverEntered.entered, "entered");
    Fiber f = bareFiber();
    check(name + "-status-wrap",
        HeapAddrOps.anyToAddr(f, original) == Abi.RETURN
            && f.r[0] instanceof Addr w && HeapAddrOps.toValue(w) == original,
        "wrap");
    Fiber g = bareFiber();
    check(name + "-status-unwrap",
        HeapAddrOps.addrToAny(g, m) == Abi.RETURN && g.r[0] == original,
        "unwrap");
  }

  private static void addrRows() {
    addrRoundTrip("heapaddr-con-roundtrip", box(box("payload")));
    Thunk t = probeThunk();
    addrRoundTrip("heapaddr-thunk-roundtrip", t);
    check("heapaddr-thunk-unevaluated",
        t.stateAcquire() == Thunk.UNEVALUATED, "state=" + t.stateAcquire());
    addrRoundTrip("heapaddr-fun-roundtrip", Pap.ofFunction(FUN_INFO));
  }

  // --- Positive (+): closure unpack and size measurement. ---

  private static void closureRows() {
    Con w1 = Con.ofWord1(1, 0x5aL);
    check("heapclosure-wordfield", HeapClosureOps.wordField(w1, 0) == 0x5aL, "word");
    Con r2 = Con.ofRef2(2, "x", "y");
    check("heapclosure-reffield",
        "x".equals(HeapClosureOps.refField(r2, 0))
            && "y".equals(HeapClosureOps.refField(r2, 1)),
        "refs");
    long[] words = HeapClosureOps.captureWords(new long[] {1L, 2L, 3L}, 2);
    check("heapclosure-capture-words",
        words.length == 2 && words[0] == 1L && words[1] == 2L, "words");
    Object[] refsCap = HeapClosureOps.captureRefs(new Object[] {"p", "q"}, 1);
    check("heapclosure-capture-refs",
        refsCap.length == 1 && "p".equals(refsCap[0]), "refs");
    Info nothing = Info.constructor("B3Misc.Nothing", 1, new byte[0], new String[0]);
    Con nil = Con.make(nothing, new long[0], new Object[0]);
    Fiber f = bareFiber();
    f.w[0] = 0x123456789abcdef0L;
    f.r[0] = nil;
    int status = HeapClosureOps.closureSize(f, nil);
    check("heapclosure-size",
        status == Abi.RETURN && f.w[0] == 2L, "status=" + status + " w0=" + f.w[0]);
    check("heapclosure-size-clears",
        f.r[0] == null && f.stackDepthWords() == 0 && f.stackDepthRefs() == 0,
        "lanes");
    check("heapclosure-ctorwords",
        HeapClosureOps.constructorSizeWords(nothing) == 2, "words");
  }

  // --- Positive (+): overflow-report bytes and never-throw emission. ---

  private static final byte[] WANT_BODY = new byte[] {
      (byte) 'O', (byte) 'u', (byte) 't', (byte) ' ',
      (byte) 'o', (byte) 'f', (byte) ' ',
      (byte) 'm', (byte) 'e', (byte) 'm', (byte) 'o',
      (byte) 'r', (byte) 'y', (byte) '\n', (byte) '\n',
  };

  private static byte[] concat(byte[] a, byte[] b) {
    byte[] out = new byte[a.length + b.length];
    System.arraycopy(a, 0, out, 0, a.length);
    System.arraycopy(b, 0, out, a.length, b.length);
    return out;
  }

  private static void overflowRows() {
    check("overflow-body-null",
        Arrays.equals(HeapOverflowReportOps.reportBytes(null), WANT_BODY), "bare");
    check("overflow-body-empty",
        Arrays.equals(HeapOverflowReportOps.reportBytes(""), WANT_BODY), "empty");
    byte[] prefix = new byte[] {
        (byte) 'm', (byte) 'y', (byte) 'p', (byte) 'r',
        (byte) 'o', (byte) 'g', (byte) ':', (byte) ' ',
    };
    check("overflow-prefixed",
        Arrays.equals(HeapOverflowReportOps.reportBytes("myprog"),
            concat(prefix, WANT_BODY)),
        "prefixed");
    byte[] first = HeapOverflowReportOps.reportBytes("myprog");
    byte[] second = HeapOverflowReportOps.reportBytes("myprog");
    boolean fresh = first != second && Arrays.equals(first, concat(prefix, WANT_BODY))
        && Arrays.equals(second, concat(prefix, WANT_BODY));
    first[0] = (byte) 'X';
    check("overflow-fresh-copy",
        fresh && Arrays.equals(HeapOverflowReportOps.reportBytes("myprog"),
            concat(prefix, WANT_BODY)),
        "alias");
    // Never-throw emission legs (bytes go to fd 2; the exact body is pinned
    // by the retained HeapOverflowReportCheck child captures).
    try {
      HeapOverflowReportOps.reportOverflow(null);
      check("overflow-report-null-fiber", true);
    } catch (Throwable t) {
      check("overflow-report-null-fiber", false, String.valueOf(t));
    }
    try {
      HeapOverflowReportOps.reportOverflow(new Fiber(1L, 8, false));
      check("overflow-report-null-scheduler", true);
    } catch (Throwable t) {
      check("overflow-report-null-scheduler", false, String.valueOf(t));
    }
    Scheduler s = null;
    try {
      s = new Scheduler(1);
      s.programName = "b3misc";
      Fiber f = s.newFiber(0);
      HeapOverflowReportOps.reportOverflow(f);
      check("overflow-report-named", true);
    } catch (Throwable t) {
      check("overflow-report-named", false, String.valueOf(t));
    } finally {
      if (s != null) {
        try {
          s.shutdown();
        } catch (Throwable ignored) {
          // Best-effort test teardown.
        }
      }
    }
  }

  // --- Positive (+): ForeignPtr single-install sharing. ---

  private static final Info PLAIN_INFO =
      Info.constructor("<b3misc-PlainForeignPtr>", 3, new byte[] {Abi.REP_REF});
  private static final Info MALLOC_INFO =
      Info.constructor("<b3misc-MallocPtr>", 4, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info HASK_INFO =
      Info.constructor("<b3misc-HaskellFinalizers>", 5, new byte[] {Abi.REP_REF},
          new String[] {"lifted"});
  private static final Info NOFIN_INFO =
      Info.constructor("<b3misc-NoFinalizers>", 6, new byte[0]);
  private static final Info CFIN_INFO =
      Info.constructor("<b3misc-CFinalizers>", 7, new byte[] {Abi.REP_REF});
  private static final Info CONS_INFO =
      Info.constructor("<b3misc-:>", 8, new byte[] {Abi.REP_REF, Abi.REP_REF},
          new String[] {"lifted", "lifted"});
  private static final Info FP_INFO =
      Info.constructor("<b3misc-ForeignPtr>", 9, new byte[] {Abi.REP_REF, Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("<b3misc-()>", 11, new byte[0]);
  private static final Info NIL_INFO = Info.constructor("<b3misc-[]>", 12, new byte[0]);

  private static final Con NIL = new Con.C0(NIL_INFO);
  private static final Con NOFIN = new Con.C0(NOFIN_INFO);
  private static final Con UNIT = new Con.C0(UNIT_INFO);

  private static Fiber stopFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 256, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static final class LogAction extends Code {
    final Info fun =
        Info.blockWithFormal(this, 0, Abi.FUNCTION, "<b3misc-log-action>", 0, 0, 1, 0, 0);

    Pap pap() {
      return Pap.ofFunction(fun);
    }

    @Override
    public int run(int label, Fiber f) {
      f.r[0] = UNIT;
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return label == 0 ? fun : null;
    }
  }

  private static int installSingle(Fiber f, Object contents, Object fin) {
    return ForeignPtrOps.addConcFinalizer(
        f, contents, fin, FP_INFO, PLAIN_INFO, MALLOC_INFO, HASK_INFO, NOFIN_INFO,
        CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN);
  }

  private static void foreignPtrRows() {
    RtsSwitchPoints.resetForTests();
    Weak.resetForTest();
    ForeignPtrOps.resetCacheForTest();
    try {
      Fiber f = stopFiber();
      MutVar mv = new MutVar(NOFIN);
      int st = installSingle(f, new Con.R1(PLAIN_INFO, mv), new LogAction().pap());
      check("foreignptr-install",
          st == Abi.RETURN && f.r[0] instanceof Weak, "status=" + st);
      check("foreignptr-env-cached",
          ForeignPtrOps.hasCachedEnvForTest(
              HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN),
          "miss");
      Fiber g = stopFiber();
      int st2 = installSingle(g, new Con.R1(PLAIN_INFO, new MutVar(NOFIN)),
          new LogAction().pap());
      check("foreignptr-env-shared",
          st2 == Abi.RETURN && g.r[0] instanceof Weak
              && ForeignPtrOps.hasCachedEnvForTest(
                  HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN),
          "status=" + st2);
      ForeignPtrOps.resetCacheForTest();
      check("foreignptr-reset",
          !ForeignPtrOps.hasCachedEnvForTest(
              HASK_INFO, NOFIN_INFO, CFIN_INFO, NIL, UNIT, NOFIN),
          "lingers");
    } finally {
      RtsSwitchPoints.resetForTests();
      Weak.resetForTest();
      ForeignPtrOps.resetCacheForTest();
    }
  }

  // --- Positive (+): float/double boundary lattices. ---

  private static void floatRows() {
    // {bits, nan, inf, denorm, negzero, finite} spot rows (independent oracle).
    int[] bits = {0x00000000, 0x80000000, 0x00000001, 0x007FFFFF,
        0x00800000, 0x7F7FFFFF, 0x7F800000, 0xFF800000,
        0x7FC00000, 0x3F800000};
    long[][] want = {{0, 0, 0, 0, 1}, {0, 0, 0, 1, 1}, {0, 0, 1, 0, 1},
        {0, 0, 1, 0, 1}, {0, 0, 0, 0, 1}, {0, 0, 0, 0, 1},
        {0, 1, 0, 0, 0}, {0, 1, 0, 0, 0}, {1, 0, 0, 0, 0}, {0, 0, 0, 0, 1}};
    boolean ok = true;
    for (int i = 0; i < bits.length; i++) {
      long raw = bits[i] & 0xFFFFFFFFL;
      ok &= FloatClassifyOps.isFloatNaN(raw) == want[i][0];
      ok &= FloatClassifyOps.isFloatInfinite(raw) == want[i][1];
      ok &= FloatClassifyOps.isFloatDenormalized(raw) == want[i][2];
      ok &= FloatClassifyOps.isFloatNegativeZero(raw) == want[i][3];
      ok &= FloatClassifyOps.isFloatFinite(raw) == want[i][4];
    }
    check("float-lattice", ok, "row");
    check("float-highbits-ignored",
        FloatClassifyOps.isFloatNaN(0xDEADBEEFL << 32 | 0x7FC00000L) == 1L
            && FloatClassifyOps.isFloatNaN(0xDEADBEEFL << 32 | 0x3F800000L) == 0L
            && FloatClassifyOps.isFloatFinite(0xDEADBEEFL << 32 | 0x3F800000L) == 1L
            && FloatClassifyOps.isFloatFinite(0xDEADBEEFL << 32 | 0x7F800000L) == 0L,
        "high bits leak");
    check("float-nan", FloatClassifyOps.isFloatNaN(0x7FC00000L) == 1L, "quiet");
    check("float-inf", FloatClassifyOps.isFloatInfinite(0xFF800000L) == 1L, "neg");
    check("float-denorm", FloatClassifyOps.isFloatDenormalized(0x00000001L) == 1L, "min");
    check("float-negzero",
        FloatClassifyOps.isFloatNegativeZero(0x80000000L) == 1L
            && FloatClassifyOps.isFloatNegativeZero(0x00000000L) == 0L,
        "zero");
    check("float-finite",
        FloatClassifyOps.isFloatFinite(0x7F7FFFFFL) == 1L
            && FloatClassifyOps.isFloatFinite(0x7FC00000L) == 0L,
        "finite");
  }

  private static void doubleRows() {
    // {bits, nan, inf, denorm, negzero, finite} spot rows (independent oracle).
    long[] raws = {0x0000000000000000L, 0x8000000000000000L, 0x0000000000000001L,
        0x000FFFFFFFFFFFFFL, 0x0010000000000000L, 0x7FEFFFFFFFFFFFFFL,
        0x7FF0000000000000L, 0xFFF0000000000000L, 0x7FF8000000000000L,
        0x3FF0000000000000L};
    long[][] want = {{0, 0, 0, 0, 1}, {0, 0, 0, 1, 1}, {0, 0, 1, 0, 1},
        {0, 0, 1, 0, 1}, {0, 0, 0, 0, 1}, {0, 0, 0, 0, 1},
        {0, 1, 0, 0, 0}, {0, 1, 0, 0, 0}, {1, 0, 0, 0, 0}, {0, 0, 0, 0, 1}};
    boolean ok = true;
    for (int i = 0; i < raws.length; i++) {
      ok &= DoubleClassifyOps.isDoubleNaN(raws[i]) == want[i][0];
      ok &= DoubleClassifyOps.isDoubleInfinite(raws[i]) == want[i][1];
      ok &= DoubleClassifyOps.isDoubleDenormalized(raws[i]) == want[i][2];
      ok &= DoubleClassifyOps.isDoubleNegativeZero(raws[i]) == want[i][3];
      ok &= DoubleClassifyOps.isDoubleFinite(raws[i]) == want[i][4];
    }
    check("double-lattice", ok, "row");
    check("double-nan",
        DoubleClassifyOps.isDoubleNaN(0x7FF8000000000000L) == 1L, "quiet");
    check("double-inf",
        DoubleClassifyOps.isDoubleInfinite(0xFFF0000000000000L) == 1L, "neg");
    check("double-denorm",
        DoubleClassifyOps.isDoubleDenormalized(0x0000000000000001L) == 1L, "min");
    check("double-negzero",
        DoubleClassifyOps.isDoubleNegativeZero(0x8000000000000000L) == 1L
            && DoubleClassifyOps.isDoubleNegativeZero(0x0000000000000000L) == 0L,
        "zero");
    check("double-finite",
        DoubleClassifyOps.isDoubleFinite(0x7FEFFFFFFFFFFFFFL) == 1L
            && DoubleClassifyOps.isDoubleFinite(0x7FF0000000000000L) == 0L,
        "finite");
  }

  // --- Positive (+): Integer fast-path rows. ---

  private static final Info INFO_IS = Info.constructor("IS", 1, new byte[] {Abi.REP_INT});
  private static final Info INFO_IP = Info.constructor("IP", 2, new byte[] {Abi.REP_REF});
  private static final Info INFO_IN = Info.constructor("IN", 3, new byte[] {Abi.REP_REF});

  private static Object conInteger(BigInteger v) {
    if (v.bitLength() <= 63) {
      return new Con.W1(INFO_IS, v.longValue());
    }
    if (v.signum() > 0) {
      return new Con.R1(INFO_IP, BigNatOps.fromBigInteger(v));
    }
    return new Con.R1(INFO_IN, BigNatOps.fromBigInteger(v.negate()));
  }

  private static BigInteger decodeInteger(Object o) {
    Con c = BigNatOps.unwrapEvaluatedCon(o);
    if (c instanceof Con.W1 w && c.info != null && c.info.tag == 1) {
      return BigInteger.valueOf(w.w0);
    }
    if (c instanceof Con.R1 r && c.info != null && r.r0 instanceof ByteArray ba) {
      BigInteger mag = BigNatOps.toBigInteger(ba);
      if (c.info.tag == 2) {
        return mag;
      }
      if (c.info.tag == 3) {
        return mag.negate();
      }
    }
    throw new IllegalStateException("b3-heapmisc undecodable con");
  }

  private static void intBinaryRows() {
    Fiber f = bareFiber();
    Con sum = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.ADD,
        conInteger(BigInteger.valueOf(20)), conInteger(BigInteger.valueOf(22)),
        INFO_IS, INFO_IP, INFO_IN);
    check("int-binary-add",
        sum != null && decodeInteger(sum).equals(BigInteger.valueOf(42)), "add");
    Con div = IntegerFastOps.evalBinaryOrNull(bareFiber(), IntegerFastOps.DIV,
        conInteger(BigInteger.valueOf(-7)), conInteger(BigInteger.valueOf(2)),
        INFO_IS, INFO_IP, INFO_IN);
    check("int-binary-div",
        div != null && decodeInteger(div).equals(BigInteger.valueOf(-4)), "floor");
    Con wide = IntegerFastOps.evalBinaryOrNull(bareFiber(), IntegerFastOps.MUL,
        conInteger(BigInteger.ONE.shiftLeft(100)), conInteger(BigInteger.valueOf(3)),
        INFO_IS, INFO_IP, INFO_IN);
    check("int-binary-wide",
        wide != null
            && decodeInteger(wide).equals(BigInteger.ONE.shiftLeft(100).multiply(
                BigInteger.valueOf(3))),
        "wide");
  }

  private static void intCompareRows() {
    check("int-compare",
        IntegerFastOps.evalCompare(conInteger(BigInteger.valueOf(3)),
            conInteger(BigInteger.valueOf(5)), INFO_IS, INFO_IP, INFO_IN) < 0
            && IntegerFastOps.evalCompare(conInteger(BigInteger.valueOf(5)),
                conInteger(BigInteger.valueOf(5)), INFO_IS, INFO_IP, INFO_IN) == 0
            && IntegerFastOps.evalCompare(
                conInteger(BigInteger.ONE.shiftLeft(100)),
                conInteger(BigInteger.valueOf(5)), INFO_IS, INFO_IP, INFO_IN) > 0,
        "order");
  }

  private static void intConvertRows() {
    Fiber f = bareFiber();
    check("int-toword",
        IntegerFastOps.evalToWord(f, IntegerFastOps.TO_WORD,
            conInteger(BigInteger.valueOf(-1)), INFO_IS, INFO_IP, INFO_IN)
            && f.w[0] == -1L,
        "w=" + f.w[0]);
    Fiber g = bareFiber();
    check("int-fromword",
        decodeInteger(IntegerFastOps.evalFromWord(g, 5L, INFO_IS, INFO_IP))
            .equals(BigInteger.valueOf(5))
            && decodeInteger(IntegerFastOps.evalFromWord(g, -1L, INFO_IS, INFO_IP))
                .equals(BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE)),
        "pack");
  }

  private static void intUnaryRows() {
    check("int-unary-negate",
        decodeInteger(IntegerFastOps.evalUnaryOrNull(bareFiber(),
            IntegerFastOps.NEGATE, conInteger(BigInteger.valueOf(5)),
            INFO_IS, INFO_IP, INFO_IN)).equals(BigInteger.valueOf(-5)),
        "neg");
    check("int-unary-abs",
        decodeInteger(IntegerFastOps.evalUnaryOrNull(bareFiber(),
            IntegerFastOps.ABS, conInteger(BigInteger.valueOf(-5)),
            INFO_IS, INFO_IP, INFO_IN)).equals(BigInteger.valueOf(5)),
        "abs");
    check("int-unary-signum",
        decodeInteger(IntegerFastOps.evalUnaryOrNull(bareFiber(),
            IntegerFastOps.SIGNUM, conInteger(BigInteger.valueOf(-5)),
            INFO_IS, INFO_IP, INFO_IN)).equals(BigInteger.valueOf(-1)),
        "signum");
  }

  private static void intPairRows() {
    Fiber f = bareFiber();
    boolean ran = IntegerFastOps.evalPairToScratch(f, IntegerFastOps.QUOT_REM,
        conInteger(BigInteger.valueOf(7)), conInteger(BigInteger.valueOf(2)),
        INFO_IS, INFO_IP, INFO_IN);
    check("int-pair-quotrem",
        ran && decodeInteger(f.r[0]).equals(BigInteger.valueOf(3))
            && decodeInteger(f.r[1]).equals(BigInteger.ONE),
        "qr");
    Fiber g = bareFiber();
    boolean ran2 = IntegerFastOps.evalPairToScratch(g, IntegerFastOps.DIV_MOD,
        conInteger(BigInteger.valueOf(-7)), conInteger(BigInteger.valueOf(2)),
        INFO_IS, INFO_IP, INFO_IN);
    check("int-pair-divmod",
        ran2 && decodeInteger(g.r[0]).equals(BigInteger.valueOf(-4))
            && decodeInteger(g.r[1]).equals(BigInteger.ONE),
        "dm");
  }

  private static void intGcdRows() {
    Con g = IntegerFastOps.evalGcdOrNull(bareFiber(),
        conInteger(BigInteger.valueOf(12)), conInteger(BigInteger.valueOf(8)),
        INFO_IS, INFO_IP, INFO_IN);
    check("int-gcd",
        g != null && decodeInteger(g).equals(BigInteger.valueOf(4)), "gcd");
    Con zero = IntegerFastOps.evalGcdOrNull(bareFiber(),
        conInteger(BigInteger.ZERO), conInteger(BigInteger.valueOf(-9)),
        INFO_IS, INFO_IP, INFO_IN);
    check("int-gcd-zero",
        zero != null && decodeInteger(zero).equals(BigInteger.valueOf(9)), "abs");
  }

  // --- Positive (+): bytestring pack/index round-trips. ---

  private static Info consInfo() {
    return Info.constructor(
        "B3Misc.:", 2, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info nilInfo() {
    return Info.constructor("B3Misc.[]", 1, new byte[0]);
  }

  private static Info w8Info() {
    return Info.constructor("B3Misc.W8#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info intInfo() {
    return Info.constructor("B3Misc.I#", 1, new byte[] {Abi.REP_WORD});
  }

  private static Info bsInfo() {
    return Info.constructor(
        "B3Misc.BS",
        1,
        new byte[] {Abi.REP_REF, Abi.REP_WORD});
  }

  private static Info fptrInfo() {
    return Info.constructor(
        "B3Misc.ForeignPtr", 1, new byte[] {Abi.REP_REF, Abi.REP_REF});
  }

  private static Info plainInfo() {
    return Info.constructor("B3Misc.PlainPtr", 1, new byte[] {Abi.REP_REF});
  }

  private static Object byteSpine(Info cons, Info w8, Object nil, long... bytes) {
    Object acc = nil;
    for (int i = bytes.length - 1; i >= 0; i--) {
      acc = new Con.R2(cons, new Con.W1(w8, bytes[i]), acc);
    }
    return acc;
  }

  private static Object boxedBs(Info bs, Info fp, Info pl, byte[] bytes) {
    ByteArray arr = ByteArrayOps.newPinnedByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      arr.writeInt8(i, bytes[i]);
    }
    Addr contents = ByteArrayOps.mutableByteArrayContents(arr);
    Con plain = Con.make(pl, null, new Object[] {arr});
    Con fptr = Con.make(fp, null, new Object[] {contents, plain});
    return Con.make(bs, new long[] {bytes.length}, new Object[] {fptr});
  }

  private static byte[] packedBytes(Object bsVal, Info bsI, Info fpI) {
    if (!(bsVal instanceof Con c) || c.info != bsI) {
      return null;
    }
    int n = (int) c.word(0);
    if (!(c.ref(0) instanceof Con fp) || fp.info != fpI) {
      return null;
    }
    if (!(fp.ref(0) instanceof Addr a)) {
      return null;
    }
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = a.readInt8Off(i);
    }
    return out;
  }

  private static Scheduler packScheduler() {
    return new Scheduler(1);
  }

  private static Fiber packFiber(Scheduler s) {
    Fiber f = s.newFiber(0);
    f.fuel = 1000;
    return f;
  }

  private static void bytestringRows() {
    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = packScheduler();
    Fiber f = packFiber(s);
    Object spine = byteSpine(cons, w8, nil, 1, 2, 3);
    int st = ByteStringPackOps.tryPackShort(
        f, spine, new Con.W1(intInfo(), 3),
        cons, nilI, nil, w8, bs, fp, pl, false);
    byte[] got = st == ByteStringPackOps.DONE ? packedBytes(f.r[0], bs, fp) : null;
    check("bytestring-pack",
        st == ByteStringPackOps.DONE && Arrays.equals(got, new byte[] {1, 2, 3}),
        "st=" + st);
    Fiber g = packFiber(s);
    Object spine2 = byteSpine(cons, w8, nil, 9, 10);
    int st2 = ByteStringPackOps.tryPackShort(
        g, spine2, null, cons, nilI, nil, w8, bs, fp, pl, false);
    byte[] got2 = st2 == ByteStringPackOps.DONE ? packedBytes(g.r[0], bs, fp) : null;
    check("bytestring-pack-unpacked-count",
        st2 == ByteStringPackOps.DONE && Arrays.equals(got2, new byte[] {9, 10}),
        "st=" + st2);
    Fiber h = packFiber(s);
    byte[] payload = new byte[] {10, 20, 30, 40};
    int sti = ByteStringOps.tryIndexByte(
        h, boxedBs(bs, fp, pl, payload), new Con.W1(intInfo(), 2), bs, fp, w8, false);
    Object r = h.r[0];
    check("bytestring-index",
        sti == ByteStringOps.DONE
            && r instanceof Con.W1 gotW && gotW.info == w8 && gotW.w0 == 30,
        "st=" + sti + " r=" + r);
    s.shutdown();
  }

  // --- Negative (-): exact refusals, declines, and untouched registers. ---

  private static void refusesExact(
      String name, Class<? extends Throwable> type, String exact, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name, type.isInstance(failure) && exact.equals(failure.getMessage()),
          "threw [" + failure + "] want [" + exact + "]");
      return;
    }
    check(name, false, "admitted");
  }

  private static void negativeRows() {
    refusesExact("neg-heapaddr-wrap-null", IllegalStateException.class,
        "REFUSED: anyToAddr# requires a lifted heap closure"
            + " (constructor, function/PAP, or thunk; never forced), got null",
        () -> HeapAddrOps.fromValue(null));
    Fiber f = bareFiber();
    f.w[0] = 0x123456789abcdef0L;
    check("neg-heapaddr-wrap-status",
        HeapAddrOps.anyToAddr(f, "nope") == Abi.FAULT
            && f.faultMessage() != null
            && f.faultMessage().contains("REFUSED")
            && f.faultMessage().contains("anyToAddr#")
            && f.w[0] == 0x123456789abcdef0L,
        "fault=" + f.faultMessage());
    Object original = box("provenance");
    Addr m = HeapAddrOps.fromValue(original);
    refusesExact("neg-heapaddr-token-message", IllegalStateException.class,
        "REFUSED: addrToAny# requires the zero-offset identity origin, got token 8",
        () -> HeapAddrOps.toValue(m.plus(8L)));
    Fiber g = bareFiber();
    g.w[0] = 0x123456789abcdef0L;
    check("neg-heapaddr-unwrap-status",
        HeapAddrOps.addrToAny(g, "nope") == Abi.FAULT
            && g.faultMessage() != null
            && g.faultMessage().contains("REFUSED")
            && g.faultMessage().contains("addrToAny#")
            && g.w[0] == 0x123456789abcdef0L,
        "fault=" + g.faultMessage());
    try {
      HeapAddrOps.anyToAddr(null, box("fiber"));
      check("neg-heapaddr-null-fiber", false, "admitted");
    } catch (NullPointerException expected) {
      check("neg-heapaddr-null-fiber", true);
    }

    Con cw = Con.ofWord1(1, 1L);
    refusesExact("neg-heapclosure-ref-noncon", IllegalStateException.class,
        "REFUSED: refField on a non-constructor value"
            + " (partial: ordinary boxed DataCons only)",
        () -> HeapClosureOps.refField(new Object(), 0));
    refusesExact("neg-heapclosure-word-index", IllegalStateException.class,
        "REFUSED: wordField index 1 outside constructor shape W1",
        () -> HeapClosureOps.wordField(cw, 1));
    refusesExact("neg-heapclosure-capture-prefix", IllegalArgumentException.class,
        "REFUSED: captured word prefix outside register bank (count=9, length=2)",
        () -> HeapClosureOps.captureWords(new long[] {1L, 2L}, 9));
    Fiber h = bareFiber();
    h.w[0] = 0x123456789abcdef0L;
    int status = HeapClosureOps.closureSize(h, new Object());
    check("neg-heapclosure-size-fault",
        status == Abi.FAULT
            && h.faultMessage() != null
            && h.faultMessage().contains("REFUSED")
            && h.faultMessage().contains("closureSize#")
            && h.w[0] == 0x123456789abcdef0L,
        "status=" + status + " fault=" + h.faultMessage());

    Object good = conInteger(BigInteger.valueOf(7));
    Object zero = conInteger(BigInteger.ZERO);
    check("neg-int-binary-unknown-op",
        IntegerFastOps.evalBinaryOrNull(bareFiber(), 99, good, good,
            INFO_IS, INFO_IP, INFO_IN) == null,
        "admitted");
    check("neg-int-binary-divzero",
        IntegerFastOps.evalBinaryOrNull(bareFiber(), IntegerFastOps.QUOT,
            good, zero, INFO_IS, INFO_IP, INFO_IN) == null,
        "admitted");
    check("neg-int-toword-op",
        !IntegerFastOps.evalToWord(bareFiber(), 99, good,
            INFO_IS, INFO_IP, INFO_IN),
        "admitted");
    check("neg-int-unary-op",
        IntegerFastOps.evalUnaryOrNull(bareFiber(), 99, good,
            INFO_IS, INFO_IP, INFO_IN) == null,
        "admitted");
    check("neg-int-pair-op",
        !IntegerFastOps.evalPairToScratch(bareFiber(), 7, good, good,
            INFO_IS, INFO_IP, INFO_IN),
        "admitted");
    Object thunk = probeThunk();
    check("neg-int-compare-unevaluated",
        IntegerFastOps.evalCompare(thunk, good, INFO_IS, INFO_IP, INFO_IN)
            == Integer.MIN_VALUE,
        "admitted");
    check("neg-int-gcd-unevaluated",
        IntegerFastOps.evalGcdOrNull(bareFiber(), thunk, good,
            INFO_IS, INFO_IP, INFO_IN) == null,
        "admitted");
    check("neg-int-pair-divzero",
        !IntegerFastOps.evalPairToScratch(bareFiber(), IntegerFastOps.QUOT_REM,
            good, zero, INFO_IS, INFO_IP, INFO_IN),
        "admitted");

    Info cons = consInfo();
    Info nilI = nilInfo();
    Info w8 = w8Info();
    Info bs = bsInfo();
    Info fp = fptrInfo();
    Info pl = plainInfo();
    Object nil = new Con.C0(nilI);
    Scheduler s = packScheduler();
    Fiber k = packFiber(s);
    Object spine = byteSpine(cons, w8, nil, 1, 2, 3);
    check("neg-bytestring-pack-overcap",
        ByteStringPackOps.tryPackShort(
            k, spine, new Con.W1(intInfo(), ByteStringPackOps.MAX_PACK + 1),
            cons, nilI, nil, w8, bs, fp, pl, false)
            == ByteStringPackOps.NO_PROGRESS,
        "admitted");
    Fiber k2 = packFiber(s);
    check("neg-bytestring-pack-mismatch",
        ByteStringPackOps.tryPackShort(
            k2, spine, new Con.W1(intInfo(), 2),
            cons, nilI, nil, w8, bs, fp, pl, false)
            == ByteStringPackOps.NO_PROGRESS,
        "admitted");
    byte[] payload = new byte[] {1, 2, 3};
    Fiber kk = packFiber(s);
    check("neg-bytestring-index-range",
        ByteStringOps.tryIndexByte(kk, boxedBs(bs, fp, pl, payload),
            new Con.W1(intInfo(), 3), bs, fp, w8, false)
            == ByteStringOps.NO_PROGRESS,
        "admitted");
    Fiber kk2 = packFiber(s);
    check("neg-bytestring-index-negative",
        ByteStringOps.tryIndexByte(kk2, boxedBs(bs, fp, pl, payload),
            new Con.W1(intInfo(), -1), bs, fp, w8, false)
            == ByteStringOps.NO_PROGRESS,
        "admitted");
    s.shutdown();

    check("neg-foreignptr-null-fiber",
        ForeignPtrOps.addConcFinalizer(null, new Object(), new Object(),
            FP_INFO, PLAIN_INFO, MALLOC_INFO, HASK_INFO, NOFIN_INFO,
            CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN) == ForeignPtrOps.FALLBACK,
        "admitted");
    RtsSwitchPoints.resetForTests();
    Weak.resetForTest();
    ForeignPtrOps.resetCacheForTest();
    try {
      Fiber e = stopFiber();
      Object sentinel = e.r[0];
      int depth = e.stackDepthRefs();
      MutVar mv = new MutVar(NOFIN);
      Con exotic = new Con.R2(MALLOC_INFO, new Object(), mv);
      int st = installSingle(e, exotic, new LogAction().pap());
      check("neg-foreignptr-exotic-key",
          st == ForeignPtrOps.FALLBACK
              && e.r[0] == sentinel && e.stackDepthRefs() == depth,
          "status=" + st);
      Fiber e2 = stopFiber();
      Object sentinel2 = e2.r[0];
      MutVar mv2 = new MutVar(NOFIN);
      int st2 = ForeignPtrOps.addConcFinalizersChained(
          e2, new Con.R1(PLAIN_INFO, mv2), new Object[] {new LogAction().pap()}, 2,
          FP_INFO, PLAIN_INFO, MALLOC_INFO, HASK_INFO, NOFIN_INFO,
          CFIN_INFO, CONS_INFO, NIL, UNIT, NOFIN);
      check("neg-foreignptr-chained-count",
          st2 == ForeignPtrOps.FALLBACK && e2.r[0] == sentinel2,
          "status=" + st2);
    } finally {
      RtsSwitchPoints.resetForTests();
      Weak.resetForTest();
      ForeignPtrOps.resetCacheForTest();
    }
  }

  public static void main(String[] args) throws Exception {
    inlineBudgets();
    hotZeroIndy();
    coldHelpersPresent();
    addrRows();
    closureRows();
    overflowRows();
    foreignPtrRows();
    floatRows();
    doubleRows();
    intBinaryRows();
    intCompareRows();
    intConvertRows();
    intUnaryRows();
    intPairRows();
    intGcdRows();
    bytestringRows();
    negativeRows();
    if (FAILURES.isEmpty()) {
      System.out.println("b3-heapmisc checks " + passed + " passed"
          + " (vm.info=" + VM_INFO + ")");
    } else {
      System.out.println("b3-heapmisc FAILURES " + FAILURES);
      System.exit(1);
    }
  }
}
