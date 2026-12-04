// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.List;

/**
 * B3 (perf-con-info-b3) checks for {@link Con}, {@link Closure}, {@link
 * Info}, and {@link UnboxedRet}.
 *
 * <p>General-purpose inline-budget remediation (zero benchmark/symbol
 * special-casing, zero new flags): the hot allocation/copy factories
 * ({@link Con#make}, {@link Con#makeOwned}) dispatch on the lane-kind
 * family into three small helpers plus the degenerate/unbounded default
 * arm (Note [Lane-kind family dispatch]); the {@link Con#tmcSlabPrepend}
 * steady-state append stays inline while allocating arms move to the
 * cold outline; {@link Info#withPrimResult} validation moves to its own
 * link-time outline; {@link UnboxedRet#fromBanks} splits into
 * word/double-only and reference-carrying arms. Every hot RTS entry in
 * the four owned files stays under HotSpot C2 {@code FreqInlineSize}
 * (325 B), measured from the real class bytes.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.PerfConInfoB3Check}.
 *
 * <p>Sections: family-dispatch regression (full shape matrix through the
 * unchanged {@link Con#shape} oracle), hot accessor/metadata/transition
 * agreement, closure contract, fail-closed refusals, inline budgets.
 */
public final class PerfConInfoB3Check {
  private PerfConInfoB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok b3-con-info: " + name : "FAIL b3-con-info: " + name + ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    passed = 0;
    try {
      regressionFamilyDispatch();
    } catch (Throwable t) {
      check("regression-dispatch-ran", false, t.toString());
    }
    try {
      positiveAccessors();
    } catch (Throwable t) {
      check("positive-accessors-ran", false, t.toString());
    }
    try {
      positiveInfoMetadata();
    } catch (Throwable t) {
      check("positive-info-ran", false, t.toString());
    }
    try {
      positiveUnboxedTransitions();
    } catch (Throwable t) {
      check("positive-unboxed-ran", false, t.toString());
    }
    try {
      positiveClosureContract();
    } catch (Throwable t) {
      check("positive-closure-ran", false, t.toString());
    }
    try {
      positiveTmcSlab();
    } catch (Throwable t) {
      check("positive-tmcslab-ran", false, t.toString());
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("negative-refusals-ran", false, t.toString());
    }
    try {
      budgetInline();
    } catch (Throwable t) {
      check("budget-inline-ran", false, t.toString());
    }
    System.out.println("perf-con-info-b3-cases " + (FAILURES.isEmpty() ? "ok" : "FAILED")
        + " passed=" + passed + " failed=" + FAILURES.size());
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static Info conInfo(String name, int tag) {
    return Info.constructor(name, tag, new byte[0]);
  }

  private static long[] words(int n, long base) {
    long[] w = new long[n];
    for (int i = 0; i < n; i++) {
      w[i] = base + i;
    }
    return w;
  }

  private static Object[] refs(int n) {
    Object[] r = new Object[n];
    for (int i = 0; i < n; i++) {
      r[i] = new Object();
    }
    return r;
  }

  private static Fiber bank() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, false);
  }

  /**
   * Regression: the lane-kind family dispatch maps every count pair
   * exactly like the unchanged {@link Con#shape} oracle. Payload counts,
   * tags, and lane values must agree for all {@code 0..9 x 0..9} pairs
   * through both {@link Con#make} and {@link Con#makeOwned}; exact
   * carrier classes are pinned for the flat tier and the {@link Con.ConN}
   * fallback. Any dispatch drift (wrong helper, lost default, aliased
   * singleton) fails here first.
   */
  private static void regressionFamilyDispatch() {
    int bad = 0;
    String miss = "";
    for (int w = 0; w <= 9; w++) {
      for (int r = 0; r <= 9; r++) {
        Info info = conInfo("B3.Matrix", 1000 + w * 16 + r);
        long[] wl = words(w, 5000L);
        Object[] rl = refs(r);
        Con c = Con.make(info, wl, rl);
        if (c.refCount() != r || c.wordCount() != w || c.tag() != info.tag) {
          bad++;
          miss = "make(" + w + "," + r + ")=" + c.getClass().getSimpleName();
          continue;
        }
        for (int i = 0; i < w; i++) {
          if (c.word(i) != wl[i]) {
            bad++;
            miss = "make(" + w + "," + r + ").word(" + i + ")";
          }
        }
        for (int i = 0; i < r; i++) {
          if (c.ref(i) != rl[i]) {
            bad++;
            miss = "make(" + w + "," + r + ").ref(" + i + ")";
          }
        }
        Object owner = new Object();
        Con o = Con.makeOwned(info, wl, rl, owner);
        if (o.refCount() != r || o.wordCount() != w || o.tag() != info.tag
            || o.compactOwner() != owner) {
          bad++;
          miss = "makeOwned(" + w + "," + r + ")=" + o.getClass().getSimpleName();
        }
      }
    }
    check("regression-matrix-counts", bad == 0, bad + " mismatches, first " + miss);

    check("regression-flat-c0",
        Con.make(conInfo("B3.C0", 1), null, null) instanceof Con.C0,
        "named nullary missed C0");
    check("regression-flat-w1",
        Con.make(conInfo("B3.W1", 2), new long[] {9L}, new Object[0]) instanceof Con.W1,
        "missed W1");
    Con w4probe = Con.make(conInfo("B3.W4", 3), new long[] {1L, 2L, 3L, 4L}, new Object[0]);
    check("regression-flat-w4", w4probe instanceof Con.W4, "missed W4");
    check("regression-flat-r8",
        Con.make(conInfo("B3.R8", 4), new long[0], refs(8)) instanceof Con.R8,
        "missed R8");
    check("regression-flat-w3r1",
        Con.make(conInfo("B3.W3R1", 5), new long[] {1L, 2L, 3L}, refs(1))
            instanceof Con.W3R1,
        "missed W3R1");
    check("regression-flat-w2r3",
        Con.make(conInfo("B3.W2R3", 6), new long[] {1L, 2L}, refs(3))
            instanceof Con.W2R3,
        "missed W2R3");
    check("regression-wide-conn-word",
        Con.make(conInfo("B3.NW", 7), new long[5], new Object[0]) instanceof Con.ConN,
        "(5,0) missed the ConN fallback");
    check("regression-wide-conn-ref",
        Con.make(conInfo("B3.NR", 8), new long[0], refs(9)) instanceof Con.ConN,
        "(0,9) missed the ConN fallback");
    check("regression-wide-conn-mixed",
        Con.make(conInfo("B3.NM", 9), new long[] {1L, 2L, 3L}, refs(2))
            instanceof Con.ConN,
        "(3,2) missed the ConN fallback");
    check("regression-wide-conn-w44",
        Con.make(conInfo("B3.N44", 10), new long[] {1L, 2L, 3L, 4L}, refs(4))
            instanceof Con.ConN,
        "(4,4) missed the ConN fallback");
    Object owner = new Object();
    check("regression-owned-never-singleton",
        Con.makeOwned(conInfo("B3.O0", 11), null, null, owner) instanceof Con.C0
            && Con.makeOwned(conInfo("B3.O0", 11), null, null, owner) != Con.of0(11)
            && Con.makeOwned(conInfo("B3.O0", 11), null, null, owner).compactOwner() == owner,
        "owned nullary aliased the singleton or lost its owner");
    check("regression-owned-wide-conn",
        Con.makeOwned(conInfo("B3.ON", 12), new long[6], refs(6), owner)
            instanceof Con.ConN,
        "owned (6,6) missed the ConN fallback");

    // shape() oracle agreement: the family dispatch must select the same
    // carrier class the shape rule names, for every flat count pair.
    int shapeBad = 0;
    for (int w = 0; w <= 4; w++) {
      for (int r = 0; r <= 8; r++) {
        Con.Shape s = Con.shape(w, r);
        if (s == Con.Shape.N) {
          continue;
        }
        Info info = conInfo("B3.Shape" + s, 200 + w * 16 + r);
        Con c = Con.make(info, words(w, 1L), refs(r));
        String simple = c.getClass().getSimpleName();
        String want = s.name();
        // Owned-nest carriers (W1R3Owned et al.) never surface here;
        // make() must answer the plain shape name exactly.
        if (!simple.equals(want) && !(s == Con.Shape.C0 && simple.equals("C0"))) {
          shapeBad++;
        }
      }
    }
    check("regression-shape-oracle", shapeBad == 0, shapeBad + " shape/dispatch disagreements");

    // Defensive-copy contract: make() clones caller arrays (ConN path),
    // ofTrustedArrays() takes ownership.
    long[] wl = new long[] {11L, 12L, 13L, 14L, 15L};
    Object[] rl = refs(9);
    Con cloned = Con.make(conInfo("B3.Clone", 21), wl, rl);
    wl[0] = -1L;
    rl[0] = "mutated";
    check("regression-make-clones",
        cloned.word(0) == 11L && !"mutated".equals(cloned.ref(0)),
        "make(ConN) aliases caller arrays");
    long[] tw = new long[] {21L, 22L, 23L, 24L, 25L};
    Object[] tr = refs(9);
    Con.ConN trusted = Con.ofTrustedArrays(conInfo("B3.Trust", 22), tw, tr);
    check("regression-trusted-takes-ownership",
        trusted.word(0) == 21L && trusted.ref(0) == tr[0],
        "ofTrustedArrays lost the handed-over lanes");
  }

  /** Positive (+): hot tag/field/payload accessors agree everywhere. */
  private static void positiveAccessors() {
    Object p = new Object();
    Con w1 = Con.make(conInfo("B3.AW1", 1), new long[] {13L}, new Object[0]);
    Con w2 = Con.make(conInfo("B3.AW2", 2), new long[] {1L, 2L}, new Object[0]);
    Con r1 = Con.make(conInfo("B3.AR1", 3), new long[0], new Object[] {p});
    Con r2 = Con.make(conInfo("B3.AR2", 4), new long[0], new Object[] {p, p});
    Con w1r2 = Con.make(conInfo("B3.AMX", 5), new long[] {9L}, new Object[] {p, p});
    check("positive-word0-direct", w1.word0() == 13L && w1.word(0) == w1.word0(),
        "W1.word0 drifted from word(0)");
    check("positive-w2-lanes", w2.word(0) == 1L && w2.word(1) == 2L,
        "W2 lane values drifted");
    check("positive-ref0-direct", r1.ref0() == p && r1.ref(0) == r1.ref0(),
        "R1.ref0 drifted from ref(0)");
    check("positive-ref01-direct", r2.ref0() == p && r2.ref1() == p,
        "R2.ref0/ref1 drifted");
    check("positive-mixed-direct",
        w1r2.word0() == 9L && w1r2.ref0() == p && w1r2.ref1() == p,
        "W1R2 convenience accessors drifted");
    boolean tagsOk = true;
    for (int tag = 0; tag < 64; tag++) {
      if (Con.of0(tag).tag() != tag || Con.of0(tag) != Con.of0(tag)) {
        tagsOk = false;
      }
    }
    check("positive-of0-singletons", tagsOk, "of0 singleton/tag drift");
    Info intInfo = Info.constructor("GHC.Internal.Types.I#", 1,
        new byte[] {Abi.REP_WORD}, new String[] {"word"});
    check("positive-boxint-cache",
        Con.boxInt(intInfo, 7L) == Con.boxInt(intInfo, 7L),
        "INTLIKE in-range boxing lost cache identity");
    boolean intCache = true;
    for (long v = -129; v <= 257; v++) {
      Con a = Con.boxInt(intInfo, v);
      if (a.tag() != intInfo.tag) {
        intCache = false;
      }
      if (v >= -128 && v <= 255 && a != Con.boxInt(intInfo, v)) {
        intCache = false;
      }
      if ((v < -128 || v > 255) && a == Con.boxInt(intInfo, v)) {
        intCache = false;
      }
    }
    check("positive-boxint-range", intCache, "INTLIKE cache boundary drift");
    Info charInfo = Info.constructor("GHC.Internal.Types.C#", 2,
        new byte[] {Abi.REP_WORD}, new String[] {"word"});
    boolean charCache = true;
    for (long v = -2; v <= 258; v++) {
      Con a = Con.boxChar(charInfo, v);
      if (a.tag() != charInfo.tag) {
        charCache = false;
      }
      if (v >= 0 && v <= 255 && a != Con.boxChar(charInfo, v)) {
        charCache = false;
      }
      if ((v < 0 || v > 255) && a == Con.boxChar(charInfo, v)) {
        charCache = false;
      }
    }
    check("positive-boxchar-range", charCache, "CHARLIKE cache boundary drift");
    check("positive-boxintw1-typed",
        Con.boxIntW1(intInfo, 3L) == Con.boxInt(intInfo, 3L)
            && Con.boxIntW1(intInfo, 300L).word0() == 300L,
        "boxIntW1 drifted from boxInt");
    check("positive-boxcharw1-typed",
        Con.boxCharW1(charInfo, 65L) == Con.boxChar(charInfo, 65L)
            && Con.boxCharW1(charInfo, 300L).word0() == 300L,
        "boxCharW1 drifted from boxChar");
  }

  /** Positive (+): {@link Info} metadata reads agree end to end. */
  private static void positiveInfoMetadata() {
    byte[] reps = new byte[] {Abi.REP_REF, Abi.REP_WORD};
    String[] sem = new String[] {"lifted", "word"};
    Info meta = Info.constructor("B3.Meta", 9, reps, sem);
    check("positive-field-geometry",
        meta.fieldCount() == 2 && meta.fieldRep(0) == Abi.REP_REF && meta.fieldRep(1) == Abi.REP_WORD,
        "fieldRep geometry drifted");
    check("positive-field-semantics",
        meta.hasSemanticFieldReps() && "lifted".equals(meta.fieldSemanticRep(0))
            && meta.fieldIsClosure(0) && !meta.fieldIsClosure(1),
        "semantic field tags drifted");
    check("positive-field-no-semantics",
        !Info.constructor("B3.Plain", 10, new byte[0]).hasSemanticFieldReps(),
        "legacy descriptor gained semantic tags");
    check("positive-charge-word",
        Info.constructor("GHC.Internal.Types.I#", 1,
            new byte[] {Abi.REP_WORD}, new String[] {"word"}).chargeBytes == 16L,
        "I# charge drifted from 16B");
    check("positive-charge-nullary",
        Info.constructor("B3.Nil", 1, new byte[0]).chargeBytes == 16L,
        "nullary charge drifted from 16B");
    ProbeCode probe = new ProbeCode();
    Info block = Info.block(probe, 7, Abi.FUNCTION, "b3probe", 1, 1, 0, 0);
    check("positive-charge-block", block.chargeBytes == 16L + 8L * (1 + 1),
        "block charge drifted");
    check("positive-native-type",
        Info.constrNativeType(1, 0) == 2 && Info.constrNativeType(0, 1) == 3
            && Info.constrNativeType(2, 0) == 4 && Info.constrNativeType(1, 1) == 5
            && Info.constrNativeType(0, 2) == 6 && Info.constrNativeType(0, 0) == 7
            && Info.constrNativeType(3, 3) == 1,
        "constrNativeType drifted");
    check("positive-lexical-cc",
        block.lexicalCostCenterId != 0L
            && Info.block(probe, 8, Abi.FUNCTION, "<synthetic>", 0, 0, 0, 0)
                .lexicalCostCenterId == 0L
            && Info.constructor("B3.K", 1, new byte[0]).lexicalCostCenterId == 0L,
        "lexical cost-center derivation drifted");

    // Scalar-result lane: every box kind round-trips through boxPrim.
    Info wordBox = Info.constructor("B3.WBox", 1,
        new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Info thunkInfo = Info.thunk(probe, 3, "b3scalar");
    Info intBox = Info.constructor("GHC.Internal.Types.I#", 1,
        new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Info charBox = Info.constructor("GHC.Internal.Types.C#", 1,
        new byte[] {Abi.REP_WORD}, new String[] {"word"});
    check("positive-boxprim-conw1",
        thunkInfo.withPrimResult(wordBox, Info.BOX_CON_W1).boxPrim(123L).word0() == 123L,
        "BOX_CON_W1 round trip failed");
    check("positive-boxprim-intcache",
        thunkInfo.withPrimResult(intBox, Info.BOX_INT_CACHE).boxPrim(7L)
            == Con.boxInt(intBox, 7L),
        "BOX_INT_CACHE missed the static cache");
    check("positive-boxprim-charcache",
        thunkInfo.withPrimResult(charBox, Info.BOX_CHAR_CACHE).boxPrim(65L)
            == Con.boxChar(charBox, 65L),
        "BOX_CHAR_CACHE missed the static cache");
    check("positive-boxprim-word",
        thunkInfo.withPrimResult(wordBox, Info.BOX_WORD).boxPrim(-5L).word0() == -5L,
        "BOX_WORD round trip failed");
    double pi = 3.14159;
    check("positive-boxprim-double",
        Double.longBitsToDouble(
            thunkInfo.withPrimResult(wordBox, Info.BOX_DOUBLE)
                .boxPrim(Double.doubleToRawLongBits(pi)).word0()) == pi,
        "BOX_DOUBLE bit-preserving round trip failed");
    float fe = 1.5f;
    check("positive-boxprim-float",
        Float.intBitsToFloat((int)
            thunkInfo.withPrimResult(wordBox, Info.BOX_FLOAT)
                .boxPrim(Float.floatToRawIntBits(fe)).word0()) == fe,
        "BOX_FLOAT bit-preserving round trip failed");
    Info derived = thunkInfo.withPrimResult(wordBox, Info.BOX_WORD);
    check("positive-withprim-copy",
        derived != thunkInfo && derived.resultConInfo == wordBox
            && derived.primBoxKind == Info.BOX_WORD && "b3scalar".equals(derived.name),
        "withPrimResult copy lost descriptor fields");

    // Direct-entry metadata: no-code and non-FUNCTION entries refuse null-safe.
    check("positive-directentry-nonfunction",
        Info.constructor("B3.D", 1, new byte[0]).directEntry() == null,
        "constructor descriptor grew a direct entry");
    check("positive-unboxedentry-guards",
        block.unboxedEntry(null) == null
            && Info.constructor("B3.U", 1, new byte[0]).unboxedEntry(
                java.lang.invoke.MethodType.methodType(
                    UnboxedRet.RetWW.class, Fiber.class)) == null,
        "unboxedEntry admitted a null type or a non-FUNCTION");

    // Lazy heap-info machinery without native images: null and throwing
    // suppliers stay unavailable (fail-closed), and a lazy registration
    // flips the code-free PAP predicate exactly.
    Info pic = Pap.descriptor("b3pap");
    check("positive-pap-codefree", pic.isCodeFreePapDescriptor(),
        "fresh PAP descriptor is not code-free");
    pic.attachHeapInfoLazy(() -> null);
    check("positive-pap-nolonger-codefree", !pic.isCodeFreePapDescriptor(),
        "lazy heap-info registration did not flip the PAP predicate");
    check("positive-heapinfo-lazy-null", pic.heapInfo() == null,
        "null heap-info supplier did not stay unavailable");
    Info pic2 = Pap.descriptor("b3pap2");
    pic2.attachHeapInfoLazy(() -> {
      throw new IllegalStateException("no image");
    });
    check("positive-heapinfo-lazy-throw", pic2.heapInfo() == null,
        "throwing heap-info supplier did not stay unavailable");

    // Packed descriptor-table fill: THUNK/FUNCTION/other block modes plus
    // the PAP-descriptor mode.
    Info[] dst = new Info[3];
    Info.initPackedInfos(probe, dst, "3,6,1,2,3,4,5,0;4,1,0,1,7,0,0,0;5,2,0,0,0,1,2,0;",
        "b3thunk\0b3fun\0b3ret\0", 0);
    check("positive-packed-thunk",
        dst[0].kind == Abi.THUNK && dst[0].wordArgs == 1 && dst[0].refArgs == 2
            && dst[0].wordSlots == 4 && dst[0].refSlots == 5 && "b3thunk".equals(dst[0].name),
        "packed THUNK entry misdecoded");
    check("positive-packed-function",
        dst[1].kind == Abi.FUNCTION && dst[1].formalArity == 7 && "b3fun".equals(dst[1].name),
        "packed FUNCTION entry misdecoded");
    check("positive-packed-retpoint",
        dst[2].kind == Abi.RETURN_POINT && "b3ret".equals(dst[2].name),
        "packed return-point entry misdecoded");
    Info[] papDst = new Info[2];
    Info.initPackedInfos(null, papDst, "", "pa\0pb\0", 0);
    check("positive-packed-pap",
        papDst[0].kind == Abi.PAP && papDst[1].kind == Abi.PAP,
        "packed PAP-descriptor mode misdecoded");

    // invokeDirect trampolines delegate to the Code entry points.
    Fiber f = bank();
    check("positive-invokedirect0", block.invokeDirect0(f) == 41, "invokeDirect0 misrouted");
    check("positive-invokedirectw1", block.invokeDirectW1(f, 40L) == 41, "invokeDirectW1 misrouted");
    check("positive-invokedirectr3",
        block.invokeDirectR3(f, new Object(), new Object(), new Object()) == 43,
        "invokeDirectR3 misrouted");
    check("positive-invokedirectw1r2",
        block.invokeDirectW1R2(f, 1L, new Object(), new Object()) == 44,
        "invokeDirectW1R2 misrouted");
  }

  /** Direct-entry probe code for the invokeDirect legs. */
  private static final class ProbeCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      return null;
    }

    @Override
    public int runDirect0(int label, Fiber f) {
      return 41;
    }

    @Override
    public int runDirectW1(int label, Fiber f, long w0) {
      return (int) (w0 + 1);
    }

    @Override
    public int runDirectR3(int label, Fiber f, Object a, Object b, Object c) {
      return 43;
    }

    @Override
    public int runDirectW1R2(int label, Fiber f, long w0, Object a, Object b) {
      return 44;
    }
  }

  /** Positive (+): {@link UnboxedRet} fast transitions agree lane for lane. */
  private static void positiveUnboxedTransitions() {
    // fromBanks: all twelve count-unambiguous triples build the exact carrier.
    check("positive-frombanks-ww", fromBanksCarrier(2, 0, 0) == UnboxedRet.RetWW.class,
        "fromBanks(2,0,0) missed RetWW");
    check("positive-frombanks-www", fromBanksCarrier(3, 0, 0) == UnboxedRet.RetWWW.class,
        "fromBanks(3,0,0) missed RetWWW");
    check("positive-frombanks-wwww", fromBanksCarrier(4, 0, 0) == UnboxedRet.RetWWWW.class,
        "fromBanks(4,0,0) missed RetWWWW");
    check("positive-frombanks-wd", fromBanksCarrier(2, 0, 1) == UnboxedRet.RetWD.class,
        "fromBanks(2,0,1) missed RetWD");
    check("positive-frombanks-dd", fromBanksCarrier(2, 0, 2) == UnboxedRet.RetDD.class,
        "fromBanks(2,0,2) missed RetDD");
    check("positive-frombanks-ddd", fromBanksCarrier(3, 0, 3) == UnboxedRet.RetDDD.class,
        "fromBanks(3,0,3) missed RetDDD");
    check("positive-frombanks-dddd", fromBanksCarrier(4, 0, 4) == UnboxedRet.RetDDDD.class,
        "fromBanks(4,0,4) missed RetDDDD");
    check("positive-frombanks-wr", fromBanksCarrier(1, 1, 0) == UnboxedRet.RetWR.class,
        "fromBanks(1,1,0) missed RetWR");
    check("positive-frombanks-w2r1", fromBanksCarrier(2, 1, 0) == UnboxedRet.RetW2R1.class,
        "fromBanks(2,1,0) missed RetW2R1");
    check("positive-frombanks-rr", fromBanksCarrier(0, 2, 0) == UnboxedRet.RetRR.class,
        "fromBanks(0,2,0) missed RetRR");
    check("positive-frombanks-rrr", fromBanksCarrier(0, 3, 0) == UnboxedRet.RetRRR.class,
        "fromBanks(0,3,0) missed RetRRR");
    check("positive-frombanks-rrrr", fromBanksCarrier(0, 4, 0) == UnboxedRet.RetRRRR.class,
        "fromBanks(0,4,0) missed RetRRRR");
    Fiber f = bank();
    f.w[0] = 11L;
    f.w[1] = Double.doubleToRawLongBits(2.5);
    UnboxedRet wd = UnboxedRet.fromBanks(f, 2, 0, 1);
    check("positive-frombanks-wd-values",
        wd instanceof UnboxedRet.RetWD rw && rw.w0 == 11L && rw.d0 == 2.5,
        "RetWD lane values drifted");
    Fiber g = bank();
    Object marker = new Object();
    g.w[0] = 13L;
    g.w[1] = 14L;
    g.r[0] = marker;
    UnboxedRet w2r1 = UnboxedRet.fromBanks(g, 2, 1, 0);
    check("positive-frombanks-w2r1-values",
        w2r1 instanceof UnboxedRet.RetW2R1 rr && rr.w0 == 13L && rr.w1 == 14L && rr.r0 == marker,
        "RetW2R1 lane values drifted");

    // fromCarrier: the exact-class entry serves every admitted shape.
    Class<?>[] carriers = {
      UnboxedRet.RetWW.class, UnboxedRet.RetWWW.class, UnboxedRet.RetWWWW.class,
      UnboxedRet.RetWD.class, UnboxedRet.RetDD.class, UnboxedRet.RetWR.class,
      UnboxedRet.RetW2R1.class, UnboxedRet.RetRR.class, UnboxedRet.RetRW.class,
      UnboxedRet.RetRRR.class, UnboxedRet.RetDW.class, UnboxedRet.RetRWW.class,
      UnboxedRet.RetWRR.class, UnboxedRet.RetRRW.class, UnboxedRet.RetRRRR.class,
      UnboxedRet.RetDR.class, UnboxedRet.RetRD.class, UnboxedRet.RetDDD.class,
      UnboxedRet.RetWWD.class, UnboxedRet.RetWDW.class, UnboxedRet.RetDWW.class,
      UnboxedRet.RetWDD.class, UnboxedRet.RetDWD.class, UnboxedRet.RetDDW.class,
      UnboxedRet.RetDDDD.class, UnboxedRet.RetDWWW.class, UnboxedRet.RetWDWW.class,
      UnboxedRet.RetWWDW.class, UnboxedRet.RetWWWD.class, UnboxedRet.RetDDWW.class,
      UnboxedRet.RetDWDW.class, UnboxedRet.RetDWWD.class, UnboxedRet.RetWDDW.class,
      UnboxedRet.RetWDWD.class, UnboxedRet.RetWWDD.class, UnboxedRet.RetDDDW.class,
      UnboxedRet.RetDDWD.class, UnboxedRet.RetDWDD.class, UnboxedRet.RetWDDD.class,
    };
    int carrierBad = 0;
    String carrierMiss = "";
    for (Class<?> carrier : carriers) {
      Fiber h = bank();
      h.w[0] = Double.doubleToRawLongBits(1.25);
      h.w[1] = 21L;
      h.w[2] = Double.doubleToRawLongBits(3.5);
      h.w[3] = 22L;
      h.r[0] = new Object();
      h.r[1] = new Object();
      h.r[2] = new Object();
      h.r[3] = new Object();
      UnboxedRet got = UnboxedRet.fromCarrier(carrier, h);
      if (got == null || got.getClass() != carrier) {
        carrierBad++;
        carrierMiss = carrier.getSimpleName();
      }
    }
    check("positive-fromcarrier-all39", carrierBad == 0 && carriers.length == 39,
        carrierBad + " mismatches, first " + carrierMiss);
    Fiber v = bank();
    Object m0 = new Object();
    Object m1 = new Object();
    v.w[0] = Double.doubleToRawLongBits(9.5);
    v.r[0] = m0;
    UnboxedRet dr = UnboxedRet.fromCarrier(UnboxedRet.RetDR.class, v);
    check("positive-fromcarrier-dr-values",
        dr instanceof UnboxedRet.RetDR d && d.d0 == 9.5 && d.r0 == m0,
        "RetDR lane values drifted");
    Fiber w = bank();
    w.w[0] = 31L;
    w.w[1] = 32L;
    w.r[0] = m0;
    w.r[1] = m1;
    UnboxedRet rrw = UnboxedRet.fromCarrier(UnboxedRet.RetRRW.class, w);
    check("positive-fromcarrier-rrw-values",
        rrw instanceof UnboxedRet.RetRRW q && q.r0 == m0 && q.r1 == m1 && q.w0 == 31L,
        "RetRRW lane values drifted");
  }

  private static Class<?> fromBanksCarrier(int words, int refs, int doubles) {
    Fiber f = bank();
    f.w[0] = 1L;
    f.w[1] = 2L;
    f.w[2] = 3L;
    f.w[3] = 4L;
    f.r[0] = new Object();
    f.r[1] = new Object();
    f.r[2] = new Object();
    f.r[3] = new Object();
    return UnboxedRet.fromBanks(f, words, refs, doubles).getClass();
  }

  /** Positive (+): the {@link Closure} fast-apply contract is intact. */
  private static void positiveClosureContract() {
    java.lang.reflect.Method[] methods = Closure.class.getDeclaredMethods();
    check("positive-closure-arity", methods.length == 7,
        "Closure declares " + methods.length + " methods, want 7");
    boolean allAbstract = true;
    boolean hasShapeTag = false;
    for (java.lang.reflect.Method m : methods) {
      allAbstract &= Modifier.isAbstract(m.getModifiers());
      hasShapeTag |= m.getName().equals("shapeTag");
    }
    check("positive-closure-abstract", allAbstract, "Closure gained a concrete method");
    check("positive-closure-shapetag", hasShapeTag, "Closure lost shapeTag");
    check("positive-closure-pap", Closure.class.isAssignableFrom(Pap.class),
        "Pap stopped implementing Closure");
    check("positive-closure-pap-sealed",
        Pap.class.isSealed() && Modifier.isAbstract(Pap.class.getModifiers()),
        "Pap lost its sealed-abstract shape");
  }

  /**
   * Positive (+): the TMC chunked-accumulator state machine materializes
   * exactly (nil entry, 1-element fast path, root-slab growth, fill
   * seal, ladder chaining). This is the steady-state path the B3
   * {@link Con#tmcSlabPrepend} hot/cold split preserves.
   */
  private static void positiveTmcSlab() {
    Info info = conInfo("B3.TMC", 5);
    Con nil = Con.of0(0);
    Object e1 = new Object();
    Object e2 = new Object();
    Con one = Con.tmcSlabPrepend(info, e1, nil);
    check("positive-tmcslab-first",
        one instanceof Con.R2 r2 && r2.r0 == e1 && r2.r1 == nil,
        "genuine-nil entry missed the exact 1-element cell");
    Con two = Con.tmcSlabPrepend(info, e2, one);
    check("positive-tmcslab-convert",
        two instanceof Con.TmcSlab s && s.len == 2 && !s.sealed
            && s.elems[0] == e1 && s.elems[1] == e2 && s.prev == null
            && s.baseCount == 0 && s.cap == Con.TmcSlab.SLAB_ROOT,
        "second element missed the root-slab conversion");
    Con acc = two;
    for (int i = 2; i < Con.TmcSlab.SLAB_ROOT; i++) {
      acc = Con.tmcSlabPrepend(info, new Object(), acc);
    }
    check("positive-tmcslab-fill",
        acc instanceof Con.TmcSlab s && s.len == s.cap && s.sealed
            && s.totalCount() == Con.TmcSlab.SLAB_ROOT,
        "root slab did not fill and seal at cap");
    Con chained = Con.tmcSlabPrepend(info, new Object(), acc);
    check("positive-tmcslab-chain",
        chained instanceof Con.TmcSlab s && s.len == 1 && !s.sealed
            && s.prev == acc && s.baseCount == Con.TmcSlab.SLAB_ROOT
            && s.cap == Con.TmcSlab.SLAB_NEXT,
        "full slab did not chain down the ladder");
    Con synthetic = Con.tmcSlabPrepend(info, new Object(), null);
    check("positive-tmcslab-synthetic",
        synthetic instanceof Con.TmcSlab s && s.len == 1 && s.prev == null,
        "synthetic-empty entry missed the root slab");
    // In-place appends on a live slab allocate nothing observable here:
    // the same slab instance serves every append below cap (the append
    // that fills it still returns the same slab, now sealed).
    Con.TmcSlab live = (Con.TmcSlab) Con.tmcSlabPrepend(
        info, new Object(), Con.tmcSlabPrepend(info, new Object(), Con.of0(1)));
    boolean same = live.len == 2 && !live.sealed;
    for (int i = 2; i < Con.TmcSlab.SLAB_ROOT; i++) {
      if (Con.tmcSlabPrepend(info, new Object(), live) != live) {
        same = false;
      }
    }
    check("positive-tmcslab-inplace", same, "steady-state append allocated");
  }

  /** Negative (-): every refusal shape fails closed deterministically. */
  private static void negativeRefusals() {
    expectIllegalArgument("negative-of0-tag", () -> Con.of0(-1));
    expectIllegalArgument("negative-of-tag", () -> Con.of(-3, Con.EMPTY_REFS, Con.EMPTY_WORDS));
    expectIllegalArgument("negative-tmcslab-foreign",
        () -> Con.tmcSlabPrepend(conInfo("B3.TMC", 1), new Object(), 42));
    ProbeCode probe = new ProbeCode();
    Info thunkInfo = Info.thunk(probe, 3, "b3neg");
    expectIllegalState("negative-boxprim-nolane", () -> thunkInfo.boxPrim(5L));
    expectIllegalState("negative-withprim-nonthunk",
        () -> Info.block(probe, 1, Abi.FUNCTION, "b3f", 0, 0, 0, 0)
            .withPrimResult(conInfo("B3.X", 1), Info.BOX_WORD));
    expectIllegalState("negative-withprim-singleton",
        () -> ThunkUpdate.frame().withPrimResult(conInfo("B3.X", 1), Info.BOX_WORD));
    expectNullPointer("negative-withprim-nullresult",
        () -> thunkInfo.withPrimResult(null, Info.BOX_WORD));
    expectIllegalArgument("negative-withprim-nonctor",
        () -> thunkInfo.withPrimResult(
            Info.thunk(probe, 4, "b3t2"), Info.BOX_WORD));
    expectIllegalArgument("negative-withprim-badkind",
        () -> thunkInfo.withPrimResult(conInfo("B3.X", 1), (byte) 99));
    expectIllegalState("negative-withlexical-singleton",
        () -> ThunkUpdate.frame().withLexicalCostCenterId(5L));
    try {
      UnboxedRet.fromBanks(bank(), 5, 5, 0);
      check("negative-frombanks-refused", false, "no throw for (5,5,0)");
    } catch (LinkageError e) {
      check("negative-frombanks-refused",
          "REFUSED: UnboxedRet has no carrier for 5 words, 5 refs, 0 doubles".equals(e.getMessage()),
          "wrong message: " + e.getMessage());
    }
    try {
      UnboxedRet.fromBanks(bank(), 1, 1, 1);
      check("negative-frombanks-doubles-refused", false, "no throw for (1,1,1)");
    } catch (LinkageError e) {
      check("negative-frombanks-doubles-refused", true, "");
    }
    try {
      UnboxedRet.fromCarrier(String.class, bank());
      check("negative-fromcarrier-refused", false, "no throw for String");
    } catch (LinkageError e) {
      check("negative-fromcarrier-refused",
          e.getMessage() != null && e.getMessage().startsWith("REFUSED: UnboxedRet has no carrier for "),
          "wrong message: " + e.getMessage());
    }
    Con r1 = Con.ofRef1(7, new Object());
    expectIndexOutOfBounds("negative-r1-ref1", () -> r1.ref(1));
    expectIndexOutOfBounds("negative-r1-ref1-conv", () -> r1.ref1());
    expectIndexOutOfBounds("negative-r1-word", () -> r1.word(0));
    expectIndexOutOfBounds("negative-c0-ref", () -> Con.of0(3).ref(0));
    expectIndexOutOfBounds("negative-c0-word", () -> Con.of0(3).word(0));
    Con.ConN conn = new Con.ConN(conInfo("B3.CN", 30), new long[] {1L}, new Object[] {new Object()});
    expectIndexOutOfBounds("negative-conn-ref-oob", () -> conn.ref(3));
    expectIndexOutOfBounds("negative-conn-word-oob", () -> conn.word(4));
    expectIllegalState("negative-semantic-missing",
        () -> Info.constructor("B3.S", 1, new byte[0]).fieldSemanticRep(0));
    expectIllegalState("negative-isclosure-missing",
        () -> Info.constructor("B3.S", 1, new byte[0]).fieldIsClosure(0));
    expectIllegalArgument("negative-packed-range",
        () -> Info.initPackedInfos(probe, new Info[1], "0,6,0,0,0,0,0,0;", "x\0", 1));
    expectIllegalArgument("negative-packed-truncated",
        () -> Info.initPackedInfos(probe, new Info[1], "0,6,0", "x\0", 0));
    expectIllegalState("negative-lazy-double",
        () -> {
          Info d = Pap.descriptor("b3neg-dup");
          d.attachHeapInfoLazy(() -> null);
          d.attachHeapInfoLazy(() -> null);
        });
    expectNullPointer("negative-lazy-null",
        () -> Pap.descriptor("b3neg-null").attachHeapInfoLazy(null));
    expectNullPointer("negative-directentry-null",
        () -> Info.constructor("B3.DE", 1, new byte[0])
            .attachDirectEntry(null));

    // Compact-seam no-op edges: shared static boxes never gain an owner
    // edge and are never marked guest-static (INV-HEAP-001/005: caches
    // stay pristine values, never roots or region members).
    Info cacheInfo = Info.constructor("GHC.Internal.Types.I#", 1,
        new byte[] {Abi.REP_WORD}, new String[] {"word"});
    Con cached = Con.boxInt(cacheInfo, 7L);
    Object region = new Object();
    cached.setCompactOwner(region);
    cached.markGuestStatic();
    check("negative-shared-box-pristine",
        cached.compactOwner() == null && !cached.isGuestStatic(),
        "shared INTLIKE box gained an owner edge or static mark");
    // Ordinary carriers keep exact edges: set, read, clear.
    Con plain = Con.ofWord1(31, 77L);
    plain.setCompactOwner(region);
    boolean setOk = plain.compactOwner() == region;
    plain.setCompactOwner(null);
    check("negative-owner-edge", setOk && plain.compactOwner() == null,
        "ordinary compact-owner edge did not round-trip");
    Con guest = Con.ofWord1(32, 78L);
    guest.markGuestStatic();
    check("negative-guest-static", guest.isGuestStatic(), "markGuestStatic lost the mark");
  }

  private static void expectIllegalArgument(String name, Runnable body) {
    try {
      body.run();
    } catch (IllegalArgumentException expected) {
      check(name, true, "");
      return;
    } catch (Throwable t) {
      check(name, false, "wrong throw " + t);
      return;
    }
    check(name, false, "no throw");
  }

  private static void expectIllegalState(String name, Runnable body) {
    try {
      body.run();
    } catch (IllegalStateException expected) {
      check(name, true, "");
      return;
    } catch (Throwable t) {
      check(name, false, "wrong throw " + t);
      return;
    }
    check(name, false, "no throw");
  }

  private static void expectNullPointer(String name, Runnable body) {
    try {
      body.run();
    } catch (NullPointerException expected) {
      check(name, true, "");
      return;
    } catch (Throwable t) {
      check(name, false, "wrong throw " + t);
      return;
    }
    check(name, false, "no throw");
  }

  private static void expectIndexOutOfBounds(String name, Runnable body) {
    try {
      body.run();
    } catch (IndexOutOfBoundsException expected) {
      check(name, true, "");
      return;
    } catch (Throwable t) {
      check(name, false, "wrong throw " + t);
      return;
    }
    check(name, false, "no throw");
  }

  /**
   * Hot fast-path methods that must fit HotSpot C2 {@code FreqInlineSize}
   * (325 B), measured from the compiled class bytes (instruction sizes,
   * not source lines): every entry on the hot allocation, accessor,
   * metadata, and unboxed-transition paths, including the B3 lane-kind
   * family helpers (which inline into their hot callers as one chain).
   */
  private static final String[][] HOT_METHODS = {
    {"ghcjvm.rts.Con", "tag"},
    {"ghcjvm.rts.Con", "shape"},
    {"ghcjvm.rts.Con", "shapeFamily"},
    {"ghcjvm.rts.Con", "make"},
    {"ghcjvm.rts.Con", "makeWords"},
    {"ghcjvm.rts.Con", "makeRefs"},
    {"ghcjvm.rts.Con", "makeMixed"},
    {"ghcjvm.rts.Con", "makeOwned"},
    {"ghcjvm.rts.Con", "makeOwnedWords"},
    {"ghcjvm.rts.Con", "makeOwnedRefs"},
    {"ghcjvm.rts.Con", "makeOwnedMixed"},
    {"ghcjvm.rts.Con", "noteConstructedIfMultiWord"},
    {"ghcjvm.rts.Con", "noteConstructed"},
    {"ghcjvm.rts.Con", "of"},
    {"ghcjvm.rts.Con", "of0"},
    {"ghcjvm.rts.Con", "anonInfo"},
    {"ghcjvm.rts.Con", "ref0"},
    {"ghcjvm.rts.Con", "ref1"},
    {"ghcjvm.rts.Con", "word0"},
    {"ghcjvm.rts.Con", "ofTrustedArrays"},
    {"ghcjvm.rts.Con", "boxInt"},
    {"ghcjvm.rts.Con", "boxIntW1"},
    {"ghcjvm.rts.Con", "boxChar"},
    {"ghcjvm.rts.Con", "boxCharW1"},
    {"ghcjvm.rts.Con", "compactOwner"},
    {"ghcjvm.rts.Con", "setCompactOwner"},
    {"ghcjvm.rts.Con", "isGuestStatic"},
    {"ghcjvm.rts.Con", "markGuestStatic"},
    {"ghcjvm.rts.Con", "isSharedStaticBox"},
    {"ghcjvm.rts.Con", "tmcSlabPrepend"},
    {"ghcjvm.rts.Con", "tmcSlabPrependSlow"},
    {"ghcjvm.rts.Con", "tmcLink"},
    {"ghcjvm.rts.Con", "tmcSeal"},
    {"ghcjvm.rts.Con", "tmcCell"},
    {"ghcjvm.rts.Con", "tmcPrepend"},
    {"ghcjvm.rts.Con", "ofRef1"},
    {"ghcjvm.rts.Con", "ofRef2"},
    {"ghcjvm.rts.Con", "ofWord1"},
    {"ghcjvm.rts.Con", "ofWord2"},
    {"ghcjvm.rts.Con", "ofRef1Word1"},
    {"ghcjvm.rts.Con", "ofRef2Word1"},
    {"ghcjvm.rts.Con", "ofWord2Ref2"},
    {"ghcjvm.rts.Con$ConN", "tag"},
    {"ghcjvm.rts.Con$ConN", "ref"},
    {"ghcjvm.rts.Con$ConN", "word"},
    {"ghcjvm.rts.Con$W1R2", "tag"},
    {"ghcjvm.rts.Con$W1R2", "ref"},
    {"ghcjvm.rts.Con$W1R2", "word"},
    {"ghcjvm.rts.Con$W2", "tag"},
    {"ghcjvm.rts.Con$W2", "word"},
    {"ghcjvm.rts.Con$R2", "tag"},
    {"ghcjvm.rts.Con$R2", "ref"},
    {"ghcjvm.rts.Info", "fieldCount"},
    {"ghcjvm.rts.Info", "fieldRep"},
    {"ghcjvm.rts.Info", "hasSemanticFieldReps"},
    {"ghcjvm.rts.Info", "fieldSemanticRep"},
    {"ghcjvm.rts.Info", "fieldIsClosure"},
    {"ghcjvm.rts.Info", "boxPrim"},
    {"ghcjvm.rts.Info", "heapInfo"},
    {"ghcjvm.rts.Info", "directEntry"},
    {"ghcjvm.rts.Info", "unboxedEntry"},
    {"ghcjvm.rts.Info", "invokeDirect0"},
    {"ghcjvm.rts.Info", "invokeDirectW1"},
    {"ghcjvm.rts.Info", "invokeDirectW2"},
    {"ghcjvm.rts.Info", "invokeDirectW3"},
    {"ghcjvm.rts.Info", "invokeDirectR1"},
    {"ghcjvm.rts.Info", "invokeDirectR2"},
    {"ghcjvm.rts.Info", "invokeDirectR3"},
    {"ghcjvm.rts.Info", "invokeDirectW1R1"},
    {"ghcjvm.rts.Info", "invokeDirectW2R1"},
    {"ghcjvm.rts.Info", "invokeDirectW1R2"},
    {"ghcjvm.rts.Info", "isCodeFreePapDescriptor"},
    {"ghcjvm.rts.Info", "constructor"},
    {"ghcjvm.rts.Info", "chargeBytesOf"},
    {"ghcjvm.rts.Info", "constrNativeType"},
    {"ghcjvm.rts.Info", "withPrimResult"},
    {"ghcjvm.rts.Info", "checkPrimResultArgs"},
    {"ghcjvm.rts.Info", "withLexicalCostCenterId"},
    {"ghcjvm.rts.Info", "thunk"},
    {"ghcjvm.rts.Info", "thunkBlock"},
    {"ghcjvm.rts.Info", "primThunk"},
    {"ghcjvm.rts.Info", "block"},
    {"ghcjvm.rts.Info", "blockWithFormal"},
    {"ghcjvm.rts.Info", "attachDirectEntry"},
    {"ghcjvm.rts.Info", "isNoPrompts"},
    {"ghcjvm.rts.Info", "isSingleFiberUnbounded"},
    {"ghcjvm.rts.UnboxedRet", "fromBanks"},
    {"ghcjvm.rts.UnboxedRet", "fromBanksWord"},
    {"ghcjvm.rts.UnboxedRet", "fromBanksRef"},
    {"ghcjvm.rts.UnboxedRet$RetWW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWWW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWWWW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWR", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetW2R1", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetRR", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetRW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetRRR", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetRWW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWRR", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetRRW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetRRRR", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDR", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetRD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDDD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWWD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWDW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDWW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWDD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDWD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDDW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDDDD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDWWW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWDWW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWWDW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWWWD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDDWW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDWDW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDWWD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWDDW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWDWD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWWDD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDDDW", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDDWD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetDWDD", "<init>"},
    {"ghcjvm.rts.UnboxedRet$RetWDDD", "<init>"},
  };

  /**
   * Deliberately cold (excluded from the budget, printed only): {@code
   * UnboxedRet.fromCarrier} serves solely the eager-fallback completion
   * in {@link ImportBootstrap} (no {@code $unboxed} entry: link-time and
   * fallback only; steady-state calls never reach it), and {@code
   * Info.initPackedInfos} is the once-per-module descriptor-table fill
   * run from generated {@code <init>}. Splitting them would add dispatch
   * hops to cold paths for zero steady-state gain.
   */
  private static final String[][] COLD_DOCUMENTED = {
    {"ghcjvm.rts.UnboxedRet", "fromCarrier"},
    {"ghcjvm.rts.Info", "initPackedInfos"},
  };

  /** Instruction bytes of a named method (max over overloads). */
  static int codeBytes(Class<?> cls, String name) throws Exception {
    String outer = cls.getName();
    String res;
    if (cls.getEnclosingClass() != null) {
      res = cls.getEnclosingClass().getSimpleName() + "$" + cls.getSimpleName() + ".class";
    } else {
      res = cls.getSimpleName() + ".class";
    }
    byte[] bytes;
    try (java.io.InputStream in = cls.getResourceAsStream(res)) {
      if (in == null) {
        throw new AssertionError("no class bytes for " + outer);
      }
      bytes = in.readAllBytes();
    }
    java.lang.classfile.ClassModel cm = java.lang.classfile.ClassFile.of().parse(bytes);
    int best = -1;
    for (java.lang.classfile.MethodModel m : cm.methods()) {
      if (!m.methodName().stringValue().equals(name)) {
        continue;
      }
      var code = m.code();
      if (code.isEmpty()) {
        continue;
      }
      int len = code.get().elementList().stream()
          .mapToInt(e -> e instanceof java.lang.classfile.Instruction ins ? ins.sizeInBytes()
              : 0)
          .sum();
      best = Math.max(best, len);
    }
    if (best < 0) {
      throw new AssertionError("no code for " + outer + "#" + name);
    }
    return best;
  }

  private static void budgetInline() throws Exception {
    int worst = 0;
    String worstName = "";
    for (String[] entry : HOT_METHODS) {
      Class<?> cls = Class.forName(entry[0]);
      int bytes = codeBytes(cls, entry[1]);
      check("budget " + entry[0] + "#" + entry[1] + "=" + bytes, bytes <= 325, "over FreqInlineSize");
      if (bytes > worst) {
        worst = bytes;
        worstName = entry[0] + "#" + entry[1];
      }
    }
    System.out.println("metric max-hot-bytes=" + worst + " (" + worstName + ")");
    check("budget sane", worst > 0 && worst <= 325, "worst=" + worst);
    for (String[] entry : COLD_DOCUMENTED) {
      Class<?> cls = Class.forName(entry[0]);
      System.out.println("metric cold-documented " + entry[0] + "#" + entry[1]
          + "=" + codeBytes(cls, entry[1]) + "B (cold path, budget-exempt)");
    }
    check("budget cold-documented", COLD_DOCUMENTED.length == 2, "cold table changed");
  }
}
