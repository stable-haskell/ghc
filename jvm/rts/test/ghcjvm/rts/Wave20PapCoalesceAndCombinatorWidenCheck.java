// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * W20-6 (TODO.md line 111): coalesced multi-step unsaturated {@code Pap}
 * extension plus widened {@code CombinatorSpecializer} ({@code cw <= 1, cr <=
 * 2}) with cheap pre-call gating.
 *
 * <ul>
 *   <li>Coalescing: {@link Apply#papExtendRR}, {@link Apply#papExtendRW},
 *       {@link Apply#papExtendWR} and {@link Apply#papExtendWW} build the
 *       two-argument extension in a single pass over the source lanes (one
 *       allocation per lane, canonical reps, {@link Pap.Saturated} when the
 *       extension saturates) with no intermediate single-argument {@link
 *       Pap}. Results are lane-for-lane equal to sequential {@code
 *       applyRef}/{@code applyWord} extension while allocating measurably
 *       less (one fewer {@code Pap} plus its lane array per step).</li>
 *   <li>Widening: {@code (cw <= 1, 1 <= cr <= 2)} combinator {@code Pap}s
 *       with a dictionary head profile and specialize into unloadable
 *       {@code defineHiddenClass} clones with {@code BSM_CLASS_DATA}
 *       {@code $direct} handles; non-combinator shapes skip the profiler
 *       helper entirely via {@link CombinatorSpecializer#isCombinatorShape}.</li>
 * </ul>
 *
 * <p>Two-mode contract (mirrors Wave16): with {@code
 * -Dghcjvm.fastRuntime=true} the drain gate is open and hot wide clones
 * answer {@code Abi.RETURN} with zero {@code Dispatcher} bounce. In default
 * mode the grant is refused by design and the same clones take {@link
 * CombinatorSpecializer#MISS} while synthesis, shape, guard and counting
 * assertions hold identically.
 */
public final class Wave20PapCoalesceAndCombinatorWidenCheck {
  private Wave20PapCoalesceAndCombinatorWidenCheck() {}

  /** Whether the fast path is armed (same gate as production). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave20PapCoalesceAndCombinatorWidenCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Throwable {
    PapSpecializer.resetForTests();
    CombinatorSpecializer.resetForTests();
    papExtendEqualityRR();
    papExtendEqualityRW();
    papExtendEqualityWR();
    papExtendEqualityWW();
    papExtendSaturating();
    papExtendSinglePass();
    combinatorWide11();
    combinatorWide02();
    combinatorWideDictIdentity();
    combinatorWideGuardsAndRelease();
    combinatorGating();
    System.out.println("wave20-pap-coalesce-and-combinator-widen " + checks);
  }

  // ------------------------------------------------------------ scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Info funInfo(String name, Code code, int label, int words, int refs, int formal) {
    return Info.blockWithFormal(code, label, Abi.FUNCTION, name, words, refs, formal, 0, 0);
  }

  private static void checkPapEqual(String tag, Pap got, Pap want) {
    check(tag + "-fun", got.fun == want.fun);
    check(tag + "-lanes", got.wordCount() == want.wordCount() && got.refCount() == want.refCount());
    boolean vals = got.arityLeft == want.arityLeft;
    for (int i = 0; vals && i < got.wordCount(); i++) {
      vals = got.wordAt(i) == want.wordAt(i);
    }
    for (int i = 0; vals && i < got.refCount(); i++) {
      vals = got.refAt(i) == want.refAt(i);
    }
    check(tag + "-values", vals);
    check(tag + "-reps", Arrays.equals(got.argReps(), want.argReps()));
  }

  private static void checkSaturatedEqual(
      String tag, Pap.Saturated got, Info fun, long[] words, Object[] refs) {
    check(tag + "-fun", got.fun() == fun);
    check(tag + "-words", Arrays.equals(got.words(), words));
    check(tag + "-refs", Arrays.equals(got.refs(), refs));
  }

  // ------------------------------------------------------- papExtend halves

  /** RR: flat and array-backed bases extend by two refs in one pass. */
  private static void papExtendEqualityRR() {
    Info fun = funInfo("w20-rr", new W20CombRRR(), 50, 0, 4, 4);
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    // Flat base (0, 1): sequential extension materializes an intermediate
    // Pap plus its lane array; the combined path builds the final lanes once.
    Pap flat = Pap.ofR1(Pap.descriptor("w20-rr-flat"), fun, a, new byte[] {Abi.REP_REF}, 3);
    Pap p1 = (Pap) flat.applyRef(b);
    Pap p2 = (Pap) p1.applyRef(c);
    Object q = Apply.papExtendRR(flat, b, c);
    check("w20-rr-flat-type", q instanceof Pap);
    checkPapEqual("w20-rr-flat", (Pap) q, p2);
    // Array-backed base: the untouched word lane is shared by reference.
    // Flat shapes have no backing arrays, so pin the array-backed N path
    // with the flatPap kill-switch for this sharing leg only.
    String savedFlat = System.getProperty("ghcjvm.rts.flatPap");
    boolean savedFlatEnabled = Pap.isFlatPapEnabled();
    System.setProperty("ghcjvm.rts.flatPap", "false");
    Pap.setFlatPapEnabled(false);
    try {
      Info funW = funInfo("w20-rrw", new W20CombRRR(), 50, 1, 3, 5);
      Pap wbase =
          (Pap) Pap.of0(Pap.descriptor(funW.name + "/pap"), funW, funW.formalArity)
              .applyWord(11L);
      wbase = (Pap) wbase.applyRef(a);
      Object x = new Object();
      Object y = new Object();
      Pap seq = (Pap) ((Pap) wbase.applyRef(x)).applyRef(y);
      Object comb = Apply.papExtendRR(wbase, x, y);
      check("w20-rr-ab-type", comb instanceof Pap);
      checkPapEqual("w20-rr-ab", (Pap) comb, seq);
      check("w20-rr-ab-share", wbase.arrayWordsOrNull() != null
          && ((Pap) comb).arrayWordsOrNull() == wbase.arrayWordsOrNull());
    } finally {
      if (savedFlat == null) {
        System.clearProperty("ghcjvm.rts.flatPap");
      } else {
        System.setProperty("ghcjvm.rts.flatPap", savedFlat);
      }
      Pap.setFlatPapEnabled(savedFlatEnabled);
    }
  }

  /** RW: reference then word, application order preserved. */
  private static void papExtendEqualityRW() {
    Info fun = funInfo("w20-rw", new W20CombWRR(), 51, 1, 2, 3);
    Object a = new Object();
    Pap flat = Pap.ofR1(Pap.descriptor("w20-rw-flat"), fun, a, new byte[] {Abi.REP_REF}, 3);
    long w = 0x12345678L;
    Pap seq = (Pap) ((Pap) flat.applyRef(new Object())).applyWord(w);
    Object marker = seq.refAt(1);
    Object comb = Apply.papExtendRW(flat, marker, w);
    check("w20-rw-flat-type", comb instanceof Pap);
    checkPapEqual("w20-rw-flat", (Pap) comb, seq);
    check("w20-rw-order", ((Pap) comb).argReps()[0] == Abi.REP_REF
        && ((Pap) comb).argReps()[1] == Abi.REP_REF
        && ((Pap) comb).argReps()[2] == Abi.REP_INT);
  }

  /** WR: word then reference, application order preserved. */
  private static void papExtendEqualityWR() {
    Info fun = funInfo("w20-wr", new W20CombWRR(), 51, 1, 2, 3);
    long w = 0xABCDEF01L;
    Pap flat = Pap.ofW1(Pap.descriptor("w20-wr-flat"), fun, w, new byte[] {Abi.REP_INT}, 3);
    Object r = new Object();
    Pap seq = (Pap) ((Pap) flat.applyWord(22L)).applyRef(r);
    Object comb = Apply.papExtendWR(flat, 22L, r);
    check("w20-wr-flat-type", comb instanceof Pap);
    checkPapEqual("w20-wr-flat", (Pap) comb, seq);
    check("w20-wr-order", ((Pap) comb).argReps()[1] == Abi.REP_INT
        && ((Pap) comb).argReps()[2] == Abi.REP_REF);
  }

  /** WW: two words; untouched reference lane shared by reference. */
  private static void papExtendEqualityWW() {
    Info fun = funInfo("w20-ww", new W20CombWW(), 52, 2, 1, 4);
    Object r = new Object();
    Pap flat = Pap.ofR1(Pap.descriptor("w20-ww-flat"), fun, r, new byte[] {Abi.REP_REF}, 3);
    Pap seq = (Pap) ((Pap) flat.applyWord(1L)).applyWord(2L);
    Object comb = Apply.papExtendWW(flat, 1L, 2L);
    check("w20-ww-flat-type", comb instanceof Pap);
    checkPapEqual("w20-ww-flat", (Pap) comb, seq);
    // Array-backed base: refs untouched, shared (N path pinned via the
    // flatPap kill-switch; flat shapes have no backing arrays to share).
    String savedFlatWw = System.getProperty("ghcjvm.rts.flatPap");
    boolean savedFlatWwEnabled = Pap.isFlatPapEnabled();
    System.setProperty("ghcjvm.rts.flatPap", "false");
    Pap.setFlatPapEnabled(false);
    try {
      Pap ab = (Pap) Pap.of0(Pap.descriptor(fun.name + "/pap"), fun, fun.formalArity)
          .applyRef(r);
      Pap seqAb = (Pap) ((Pap) ab.applyWord(3L)).applyWord(4L);
      Object combAb = Apply.papExtendWW(ab, 3L, 4L);
      check("w20-ww-ab-type", combAb instanceof Pap);
      checkPapEqual("w20-ww-ab", (Pap) combAb, seqAb);
      check("w20-ww-ab-share", ab.arrayRefsOrNull() != null
          && ((Pap) combAb).arrayRefsOrNull() == ab.arrayRefsOrNull());
    } finally {
      if (savedFlatWw == null) {
        System.clearProperty("ghcjvm.rts.flatPap");
      } else {
        System.setProperty("ghcjvm.rts.flatPap", savedFlatWw);
      }
      Pap.setFlatPapEnabled(savedFlatWwEnabled);
    }
  }

  /** Saturating extensions return a Saturated package, never a Pap. */
  private static void papExtendSaturating() {
    Info funRR = funInfo("w20-sat-rr", new W20CombRRR(), 50, 0, 3, 3);
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    Pap baseRR = Pap.ofR1(Pap.descriptor("w20-sat-rr"), funRR, a, new byte[] {Abi.REP_REF}, 2);
    Object satRR = Apply.papExtendRR(baseRR, b, c);
    check("w20-sat-rr-type", satRR instanceof Pap.Saturated);
    check("w20-sat-rr-nopap", !(satRR instanceof Pap));
    checkSaturatedEqual(
        "w20-sat-rr", (Pap.Saturated) satRR, funRR, new long[0], new Object[] {a, b, c});
    // Word-pair saturation over a flat word base.
    Info funWW = funInfo("w20-sat-ww", new W20CombWW(), 52, 3, 0, 3);
    Pap baseWW = Pap.ofW1(Pap.descriptor("w20-sat-ww"), funWW, 9L, new byte[] {Abi.REP_INT}, 2);
    Object satWW = Apply.papExtendWW(baseWW, 10L, 11L);
    check("w20-sat-ww-type", satWW instanceof Pap.Saturated);
    checkSaturatedEqual(
        "w20-sat-ww", (Pap.Saturated) satWW, funWW, new long[] {9L, 10L, 11L}, new Object[0]);
    // Oversaturation is refused: fewer than two outstanding arguments.
    boolean refused = false;
    try {
      Pap one = Pap.ofR1(Pap.descriptor("w20-sat-1"), funRR, a, new byte[] {Abi.REP_REF}, 1);
      Apply.papExtendRR(one, b, c);
    } catch (IllegalStateException expected) {
      refused = true;
    }
    check("w20-sat-refused", refused);
  }

  /**
   * Single-pass proof: the combined path allocates strictly less than the
   * sequential path (one fewer intermediate Pap per step), measured with
   * per-thread allocation accounting. ThreadMXBean counts exact object
   * bytes (TLAB waste excluded); skips cleanly where accounting is
   * unsupported.
   *
   * <p>Every Pap built in both loops — the bases and every extension —
   * escapes into holder arrays published through {@code static} cells, so
   * C2 escape analysis cannot scalar-replace the very allocation under
   * test. Without the holders the intermediate flat Pap (exactly one 32 B
   * object in either header mode) is the only materialized difference,
   * and JIT state decides whether its neighbors vaporize too — the
   * saving then prints 31 or 32 B/op and the exact-32 threshold fails by
   * pure measurement truncation. Local (non-escaping) holders do NOT fix
   * this: C2 sees through a method-local container and still vaporizes
   * unobserved stores. The bases escape in both loops symmetrically, so
   * base materialization cancels exactly instead of by JIT luck; the only
   * remaining asymmetry is the sequential path's dead single-step temp,
   * which can only ever add to the saving, never subtract.
   *
   * <p>One-time cold-state JIT droppings (order ~10^2 B total, e.g. a
   * deopt reallocation landing inside one measured window) can still move
   * a single round by ~0.002 B/op, which is enough to flip an exact-32
   * bar. Three scored rounds are therefore measured and the verdict runs
   * on the median saving: a systematic regression (saving collapse) moves
   * every round and still fails, while one-time noise in a single round
   * cannot move the median. The threshold itself is unchanged: at least
   * 32 B/op saved (one flat Pap).
   */
  private static long sink;

  /** Escape cells for the single-pass holders (see above); never read. */
  private static Object[] lastSeqBaseHold;
  private static Object[] lastSeqHold;
  private static Object[] lastExtBaseHold;
  private static Object[] lastExtHold;

  private static void papExtendSinglePass() {
    Object allocBean = threadAllocatedBeanOrNull();
    if (allocBean == null) {
      System.out.println("ok w20-alloc-skip (thread allocation accounting unsupported)");
      checks++;
      return;
    }
    Info fun = funInfo("w20-alloc", new W20CombRRR(), 50, 0, 3, 4);
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    int warm = 20_000;
    int n = 50_000;
    int rounds = 3;
    // Escape holders: force full materialization of every Pap in both loops
    // (see the javadoc above); sized once, reused for warmup and measure.
    Object[] holdSeqBase = new Object[n];
    Object[] holdSeq = new Object[2 * n];
    Object[] holdExtBase = new Object[n];
    Object[] holdExt = new Object[n];
    for (int i = 0; i < warm; i++) {
      Pap base = Pap.ofR1(Pap.descriptor("w20-alloc-w"), fun, a, new byte[] {Abi.REP_REF}, 4);
      Pap p1 = (Pap) base.applyRef(b);
      Pap p2 = (Pap) p1.applyRef(c);
      holdSeqBase[i % n] = base;
      holdSeq[(2 * i) % holdSeq.length] = p1;
      holdSeq[(2 * i + 1) % holdSeq.length] = p2;
      sink += p2.refCount();
      Pap q = (Pap) Apply.papExtendRR(base, b, c);
      holdExtBase[i % n] = base;
      holdExt[i % holdExt.length] = q;
      sink += q.refCount();
    }
    long[] seqBytes = new long[rounds];
    long[] extBytes = new long[rounds];
    for (int r = 0; r < rounds; r++) {
      long seqBefore = threadAllocatedBytes(allocBean);
      for (int i = 0; i < n; i++) {
        Pap base = Pap.ofR1(Pap.descriptor("w20-alloc-w"), fun, a, new byte[] {Abi.REP_REF}, 4);
        Pap p1 = (Pap) base.applyRef(b);
        Pap p2 = (Pap) p1.applyRef(c);
        holdSeqBase[i] = base;
        holdSeq[2 * i] = p1;
        holdSeq[2 * i + 1] = p2;
        sink += p2.refCount();
      }
      lastSeqBaseHold = holdSeqBase;
      lastSeqHold = holdSeq;
      seqBytes[r] = threadAllocatedBytes(allocBean) - seqBefore;
      long extBefore = threadAllocatedBytes(allocBean);
      for (int i = 0; i < n; i++) {
        Pap base = Pap.ofR1(Pap.descriptor("w20-alloc-w"), fun, a, new byte[] {Abi.REP_REF}, 4);
        Pap q = (Pap) Apply.papExtendRR(base, b, c);
        holdExtBase[i] = base;
        holdExt[i] = q;
        sink += q.refCount();
      }
      lastExtBaseHold = holdExtBase;
      lastExtHold = holdExt;
      extBytes[r] = threadAllocatedBytes(allocBean) - extBefore;
    }
    long[] savingBytes = new long[rounds];
    for (int r = 0; r < rounds; r++) {
      savingBytes[r] = seqBytes[r] - extBytes[r];
    }
    // Per-round detail before the verdict: a future saving miss is
    // diagnosable (single-round transient vs systematic collapse) from
    // the printed rounds instead of a bare pass/fail.
    for (int r = 0; r < rounds; r++) {
      System.out.println(
          "w20-alloc round"
              + r
              + " seq/op="
              + (seqBytes[r] / n)
              + " ext/op="
              + (extBytes[r] / n)
              + " saving/op="
              + (savingBytes[r] / n));
    }
    java.util.Arrays.sort(seqBytes);
    java.util.Arrays.sort(extBytes);
    java.util.Arrays.sort(savingBytes);
    long seqMed = seqBytes[rounds / 2];
    long extMed = extBytes[rounds / 2];
    long savingMed = savingBytes[rounds / 2];
    // Sequential path creates one extra intermediate Pap per step; demand at
    // least 32 bytes/op saved (one flat Pap in either header mode), judged
    // on the median round (see the javadoc above).
    boolean less = true;
    for (int r = 0; r < rounds; r++) {
      less = less && extBytes[r] < seqBytes[r];
    }
    check("w20-alloc-less", less);
    check("w20-alloc-saving", savingMed >= (long) n * 32L);
    System.out.println("w20-alloc seq/op=" + (seqMed / n) + " ext/op=" + (extMed / n));
  }

  private static Object threadAllocatedBeanOrNull() {
    try {
      com.sun.management.ThreadMXBean bean =
          (com.sun.management.ThreadMXBean) java.lang.management.ManagementFactory.getThreadMXBean();
      if (!bean.isThreadAllocatedMemorySupported()) {
        return null;
      }
      bean.setThreadAllocatedMemoryEnabled(true);
      return bean;
    } catch (RuntimeException | LinkageError e) {
      return null;
    }
  }

  private static long threadAllocatedBytes(Object bean) {
    return ((com.sun.management.ThreadMXBean) bean)
        .getThreadAllocatedBytes(Thread.currentThread().threadId());
  }

  // ------------------------------------------------- widened combinator half

  /** (1, 1) shapes: word capture + dictionary head, both lane orders. */
  private static void combinatorWide11() throws Throwable {
    W20CombWRR combCode = new W20CombWRR();
    Info combFun = funInfo("w20-comb11", combCode, 51, 1, 2, 3);
    Info methodFun = funInfo("w20-method11", W20NoEntry.CODE, 60, 0, 1, 1);
    Info dictInfo = Info.constructor("W20WideDict11", 1, new byte[] {Abi.REP_REF});
    Pap methodPap = Pap.ofFunction(methodFun);
    Con dict = new Con.R1(dictInfo, methodPap);
    Object marker = new Object();
    long w = 0x77L;
    // Application order [dict, word].
    Pap papRW = Pap.ofW1R1(
        Pap.descriptor("w20-pap11rw"), combFun, w, dict,
        new byte[] {Abi.REP_REF, Abi.REP_INT}, 1);
    driveWideToHot(() -> {
      Fiber g = fiber();
      int st = CombinatorSpecializer.tryExtractRef(g, papRW, marker);
      if (!wideHotOk(st)) {
        throw new AssertionError("w20-11rw status=" + st);
      }
      int pst = PapSpecializer.tryEnterRef(g, papRW, marker);
      if (!scalarHotOk(pst)) {
        throw new AssertionError("w20-11rw pap status=" + pst);
      }
    });
    Class<?> clazz = CombinatorSpecializer.hiddenClassFor(
        CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun, 1, 1);
    check("w20-11rw-clone", clazz != null);
    check("w20-11rw-shape", clazz.getName().startsWith("ghcjvm.rts.CombClone")
        && clazz.isHidden() && clazz.getDeclaredFields().length == 0);
    check("w20-11rw-count", CombinatorSpecializer.countFor(
            CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun, 1, 1)
        >= PapSpecializer.HOT_THRESHOLD);
    W20CombWRR.reset();
    Fiber f2 = fiber();
    f2.next = null;
    int st = PapSpecializer.tryEnterRef(f2, papRW, marker);
    if (FAST) {
      check("w20-11rw-return", st == Abi.RETURN);
      check("w20-11rw-lanes", W20CombWRR.seen0 == dict && W20CombWRR.seen1 == marker
          && W20CombWRR.seenW == w && W20CombWRR.calls == 1);
      check("w20-11rw-no-bounce", f2.next == null);
    } else {
      check("w20-11rw-return", st == Abi.CONTINUE || st == PapSpecializer.MISS);
      if (st == Abi.CONTINUE) {
        check("w20-11rw-regs", f2.next == combFun && f2.r[0] == dict && f2.r[1] == marker
            && f2.w[0] == w);
      }
    }
    // Application order [word, dict]: the grouped words-then-refs entry
    // serves every lane order through the one (1, 1) clone above.
    Pap papWR = Pap.ofW1R1(
        Pap.descriptor("w20-pap11wr"), combFun, w, dict,
        new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
    driveWideToHot(() -> {
      Fiber g = fiber();
      int s2 = CombinatorSpecializer.tryExtractRef(g, papWR, marker);
      if (!wideHotOk(s2)) {
        throw new AssertionError("w20-11wr status=" + s2);
      }
    });
    Class<?> clazzWR = CombinatorSpecializer.hiddenClassFor(
        CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun, 1, 1);
    check("w20-11wr-clone", clazzWR != null);
    check("w20-11wr-shared", clazzWR == clazz);
    W20CombWRR.reset();
    int stWR = CombinatorSpecializer.tryExtractRef(fiber(), papWR, marker);
    if (FAST) {
      check("w20-11wr-direct", stWR == Abi.RETURN);
      check("w20-11wr-lanes", W20CombWRR.seenW == w && W20CombWRR.seen0 == dict
          && W20CombWRR.seen1 == marker);
    } else {
      check("w20-11wr-direct", stWR == CombinatorSpecializer.MISS);
    }
  }

  /** (0, 2) shapes: dictionary head plus one extra reference capture. */
  private static void combinatorWide02() throws Throwable {
    W20CombRRR combCode = new W20CombRRR();
    Info combFun = funInfo("w20-comb02", combCode, 50, 0, 3, 3);
    Info methodFun = funInfo("w20-method02", W20NoEntry.CODE, 61, 0, 1, 1);
    Info dictInfo = Info.constructor("W20WideDict02", 1, new byte[] {Abi.REP_REF});
    Pap methodPap = Pap.ofFunction(methodFun);
    Con dict = new Con.R1(dictInfo, methodPap);
    Object x = new Object();
    Object marker = new Object();
    Pap pap = Pap.ofR2(
        Pap.descriptor("w20-pap02"), combFun, dict, x,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, 1);
    driveWideToHot(() -> {
      Fiber g = fiber();
      int s2 = CombinatorSpecializer.tryExtractRef(g, pap, marker);
      if (!wideHotOk(s2)) {
        throw new AssertionError("w20-02 status=" + s2);
      }
      int pst = PapSpecializer.tryEnterRef(g, pap, marker);
      if (!scalarHotOk(pst)) {
        throw new AssertionError("w20-02 pap status=" + pst);
      }
    });
    check("w20-02-clone", CombinatorSpecializer.hiddenClassFor(
            CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun, 0, 2)
        != null);
    long hitsBefore = CombinatorSpecializer.cloneHits();
    W20CombRRR.reset();
    Fiber f2 = fiber();
    f2.next = null;
    int st = PapSpecializer.tryEnterRef(f2, pap, marker);
    if (FAST) {
      check("w20-02-return", st == Abi.RETURN);
      check("w20-02-lanes", W20CombRRR.seen0 == dict && W20CombRRR.seen1 == x
          && W20CombRRR.seen2 == marker && W20CombRRR.calls == 1);
      check("w20-02-no-bounce", f2.next == null);
    } else {
      check("w20-02-return", st == Abi.CONTINUE || st == PapSpecializer.MISS);
    }
    int st2 = CombinatorSpecializer.tryExtractRef(fiber(), pap, marker);
    if (FAST) {
      check("w20-02-direct", st2 == Abi.RETURN);
    } else {
      check("w20-02-direct", st2 == CombinatorSpecializer.MISS);
    }
    check("w20-02-hits", CombinatorSpecializer.cloneHits() > hitsBefore);
  }

  /**
   * Wide-shape {@code r0} identity regression: a {@code (1, 1)}
   * dictionary-consuming combinator (casts {@code r0} to {@link Con},
   * extracts and invokes {@code dict.ref(slot)}) runs past {@link
   * PapSpecializer#HOT_THRESHOLD} plus 50 calls. Pre-fix, every post-hot
   * FAST call threw {@link ClassCastException} (the widened clone
   * substituted the method {@link Pap} for the {@link Con} dictionary);
   * post-fix both modes agree with {@link Pap#enterWithRef} ({@code r0 ==
   * dict}).
   */
  private static void combinatorWideDictIdentity() throws Throwable {
    W20DictComb combCode = new W20DictComb();
    Info combFun = funInfo("w20-dict-comb", combCode, 65, 1, 2, 3);
    Info methodFun = funInfo("w20-dict-method", W20DictStep.CODE, 66, 0, 1, 1);
    Info dictInfo = Info.constructor("W20DictCombDict", 1, new byte[] {Abi.REP_REF});
    Pap methodPap = Pap.ofFunction(methodFun);
    Con dict = new Con.R1(dictInfo, methodPap);
    Object marker = new Object();
    long w = 0x65L;
    Pap pap = Pap.ofW1R1(Pap.descriptor("w20-dict-pap"), combFun, w, dict,
        new byte[] {Abi.REP_REF, Abi.REP_INT}, 1);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 50; i++) {
      Fiber g = fiber();
      int st = PapSpecializer.tryEnterRef(g, pap, marker);
      if (!scalarHotOk(st)) {
        throw new AssertionError("w20-dict status=" + st);
      }
      if (FAST && st == Abi.RETURN && !"w20-c65".equals(g.r[0])) {
        throw new AssertionError("w20-dict i=" + i + " result=" + g.r[0]);
      }
    }
    check("w20-dict-clone", CombinatorSpecializer.hiddenClassFor(
            CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun, 1, 1)
        != null);
    W20DictComb.reset();
    W20DictStep.reset();
    Fiber f2 = fiber();
    f2.next = null;
    int st = PapSpecializer.tryEnterRef(f2, pap, marker);
    if (FAST) {
      check("w20-dict-return", st == Abi.RETURN);
      // FAST agrees with !FAST: r0 is the Con dictionary itself.
      check("w20-dict-r0", W20DictComb.seenDict == dict);
      check("w20-dict-method", W20DictComb.seenMethod == methodPap
          && W20DictStep.seenX == marker && W20DictStep.calls == 1);
      check("w20-dict-lanes", W20DictComb.seenW == w && W20DictComb.seenArg == marker
          && W20DictComb.calls == 1);
      check("w20-dict-result", "w20-c65".equals(f2.r[0]));
      check("w20-dict-no-bounce", f2.next == null);
    } else {
      check("w20-dict-return", st == Abi.CONTINUE || st == PapSpecializer.MISS);
      if (st == Abi.CONTINUE) {
        check("w20-dict-regs", f2.next == combFun && f2.r[0] == dict && f2.r[1] == marker
            && f2.w[0] == w);
      }
    }
  }

  /** Drive one wide pattern past the hot threshold through both consult paths. */
  private interface HotDriver {
    void drive() throws Throwable;
  }

  private static void driveWideToHot(HotDriver driver) throws Throwable {
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      driver.drive();
    }
  }

  /** Hot-loop statuses for the fused wide-clone path (same fast/continue split as Wave16). */
  private static boolean wideHotOk(int st) {
    if (FAST) {
      return st == CombinatorSpecializer.MISS || st == Abi.RETURN;
    }
    return st == CombinatorSpecializer.MISS || st == Abi.CONTINUE;
  }

  /** Hot-loop statuses for the shared-class path (mirrors Wave16 scalarHotOk). */
  private static boolean scalarHotOk(int st) {
    if (FAST) {
      return st == PapSpecializer.MISS || st == Abi.RETURN;
    }
    return st == PapSpecializer.MISS || st == Abi.CONTINUE;
  }

  /** Guard fallback, explicit-shape counting, release/re-observe and gating. */
  private static void combinatorWideGuardsAndRelease() throws Throwable {
    W20CombWRR combCode = new W20CombWRR();
    Info combFun = funInfo("w20-guard11", combCode, 51, 1, 2, 3);
    Info methodFun = funInfo("w20-guard-method", W20NoEntry.CODE, 62, 0, 1, 1);
    Info dictInfo = Info.constructor("W20GuardDict", 1, new byte[] {Abi.REP_REF});
    Pap methodPap = Pap.ofFunction(methodFun);
    Con dict = new Con.R1(dictInfo, methodPap);
    Object marker = new Object();
    Pap pap = Pap.ofW1R1(
        Pap.descriptor("w20-guard-pap"), combFun, 5L, dict,
        new byte[] {Abi.REP_REF, Abi.REP_INT}, 1);
    driveWideToHot(() -> {
      Fiber g = fiber();
      int s2 = CombinatorSpecializer.tryExtractRef(g, pap, marker);
      if (!wideHotOk(s2)) {
        throw new AssertionError("w20-guard drive status=" + s2);
      }
      int pst = PapSpecializer.tryEnterRef(g, pap, marker);
      if (!scalarHotOk(pst)) {
        throw new AssertionError("w20-guard drive pap status=" + pst);
      }
    });
    check("w20-guard-clone", CombinatorSpecializer.hiddenClassFor(
            CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun, 1, 1)
        != null);
    // Wrong dictionary info, wrong method and non-Con head all miss.
    Info otherDictInfo = Info.constructor("W20GuardDictOther", 1, new byte[] {Abi.REP_REF});
    Pap otherPap = Pap.ofW1R1(Pap.descriptor("w20-guard-o"), combFun, 5L,
        new Con.R1(otherDictInfo, methodPap), new byte[] {Abi.REP_REF, Abi.REP_INT}, 1);
    check("w20-guard-miss-dict",
        CombinatorSpecializer.tryExtractRef(fiber(), otherPap, marker)
            == CombinatorSpecializer.MISS);
    Info otherMethodFun = funInfo("w20-guard-method-o", W20NoEntry.CODE, 63, 0, 1, 1);
    Pap otherMethodPap = Pap.ofFunction(otherMethodFun);
    Pap otherMethodUnder = Pap.ofW1R1(Pap.descriptor("w20-guard-m"), combFun, 5L,
        new Con.R1(dictInfo, otherMethodPap), new byte[] {Abi.REP_REF, Abi.REP_INT}, 1);
    check("w20-guard-miss-method",
        CombinatorSpecializer.tryExtractRef(fiber(), otherMethodUnder, marker)
            == CombinatorSpecializer.MISS);
    Pap nonDictPap = Pap.ofW1R1(Pap.descriptor("w20-guard-n"), combFun, 5L, marker,
        new byte[] {Abi.REP_REF, Abi.REP_INT}, 1);
    check("w20-guard-miss-slot",
        CombinatorSpecializer.tryExtractRef(fiber(), nonDictPap, marker)
            == CombinatorSpecializer.MISS);
    // Out-of-range captures refuse: arity beyond (cw <= 1, cr <= 2) never consults.
    Pap tooWide = Pap.ofR2(Pap.descriptor("w20-guard-w"), combFun, dict, marker,
        new byte[] {Abi.REP_REF, Abi.REP_REF}, 2);
    Pap tooWide2 = (Pap) tooWide.applyRef(new Object());
    check("w20-guard-miss-wide",
        CombinatorSpecializer.tryExtractRef(fiber(), tooWide2, marker)
            == CombinatorSpecializer.MISS);
    check("w20-gate-wide-shape", !CombinatorSpecializer.isCombinatorShape(tooWide2));
    // Release models CallSite collection: the clone drops out, the shape
    // re-profiles and re-synthesizes on demand.
    CombinatorSpecializer.releaseClone(
        CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun, 1, 1);
    check("w20-guard-released", CombinatorSpecializer.hiddenClassFor(
            CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun, 1, 1)
        == null);
    check("w20-guard-released-miss",
        CombinatorSpecializer.tryExtractRef(fiber(), pap, marker)
            == CombinatorSpecializer.MISS);
  }

  /** Pre-call gating: non-combinator shapes never reach the profiler. */
  private static void combinatorGating() {
    Info fun = funInfo("w20-gate", new W20CombRRR(), 50, 0, 2, 2);
    Object o = new Object();
    check("w20-gate-null", !CombinatorSpecializer.isCombinatorShape(null));
    Pap zero = Pap.ofFunction(fun);
    check("w20-gate-zero", !CombinatorSpecializer.isCombinatorShape(zero));
    Pap dict = (Pap) Pap.ofFunction(fun).applyRef(new Con.R1(
        Info.constructor("W20GateDict", 1, new byte[] {Abi.REP_REF}), Pap.ofFunction(fun)));
    check("w20-gate-01dict", CombinatorSpecializer.isCombinatorShape(dict));
    Pap plain = (Pap) Pap.ofFunction(fun).applyRef(o);
    check("w20-gate-01plain", !CombinatorSpecializer.isCombinatorShape(plain));
    Info funW = funInfo("w20-gatew", new W20CombRRR(), 50, 2, 1, 3);
    Pap wide = (Pap) ((Pap) Pap.ofFunction(funW).applyWord(1L)).applyWord(2L);
    check("w20-gate-wide-word", !CombinatorSpecializer.isCombinatorShape(wide));
    // Junk shapes observed at volume leave no profiler trace: count the
    // legacy key for this combinator before and after.
    long before = CombinatorSpecializer.countFor(
        CombinatorSpecializer.Kind.EXTRACT, fun, dictInfoOf(dict), 0, fun);
    for (int i = 0; i < 64; i++) {
      PapSpecializer.observe(plain);
      PapSpecializer.observe(wide);
      PapSpecializer.observe(zero);
    }
    check("w20-gate-unprofiled", CombinatorSpecializer.countFor(
            CombinatorSpecializer.Kind.EXTRACT, fun, dictInfoOf(dict), 0, fun)
        == before);
    // The widened shapes DO profile: one observation is enough to register.
    Info combFun = funInfo("w20-gate11", new W20CombWRR(), 51, 1, 2, 3);
    Info methodFun = funInfo("w20-gate-m", W20NoEntry.CODE, 64, 0, 1, 1);
    Info di = Info.constructor("W20GateDict11", 1, new byte[] {Abi.REP_REF});
    Pap mp = Pap.ofFunction(methodFun);
    Pap wp = Pap.ofW1R1(Pap.descriptor("w20-gate11"), combFun, 3L, new Con.R1(di, mp),
        new byte[] {Abi.REP_REF, Abi.REP_INT}, 1);
    check("w20-gate-11shape", CombinatorSpecializer.isCombinatorShape(wp));
    long wBefore = CombinatorSpecializer.countFor(
        CombinatorSpecializer.Kind.EXTRACT, combFun, di, 0, methodFun, 1, 1);
    CombinatorSpecializer.observePap(wp);
    check("w20-gate-11counted", CombinatorSpecializer.countFor(
            CombinatorSpecializer.Kind.EXTRACT, combFun, di, 0, methodFun, 1, 1)
        == wBefore + 1);
    // Legacy positive control through the same gate: a (0, 1) dictionary
    // shape with exact-typed entries on both sides profiles as before.
    Info combL = funInfo("w20-leg", new W20CombLegacy(), 70, 0, 2, 2);
    Info methL = funInfo("w20-legm", new W20MethodLegacy(), 71, 0, 1, 1);
    Info diL = Info.constructor("W20GateDictL", 1, new byte[] {Abi.REP_REF});
    Pap mpL = Pap.ofFunction(methL);
    Pap wpL = (Pap) Pap.ofFunction(combL).applyRef(new Con.R1(diL, mpL));
    check("w20-gate-legshape", CombinatorSpecializer.isCombinatorShape(wpL));
    long lBefore = CombinatorSpecializer.countFor(
        CombinatorSpecializer.Kind.EXTRACT, combL, diL, 0, methL);
    CombinatorSpecializer.observePap(wpL);
    check("w20-gate-legcounted", CombinatorSpecializer.countFor(
            CombinatorSpecializer.Kind.EXTRACT, combL, diL, 0, methL)
        == lBefore + 1);
  }

  private static Info dictInfoOf(Pap pap) {
    Object r0 = pap.refAt(0);
    return r0 instanceof Con c ? c.info : null;
  }

  // ------------------------------------------------------------- test codes

  /** Combinator with a {@code (Fiber, Object, Object, Object)} direct entry. */
  public static final class W20CombRRR extends Code {
    static Object seen0;
    static Object seen1;
    static Object seen2;
    static int calls;

    static void reset() {
      seen0 = null;
      seen1 = null;
      seen2 = null;
      calls = 0;
    }

    public int b50$direct(Fiber f, Object r0, Object r1, Object r2) {
      seen0 = r0;
      seen1 = r1;
      seen2 = r2;
      calls++;
      f.r[0] = "w20-c50";
      return Abi.RETURN;
    }

    @Override
    public int runDirectR3(int label, Fiber f, Object r0, Object r1, Object r2) {
      if (label == 50) {
        return b50$direct(f, r0, r1, r2);
      }
      return super.runDirectR3(label, f, r0, r1, r2);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Combinator with a {@code (Fiber, long, Object, Object)} direct entry. */
  public static final class W20CombWRR extends Code {
    static long seenW;
    static Object seen0;
    static Object seen1;
    static int calls;

    static void reset() {
      seenW = 0;
      seen0 = null;
      seen1 = null;
      calls = 0;
    }

    public int b51$direct(Fiber f, long w, Object r0, Object r1) {
      seenW = w;
      seen0 = r0;
      seen1 = r1;
      calls++;
      f.r[0] = "w20-c51";
      return Abi.RETURN;
    }

    @Override
    public int runDirectW1R2(int label, Fiber f, long w, Object r0, Object r1) {
      if (label == 51) {
        return b51$direct(f, w, r0, r1);
      }
      return super.runDirectW1R2(label, f, w, r0, r1);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Combinator with a {@code (Fiber, long, long, Object)} direct entry. */
  public static final class W20CombWW extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Method code with no {@code $direct} entry: the wide path needs none. */
  public static final class W20NoEntry extends Code {
    static final W20NoEntry CODE = new W20NoEntry();

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Legacy-shaped combinator with a {@code (Fiber, Object, Object)} direct entry. */
  public static final class W20CombLegacy extends Code {
    public int b70$direct(Fiber f, Object r0, Object r1) {
      f.r[0] = "w20-c70";
      return Abi.RETURN;
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      if (label == 70) {
        return b70$direct(f, r0, r1);
      }
      return super.runDirectR2(label, f, r0, r1);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /**
   * Wide-shape dictionary consumer: casts {@code r0} to {@link Con} and
   * invokes {@code dict.ref(0)}, exactly as compiled STG dictionary code
   * does. Under the widened-EXTRACT {@code r0} corruption this cast threw
   * {@link ClassCastException} on every post-hot FAST call.
   */
  public static final class W20DictComb extends Code {
    static long seenW;
    static Object seenDict;
    static Object seenMethod;
    static Object seenArg;
    static int calls;

    static void reset() {
      seenW = 0;
      seenDict = null;
      seenMethod = null;
      seenArg = null;
      calls = 0;
    }

    public int b65$direct(Fiber f, long w, Object r0, Object r1) {
      Con dict = (Con) r0;
      Pap m = (Pap) dict.ref(0);
      seenW = w;
      seenDict = dict;
      seenMethod = m;
      seenArg = r1;
      calls++;
      int st = W20DictStep.CODE.invoke(f, r1);
      if (st != Abi.RETURN) {
        f.r[0] = "w20-c65-badstep";
        return st;
      }
      f.r[0] = "w20-c65";
      return Abi.RETURN;
    }

    @Override
    public int runDirectW1R2(int label, Fiber f, long w, Object r0, Object r1) {
      if (label == 65) {
        return b65$direct(f, w, r0, r1);
      }
      return super.runDirectW1R2(label, f, w, r0, r1);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Dictionary method invoked through the extracted {@code dict.ref(0)}. */
  public static final class W20DictStep extends Code {
    static final W20DictStep CODE = new W20DictStep();
    static Object seenX;
    static int calls;

    static void reset() {
      seenX = null;
      calls = 0;
    }

    int invoke(Fiber f, Object x) {
      seenX = x;
      calls++;
      f.r[0] = "w20-s65";
      return Abi.RETURN;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }

  /** Legacy-shaped method with a {@code (Fiber, Object)} direct entry. */
  public static final class W20MethodLegacy extends Code {
    public int b71$direct(Fiber f, Object x) {
      f.r[0] = "w20-c71";
      return Abi.RETURN;
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.RETURN;
    }

    @Override
    public Info info(int label) {
      throw new UnsupportedOperationException("probe");
    }
  }
}
