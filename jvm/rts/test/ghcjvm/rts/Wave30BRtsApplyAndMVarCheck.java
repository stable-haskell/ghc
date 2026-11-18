// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;

/**
 * W30B: RTS apply/MVar fast-path checks.
 *
 * <p>Covers the Wave 30B slice: {@link ApplyBootstrap} saturating
 * {@code fast*}/{@code direct*}/register paths read {@link Pap} lanes
 * through {@code shapeTag} tableswitches instead of megamorphic virtual
 * dispatch (parity with {@link Apply} across every flat shape plus the
 * array-backed {@link Pap.N} shape); {@link PapSpecializer} no longer
 * re-enters {@code observe} on every call once a dictionary shape is hot
 * (profiler state stays frozen while specialization keeps serving); and
 * uncontended {@link MVar} take/put/read still round-trip with zero
 * per-cell {@code AtomicLong} allocation.
 *
 * <p>Mode-aware, 100% pure in-process Java in both modes: statuses are
 * accepted as {@code CONTINUE} (or {@code YIELD} on fuel exhaustion in fast
 * mode) with identical lane images. Run in default mode and with
 * {@code -Dghcjvm.fastRuntime=true}.
 */
public final class Wave30BRtsApplyAndMVarCheck {
  private Wave30BRtsApplyAndMVarCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave30BRtsApplyAndMVarCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) {
    PapSpecializer.resetForTests();
    CombinatorSpecializer.resetForTests();
    flatParity();
    observeGateSteady();
    mvarUncontended();
    System.out.println("wave30b-rts-apply-mvar " + checks);
  }

  // ---------------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Info funInfo(String name, int wordArgs, int refArgs, int formalArity) {
    return Info.blockWithFormal(new DoneCode(name), 0, Abi.FUNCTION, name,
        wordArgs, refArgs, formalArity, 0, 0);
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode(String name) {
      self = Info.block(this, 0, Abi.FUNCTION, name, 0, 0, 0, 0);
    }

    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  private static boolean statusOk(int st) {
    return st == Abi.CONTINUE || st == Abi.YIELD;
  }

  /** Both paths must agree on status, next target and the full lane image. */
  private static void compareLanes(
      String tag, Fiber fa, int stA, Fiber fb, int stB, Info fun, long[] words, Object[] refs) {
    check(tag + " status-apply", statusOk(stA));
    check(tag + " status-fast", statusOk(stB));
    check(tag + " status-eq", stA == stB);
    check(tag + " next", fa.next == fun && fb.next == fun);
    for (int i = 0; i < words.length; i++) {
      check(tag + " w" + i, fa.w[i] == words[i] && fb.w[i] == words[i]);
    }
    for (int i = 0; i < refs.length; i++) {
      check(tag + " r" + i, fa.r[i] == refs[i] && fb.r[i] == refs[i]);
    }
  }

  // ------------------------------------------ ApplyBootstrap devirtualization

  /**
   * Every flat shape plus {@link Pap.N}: the {@link Apply} entrypoint and
   * the matching {@link ApplyBootstrap} {@code fast*} entry must install
   * the identical lane image. Fresh shapes take the register-install
   * fallbacks on both sides (no direct entry on stub code, no
   * specialization below the threshold), which is exactly the converted
   * {@code copyWordsInto}/{@code copyRefsInto}/{@code wordAt}/{@code
   * refAt} tableswitch code.
   */
  private static void flatParity() {
    // C0: no captures, void saturation.
    {
      Info fun = funInfo("w30-c0", 0, 0, 1);
      Pap pap = Pap.ofFunction(fun);
      Fiber fa = fiber();
      Fiber fb = fiber();
      int stA = Apply.applyVoid(fa, pap);
      int stB = ApplyBootstrap.fastVoid(fb, pap, fun);
      compareLanes("w30-c0", fa, stA, fb, stB, fun, new long[0], new Object[0]);
    }
    // W1: one captured word, void saturation.
    {
      Info fun = funInfo("w30-w1", 1, 0, 1);
      Pap pap = new Pap.W1(fun, 11L, 1);
      Fiber fa = fiber();
      Fiber fb = fiber();
      int stA = Apply.applyVoid(fa, pap);
      int stB = ApplyBootstrap.fastVoid(fb, pap, fun);
      compareLanes("w30-w1", fa, stA, fb, stB, fun, new long[] {11L}, new Object[0]);
    }
    // W2: two captured words, void saturation.
    {
      Info fun = funInfo("w30-w2", 2, 0, 1);
      Pap pap = new Pap.W2(fun, 21L, 22L, 1);
      Fiber fa = fiber();
      Fiber fb = fiber();
      int stA = Apply.applyVoid(fa, pap);
      int stB = ApplyBootstrap.fastVoid(fb, pap, fun);
      compareLanes("w30-w2", fa, stA, fb, stB, fun, new long[] {21L, 22L}, new Object[0]);
    }
    // R1: one captured ref, ref saturation.
    {
      Info fun = funInfo("w30-r1", 0, 2, 2);
      Object d0 = new Object();
      Object r1 = new Object();
      Pap pap = new Pap.R1(fun, d0, 1);
      Fiber fa = fiber();
      Fiber fb = fiber();
      int stA = Apply.applyRef(fa, pap, r1);
      int stB = ApplyBootstrap.fastRef(fb, pap, r1, fun);
      compareLanes("w30-r1", fa, stA, fb, stB, fun, new long[0], new Object[] {d0, r1});
    }
    // R2: two captured refs, ref saturation.
    {
      Info fun = funInfo("w30-r2", 0, 3, 3);
      Object d0 = new Object();
      Object d1 = new Object();
      Object r2 = new Object();
      Pap pap = new Pap.R2(fun, d0, d1, 1);
      Fiber fa = fiber();
      Fiber fb = fiber();
      int stA = Apply.applyRef(fa, pap, r2);
      int stB = ApplyBootstrap.fastRef(fb, pap, r2, fun);
      compareLanes("w30-r2", fa, stA, fb, stB, fun, new long[0], new Object[] {d0, d1, r2});
    }
    // W1R1: word saturation over a mixed capture.
    {
      Info fun = funInfo("w30-w1r1", 2, 1, 3);
      Object e0 = new Object();
      Pap pap = new Pap.W1R1(fun, 31L, e0, new byte[] {Abi.REP_INT, Abi.REP_REF}, 1);
      Fiber fa = fiber();
      Fiber fb = fiber();
      int stA = Apply.applyWord(fa, pap, 32L);
      int stB = ApplyBootstrap.fastWord(fb, pap, 32L, fun);
      compareLanes("w30-w1r1", fa, stA, fb, stB, fun, new long[] {31L, 32L}, new Object[] {e0});
    }
    // W1R2: ref saturation over a mixed capture.
    {
      Info fun = funInfo("w30-w1r2", 1, 3, 4);
      Object f0 = new Object();
      Object f1 = new Object();
      Object f2 = new Object();
      Pap pap = new Pap.W1R2(
          fun, 41L, f0, f1, new byte[] {Abi.REP_INT, Abi.REP_REF, Abi.REP_REF}, 1);
      Fiber fa = fiber();
      Fiber fb = fiber();
      int stA = Apply.applyRef(fa, pap, f2);
      int stB = ApplyBootstrap.fastRef(fb, pap, f2, fun);
      compareLanes(
          "w30-w1r2", fa, stA, fb, stB, fun, new long[] {41L}, new Object[] {f0, f1, f2});
    }
    // W2R1: word saturation over a mixed capture.
    {
      Info fun = funInfo("w30-w2r1", 3, 1, 4);
      Object g0 = new Object();
      Pap pap = new Pap.W2R1(
          fun, 51L, 52L, g0, new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_REF}, 1);
      Fiber fa = fiber();
      Fiber fb = fiber();
      int stA = Apply.applyWord(fa, pap, 53L);
      int stB = ApplyBootstrap.fastWord(fb, pap, 53L, fun);
      compareLanes(
          "w30-w2r1", fa, stA, fb, stB, fun, new long[] {51L, 52L, 53L}, new Object[] {g0});
    }
    // W2R2: two-ref saturation over a mixed capture.
    {
      Info fun = funInfo("w30-w2r2", 2, 4, 6);
      Object h0 = new Object();
      Object h1 = new Object();
      Object h2 = new Object();
      Object h3 = new Object();
      Pap pap = new Pap.W2R2(fun, 61L, 62L, h0, h1,
          new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_REF, Abi.REP_REF}, 2);
      Fiber fa = fiber();
      Fiber fb = fiber();
      int stA = Apply.applyRR(fa, pap, h2, h3);
      int stB = ApplyBootstrap.fastRR(fb, pap, h2, h3, fun);
      compareLanes("w30-w2r2", fa, stA, fb, stB, fun,
          new long[] {61L, 62L}, new Object[] {h0, h1, h2, h3});
    }
    // N: array-backed captures beyond every flat shape, word saturation.
    {
      Info fun = funInfo("w30-n", 4, 1, 5);
      Pap base = Pap.ofFunction(fun);
      Pap q1 = (Pap) base.applyWord(81L);
      Pap q2 = (Pap) q1.applyWord(82L);
      Pap q3 = (Pap) q2.applyWord(83L);
      Object j0 = new Object();
      Pap undersat = (Pap) q3.applyRef(j0);
      check("w30-n shape", undersat.wordCount() == 3 && undersat.refCount() == 1
          && undersat.arityLeft == 1 && undersat.shapeTag == Pap.TAG_N);
      Fiber fa = fiber();
      Fiber fb = fiber();
      int stA = Apply.applyWord(fa, undersat, 84L);
      int stB = ApplyBootstrap.fastWord(fb, undersat, 84L, fun);
      compareLanes("w30-n", fa, stA, fb, stB, fun,
          new long[] {81L, 82L, 83L, 84L}, new Object[] {j0});
    }
  }

  // ------------------------------------------------- specializer observe gate

  /**
   * A hot dictionary shape that is NOT combinator-eligible (zero-capture
   * {@link Pap} dictionary): after the threshold the profiler state must
   * stay exactly frozen across a long serving loop, including after a
   * second dictionary displaces {@link PapSpecializer} hot-shape fast
   * path, while every call still serves the specialization with the exact
   * lane image.
   */
  private static void observeGateSteady() {
    Info fun = funInfo("w30-gate", 0, 2, 2);
    Info methodFun = funInfo("w30-gate-method", 0, 0, 1);
    Pap method = Pap.ofFunction(methodFun);
    Pap base = Pap.ofFunction(fun);
    Pap underA = (Pap) base.applyRef(method);
    Object marker = new Object();
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = Apply.applyRef(f, underA, marker);
      if (!statusOk(st) || f.next != fun || f.r[0] != method || f.r[1] != marker) {
        throw new AssertionError("w30-gate-warm i=" + i);
      }
    }
    check("w30-gate-hot", PapSpecializer.isSpecialized(fun, 0, 1));
    long countA = PapSpecializer.countFor(fun, 0, 1, method);
    check("w30-gate-count", countA >= PapSpecializer.HOT_THRESHOLD);
    // A second dictionary identity profiles independently on the shared
    // class and displaces the single-entry hot-shape fast path.
    Pap methodB = Pap.ofFunction(funInfo("w30-gate-method-b", 0, 0, 1));
    Pap underB = (Pap) base.applyRef(methodB);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = Apply.applyRef(f, underB, marker);
      if (!statusOk(st) || f.next != fun || f.r[0] != methodB || f.r[1] != marker) {
        throw new AssertionError("w30-gate-warm-b i=" + i);
      }
    }
    check("w30-gate-b-hot", PapSpecializer.countFor(fun, 0, 1, methodB)
        >= PapSpecializer.HOT_THRESHOLD);
    long trackedBefore = PapSpecializer.trackedShapeCount();
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 20_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = Apply.applyRef(f, underA, marker);
      if (!statusOk(st) || f.next != fun || f.r[0] != method || f.r[1] != marker) {
        throw new AssertionError("w30-gate-loop i=" + i);
      }
    }
    check("w30-gate-loop", true);
    check("w30-gate-hits", PapSpecializer.specializedHits() > hitsBefore);
    check("w30-gate-count-frozen", PapSpecializer.countFor(fun, 0, 1, method) == countA);
    check("w30-gate-no-growth", PapSpecializer.trackedShapeCount() == trackedBefore);
  }

  // ------------------------------------------------------- uncontended MVar

  /**
   * Uncontended {@link MVar} round-trips ({@code exception-catch-unwind}
   * {@code sync} shape: fresh cells, take/put pairs, reads) plus the W30B
   * allocation pin: no per-cell {@code AtomicLong} waiter-edge sequence
   * field remains.
   */
  private static void mvarUncontended() {
    for (Field fld : MVar.class.getDeclaredFields()) {
      if (!java.lang.reflect.Modifier.isStatic(fld.getModifiers())
          && fld.getType() == java.util.concurrent.atomic.AtomicLong.class) {
        throw new AssertionError("w30-mvar-atomic-field: " + fld.getName());
      }
    }
    check("w30-mvar-no-atomic-field", true);
    Fiber f = fiber();
    for (int i = 0; i < 2_000; i++) {
      MVar m = new MVar();
      if (!m.isEmpty()) {
        throw new AssertionError("w30-mvar-fresh-full i=" + i);
      }
      f.r[1] = Long.valueOf(i);
      int putSt = m.put(f);
      if (putSt != Abi.CONTINUE || m.isEmpty()) {
        throw new AssertionError("w30-mvar-put i=" + i + " st=" + putSt);
      }
      int readSt = m.read(f);
      if (readSt != Abi.CONTINUE || !Long.valueOf(i).equals(f.r[0])) {
        throw new AssertionError("w30-mvar-read i=" + i);
      }
      int takeSt = m.take(f);
      if (takeSt != Abi.CONTINUE || !Long.valueOf(i).equals(f.r[0]) || !m.isEmpty()) {
        throw new AssertionError("w30-mvar-take i=" + i);
      }
    }
    check("w30-mvar-pingpong", true);
    // try* on empty and full cells, including null payloads.
    {
      MVar m = new MVar();
      Fiber g = fiber();
      int st = m.tryTake(g);
      check("w30-mvar-try-take-empty", st == Abi.CONTINUE && g.w[0] == 0);
      st = m.tryRead(g);
      check("w30-mvar-try-read-empty", st == Abi.CONTINUE && g.w[0] == 0);
      g.r[1] = null;
      st = m.tryPut(g);
      check("w30-mvar-try-put", st == Abi.CONTINUE && g.w[0] == 1);
      st = m.tryRead(g);
      check("w30-mvar-try-read-full", st == Abi.CONTINUE && g.w[0] == 1 && g.r[0] == null);
      g.r[1] = "x";
      st = m.tryPut(g);
      check("w30-mvar-try-put-full", st == Abi.CONTINUE && g.w[0] == 0);
      st = m.tryTake(g);
      check("w30-mvar-try-take-full", st == Abi.CONTINUE && g.w[0] == 1 && g.r[0] == null);
    }
  }
}
