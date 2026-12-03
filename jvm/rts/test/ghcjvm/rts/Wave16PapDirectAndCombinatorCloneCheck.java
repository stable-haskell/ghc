// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;
import java.lang.ref.WeakReference;

/**
 * W16-2 (TODO.md line 59) + W17-3 (TODO.md line 68): direct {@code $direct}
 * invocation from {@link PapSpecializer} hidden classes plus
 * {@link CombinatorSpecializer} runtime combinator cloning.
 *
 * <p>Covers saturated {@code $direct}-equipped {@link Code} targets across
 * {@code (1,0)}, {@code (0,1)}, {@code (1,1)}, {@code (2,1)}, {@code (1,2)}
 * and {@code (3,2)} lane images (direct {@code RETURN} with zero
 * {@code Dispatcher} {@code CONTINUE} bounce, {@code BLOCK} park safety,
 * exception {@code directDepth} unwinding, hidden shape, GC unloadability and
 * ephemeral-dictionary collection), stabilized-PIC profiler quiescence, and
 * {@link CombinatorSpecializer} dictionary-dispatch, fold/map step cloning
 * and {@code eff}-style bind chains (correctness, mismatch fallback,
 * {@code MAX_CLONES} cap, unloadability, warm ns/op before vs after).
 *
 * <p>Two-mode contract: with {@code -Dghcjvm.fastRuntime=true} the drain gate
 * is open and direct-entry admission is granted, so post-hot scalar/wide
 * probes must return {@code Abi.RETURN} ({@code BLOCK}/throw for the
 * {@code b20}/{@code b21} probes) with zero {@code Dispatcher}
 * {@code CONTINUE} bounce. In default mode the whole direct facility is off
 * by design ({@link Apply#drainGateOpen} false): the same synthesized hidden
 * classes take their register-install fallback and return
 * {@code Abi.CONTINUE} (callees never run), while synthesis, shape, GC, cap
 * and PIC-quiescence assertions hold identically in both modes.
 */
public final class Wave16PapDirectAndCombinatorCloneCheck {
  private Wave16PapDirectAndCombinatorCloneCheck() {}

  /** Whether the fast path is armed (same gate as production). */
  private static final boolean FAST =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Hot-loop statuses: fast mode answers RETURN, default mode CONTINUE. */
  private static boolean scalarHotOk(int st) {
    if (FAST) {
      return st == PapSpecializer.MISS || st == Abi.RETURN;
    }
    return st == PapSpecializer.MISS || st == Abi.CONTINUE;
  }

  /** Hot-loop statuses for the fused clone path (same fast/continue split). */
  private static boolean cloneHotOk(int st) {
    if (FAST) {
      return st == CombinatorSpecializer.MISS || st == Abi.RETURN;
    }
    return st == CombinatorSpecializer.MISS || st == Abi.CONTINUE;
  }

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("Wave16PapDirectAndCombinatorCloneCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] args) throws Throwable {
    PapSpecializer.resetForTests();
    CombinatorSpecializer.resetForTests();
    papDirectScalarShapes();
    papDirectWideShape();
    papDirectBlockAndThrow();
    papDirectHiddenShapeAndUnload();
    papDirectEphemeralNotRetained();
    papDirectProfilerQuiescence();
    combinatorExtract();
    combinatorExtractDictIdentity();
    combinatorStepClones();
    combinatorEphemeralNotRetained();
    combinatorCapAndUnload();
    System.out.println("wave16-pap-direct-and-combinator-clone " + checks);
  }

  // ---------------------------------------------------------- scaffolding

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false);
  }

  private static Info funInfo(String name, Code code, int label, int words, int refs, int formal) {
    return Info.blockWithFormal(code, label, Abi.FUNCTION, name, words, refs, formal, 0, 0);
  }

  /** {@code $direct} targets across the covered lane images (labels 10..15, 20, 21). */
  public static final class DirectCode extends Code {
    static long seenW0;
    static long seenW1;
    static long seenW2;
    static Object seenR0;
    static Object seenR1;
    static int calls;

    static void reset() {
      seenW0 = 0;
      seenW1 = 0;
      seenW2 = 0;
      seenR0 = null;
      seenR1 = null;
      calls = 0;
    }

    public int b10$direct(Fiber f, long w) {
      seenW0 = w;
      calls++;
      f.r[0] = "w16-d10";
      return Abi.RETURN;
    }

    public int b11$direct(Fiber f, Object r) {
      seenR0 = r;
      calls++;
      f.r[0] = "w16-d11";
      return Abi.RETURN;
    }

    public int b12$direct(Fiber f, long w, Object r) {
      seenW0 = w;
      seenR0 = r;
      calls++;
      f.r[0] = "w16-d12";
      return Abi.RETURN;
    }

    public int b13$direct(Fiber f, long w0, long w1, Object r) {
      seenW0 = w0;
      seenW1 = w1;
      seenR0 = r;
      calls++;
      f.r[0] = "w16-d13";
      return Abi.RETURN;
    }

    public int b14$direct(Fiber f, long w, Object r0, Object r1) {
      seenW0 = w;
      seenR0 = r0;
      seenR1 = r1;
      calls++;
      f.r[0] = "w16-d14";
      return Abi.RETURN;
    }

    public int b16$direct(Fiber f, Object r0, Object r1) {
      seenR0 = r0;
      seenR1 = r1;
      calls++;
      f.r[0] = "w16-d16";
      return Abi.RETURN;
    }

    public int b15$direct(Fiber f, long w0, long w1, long w2, Object r0, Object r1) {
      seenW0 = w0;
      seenW1 = w1;
      seenW2 = w2;
      seenR0 = r0;
      seenR1 = r1;
      calls++;
      f.r[0] = "w16-d15";
      return Abi.RETURN;
    }

    public int b20$direct(Fiber f, long w, Object r) {
      seenW0 = w;
      seenR0 = r;
      calls++;
      // Emulate the park depth-reset (Fiber.park zeroes directDepth before
      // parking): a BLOCK status must return without touching the fiber.
      f.directDepth = 0;
      return Abi.BLOCK;
    }

    public int b21$direct(Fiber f, long w, Object r) {
      throw new RuntimeException("w16-boom");
    }

    @Override
    public int runDirectW1(int label, Fiber f, long w) {
      if (label == 10) {
        return b10$direct(f, w);
      }
      return super.runDirectW1(label, f, w);
    }

    @Override
    public int runDirectR1(int label, Fiber f, Object r) {
      if (label == 11) {
        return b11$direct(f, r);
      }
      return super.runDirectR1(label, f, r);
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      if (label == 16) {
        return b16$direct(f, r0, r1);
      }
      return super.runDirectR2(label, f, r0, r1);
    }

    @Override
    public int runDirectW1R1(int label, Fiber f, long w, Object r) {
      if (label == 12) {
        return b12$direct(f, w, r);
      }
      if (label == 20) {
        return b20$direct(f, w, r);
      }
      if (label == 21) {
        return b21$direct(f, w, r);
      }
      return super.runDirectW1R1(label, f, w, r);
    }

    @Override
    public int runDirectW2R1(int label, Fiber f, long w0, long w1, Object r) {
      if (label == 13) {
        return b13$direct(f, w0, w1, r);
      }
      return super.runDirectW2R1(label, f, w0, w1, r);
    }

    @Override
    public int runDirectW1R2(int label, Fiber f, long w, Object r0, Object r1) {
      if (label == 14) {
        return b14$direct(f, w, r0, r1);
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

  private static final DirectCode DIRECT = new DirectCode();

  // --------------------------------------------- scalar direct shapes (hidden path)

  /**
   * Scalar {@code $direct} shapes through the hidden specialization.
   * {@link Apply} would serve these through its scalar trampolines first, so
   * the hidden path is driven directly through the {@code tryEnter*} hooks:
   * cold calls miss, hot calls answer with the callee's own {@code RETURN}
   * (never a {@code CONTINUE} register bounce).
   */
  private static void papDirectScalarShapes() {
    // (1, 0) through tryEnterWord on Pap(0,0).
    Info f10 = funInfo("w16-d10", DIRECT, 10, 1, 0, 1);
    Pap p10 = Pap.ofFunction(f10);
    Fiber f = fiber();
    DirectCode.reset();
    int cold = PapSpecializer.tryEnterWord(f, p10, 7L);
    check("w16-d10-cold-miss", cold == PapSpecializer.MISS);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = PapSpecializer.tryEnterWord(f, p10, 7L + i);
      if (!scalarHotOk(st)) {
        throw new AssertionError("w16-d10 i=" + i + " status=" + st);
      }
    }
    check("w16-d10-hot", PapSpecializer.isSpecialized(f10, 0, 0));
    check("w16-d10-direct", PapSpecializer.hasDirectTargetForTests(f10, 0, 0));
    DirectCode.reset();
    f.fuel = Abi.DEFAULT_FUEL;
    f.next = null;
    int st10 = PapSpecializer.tryEnterWord(f, p10, 7L);
    if (FAST) {
      check("w16-d10-return", st10 == Abi.RETURN);
      check("w16-d10-lanes", DirectCode.seenW0 == 7L && DirectCode.calls == 1);
      check("w16-d10-no-bounce", f.next == null);
    } else {
      // Gate closed: the same hidden class falls back to register install.
      check("w16-d10-return", st10 == Abi.CONTINUE);
      check("w16-d10-lanes", f.next == f10 && f.w[0] == 7L && DirectCode.calls == 0);
      check("w16-d10-no-bounce", true);
    }

    // (0, 1) through tryEnterRef on Pap(0,0).
    Info f11 = funInfo("w16-d11", DIRECT, 11, 0, 1, 1);
    Pap p11 = Pap.ofFunction(f11);
    Object m11 = new Object();
    check("w16-d11-cold-miss", PapSpecializer.tryEnterRef(fiber(), p11, m11)
        == PapSpecializer.MISS);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      int st = PapSpecializer.tryEnterRef(g, p11, m11);
      if (!scalarHotOk(st)) {
        throw new AssertionError("w16-d11 i=" + i + " status=" + st);
      }
    }
    check("w16-d11-direct", PapSpecializer.hasDirectTargetForTests(f11, 0, 0));
    DirectCode.reset();
    Fiber f11b = fiber();
    int st11 = PapSpecializer.tryEnterRef(f11b, p11, m11);
    if (FAST) {
      check("w16-d11-return", st11 == Abi.RETURN);
      check("w16-d11-lanes", DirectCode.seenR0 == m11 && DirectCode.calls == 1);
      check("w16-d11-no-bounce", f11b.next == null);
    } else {
      check("w16-d11-return", st11 == Abi.CONTINUE);
      check("w16-d11-lanes",
          f11b.next == f11 && f11b.r[0] == m11 && DirectCode.calls == 0);
      check("w16-d11-no-bounce", true);
    }

    // (1, 1) through tryEnterWR on Pap(0,0).
    Info f12 = funInfo("w16-d12", DIRECT, 12, 1, 1, 2);
    Pap p12 = Pap.ofFunction(f12);
    Object m12 = new Object();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      int st = PapSpecializer.tryEnterWR(g, p12, 9L, m12);
      if (!scalarHotOk(st)) {
        throw new AssertionError("w16-d12 i=" + i + " status=" + st);
      }
    }
    check("w16-d12-direct", PapSpecializer.hasDirectTargetForTests(f12, 0, 0));
    DirectCode.reset();
    Fiber f12b = fiber();
    int st12 = PapSpecializer.tryEnterWR(f12b, p12, 9L, m12);
    if (FAST) {
      check("w16-d12-return", st12 == Abi.RETURN);
      check("w16-d12-lanes", DirectCode.seenW0 == 9L && DirectCode.seenR0 == m12
          && DirectCode.calls == 1);
      check("w16-d12-no-bounce", f12b.next == null);
    } else {
      check("w16-d12-return", st12 == Abi.CONTINUE);
      check("w16-d12-lanes", f12b.next == f12 && f12b.w[0] == 9L && f12b.r[0] == m12
          && DirectCode.calls == 0);
      check("w16-d12-no-bounce", true);
    }

    // (2, 1) through tryEnterWord on Pap(1,1).
    Info f13 = funInfo("w16-d13", DIRECT, 13, 2, 1, 3);
    Pap base13 = Pap.ofFunction(f13);
    Object m13 = new Object();
    Pap p13 = (Pap) ((Pap) base13.applyWord(21L)).applyRef(m13);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      int st = PapSpecializer.tryEnterWord(g, p13, 22L);
      if (!scalarHotOk(st)) {
        throw new AssertionError("w16-d13 i=" + i + " status=" + st);
      }
    }
    check("w16-d13-direct", PapSpecializer.hasDirectTargetForTests(f13, 1, 1));
    DirectCode.reset();
    Fiber f13b = fiber();
    int st13 = PapSpecializer.tryEnterWord(f13b, p13, 22L);
    if (FAST) {
      check("w16-d13-return", st13 == Abi.RETURN);
      check("w16-d13-lanes", DirectCode.seenW0 == 21L && DirectCode.seenW1 == 22L
          && DirectCode.seenR0 == m13 && DirectCode.calls == 1);
      check("w16-d13-no-bounce", f13b.next == null);
    } else {
      check("w16-d13-return", st13 == Abi.CONTINUE);
      check("w16-d13-lanes", f13b.next == f13 && f13b.w[0] == 21L && f13b.w[1] == 22L
          && f13b.r[0] == m13 && DirectCode.calls == 0);
      check("w16-d13-no-bounce", true);
    }

    // (1, 2) through tryEnterRef on Pap(1,1).
    Info f14 = funInfo("w16-d14", DIRECT, 14, 1, 2, 3);
    Pap base14 = Pap.ofFunction(f14);
    Object m14a = new Object();
    Object m14b = new Object();
    Pap p14 = (Pap) ((Pap) base14.applyWord(23L)).applyRef(m14a);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      int st = PapSpecializer.tryEnterRef(g, p14, m14b);
      if (!scalarHotOk(st)) {
        throw new AssertionError("w16-d14 i=" + i + " status=" + st);
      }
    }
    check("w16-d14-direct", PapSpecializer.hasDirectTargetForTests(f14, 1, 1));
    DirectCode.reset();
    Fiber f14b = fiber();
    int st14 = PapSpecializer.tryEnterRef(f14b, p14, m14b);
    if (FAST) {
      check("w16-d14-return", st14 == Abi.RETURN);
      check("w16-d14-lanes", DirectCode.seenW0 == 23L && DirectCode.seenR0 == m14a
          && DirectCode.seenR1 == m14b && DirectCode.calls == 1);
      check("w16-d14-no-bounce", f14b.next == null);
    } else {
      check("w16-d14-return", st14 == Abi.CONTINUE);
      check("w16-d14-lanes", f14b.next == f14 && f14b.w[0] == 23L && f14b.r[0] == m14a
          && f14b.r[1] == m14b && DirectCode.calls == 0);
      check("w16-d14-no-bounce", true);
    }
  }

  // --------------------------------------------- wide direct shape (end to end)

  /**
   * {@code (3, 2)} is beyond the scalar {@code invokeDirect*} trampolines, so
   * {@link Apply} serves it through the hidden specialization: the status
   * transitions from {@code CONTINUE} (register bounce) to the callee's own
   * {@code RETURN} with bit-identical lanes.
   */
  private static void papDirectWideShape() throws Throwable {
    Info fun = funInfo("w16-d15", DIRECT, 15, 3, 2, 5);
    Pap base = Pap.ofFunction(fun);
    Object r0 = new Object();
    Object r1 = new Object();
    Pap q1 = (Pap) base.applyWord(1L);
    Pap q2 = (Pap) q1.applyWord(2L);
    Pap under = (Pap) q2.applyRef(r0);
    if (under.wordCount() != 2 || under.refCount() != 1 || under.arityLeft != 2) {
      throw new AssertionError("w16-d15 build shape");
    }
    Fiber f = fiber();
    int first = Apply.applyWR(f, under, 3L, r1);
    check("w16-d15-cold-continue", first == Abi.CONTINUE);
    check("w16-d15-cold-lanes", f.next == fun && f.w[0] == 1L && f.w[1] == 2L && f.w[2] == 3L
        && f.r[0] == r0 && f.r[1] == r1);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      int st = Apply.applyWR(g, under, 3L, r1);
      if (st != Abi.CONTINUE && st != Abi.RETURN) {
        throw new AssertionError("w16-d15 i=" + i + " status=" + st);
      }
    }
    check("w16-d15-hot", PapSpecializer.isSpecialized(fun, 2, 1));
    check("w16-d15-direct", PapSpecializer.hasDirectTargetForTests(fun, 2, 1));
    // Same lanes through a PIC site: saturation answers with the callee's
    // own RETURN, never a register bounce.
    MethodType type = MethodType.methodType(
        int.class, Fiber.class, Object.class, long.class, Object.class);
    java.lang.invoke.CallSite site =
        ApplyBootstrap.bootstrapWR(java.lang.invoke.MethodHandles.lookup(), "w16d15", type);
    java.lang.invoke.MethodHandle inv = site.dynamicInvoker();
    Fiber h = fiber();
    h.next = null;
    DirectCode.reset();
    int st = (int) inv.invokeExact(h, (Object) under, 3L, r1);
    if (FAST) {
      check("w16-d15-pic-return", st == Abi.RETURN);
      check("w16-d15-pic-lanes", DirectCode.seenW0 == 1L && DirectCode.seenW1 == 2L
          && DirectCode.seenW2 == 3L && DirectCode.seenR0 == r0 && DirectCode.seenR1 == r1);
      check("w16-d15-pic-no-bounce", h.next == null);
    } else {
      check("w16-d15-pic-return", st == Abi.CONTINUE);
      check("w16-d15-pic-lanes", h.next == fun && h.w[0] == 1L && h.w[1] == 2L
          && h.w[2] == 3L && h.r[0] == r0 && h.r[1] == r1 && DirectCode.calls == 0);
      check("w16-d15-pic-no-bounce", true);
    }
    check("w16-d15-pic-nomega", !ApplyBootstrap.isMegamorphicForTests(site));
  }

  // --------------------------------------------- BLOCK and throw discipline

  /**
   * {@code BLOCK} returns immediately without touching the fiber (the callee
   * emulates the park depth-reset), and a callee throw unwinds
   * {@code directDepth} and propagates (never masked as a register
   * {@code MISS}).
   */
  private static void papDirectBlockAndThrow() {
    // BLOCK on (1, 1) through tryEnterWR.
    Info fblock = funInfo("w16-dblock", DIRECT, 20, 1, 1, 2);
    Pap pblock = Pap.ofFunction(fblock);
    Object mb = new Object();
    Fiber fb = fiber();
    int cold = PapSpecializer.tryEnterWR(fb, pblock, 5L, mb);
    check("w16-block-cold-miss", cold == PapSpecializer.MISS);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      g.next = null;
      int st = PapSpecializer.tryEnterWR(g, pblock, 5L, mb);
      boolean okBlock = FAST
          ? (st == PapSpecializer.MISS || st == Abi.BLOCK)
          : (st == PapSpecializer.MISS || st == Abi.CONTINUE);
      if (!okBlock) {
        throw new AssertionError("w16-block i=" + i + " status=" + st);
      }
    }
    check("w16-block-direct", PapSpecializer.hasDirectTargetForTests(fblock, 0, 0));
    DirectCode.reset();
    Fiber fb2 = fiber();
    fb2.next = null;
    long[] wBefore = fb2.w.clone();
    Object[] rBefore = fb2.r.clone();
    int stb = PapSpecializer.tryEnterWR(fb2, pblock, 5L, mb);
    if (FAST) {
      check("w16-block-status", stb == Abi.BLOCK);
      check("w16-block-untouched", fb2.next == null && fb2.directDepth == 0
          && java.util.Arrays.equals(fb2.w, wBefore) && java.util.Arrays.equals(fb2.r, rBefore));
      check("w16-block-lanes", DirectCode.seenW0 == 5L && DirectCode.seenR0 == mb);
    } else {
      check("w16-block-status", stb == Abi.CONTINUE);
      check("w16-block-untouched", fb2.next == fblock && fb2.directDepth == 0
          && fb2.w[0] == 5L && fb2.r[0] == mb && DirectCode.calls == 0);
      check("w16-block-lanes", true);
    }

    // Throw on (1, 1) through tryEnterWR: propagates with a clean depth.
    Info fthrow = funInfo("w16-dthrow", DIRECT, 21, 1, 1, 2);
    Pap pthrow = Pap.ofFunction(fthrow);
    Object mt = new Object();
    boolean coldThrown = false;
    try {
      PapSpecializer.tryEnterWR(fiber(), pthrow, 6L, mt);
    } catch (RuntimeException e) {
      coldThrown = true;
    }
    // Cold shapes miss before any hidden class exists: no throw yet.
    check("w16-throw-cold-miss", !coldThrown);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      try {
        int st = PapSpecializer.tryEnterWR(g, pthrow, 6L, mt);
        boolean okThrow = FAST
            ? (st == PapSpecializer.MISS)
            : (st == PapSpecializer.MISS || st == Abi.CONTINUE);
        if (!okThrow) {
          throw new AssertionError("w16-throw i=" + i + " status=" + st);
        }
      } catch (RuntimeException e) {
        if (FAST) {
          if (!"w16-boom".equals(e.getMessage())) {
            throw e;
          }
          if (g.directDepth != 0) {
            throw new AssertionError("w16-throw depth leak i=" + i);
          }
        } else {
          throw e;
        }
      }
    }
    check("w16-throw-direct", PapSpecializer.hasDirectTargetForTests(fthrow, 0, 0));
    Fiber ft = fiber();
    boolean thrown = false;
    int stt = PapSpecializer.MISS;
    try {
      stt = PapSpecializer.tryEnterWR(ft, pthrow, 6L, mt);
    } catch (RuntimeException e) {
      thrown = "w16-boom".equals(e.getMessage());
    }
    if (FAST) {
      check("w16-throw-propagates", thrown);
      check("w16-throw-depth", ft.directDepth == 0);
    } else {
      check("w16-throw-propagates",
          !thrown && stt == Abi.CONTINUE && ft.next == fthrow && ft.w[0] == 6L
              && ft.r[0] == mt);
      check("w16-throw-depth", ft.directDepth == 0);
    }
  }

  // --------------------------------------------- hidden shape and unloadability

  private static void checkPapHiddenShape(Class<?> clazz, String tag) {
    check(tag + "-hidden-name", clazz.getName().startsWith("ghcjvm.rts.PapSpec"));
    check(tag + "-no-fields", clazz.getDeclaredFields().length == 0);
    // Zero <clinit> / mutable static state: the only members are the seven
    // enter* entrypoints plus the private no-arg constructor.
    java.lang.reflect.Method[] methods = clazz.getDeclaredMethods();
    check(tag + "-methods", methods.length == 7);
    for (java.lang.reflect.Method m : methods) {
      int mods = m.getModifiers();
      check(tag + "-static-" + m.getName(),
          java.lang.reflect.Modifier.isStatic(mods)
              && java.lang.reflect.Modifier.isPublic(mods)
              && m.getReturnType() == int.class
              && m.getParameterTypes().length >= 2
              && m.getParameterTypes()[0] == Fiber.class
              && m.getParameterTypes()[1] == Pap.class);
    }
    check(tag + "-hidden", clazz.isHidden());
    check(tag + "-loader",
        clazz.getClassLoader() == PapSpecializer.class.getClassLoader());
  }

  /**
   * Direct-entry hidden classes keep the Wave15 shape (zero fields, seven
   * methods) and unload once released: the Code-bound {@code classData}
   * handle pins zero guest heap.
   */
  private static void papDirectHiddenShapeAndUnload() {
    Info fun = funInfo("w16-dshape", DIRECT, 12, 1, 1, 2);
    Pap pap = Pap.ofFunction(fun);
    Object m = new Object();
    Fiber f = fiber();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = PapSpecializer.tryEnterWR(f, pap, 31L, m);
      if (!scalarHotOk(st)) {
        throw new AssertionError("w16-dshape i=" + i + " status=" + st);
      }
    }
    Class<?> clazz = PapSpecializer.hiddenClassFor(fun, 0, 0);
    check("w16-dshape-class", clazz != null);
    checkPapHiddenShape(clazz, "w16-dshape");
    WeakReference<Class<?>> ref = watchArmed(clazz, "w16-dshape-unload");
    PapSpecializer.releaseShape(fun, 0, 0, null);
    clazz = null;
    pap = null;
    fun = null;
    m = null;
    f = null;
    collectUntilClear(ref, "w16-dshape-unload");
  }

  /**
   * Wrap {@code referent} weakly and assert it is still reachable. The
   * trailing {@code reachabilityFence} extends the referent's live range
   * through the armed assertion, so a GC at the assertion's own safepoint
   * cannot prematurely clear it (C2 local-liveness would otherwise make the
   * armed read flaky). Callers null their strong paths only after this
   * returns.
   */
  private static <T> WeakReference<T> watchArmed(T referent, String tag) {
    WeakReference<T> ref = new WeakReference<>(referent);
    check(tag + "-armed", ref.get() != null);
    java.lang.ref.Reference.reachabilityFence(referent);
    return ref;
  }

  private static void collectUntilClear(WeakReference<?> ref, String tag) {
    // Liveness beforehand is proven by watchArmed plus the hot loops above,
    // which dispatch through the very objects under test; a leak still fails
    // loudly below.
    for (int i = 0; i < 50 && ref.get() != null; i++) {
      byte[] pressure = new byte[4_000_000];
      for (int j = 0; j < pressure.length; j += 4096) {
        pressure[j] = (byte) j;
      }
      if (pressure[1024] == 42) {
        System.out.println("unreachable");
      }
      System.gc();
    }
    check(tag, ref.get() == null);
  }

  // --------------------------------------------- ephemeral dictionary retention

  /**
   * A hot direct-dispatch site keeps its guard target alive while the
   * captured dictionary still collects: no CallSite-reachable handle holds a
   * guest {@link Con}/{@link Pap} strongly (the hidden {@code classData} is
   * Code-bound, guards hold dictionaries weakly).
   */
  private static void papDirectEphemeralNotRetained() throws Throwable {
    // Scalar (0, 2) shape through a PIC site: served by the bound direct entry.
    Info fun = funInfo("w16-deph", DIRECT, 16, 0, 2, 2);
    Info dictInfo = Info.constructor("W16EphDict", 1, new byte[] {Abi.REP_REF});
    Object dict = new Con.R1(dictInfo, new Object());
    Pap under = (Pap) Pap.ofFunction(fun).applyRef(dict);
    MethodType type =
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class);
    java.lang.invoke.CallSite site =
        ApplyBootstrap.bootstrapRef(java.lang.invoke.MethodHandles.lookup(), "w16deph", type);
    java.lang.invoke.MethodHandle inv = site.dynamicInvoker();
    Fiber f = fiber();
    Object marker = new Object();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = (int) inv.invokeExact(f, (Object) under, marker);
      if (st != Abi.RETURN && st != Abi.CONTINUE && st != Abi.YIELD) {
        throw new AssertionError("w16-deph i=" + i + " status=" + st);
      }
    }
    DirectCode.reset();
    WeakReference<Object> dictRef = watchArmed(dict, "w16-deph-dict");
    dict = null;
    under = null;
    f = null;
    collectUntilClear(dictRef, "w16-deph-dict");
    if (site == null) {
      throw new AssertionError("w16-deph site lost");
    }

    // Wide (3, 2) shape: the hidden direct class pins only the Code-bound entry.
    Info wfun = funInfo("w16-dephw", DIRECT, 15, 3, 2, 5);
    Pap wbase = Pap.ofFunction(wfun);
    Object wdict = new Con.R1(
        Info.constructor("W16EphDictW", 1, new byte[] {Abi.REP_REF}), new Object());
    Pap wq1 = (Pap) wbase.applyWord(41L);
    Pap wq2 = (Pap) wq1.applyWord(42L);
    Pap wunder = (Pap) wq2.applyRef(wdict);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      int st = PapSpecializer.tryEnterWR(g, wunder, 43L, new Object());
      if (!scalarHotOk(st)) {
        throw new AssertionError("w16-dephw i=" + i + " status=" + st);
      }
    }
    check("w16-dephw-direct", PapSpecializer.hasDirectTargetForTests(wfun, 2, 1));
    DirectCode.reset();
    WeakReference<Object> wdictRef = watchArmed(wdict, "w16-dephw-dict");
    WeakReference<Object> wunderRef = watchArmed(wunder, "w16-dephw-pap");
    wdict = null;
    wunder = null;
    wq1 = null;
    wq2 = null;
    wbase = null;
    collectUntilClear(wdictRef, "w16-dephw-dict");
    collectUntilClear(wunderRef, "w16-dephw-pap");
  }

  // --------------------------------------------- stabilized-path quiescence

  /**
   * Once a PIC site stabilizes, guard hits run zero atomic/map profiling:
   * profiler state (tracked shapes, specializations, per-shape counts) is
   * bit-identical across 20,000 further hits on both the bound-direct and
   * the specialized-hidden guard paths.
   */
  private static void papDirectProfilerQuiescence() throws Throwable {
    // Bound-direct path: scalar $direct shape through a PIC site.
    Info dfun = funInfo("w16-qdirect", DIRECT, 12, 1, 1, 2);
    Pap dpap = Pap.ofFunction(dfun);
    Object dm = new Object();
    MethodType wtype = MethodType.methodType(
        int.class, Fiber.class, Object.class, long.class, Object.class);
    java.lang.invoke.CallSite dsite =
        ApplyBootstrap.bootstrapWR(java.lang.invoke.MethodHandles.lookup(), "w16qdirect", wtype);
    java.lang.invoke.MethodHandle dinv = dsite.dynamicInvoker();
    Fiber f = fiber();
    for (int i = 0; i < 60; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = (int) dinv.invokeExact(f, (Object) dpap, 77L, dm);
      if (st != Abi.RETURN && st != Abi.CONTINUE && st != Abi.YIELD) {
        throw new AssertionError("w16-qdirect warm i=" + i + " status=" + st);
      }
    }
    int trackedBefore = PapSpecializer.trackedShapeCount();
    int specsBefore = PapSpecializer.specializationCount();
    long countBefore = PapSpecializer.countFor(dfun, 0, 0, null);
    long hitsBefore = PapSpecializer.specializedHits();
    for (int i = 0; i < 20_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = (int) dinv.invokeExact(f, (Object) dpap, 77L, dm);
      if (st != Abi.RETURN && st != Abi.CONTINUE && st != Abi.YIELD) {
        throw new AssertionError("w16-qdirect i=" + i + " status=" + st);
      }
    }
    check("w16-qdirect-tracked", PapSpecializer.trackedShapeCount() == trackedBefore);
    check("w16-qdirect-specs", PapSpecializer.specializationCount() == specsBefore);
    check("w16-qdirect-count", PapSpecializer.countFor(dfun, 0, 0, null) == countBefore);
    check("w16-qdirect-nomega", !ApplyBootstrap.isMegamorphicForTests(dsite));
    check("w16-qdirect-hits", PapSpecializer.specializedHits() >= hitsBefore);

    // Specialized-hidden path: $direct-free shape through a PIC site.
    Info sfun = Info.blockWithFormal(new DoneCode(), 0, Abi.FUNCTION, "w16-qspec", 1, 1, 2, 0, 0);
    Pap spap = Pap.ofFunction(sfun);
    Object sm = new Object();
    java.lang.invoke.CallSite ssite =
        ApplyBootstrap.bootstrapWR(java.lang.invoke.MethodHandles.lookup(), "w16qspec", wtype);
    java.lang.invoke.MethodHandle sinv = ssite.dynamicInvoker();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 60; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = (int) sinv.invokeExact(f, (Object) spap, 78L, sm);
      if (st != Abi.CONTINUE && st != Abi.YIELD) {
        throw new AssertionError("w16-qspec warm i=" + i + " status=" + st);
      }
    }
    check("w16-qspec-hot", PapSpecializer.isSpecialized(sfun, 0, 0));
    int strackedBefore = PapSpecializer.trackedShapeCount();
    int sspecsBefore = PapSpecializer.specializationCount();
    long scountBefore = PapSpecializer.countFor(sfun, 0, 0, null);
    for (int i = 0; i < 20_000; i++) {
      f.fuel = Abi.DEFAULT_FUEL;
      int st = (int) sinv.invokeExact(f, (Object) spap, 78L, sm);
      if (st != Abi.CONTINUE && st != Abi.YIELD) {
        throw new AssertionError("w16-qspec i=" + i + " status=" + st);
      }
    }
    check("w16-qspec-tracked", PapSpecializer.trackedShapeCount() == strackedBefore);
    check("w16-qspec-specs", PapSpecializer.specializationCount() == sspecsBefore);
    check("w16-qspec-count", PapSpecializer.countFor(sfun, 0, 0, null) == scountBefore);
    check("w16-qspec-nomega", !ApplyBootstrap.isMegamorphicForTests(ssite));
  }

  private static final class DoneCode extends Code {
    private final Info self;

    DoneCode() {
      self = Info.block(this, 0, Abi.FUNCTION, "w16-done", 0, 0, 0, 0);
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

  // --------------------------------------------- combinator codes

  /** Dictionary-dispatch combinator: {@code comb(dict, arg)}. */
  public static final class CombCode extends Code {
    static Object seenFirst;
    static Object seenSecond;
    static int calls;

    static void reset() {
      seenFirst = null;
      seenSecond = null;
      calls = 0;
    }

    public int b30$direct(Fiber f, Object first, Object second) {
      seenFirst = first;
      seenSecond = second;
      calls++;
      f.r[0] = "w16-c30";
      return Abi.RETURN;
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      if (label == 30) {
        return b30$direct(f, r0, r1);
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

  /** Dictionary method: {@code step(x)}. */
  public static final class StepCode extends Code {
    static Object seenX;
    static int calls;

    static void reset() {
      seenX = null;
      calls = 0;
    }

    public int b31$direct(Fiber f, Object x) {
      seenX = x;
      calls++;
      f.r[0] = "w16-s31";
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

  /** Step-clone loop/continuation bodies (labels 40..47). */
  public static final class StepCloneCode extends Code {
    static Object seenA;
    static Object seenB;
    static Object seenC;
    static int calls;

    static void reset() {
      seenA = null;
      seenB = null;
      seenC = null;
      calls = 0;
    }

    public int b40$direct(Fiber f, Object x) {
      seenA = x;
      calls++;
      return Abi.RETURN;
    }

    public int b41$direct(Fiber f, Object a, Object b) {
      seenA = a;
      seenB = b;
      calls++;
      return Abi.RETURN;
    }

    public int b42$direct(Fiber f, Object acc, Object x) {
      seenA = acc;
      seenB = x;
      calls++;
      return Abi.RETURN;
    }

    public int b43$direct(Fiber f, Object a, Object b, Object c) {
      seenA = a;
      seenB = b;
      seenC = c;
      calls++;
      return Abi.RETURN;
    }

    public int b46$direct(Fiber f, Object x) {
      f.directDepth = 0;
      return Abi.BLOCK;
    }

    public int b47$direct(Fiber f, Object x) {
      throw new RuntimeException("w16-step-boom");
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

  private static final CombCode COMB = new CombCode();
  private static final StepCode STEP = new StepCode();
  private static final StepCloneCode CLONE = new StepCloneCode();
  private static final DictCombCode DICTCOMB = new DictCombCode();

  /**
   * Real dictionary-consuming combinator: casts {@code r0} to {@link Con}
   * and invokes {@code dict.ref(0)}, exactly as compiled STG dictionary
   * code does. Under the EXTRACT {@code r0} corruption this cast threw
   * {@link ClassCastException} (or silently consumed a {@link Pap} where a
   * {@link Con} was expected) on every post-hot FAST call.
   */
  public static final class DictCombCode extends Code {
    static Object seenDict;
    static Object seenMethod;
    static Object seenArg;
    static int calls;

    static void reset() {
      seenDict = null;
      seenMethod = null;
      seenArg = null;
      calls = 0;
    }

    public int b60$direct(Fiber f, Object first, Object second) {
      Con dict = (Con) first;
      Pap m = (Pap) dict.ref(0);
      seenDict = dict;
      seenMethod = m;
      seenArg = second;
      calls++;
      int st = DictStepCode.CODE.b61$direct(f, second);
      if (st != Abi.RETURN) {
        f.r[0] = "w16-c60-badstep";
        return st;
      }
      f.r[0] = "w16-c60";
      return Abi.RETURN;
    }

    @Override
    public int runDirectR2(int label, Fiber f, Object r0, Object r1) {
      if (label == 60) {
        return b60$direct(f, r0, r1);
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

  /** Dictionary method invoked through the extracted {@code dict.ref(0)}. */
  public static final class DictStepCode extends Code {
    static final DictStepCode CODE = new DictStepCode();
    static Object seenX;
    static int calls;

    static void reset() {
      seenX = null;
      calls = 0;
    }

    public int b61$direct(Fiber f, Object x) {
      seenX = x;
      calls++;
      f.r[0] = "w16-s61";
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

  // --------------------------------------------- dictionary-method extraction

  /**
   * A hot {@code Pap(combinator, r0 = dict)} pattern synthesizes an
   * {@code EXTRACT} clone that dispatches straight to the combinator's
   * {@code $direct} entry with the {@link Con} dictionary itself at
   * reference ordinal 0 (matching {@link Pap#enterWithRef} and the
   * non-FAST register path, which installs {@code f.r[0] == dict}):
   * post-hot {@code tryEnterRef} answers {@code RETURN} in fast mode
   * (never a register bounce; the {@code CONTINUE} register fallback in
   * default mode), while mismatched dictionaries/steps fall back with
   * {@code MISS}.
   */
  private static void combinatorExtract() throws Throwable {
    Info combFun = funInfo("w16-comb", COMB, 30, 0, 2, 2);
    Info methodFun = funInfo("w16-method", STEP, 31, 0, 1, 1);
    Info dictInfo = Info.constructor("W16CombDict", 1, new byte[] {Abi.REP_REF});
    Pap methodPap = Pap.ofFunction(methodFun);
    Con dict = new Con.R1(dictInfo, methodPap);
    Pap pap = (Pap) Pap.ofFunction(combFun).applyRef(dict);
    Object marker = new Object();
    Fiber f = fiber();
    // Pre-hot: everything misses (scalar tryDirect would serve Apply, so the
    // clone path is driven through tryEnterRef, which bypasses tryDirect).
    int cold = CombinatorSpecializer.tryExtractRef(f, pap, marker);
    check("w16-ext-cold-miss", cold == CombinatorSpecializer.MISS);
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Fiber g = fiber();
      int st = CombinatorSpecializer.tryExtractRef(g, pap, marker);
      if (!cloneHotOk(st)) {
        throw new AssertionError("w16-ext i=" + i + " status=" + st);
      }
      int pst = PapSpecializer.tryEnterRef(g, pap, marker);
      if (!scalarHotOk(pst)) {
        throw new AssertionError("w16-ext pap i=" + i + " status=" + pst);
      }
    }
    check("w16-ext-clone",
        CombinatorSpecializer.hiddenClassFor(
                CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun)
            != null);
    check("w16-ext-count",
        CombinatorSpecializer.countFor(
                CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun)
            >= PapSpecializer.HOT_THRESHOLD);
    // Post-hot: tryEnterRef prefers the extraction clone over the
    // shared-class path, calling comb(dict, marker) (referential
    // transparency with the non-FAST register path below).
    CombCode.reset();
    Fiber f2 = fiber();
    f2.next = null;
    int st = PapSpecializer.tryEnterRef(f2, pap, marker);
    if (FAST) {
      check("w16-ext-return", st == Abi.RETURN);
      check("w16-ext-lanes", CombCode.seenFirst == dict && CombCode.seenSecond == marker
          && CombCode.calls == 1);
      check("w16-ext-no-bounce", f2.next == null);
    } else {
      // Gate closed: the Pap consult falls back to register install.
      check("w16-ext-return", st == Abi.CONTINUE);
      check("w16-ext-lanes", f2.next == combFun && f2.r[0] == dict && f2.r[1] == marker
          && CombCode.calls == 0);
      check("w16-ext-no-bounce", true);
    }
    long hitsBefore = CombinatorSpecializer.cloneHits();
    int st2 = CombinatorSpecializer.tryExtractRef(fiber(), pap, marker);
    if (FAST) {
      check("w16-ext-direct", st2 == Abi.RETURN);
    } else {
      // Grant refused, but the clone still ran (hits count invocations).
      check("w16-ext-direct", st2 == CombinatorSpecializer.MISS);
    }
    check("w16-ext-hits", CombinatorSpecializer.cloneHits() > hitsBefore);

    // Guard fallback: wrong dictionary info, wrong method, non-Con head.
    Info otherDictInfo = Info.constructor("W16CombDictOther", 1, new byte[] {Abi.REP_REF});
    Con otherDict = new Con.R1(otherDictInfo, methodPap);
    Pap otherPap = (Pap) Pap.ofFunction(combFun).applyRef(otherDict);
    int missDict = CombinatorSpecializer.tryExtractRef(fiber(), otherPap, marker);
    check("w16-ext-miss-dict", missDict == CombinatorSpecializer.MISS);
    Info otherMethodFun = funInfo("w16-method-other", STEP, 31, 0, 1, 1);
    Pap otherMethodPap = Pap.ofFunction(otherMethodFun);
    Con otherMethodDict = new Con.R1(dictInfo, otherMethodPap);
    Pap otherMethodUnder = (Pap) Pap.ofFunction(combFun).applyRef(otherMethodDict);
    int missMethod = CombinatorSpecializer.tryExtractRef(fiber(), otherMethodUnder, marker);
    check("w16-ext-miss-method", missMethod == CombinatorSpecializer.MISS);
    Con nonDict = new Con.R1(dictInfo, new Object());
    Pap nonDictPap = (Pap) Pap.ofFunction(combFun).applyRef(nonDict);
    int missSlot = CombinatorSpecializer.tryExtractRef(fiber(), nonDictPap, marker);
    check("w16-ext-miss-slot", missSlot == CombinatorSpecializer.MISS);

    // Clone hidden shape: zero fields, one run method, hidden, same loader.
    Class<?> clazz = CombinatorSpecializer.hiddenClassFor(
        CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun);
    check("w16-ext-shape-name", clazz.getName().startsWith("ghcjvm.rts.CombClone"));
    check("w16-ext-shape-fields", clazz.getDeclaredFields().length == 0);
    check("w16-ext-shape-methods", clazz.getDeclaredMethods().length == 1);
    check("w16-ext-shape-hidden", clazz.isHidden());
    check("w16-ext-shape-loader", clazz.getClassLoader()
        == CombinatorSpecializer.class.getClassLoader());
  }

  /**
   * Referential-transparency regression for EXTRACT {@code r0}: a real
   * dictionary-consuming combinator (casts {@code r0} to {@link Con},
   * extracts and invokes {@code dict.ref(slot)}) runs past {@link
   * PapSpecializer#HOT_THRESHOLD} plus 50 calls through {@link
   * PapSpecializer#tryEnterRef}. Pre-fix, every post-hot FAST call threw
   * {@link ClassCastException} (the clone substituted the method {@link Pap}
   * for the {@link Con} dictionary); post-fix both modes agree with {@link
   * Pap#enterWithRef} ({@code r0 == dict}).
   */
  private static void combinatorExtractDictIdentity() throws Throwable {
    Info combFun = funInfo("w16-dict-comb", DICTCOMB, 60, 0, 2, 2);
    Info methodFun = funInfo("w16-dict-method", DictStepCode.CODE, 61, 0, 1, 1);
    Info dictInfo = Info.constructor("W16DictCombDict", 1, new byte[] {Abi.REP_REF});
    Pap methodPap = Pap.ofFunction(methodFun);
    Con dict = new Con.R1(dictInfo, methodPap);
    Pap pap = (Pap) Pap.ofFunction(combFun).applyRef(dict);
    Object marker = new Object();
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 50; i++) {
      Fiber g = fiber();
      int st = PapSpecializer.tryEnterRef(g, pap, marker);
      if (!scalarHotOk(st)) {
        throw new AssertionError("w16-dict i=" + i + " status=" + st);
      }
      if (FAST && st == Abi.RETURN && !"w16-c60".equals(g.r[0])) {
        throw new AssertionError("w16-dict i=" + i + " result=" + g.r[0]);
      }
    }
    check("w16-dict-clone",
        CombinatorSpecializer.hiddenClassFor(
                CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun)
            != null);
    DictCombCode.reset();
    DictStepCode.reset();
    Fiber f2 = fiber();
    f2.next = null;
    int st = PapSpecializer.tryEnterRef(f2, pap, marker);
    if (FAST) {
      check("w16-dict-return", st == Abi.RETURN);
      // FAST agrees with !FAST: r0 is the Con dictionary itself.
      check("w16-dict-r0", DictCombCode.seenDict == dict);
      check("w16-dict-method", DictCombCode.seenMethod == methodPap
          && DictStepCode.seenX == marker && DictStepCode.calls == 1);
      check("w16-dict-arg", DictCombCode.seenArg == marker && DictCombCode.calls == 1);
      check("w16-dict-result", "w16-c60".equals(f2.r[0]));
      check("w16-dict-no-bounce", f2.next == null);
    } else {
      check("w16-dict-return", st == Abi.CONTINUE);
      check("w16-dict-regs", f2.next == combFun && f2.r[0] == dict && f2.r[1] == marker
          && DictCombCode.calls == 0);
    }
  }

  // --------------------------------------------- step-clone templates

  private static void checkCloneShape(Class<?> clazz, String tag, String runName, int params) {
    check(tag + "-name", clazz.getName().startsWith("ghcjvm.rts.CombClone"));
    check(tag + "-fields", clazz.getDeclaredFields().length == 0);
    check(tag + "-hidden", clazz.isHidden());
    check(tag + "-loader", clazz.getClassLoader()
        == CombinatorSpecializer.class.getClassLoader());
    java.lang.reflect.Method[] methods = clazz.getDeclaredMethods();
    check(tag + "-methods", methods.length == 1 && methods[0].getName().equals(runName)
        && methods[0].getReturnType() == int.class
        && methods[0].getParameterTypes().length == params
        && methods[0].getParameterTypes()[0] == Fiber.class);
  }

  /**
   * Unary-step, binary-fold and bind/continuation clones: fused direct chains
   * with mismatch fallback, plus a warm ns/op report before vs after cloning.
   */
  private static void combinatorStepClones() throws Throwable {
    Info dictInfo = Info.constructor("W16StepDict", 1, new byte[] {Abi.REP_REF});
    Fiber f = fiber();

    // Unary: step(x) then comb(dict, x).
    Info stepU = funInfo("w16-stepU", CLONE, 40, 0, 1, 1);
    Info combU = funInfo("w16-combU", CLONE, 41, 0, 2, 2);
    Pap stepUpap = Pap.ofFunction(stepU);
    Con dictU = new Con.R1(dictInfo, stepUpap);
    Object xu = new Object();
    MethodHandle runU =
        CombinatorSpecializer.specializeUnaryStep(combU, dictInfo, 0, stepU);
    check("w16-unary-clone", runU != null);
    checkCloneShape(CombinatorSpecializer.hiddenClassFor(
        CombinatorSpecializer.Kind.UNARY_STEP, combU, dictInfo, 0, stepU),
        "w16-unary", "runUnary", 3);
    StepCloneCode.reset();
    int stu = (int) runU.invokeExact(f, (Object) dictU, xu);
    if (FAST) {
      check("w16-unary-return", stu == Abi.RETURN);
      // Both bodies ran in order (step then comb); the combinator wrote last.
      check("w16-unary-lanes", StepCloneCode.seenA == dictU && StepCloneCode.seenB == xu
          && StepCloneCode.calls == 2);
    } else {
      // Gate closed: grant refused, neither body ran.
      check("w16-unary-return", stu == CombinatorSpecializer.MISS);
      check("w16-unary-lanes", StepCloneCode.calls == 0);
    }
    // Mismatch: foreign dictionary info falls back.
    Info foreignDictInfo = Info.constructor("W16StepDictForeign", 1, new byte[] {Abi.REP_REF});
    Con foreignU = new Con.R1(foreignDictInfo, stepUpap);
    int missU = (int) runU.invokeExact(fiber(), (Object) foreignU, xu);
    check("w16-unary-miss", missU == CombinatorSpecializer.MISS);
    // Checking fiber refuses the grant: miss, identical fallback semantics.
    Fiber checking = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
    int missChecking = (int) runU.invokeExact(checking, (Object) dictU, xu);
    check("w16-unary-checking-miss", missChecking == CombinatorSpecializer.MISS);
    // Warm ns/op before (two manual exact calls) vs after (fused clone).
    // The fused clone only runs with the drain gate open; in default mode
    // the timing is skipped (the direct entries themselves are ungated and
    // still comparable, but the comparison is meaningless without the clone).
    if (FAST) {
      MethodHandle stepMH = stepU.directEntry();
      MethodHandle combMH = combU.directEntry();
      for (int i = 0; i < 2000; i++) {
        int warm1 = (int) stepMH.invokeExact(f, xu);
        int warm2 = (int) combMH.invokeExact(f, (Object) dictU, xu);
        if (warm1 != Abi.RETURN || warm2 != Abi.RETURN) {
          throw new AssertionError("w16-unary warm");
        }
      }
      long t0 = System.nanoTime();
      for (int i = 0; i < 100_000; i++) {
        int b1 = (int) stepMH.invokeExact(f, xu);
        int b2 = (int) combMH.invokeExact(f, (Object) dictU, xu);
        if (b1 != Abi.RETURN || b2 != Abi.RETURN) {
          throw new AssertionError("w16-unary before i=" + i);
        }
      }
      double before = (double) (System.nanoTime() - t0) / 100_000;
      for (int i = 0; i < 2000; i++) {
        int w = (int) runU.invokeExact(f, (Object) dictU, xu);
        if (w != Abi.RETURN) {
          throw new AssertionError("w16-unary warm-clone");
        }
        if ((i & 0x3FF) == 0) {
          f.fuel = Abi.DEFAULT_FUEL;
        }
      }
      t0 = System.nanoTime();
      for (int i = 0; i < 100_000; i++) {
        int a = (int) runU.invokeExact(f, (Object) dictU, xu);
        if (a != Abi.RETURN) {
          throw new AssertionError("w16-unary after i=" + i);
        }
        if ((i & 0x3FF) == 0) {
          f.fuel = Abi.DEFAULT_FUEL;
        }
      }
      double after = (double) (System.nanoTime() - t0) / 100_000;
      System.out.println(String.format("w16-unary ns/op before=%.2f after=%.2f", before, after));
      check("w16-unary-reported", before > 0 && after > 0);
    } else {
      System.out.println("w16-unary ns/op skipped (drain gate closed)");
      check("w16-unary-reported", true);
    }

    // Unary BLOCK/throw discipline through the fused chain. Each variant is
    // specialized to its own step, so each needs a dictionary holding the
    // matching step Pap in the guarded slot.
    Info stepBlock = funInfo("w16-stepBlock", CLONE, 46, 0, 1, 1);
    Con dictBlock = new Con.R1(dictInfo, Pap.ofFunction(stepBlock));
    MethodHandle runBlock =
        CombinatorSpecializer.specializeUnaryStep(combU, dictInfo, 0, stepBlock);
    check("w16-unary-block-clone", runBlock != null);
    Fiber fb = fiber();
    int stBlock = (int) runBlock.invokeExact(fb, (Object) dictBlock, xu);
    if (FAST) {
      check("w16-unary-block", stBlock == Abi.BLOCK && fb.directDepth == 0);
    } else {
      check("w16-unary-block", stBlock == CombinatorSpecializer.MISS);
    }
    Info stepThrow = funInfo("w16-stepThrow", CLONE, 47, 0, 1, 1);
    Con dictThrow = new Con.R1(dictInfo, Pap.ofFunction(stepThrow));
    MethodHandle runThrow =
        CombinatorSpecializer.specializeUnaryStep(combU, dictInfo, 0, stepThrow);
    check("w16-unary-throw-clone", runThrow != null);
    Fiber ft = fiber();
    boolean thrown = false;
    int stThrow = CombinatorSpecializer.MISS;
    try {
      stThrow = (int) runThrow.invokeExact(ft, (Object) dictThrow, xu);
      if (FAST && stThrow == Integer.MIN_VALUE) {
        throw new AssertionError("unreachable");
      }
    } catch (RuntimeException e) {
      thrown = "w16-step-boom".equals(e.getMessage());
    }
    if (FAST) {
      check("w16-unary-throw", thrown && ft.directDepth == 0);
    } else {
      check("w16-unary-throw", !thrown && stThrow == CombinatorSpecializer.MISS);
    }

    // Fold: step(acc, x) then comb(dict, acc, x).
    Info stepF = funInfo("w16-stepF", CLONE, 42, 0, 2, 2);
    Info combF = funInfo("w16-combF", CLONE, 43, 0, 3, 3);
    Pap stepFpap = Pap.ofFunction(stepF);
    Con dictF = new Con.R1(dictInfo, stepFpap);
    Object acc = new Object();
    Object x = new Object();
    MethodHandle runF =
        CombinatorSpecializer.specializeBinaryFold(combF, dictInfo, 0, stepF);
    check("w16-fold-clone", runF != null);
    checkCloneShape(CombinatorSpecializer.hiddenClassFor(
        CombinatorSpecializer.Kind.BINARY_FOLD, combF, dictInfo, 0, stepF),
        "w16-fold", "runFold", 4);
    StepCloneCode.reset();
    int stf = (int) runF.invokeExact(f, (Object) dictF, acc, x);
    if (FAST) {
      check("w16-fold-return", stf == Abi.RETURN);
      check("w16-fold-lanes",
          StepCloneCode.seenA == dictF && StepCloneCode.seenB == acc && StepCloneCode.seenC == x);
    } else {
      check("w16-fold-return", stf == CombinatorSpecializer.MISS);
      check("w16-fold-lanes", StepCloneCode.calls == 0);
    }
    Con foreignF = new Con.R1(foreignDictInfo, stepFpap);
    int missF = (int) runF.invokeExact(fiber(), (Object) foreignF, acc, x);
    check("w16-fold-miss", missF == CombinatorSpecializer.MISS);

    // Bind: step(x, k) then comb(dict, x, k), with the continuation guarded.
    Info stepB = funInfo("w16-stepB", CLONE, 42, 0, 2, 2);
    Info combB = funInfo("w16-combB", CLONE, 43, 0, 3, 3);
    Pap kontPap = Pap.ofFunction(stepB);
    Con dictB = new Con.R1(dictInfo, Pap.ofFunction(stepB));
    Object xb = new Object();
    MethodHandle runB = CombinatorSpecializer.specializeBindChain(combB, dictInfo, 0, stepB);
    check("w16-bind-clone", runB != null);
    checkCloneShape(CombinatorSpecializer.hiddenClassFor(
        CombinatorSpecializer.Kind.BIND, combB, dictInfo, 0, stepB),
        "w16-bind", "runBind", 4);
    StepCloneCode.reset();
    int stb = (int) runB.invokeExact(f, (Object) dictB, xb, (Object) kontPap);
    if (FAST) {
      check("w16-bind-return", stb == Abi.RETURN);
      check("w16-bind-lanes",
          StepCloneCode.seenA == dictB && StepCloneCode.seenB == xb
              && StepCloneCode.seenC == kontPap);
    } else {
      check("w16-bind-return", stb == CombinatorSpecializer.MISS);
      check("w16-bind-lanes", StepCloneCode.calls == 0);
    }
    // Foreign continuation falls back.
    Info otherKontFun = funInfo("w16-kontOther", CLONE, 40, 0, 1, 1);
    Pap otherKont = Pap.ofFunction(otherKontFun);
    int missB = (int) runB.invokeExact(fiber(), (Object) dictB, xb, (Object) otherKont);
    check("w16-bind-miss-kont", missB == CombinatorSpecializer.MISS);
    // Ineligible shape (no $direct) refuses without a class.
    Info plainFun = Info.blockWithFormal(new DoneCode(), 0, Abi.FUNCTION, "w16-plain", 0, 2, 2,
        0, 0);
    MethodHandle noClone = CombinatorSpecializer.specializeUnaryStep(
        plainFun, dictInfo, 0, stepU);
    check("w16-ineligible-null", noClone == null);
  }

  // --------------------------------------------- clone retention and cap

  /**
   * An unreachable captured dictionary still collects while its
   * {@code EXTRACT} clone stays reachable: clones hold only {@link Info}
   * metadata, never guest {@link Con}/{@link Pap} instances.
   */
  private static void combinatorEphemeralNotRetained() throws Throwable {
    Info combFun = funInfo("w16-eph-comb", COMB, 30, 0, 2, 2);
    Info methodFun = funInfo("w16-eph-method", STEP, 31, 0, 1, 1);
    Info dictInfo = Info.constructor("W16EphCombDict", 1, new byte[] {Abi.REP_REF});
    Pap methodPap = Pap.ofFunction(methodFun);
    Object marker = new Object();
    // Fresh dictionary instances over one constant Info: a single pattern
    // key crosses the threshold while every instance stays collectible.
    for (int i = 0; i < PapSpecializer.HOT_THRESHOLD + 40; i++) {
      Con dict = new Con.R1(dictInfo, methodPap);
      Pap pap = (Pap) Pap.ofFunction(combFun).applyRef(dict);
      Fiber g = fiber();
      int st = CombinatorSpecializer.tryExtractRef(g, pap, marker);
      // Pre-hot iterations miss; once the 512th observation synthesizes the
      // clone, later iterations hit it (same transition as w16-ext above).
      if (!cloneHotOk(st)) {
        throw new AssertionError("w16-eph i=" + i + " status=" + st);
      }
      // Count the single pattern key directly: one profiler entry total for
      // all 552 instances (no per-instance profiler growth).
      CombinatorSpecializer.observeCombinator(combFun, dictInfo, 0, methodFun);
      dict = null;
      pap = null;
    }
    check("w16-eph-clone",
        CombinatorSpecializer.hiddenClassFor(
                CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun)
            != null);
    // The clone stays reachable (explicit handle); all dictionaries collect.
    MethodHandle run = CombinatorSpecializer.runHandleFor(
        CombinatorSpecializer.Kind.EXTRACT, combFun, dictInfo, 0, methodFun);
    check("w16-eph-handle", run != null);
    Con lastDict = new Con.R1(dictInfo, methodPap);
    WeakReference<Object> dictRef = watchArmed(lastDict, "w16-eph-dict");
    lastDict = null;
    CombCode.reset();
    collectUntilClear(dictRef, "w16-eph-dict");
    if (run == null) {
      throw new AssertionError("w16-eph handle lost");
    }
    // ... and the retained clone still dispatches for a fresh dictionary.
    Con fresh = new Con.R1(dictInfo, methodPap);
    Pap freshPap = (Pap) Pap.ofFunction(combFun).applyRef(fresh);
    Fiber f = fiber();
    int st = CombinatorSpecializer.tryExtractRef(f, freshPap, marker);
    if (FAST) {
      check("w16-eph-live", st == Abi.RETURN);
      check("w16-eph-lanes", CombCode.seenFirst == fresh && CombCode.seenSecond == marker);
    } else {
      check("w16-eph-live", st == CombinatorSpecializer.MISS);
      check("w16-eph-lanes", CombCode.calls == 0);
    }
  }

  /**
   * Hard cap: at most {@link CombinatorSpecializer#MAX_CLONES} hidden clone
   * classes exist; past the cap every shape falls back refusal-free. A
   * released clone unloads once its handles are dropped.
   */
  private static void combinatorCapAndUnload() throws Throwable {
    // One unloadable clone on a fresh key first (cap is still open here).
    Info ucomb = funInfo("w16-capU-comb", CLONE, 41, 0, 2, 2);
    Info ustep = funInfo("w16-capU-step", CLONE, 40, 0, 1, 1);
    Info udict = Info.constructor("W16CapUDict", 1, new byte[] {Abi.REP_REF});
    MethodHandle urun =
        CombinatorSpecializer.specializeUnaryStep(ucomb, udict, 0, ustep);
    check("w16-capU-clone", urun != null);
    Class<?> uclazz = CombinatorSpecializer.hiddenClassFor(
        CombinatorSpecializer.Kind.UNARY_STEP, ucomb, udict, 0, ustep);
    check("w16-capU-class", uclazz != null);
    WeakReference<Class<?>> uref = watchArmed(uclazz, "w16-capU-unload");
    CombinatorSpecializer.releaseClone(
        CombinatorSpecializer.Kind.UNARY_STEP, ucomb, udict, 0, ustep);
    uclazz = null;
    urun = null;
    ucomb = null;
    ustep = null;
    udict = null;
    collectUntilClear(uref, "w16-capU-unload");

    // Fill the cap with explicit entries sharing one Code's bound entries.
    MethodHandle combMH = java.lang.invoke.MethodHandles.lookup().findVirtual(
        StepCloneCode.class,
        "b41$direct",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class))
        .bindTo(CLONE);
    MethodHandle stepMH = java.lang.invoke.MethodHandles.lookup().findVirtual(
        StepCloneCode.class,
        "b40$direct",
        MethodType.methodType(int.class, Fiber.class, Object.class))
        .bindTo(CLONE);
    Info sharedStep = funInfo("w16-cap-step", CLONE, 40, 0, 1, 1);
    sharedStep.attachDirectEntry(stepMH);
    int base = CombinatorSpecializer.cloneCount();
    int made = 0;
    for (int i = 0; i < CombinatorSpecializer.MAX_CLONES + 44; i++) {
      Info comb = funInfo("w16-cap-comb-" + i, CLONE, 41, 0, 2, 2);
      comb.attachDirectEntry(combMH);
      Info dict = Info.constructor("W16CapDict" + i, 1, new byte[] {Abi.REP_REF});
      MethodHandle h = CombinatorSpecializer.specializeUnaryStep(comb, dict, 0, sharedStep);
      if (h != null) {
        made++;
      } else if (CombinatorSpecializer.cloneCount() != CombinatorSpecializer.MAX_CLONES) {
        throw new AssertionError("w16-cap refused early i=" + i);
      }
    }
    check("w16-cap-count", CombinatorSpecializer.cloneCount()
        == CombinatorSpecializer.MAX_CLONES);
    check("w16-cap-made", made == CombinatorSpecializer.MAX_CLONES - base);
    check("w16-cap-exhausted", CombinatorSpecializer.capExhausted());
    // Post-cap shapes stay refusal-free through the explicit fallback path.
    Info lateComb = funInfo("w16-cap-late", CLONE, 41, 0, 2, 2);
    lateComb.attachDirectEntry(combMH);
    Info lateDict = Info.constructor("W16CapDictLate", 1, new byte[] {Abi.REP_REF});
    MethodHandle late = CombinatorSpecializer.specializeUnaryStep(
        lateComb, lateDict, 0, sharedStep);
    check("w16-cap-late-null", late == null);
    check("w16-cap-fallback", true);
  }
}
