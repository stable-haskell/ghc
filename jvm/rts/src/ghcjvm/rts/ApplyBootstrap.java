// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;

/**
 * Bootstrap for unknown generic application {@code invokedynamic} sites (ADR 0012 §1a).
 *
 * <p>Each bootstrap matches one {@link Apply} entrypoint stack signature and returns a
 * {@link MutableCallSite} implementing a bounded depth-4 polymorphic inline cache (PIC).
 * Guards test {@code target instanceof Pap p && p.fun == cachedFun &&
 * p.wordCount() == cw && p.refCount() == cr}. Exact saturation installs the captured
 * plus new lanes and returns {@link Abi#CONTINUE} through the register path (no
 * {@code Thunk}/{@code Con}/shape dispatch); undersaturation delegates to the matching
 * {@link Apply} entrypoint (drain, extension and fault semantics identical). Misses with
 * depth below 4 prepend a {@link MethodHandles#guardWithTest} entry via plain
 * {@link MutableCallSite#setTarget} (JMM-safe: a stale target falls back to {@link Apply}
 * with identical semantics); the fifth distinct shape transitions permanently to the
 * megamorphic {@link Apply} handle. Unevaluated {@link Thunk}, over-saturated {@link Pap}
 * and blackhole targets always fall through to {@link Apply}.
 */
public final class ApplyBootstrap {
  /** Bootstrap method names the loader allowlists (ADR 0012 §1a). */
  public static final Set<String> ALLOWED_BOOTSTRAPS = Set.of(
      "bootstrapVoid",
      "bootstrapRef",
      "bootstrapWord",
      "bootstrapRR",
      "bootstrapRW",
      "bootstrapWR",
      "bootstrapWW");

  /** Maximum polymorphic entries per site before megamorphic. */
  static final int MAX_DEPTH = 4;

  private ApplyBootstrap() {}

  // ------------------------------------------------------------ bootstraps

  public static CallSite bootstrapVoid(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MethodType.methodType(int.class, Fiber.class, Object.class));
    return newVoidSite(type);
  }

  public static CallSite bootstrapRef(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    return newRefSite(type);
  }

  public static CallSite bootstrapWord(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type, MethodType.methodType(int.class, Fiber.class, Object.class, long.class));
    return newWordSite(type);
  }

  public static CallSite bootstrapRR(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type,
        MethodType.methodType(
            int.class, Fiber.class, Object.class, Object.class, Object.class));
    return newRRSite(type);
  }

  public static CallSite bootstrapRW(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type,
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class, long.class));
    return newRWSite(type);
  }

  public static CallSite bootstrapWR(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type,
        MethodType.methodType(int.class, Fiber.class, Object.class, long.class, Object.class));
    return newWRSite(type);
  }

  public static CallSite bootstrapWW(MethodHandles.Lookup lookup, String name, MethodType type)
      throws Exception {
    expect(type,
        MethodType.methodType(int.class, Fiber.class, Object.class, long.class, long.class));
    return newWWSite(type);
  }

  private static void expect(MethodType got, MethodType want) {
    if (!got.equals(want)) {
      throw new IllegalArgumentException("bad indy type " + got + ", want " + want);
    }
  }

  // ---------------------------------------------------------------- states

  /** One cached Pap shape: function entry plus captured lane counts. */
  private record Entry(Info fun, int cw, int cr, MethodHandle test) {}

  /** Per-site PIC state; mutated only under its own monitor. */
  private abstract static sealed class Pic
      permits VoidPic, RefPic, WordPic, RRPic, RWPic, WRPic, WWPic {
    final MutableCallSite site;
    final List<Entry> entries = new ArrayList<>();
    boolean megamorphic;
    /** The state-bound fallback; the guard chain tail until megamorphic. */
    MethodHandle fallback;

    Pic(MethodType type) {
      this.site = new MutableCallSite(type);
    }
  }

  private static final class VoidPic extends Pic {
    VoidPic(MethodType type) {
      super(type);
    }
  }

  private static final class RefPic extends Pic {
    RefPic(MethodType type) {
      super(type);
    }
  }

  private static final class WordPic extends Pic {
    WordPic(MethodType type) {
      super(type);
    }
  }

  private static final class RRPic extends Pic {
    RRPic(MethodType type) {
      super(type);
    }
  }

  private static final class RWPic extends Pic {
    RWPic(MethodType type) {
      super(type);
    }
  }

  private static final class WRPic extends Pic {
    WRPic(MethodType type) {
      super(type);
    }
  }

  private static final class WWPic extends Pic {
    WWPic(MethodType type) {
      super(type);
    }
  }

  // ------------------------------------------------------------- site setup

  private static CallSite newVoidSite(MethodType type) throws Exception {
    VoidPic st = new VoidPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackVoid",
            MethodType.methodType(int.class, VoidPic.class, Fiber.class, Object.class));
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  private static CallSite newRefSite(MethodType type) throws Exception {
    RefPic st = new RefPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackRef",
            MethodType.methodType(
                int.class, RefPic.class, Fiber.class, Object.class, Object.class));
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  private static CallSite newWordSite(MethodType type) throws Exception {
    WordPic st = new WordPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackWord",
            MethodType.methodType(
                int.class, WordPic.class, Fiber.class, Object.class, long.class));
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  private static CallSite newRRSite(MethodType type) throws Exception {
    RRPic st = new RRPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackRR",
            MethodType.methodType(
                int.class,
                RRPic.class,
                Fiber.class,
                Object.class,
                Object.class,
                Object.class));
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  private static CallSite newRWSite(MethodType type) throws Exception {
    RWPic st = new RWPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackRW",
            MethodType.methodType(
                int.class,
                RWPic.class,
                Fiber.class,
                Object.class,
                Object.class,
                long.class));
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  private static CallSite newWRSite(MethodType type) throws Exception {
    WRPic st = new WRPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackWR",
            MethodType.methodType(
                int.class,
                WRPic.class,
                Fiber.class,
                Object.class,
                long.class,
                Object.class));
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  private static CallSite newWWSite(MethodType type) throws Exception {
    WWPic st = new WWPic(type);
    MethodHandle fb = MethodHandles.lookup()
        .findStatic(
            ApplyBootstrap.class,
            "fallbackWW",
            MethodType.methodType(
                int.class,
                WWPic.class,
                Fiber.class,
                Object.class,
                long.class,
                long.class));
    MethodHandle bound = MethodHandles.insertArguments(fb, 0, st);
    st.fallback = bound;
    st.site.setTarget(bound);
    return st.site;
  }

  // ---------------------------------------------------------------- guards

  static boolean testVoid(Fiber f, Object target, Info fun, int cw, int cr) {
    return target instanceof Pap p && p.fun == fun && p.wordCount() == cw && p.refCount() == cr;
  }

  static boolean testRef(Fiber f, Object target, Object arg, Info fun, int cw, int cr) {
    return target instanceof Pap p && p.fun == fun && p.wordCount() == cw && p.refCount() == cr;
  }

  static boolean testWord(Fiber f, Object target, long arg, Info fun, int cw, int cr) {
    return target instanceof Pap p && p.fun == fun && p.wordCount() == cw && p.refCount() == cr;
  }

  static boolean testRR(
      Fiber f, Object target, Object a0, Object a1, Info fun, int cw, int cr) {
    return target instanceof Pap p && p.fun == fun && p.wordCount() == cw && p.refCount() == cr;
  }

  static boolean testRW(Fiber f, Object target, Object a0, long a1, Info fun, int cw, int cr) {
    return target instanceof Pap p && p.fun == fun && p.wordCount() == cw && p.refCount() == cr;
  }

  static boolean testWR(Fiber f, Object target, long a0, Object a1, Info fun, int cw, int cr) {
    return target instanceof Pap p && p.fun == fun && p.wordCount() == cw && p.refCount() == cr;
  }

  static boolean testWW(Fiber f, Object target, long a0, long a1, Info fun, int cw, int cr) {
    return target instanceof Pap p && p.fun == fun && p.wordCount() == cw && p.refCount() == cr;
  }

  // ---------------------------------------------------------------- fast paths
  //
  // Each fast path re-checks the shape defensively: on any mismatch it delegates
  // to the matching Apply entrypoint, so semantics stay identical even when reached
  // with a stale target. Saturation uses the register path (Pap.enterWith*/Pap.enter);
  // undersaturation delegates to Apply (drain, extension and fault parity).

  static int fastVoid(Fiber f, Object target) {
    if (target instanceof Pap p && p.fun != null && p.arityLeft == 1) {
      return Pap.enterWithVoid(f, p);
    }
    return Apply.applyVoid(f, target);
  }

  static int fastRef(Fiber f, Object target, Object arg) {
    if (target instanceof Pap p && p.fun != null && p.arityLeft == 1) {
      return Pap.enterWithRef(f, p, arg);
    }
    return Apply.applyRef(f, target, arg);
  }

  static int fastWord(Fiber f, Object target, long arg) {
    if (target instanceof Pap p && p.fun != null && p.arityLeft == 1) {
      return Pap.enterWithWord(f, p, arg);
    }
    return Apply.applyWord(f, target, arg);
  }

  static int fastRR(Fiber f, Object target, Object a0, Object a1) {
    if (target instanceof Pap p && p.fun != null && p.arityLeft == 2) {
      return enterRR(f, p, a0, a1);
    }
    return Apply.applyRR(f, target, a0, a1);
  }

  static int fastRW(Fiber f, Object target, Object a0, long a1) {
    if (target instanceof Pap p && p.fun != null && p.arityLeft == 2) {
      return enterRW(f, p, a0, a1);
    }
    return Apply.applyRW(f, target, a0, a1);
  }

  static int fastWR(Fiber f, Object target, long a0, Object a1) {
    if (target instanceof Pap p && p.fun != null && p.arityLeft == 2) {
      return enterWR(f, p, a0, a1);
    }
    return Apply.applyWR(f, target, a0, a1);
  }

  static int fastWW(Fiber f, Object target, long a0, long a1) {
    if (target instanceof Pap p && p.fun != null && p.arityLeft == 2) {
      return enterWW(f, p, a0, a1);
    }
    return Apply.applyWW(f, target, a0, a1);
  }

  private static int enterRR(Fiber f, Pap pap, Object a0, Object a1) {
    int nw = pap.wordCount();
    int nr = pap.refCount();
    long[] w = new long[nw];
    pap.copyWordsInto(w, 0);
    Object[] r = new Object[nr + 2];
    pap.copyRefsInto(r, 0);
    r[nr] = a0;
    r[nr + 1] = a1;
    return Pap.enter(f, new Pap.Saturated(pap.fun, w, r));
  }

  private static int enterRW(Fiber f, Pap pap, Object a0, long a1) {
    int nw = pap.wordCount();
    int nr = pap.refCount();
    long[] w = new long[nw + 1];
    pap.copyWordsInto(w, 0);
    w[nw] = a1;
    Object[] r = new Object[nr + 1];
    pap.copyRefsInto(r, 0);
    r[nr] = a0;
    return Pap.enter(f, new Pap.Saturated(pap.fun, w, r));
  }

  private static int enterWR(Fiber f, Pap pap, long a0, Object a1) {
    int nw = pap.wordCount();
    int nr = pap.refCount();
    long[] w = new long[nw + 1];
    pap.copyWordsInto(w, 0);
    w[nw] = a0;
    Object[] r = new Object[nr + 1];
    pap.copyRefsInto(r, 0);
    r[nr] = a1;
    return Pap.enter(f, new Pap.Saturated(pap.fun, w, r));
  }

  private static int enterWW(Fiber f, Pap pap, long a0, long a1) {
    int nw = pap.wordCount();
    int nr = pap.refCount();
    long[] w = new long[nw + 2];
    pap.copyWordsInto(w, 0);
    w[nw] = a0;
    w[nw + 1] = a1;
    Object[] r = new Object[nr];
    pap.copyRefsInto(r, 0);
    return Pap.enter(f, new Pap.Saturated(pap.fun, w, r));
  }

  // ---------------------------------------------------------------- fallbacks

  static int fallbackVoid(VoidPic st, Fiber f, Object target) throws Throwable {
    int result = Apply.applyVoid(f, target);
    noteShape(st, target, "testVoid",
        MethodType.methodType(
            boolean.class, Fiber.class, Object.class, Info.class, int.class, int.class),
        "fastVoid", MethodType.methodType(int.class, Fiber.class, Object.class), "applyVoid",
        MethodType.methodType(int.class, Fiber.class, Object.class));
    return result;
  }

  static int fallbackRef(RefPic st, Fiber f, Object target, Object arg) throws Throwable {
    int result = Apply.applyRef(f, target, arg);
    noteShape(st, target, "testRef",
        MethodType.methodType(boolean.class, Fiber.class, Object.class, Object.class,
            Info.class, int.class, int.class),
        "fastRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class), "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    return result;
  }

  static int fallbackWord(WordPic st, Fiber f, Object target, long arg) throws Throwable {
    int result = Apply.applyWord(f, target, arg);
    noteShape(st, target, "testWord",
        MethodType.methodType(boolean.class, Fiber.class, Object.class, long.class,
            Info.class, int.class, int.class),
        "fastWord",
        MethodType.methodType(int.class, Fiber.class, Object.class, long.class), "applyWord",
        MethodType.methodType(int.class, Fiber.class, Object.class, long.class));
    return result;
  }

  static int fallbackRR(RRPic st, Fiber f, Object target, Object a0, Object a1)
      throws Throwable {
    int result = Apply.applyRR(f, target, a0, a1);
    noteShape(st, target, "testRR",
        MethodType.methodType(boolean.class, Fiber.class, Object.class, Object.class,
            Object.class, Info.class, int.class, int.class),
        "fastRR",
        MethodType.methodType(
            int.class, Fiber.class, Object.class, Object.class, Object.class),
        "applyRR",
        MethodType.methodType(
            int.class, Fiber.class, Object.class, Object.class, Object.class));
    return result;
  }

  static int fallbackRW(RWPic st, Fiber f, Object target, Object a0, long a1)
      throws Throwable {
    int result = Apply.applyRW(f, target, a0, a1);
    noteShape(st, target, "testRW",
        MethodType.methodType(boolean.class, Fiber.class, Object.class, Object.class,
            long.class, Info.class, int.class, int.class),
        "fastRW",
        MethodType.methodType(
            int.class, Fiber.class, Object.class, Object.class, long.class),
        "applyRW",
        MethodType.methodType(
            int.class, Fiber.class, Object.class, Object.class, long.class));
    return result;
  }

  static int fallbackWR(WRPic st, Fiber f, Object target, long a0, Object a1)
      throws Throwable {
    int result = Apply.applyWR(f, target, a0, a1);
    noteShape(st, target, "testWR",
        MethodType.methodType(boolean.class, Fiber.class, Object.class, long.class,
            Object.class, Info.class, int.class, int.class),
        "fastWR",
        MethodType.methodType(
            int.class, Fiber.class, Object.class, long.class, Object.class),
        "applyWR",
        MethodType.methodType(
            int.class, Fiber.class, Object.class, long.class, Object.class));
    return result;
  }

  static int fallbackWW(WWPic st, Fiber f, Object target, long a0, long a1)
      throws Throwable {
    int result = Apply.applyWW(f, target, a0, a1);
    noteShape(st, target, "testWW",
        MethodType.methodType(boolean.class, Fiber.class, Object.class, long.class,
            long.class, Info.class, int.class, int.class),
        "fastWW",
        MethodType.methodType(
            int.class, Fiber.class, Object.class, long.class, long.class),
        "applyWW",
        MethodType.methodType(
            int.class, Fiber.class, Object.class, long.class, long.class));
    return result;
  }

  /** Cacheable Pap shape, or null for Thunk/Con/other targets (fallback only). */
  private record Shape(Info fun, int cw, int cr) {}

  private static Shape shapeOf(Object target) {
    if (target instanceof Pap p && p.fun != null) {
      return new Shape(p.fun, p.wordCount(), p.refCount());
    }
    return null;
  }

  private static void noteShape(
      Pic st, Object target, String testName, MethodType testType, String fastName,
      MethodType fastType, String applyName, MethodType applyType)
      throws Throwable {
    Shape shape = shapeOf(target);
    if (shape == null) {
      return;
    }
    synchronized (st) {
      addLocked(st, shape, testName, testType, fastName, fastType, applyName, applyType);
    }
  }

  /**
   * Record one shape and rebuild the guard chain from the fallback tail.
   * Must hold the site monitor.
   */
  private static void addLocked(
      Pic st, Shape shape, String testName, MethodType testType, String fastName,
      MethodType fastType, String applyName, MethodType applyType)
      throws Throwable {
    if (st.megamorphic) {
      return;
    }
    for (Entry e : st.entries) {
      if (e.fun() == shape.fun() && e.cw() == shape.cw() && e.cr() == shape.cr()) {
        return;
      }
    }
    if (st.entries.size() >= MAX_DEPTH) {
      st.megamorphic = true;
      MethodHandle mega =
          MethodHandles.lookup().findStatic(Apply.class, applyName, applyType);
      st.site.setTarget(mega);
      return;
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup();
    MethodHandle test = lookup.findStatic(ApplyBootstrap.class, testName, testType);
    // Bind the trailing (Info, int, int) shape key, whatever the site arity is.
    int bindPos = testType.parameterCount() - 3;
    MethodHandle boundTest =
        MethodHandles.insertArguments(test, bindPos, shape.fun(), shape.cw(), shape.cr());
    st.entries.add(new Entry(shape.fun(), shape.cw(), shape.cr(), boundTest));
    MethodHandle fast = lookup.findStatic(ApplyBootstrap.class, fastName, fastType);
    MethodHandle chain = st.fallback;
    for (int i = st.entries.size() - 1; i >= 0; i--) {
      chain = MethodHandles.guardWithTest(st.entries.get(i).test(), fast, chain);
    }
    st.site.setTarget(chain);
  }
}
