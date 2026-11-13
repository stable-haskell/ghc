// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.CallSite;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.invoke.MutableCallSite;
import java.util.ArrayList;
import java.util.Arrays;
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
  // W13-4: each fast path takes the PIC shape's constant {@code Info fun} as a
  // trailing argument, bound once per entry in {@link #addLocked} via
  // {@code MethodHandles.insertArguments}. The guard already proved
  // {@code target instanceof Pap p && p.fun == fun && counts match}, and the
  // body re-checks defensively so a stale target still delegates to the
  // matching {@link Apply} entrypoint with identical semantics. On exact
  // saturation the flat captures are unpacked with accessor reads
  // ({@code word(i)}/{@code ref(i)}, zero {@code long[]}/{@code Object[]}/
  // {@code Pap.Saturated} allocation) and, when the direct grant is
  // available, {@code fun.invokeDirect*} runs the callee straight across the
  // {@code invokedynamic} site so C2/GraalVM inlines a constant callee.
  // Undersaturation, oversaturation, Thunk/Con targets and lane mismatches
  // delegate to {@link Apply} (drain, extension and fault parity). The
  // register fallback installs directly into {@code f.w}/{@code f.r} with
  // {@code Pap}-identical clearing/fuel discipline and returns
  // {@code Abi.CONTINUE} (or {@code YIELD} on fuel exhaustion).

  /** Same fast-runtime gate as {@link Apply}/{@link Pap} for clearing/fuel parity. */
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /** Whether a lane image has a scalar {@code Info.invokeDirect*} trampoline. */
  private static boolean isDirectShape(int words, int refs) {
    if (words == 0 && refs == 0) {
      return true;
    }
    if (refs == 0 && words >= 1 && words <= 3) {
      return true;
    }
    if (words == 0 && refs >= 1 && refs <= 3) {
      return true;
    }
    return (words == 1 && refs == 1) || (words == 2 && refs == 1) || (words == 1 && refs == 2);
  }

  static int fastVoid(Fiber f, Object target, Info fun) {
    if (!(target instanceof Pap p && p.fun == fun && p.arityLeft == 1)) {
      return Apply.applyVoid(f, target);
    }
    if (p.wordCount() == fun.wordArgs && p.refCount() == fun.refArgs) {
      int direct = tryDirectVoid(f, p, fun);
      if (direct != Integer.MIN_VALUE) {
        return direct;
      }
    }
    return Pap.enterWithVoid(f, p);
  }

  static int fastRef(Fiber f, Object target, Object arg, Info fun) {
    if (!(target instanceof Pap p && p.fun == fun && p.arityLeft == 1)) {
      return Apply.applyRef(f, target, arg);
    }
    int cw = p.wordCount();
    int cr = p.refCount();
    if (cw != fun.wordArgs || cr + 1 != fun.refArgs) {
      return Apply.applyRef(f, target, arg);
    }
    int direct = tryDirectRef(f, p, fun, arg);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    return Pap.enterWithRef(f, p, arg);
  }

  static int fastWord(Fiber f, Object target, long arg, Info fun) {
    if (!(target instanceof Pap p && p.fun == fun && p.arityLeft == 1)) {
      return Apply.applyWord(f, target, arg);
    }
    int cw = p.wordCount();
    int cr = p.refCount();
    if (cw + 1 != fun.wordArgs || cr != fun.refArgs) {
      return Apply.applyWord(f, target, arg);
    }
    int direct = tryDirectWord(f, p, fun, arg);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    return Pap.enterWithWord(f, p, arg);
  }

  static int fastRR(Fiber f, Object target, Object a0, Object a1, Info fun) {
    if (!(target instanceof Pap p && p.fun == fun && p.arityLeft == 2)) {
      return Apply.applyRR(f, target, a0, a1);
    }
    int cw = p.wordCount();
    int cr = p.refCount();
    if (cw != fun.wordArgs || cr + 2 != fun.refArgs) {
      return Apply.applyRR(f, target, a0, a1);
    }
    int direct = tryDirectRR(f, p, fun, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    return enterRRRegisters(f, p, fun, a0, a1);
  }

  static int fastRW(Fiber f, Object target, Object a0, long a1, Info fun) {
    if (!(target instanceof Pap p && p.fun == fun && p.arityLeft == 2)) {
      return Apply.applyRW(f, target, a0, a1);
    }
    int cw = p.wordCount();
    int cr = p.refCount();
    if (cw + 1 != fun.wordArgs || cr + 1 != fun.refArgs) {
      return Apply.applyRW(f, target, a0, a1);
    }
    int direct = tryDirectRW(f, p, fun, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    return enterRWRegisters(f, p, fun, a0, a1);
  }

  static int fastWR(Fiber f, Object target, long a0, Object a1, Info fun) {
    if (!(target instanceof Pap p && p.fun == fun && p.arityLeft == 2)) {
      return Apply.applyWR(f, target, a0, a1);
    }
    int cw = p.wordCount();
    int cr = p.refCount();
    if (cw + 1 != fun.wordArgs || cr + 1 != fun.refArgs) {
      return Apply.applyWR(f, target, a0, a1);
    }
    int direct = tryDirectWR(f, p, fun, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    return enterWRRegisters(f, p, fun, a0, a1);
  }

  static int fastWW(Fiber f, Object target, long a0, long a1, Info fun) {
    if (!(target instanceof Pap p && p.fun == fun && p.arityLeft == 2)) {
      return Apply.applyWW(f, target, a0, a1);
    }
    int cw = p.wordCount();
    int cr = p.refCount();
    if (cw + 2 != fun.wordArgs || cr != fun.refArgs) {
      return Apply.applyWW(f, target, a0, a1);
    }
    int direct = tryDirectWW(f, p, fun, a0, a1);
    if (direct != Integer.MIN_VALUE) {
      return direct;
    }
    return enterWWRegisters(f, p, fun, a0, a1);
  }

  // ------------------------------------------------------- direct attempts
  //
  // Each packs the full lane image from flat/accessor reads (no allocation)
  // and, on a granted direct entry, invokes the constant {@code fun} so the
  // callee inlines across the site. Returns {@code Integer.MIN_VALUE} when
  // direct is unavailable (async/checking gate, no $direct entry, grant
  // refused, or shape beyond the scalar trampolines) so the caller takes the
  // allocation-free register path. Mirrors {@code Apply.tryDirectPap}: a
  // {@code BLOCK} status returns immediately (park already zeroed the direct
  // depth; {@link Fiber#leaveDirect} is a guarded no-op there); every other
  // status leaves the grant before returning.

  private static int tryDirectVoid(Fiber f, Pap p, Info fun) {
    int tw = p.wordCount();
    int tr = p.refCount();
    if (!isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    try {
      if (tw == 0 && tr == 0) {
        return fun.invokeDirect0(f);
      }
      if (tr == 0 && tw >= 1 && tw <= 3) {
        if (tw == 1) {
          return fun.invokeDirectW1(f, p.wordAt(0));
        }
        if (tw == 2) {
          return fun.invokeDirectW2(f, p.wordAt(0), p.wordAt(1));
        }
        return fun.invokeDirectW3(f, p.wordAt(0), p.wordAt(1), p.wordAt(2));
      }
      if (tw == 0 && tr >= 1 && tr <= 3) {
        if (tr == 1) {
          return fun.invokeDirectR1(f, p.refAt(0));
        }
        if (tr == 2) {
          return fun.invokeDirectR2(f, p.refAt(0), p.refAt(1));
        }
        return fun.invokeDirectR3(f, p.refAt(0), p.refAt(1), p.refAt(2));
      }
      if (tw == 1 && tr == 1) {
        return fun.invokeDirectW1R1(f, p.wordAt(0), p.refAt(0));
      }
      if (tw == 2 && tr == 1) {
        return fun.invokeDirectW2R1(f, p.wordAt(0), p.wordAt(1), p.refAt(0));
      }
      if (tw == 1 && tr == 2) {
        return fun.invokeDirectW1R2(f, p.wordAt(0), p.refAt(0), p.refAt(1));
      }
      return Integer.MIN_VALUE;
    } finally {
      f.leaveDirect();
    }
  }

  private static int tryDirectRef(Fiber f, Pap p, Info fun, Object arg) {
    int tw = p.wordCount();
    int tr = p.refCount() + 1;
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    try {
      if (tw == 0 && tr == 1) {
        return fun.invokeDirectR1(f, arg);
      }
      if (tw == 0 && tr == 2) {
        return fun.invokeDirectR2(f, p.refAt(0), arg);
      }
      if (tw == 0 && tr == 3) {
        return fun.invokeDirectR3(f, p.refAt(0), p.refAt(1), arg);
      }
      if (tw == 1 && tr == 1) {
        return fun.invokeDirectW1R1(f, p.wordAt(0), arg);
      }
      if (tw == 1 && tr == 2) {
        // Saturation (tr == cr + 1) pins cr == 1 here.
        return fun.invokeDirectW1R2(f, p.wordAt(0), p.refAt(0), arg);
      }
      if (tw == 2 && tr == 1) {
        return fun.invokeDirectW2R1(f, p.wordAt(0), p.wordAt(1), arg);
      }
      return Integer.MIN_VALUE;
    } finally {
      f.leaveDirect();
    }
  }

  private static int tryDirectWord(Fiber f, Pap p, Info fun, long arg) {
    int tw = p.wordCount() + 1;
    int tr = p.refCount();
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    try {
      if (tr == 0 && tw == 1) {
        return fun.invokeDirectW1(f, arg);
      }
      if (tr == 0 && tw == 2) {
        return fun.invokeDirectW2(f, p.wordAt(0), arg);
      }
      if (tr == 0 && tw == 3) {
        return fun.invokeDirectW3(f, p.wordAt(0), p.wordAt(1), arg);
      }
      if (tw == 1 && tr == 1) {
        return fun.invokeDirectW1R1(f, arg, p.refAt(0));
      }
      if (tw == 2 && tr == 1) {
        // Saturation (tw == cw + 1) pins cw == 1 here.
        return fun.invokeDirectW2R1(f, p.wordAt(0), arg, p.refAt(0));
      }
      if (tw == 1 && tr == 2) {
        return fun.invokeDirectW1R2(f, arg, p.refAt(0), p.refAt(1));
      }
      return Integer.MIN_VALUE;
    } finally {
      f.leaveDirect();
    }
  }

  private static int tryDirectRR(Fiber f, Pap p, Info fun, Object a0, Object a1) {
    int tw = p.wordCount();
    int tr = p.refCount() + 2;
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    try {
      // Saturation (tr == cr + 2) pins the captured ref count per branch:
      // tr == 2 -> cr == 0, tr == 3 -> cr == 1; tw == cw likewise.
      if (tw == 0 && tr == 2) {
        return fun.invokeDirectR2(f, a0, a1);
      }
      if (tw == 0 && tr == 3) {
        return fun.invokeDirectR3(f, p.refAt(0), a0, a1);
      }
      if (tw == 1 && tr == 2) {
        return fun.invokeDirectW1R2(f, p.wordAt(0), a0, a1);
      }
      return Integer.MIN_VALUE;
    } finally {
      f.leaveDirect();
    }
  }

  private static int tryDirectRW(Fiber f, Pap p, Info fun, Object a0, long a1) {
    int tw = p.wordCount() + 1;
    int tr = p.refCount() + 1;
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    try {
      if (tw == 1 && tr == 1) {
        return fun.invokeDirectW1R1(f, a1, a0);
      }
      if (tw == 2 && tr == 1) {
        return fun.invokeDirectW2R1(f, p.wordAt(0), a1, a0);
      }
      if (tw == 1 && tr == 2) {
        // Saturation pins cw == 0, cr == 1: one new word, one captured ref, one new ref.
        return fun.invokeDirectW1R2(f, a1, p.refAt(0), a0);
      }
      return Integer.MIN_VALUE;
    } finally {
      f.leaveDirect();
    }
  }

  private static int tryDirectWR(Fiber f, Pap p, Info fun, long a0, Object a1) {
    int tw = p.wordCount() + 1;
    int tr = p.refCount() + 1;
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    try {
      if (tw == 1 && tr == 1) {
        return fun.invokeDirectW1R1(f, a0, a1);
      }
      if (tw == 2 && tr == 1) {
        return fun.invokeDirectW2R1(f, p.wordAt(0), a0, a1);
      }
      if (tw == 1 && tr == 2) {
        return fun.invokeDirectW1R2(f, a0, p.refAt(0), a1);
      }
      return Integer.MIN_VALUE;
    } finally {
      f.leaveDirect();
    }
  }

  private static int tryDirectWW(Fiber f, Pap p, Info fun, long a0, long a1) {
    int tw = p.wordCount() + 2;
    int tr = p.refCount();
    if (tw != fun.wordArgs || tr != fun.refArgs
        || !isDirectShape(tw, tr) || !Apply.drainGateOpen(f) || fun.directEntry() == null) {
      return Integer.MIN_VALUE;
    }
    if (!f.tryEnterDirect()) {
      return Integer.MIN_VALUE;
    }
    try {
      // Saturation (tw == cw + 2) pins the captured word count per branch:
      // tw == 2 -> cw == 0, tw == 3 -> cw == 1. The (1,1)/(1,2) scalar
      // shapes need fewer than two new words and are unreachable here.
      if (tr == 0 && tw == 2) {
        return fun.invokeDirectW2(f, a0, a1);
      }
      if (tr == 0 && tw == 3) {
        return fun.invokeDirectW3(f, p.wordAt(0), a0, a1);
      }
      if (tw == 2 && tr == 1) {
        return fun.invokeDirectW2R1(f, a0, a1, p.refAt(0));
      }
      return Integer.MIN_VALUE;
    } finally {
      f.leaveDirect();
    }
  }

  // ------------------------------------------------- register fallbacks
  //
  // Allocation-free saturation without a direct grant: copy the flat captures
  // straight into the register file (accessor reads, no lane arrays), stage
  // the new arguments, clear the tail with Pap-identical discipline, set
  // {@code f.next} to the constant fun and return {@code CONTINUE}/{@code
  // YIELD} on fuel. Never allocates {@code long[]}, {@code Object[]} or
  // {@code Pap.Saturated}.

  private static int enterRRRegisters(Fiber f, Pap pap, Info fun, Object a0, Object a1) {
    int wLen = pap.wordCount();
    int nr = pap.refCount();
    int rLen = nr + 2;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    pap.copyWordsInto(f.w, 0);
    pap.copyRefsInto(f.r, 0);
    f.r[nr] = a0;
    f.r[nr + 1] = a1;
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  private static int enterRWRegisters(Fiber f, Pap pap, Info fun, Object a0, long a1) {
    int nw = pap.wordCount();
    int nr = pap.refCount();
    int wLen = nw + 1;
    int rLen = nr + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    pap.copyWordsInto(f.w, 0);
    f.w[nw] = a1;
    pap.copyRefsInto(f.r, 0);
    f.r[nr] = a0;
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  private static int enterWRRegisters(Fiber f, Pap pap, Info fun, long a0, Object a1) {
    int nw = pap.wordCount();
    int nr = pap.refCount();
    int wLen = nw + 1;
    int rLen = nr + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    pap.copyWordsInto(f.w, 0);
    f.w[nw] = a0;
    pap.copyRefsInto(f.r, 0);
    f.r[nr] = a1;
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  private static int enterWWRegisters(Fiber f, Pap pap, Info fun, long a0, long a1) {
    int nw = pap.wordCount();
    int rLen = pap.refCount();
    int wLen = nw + 2;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    pap.copyWordsInto(f.w, 0);
    f.w[nw] = a0;
    f.w[nw + 1] = a1;
    pap.copyRefsInto(f.r, 0);
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  // ---------------------------------------------------------------- fallbacks

  static int fallbackVoid(VoidPic st, Fiber f, Object target) throws Throwable {
    int result = Apply.applyVoid(f, target);
    noteShape(st, target, "testVoid",
        MethodType.methodType(
            boolean.class, Fiber.class, Object.class, Info.class, int.class, int.class),
        "fastVoid", MethodType.methodType(int.class, Fiber.class, Object.class, Info.class),
        "applyVoid",
        MethodType.methodType(int.class, Fiber.class, Object.class));
    return result;
  }

  static int fallbackRef(RefPic st, Fiber f, Object target, Object arg) throws Throwable {
    int result = Apply.applyRef(f, target, arg);
    noteShape(st, target, "testRef",
        MethodType.methodType(boolean.class, Fiber.class, Object.class, Object.class,
            Info.class, int.class, int.class),
        "fastRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class, Info.class),
        "applyRef",
        MethodType.methodType(int.class, Fiber.class, Object.class, Object.class));
    return result;
  }

  static int fallbackWord(WordPic st, Fiber f, Object target, long arg) throws Throwable {
    int result = Apply.applyWord(f, target, arg);
    noteShape(st, target, "testWord",
        MethodType.methodType(boolean.class, Fiber.class, Object.class, long.class,
            Info.class, int.class, int.class),
        "fastWord",
        MethodType.methodType(int.class, Fiber.class, Object.class, long.class, Info.class),
        "applyWord",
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
            int.class, Fiber.class, Object.class, Object.class, Object.class, Info.class),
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
            int.class, Fiber.class, Object.class, Object.class, long.class, Info.class),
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
            int.class, Fiber.class, Object.class, long.class, Object.class, Info.class),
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
            int.class, Fiber.class, Object.class, long.class, long.class, Info.class),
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
    // W13-4: bind the constant Info fun into the trailing parameter of the
    // fast handle, whatever the site arity is, so the callee is a
    // compile-time constant inside the guarded fast branch (C2/GraalVM can
    // inline the Haskell function straight across invokedynamic). Each entry
    // binds its own fun: the shared unbound handle is specialized per entry
    // when the chain is rebuilt below.
    MethodHandle fast = lookup.findStatic(ApplyBootstrap.class, fastName, fastType);
    int fastBindPos = fastType.parameterCount() - 1;
    MethodHandle chain = st.fallback;
    for (int i = st.entries.size() - 1; i >= 0; i--) {
      Entry e = st.entries.get(i);
      MethodHandle boundFast = MethodHandles.insertArguments(fast, fastBindPos, e.fun());
      chain = MethodHandles.guardWithTest(e.test(), boundFast, chain);
    }
    st.site.setTarget(chain);
  }
}
