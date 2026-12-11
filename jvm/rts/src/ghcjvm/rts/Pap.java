// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MutableCallSite;
import java.lang.invoke.VarHandle;
import java.util.Arrays;
import java.util.concurrent.atomic.AtomicReferenceArray;

/**
 * A partial application (Goal 0006; ADR 0013).
 *
 * <p>Ordinary PAPs clone their env arrays at construction; payload is then
 * immutable and published by final-field freeze (JLS 17.5 / ADR 0013 §3).
 *
 * <p>Recursive escaping local fun values use {@link #unsafeSharingEnv} so
 * siblings can share env array <em>references</em> while elements are filled
 * after the constructor returns. That path does <em>not</em> get JLS 17.5
 * freeze of the payload: codegen must finish every element store and then
 * call {@link #seal()} (a {@link VarHandle#releaseFence()}) before the PAP
 * group escapes the constructing carrier. See the ADR 0013 amendment
 * proposal for the recursive-group row.
 *
 * <p>{@link #fun} is the {@link Info} of the function being applied;
 * {@link #wordCount} and {@link #refCount} lanes hold already-captured
 * arguments with representations in {@link #argReps()}. {@link #arityLeft} is
 * how many further arguments are required before the function can enter.
 * Flat shapes ({@link C0}, {@link R1}, {@link R2}, {@link W1}, {@link W2},
 * {@link W1R1}, {@link W1R2}, {@link W2R1}, {@link W2R2}) keep captures in
 * {@code final} fields; {@link N} is the only array-backed shape.
 *
 * <p>Generic apply: when more arguments arrive, either build a larger PAP or,
 * when saturated, install captured arguments onto a {@link Fiber} and enter
 * {@link #fun}. Oversaturation leaves surplus args for a later APPLY frame
 * (installed by the caller / codegen).
 */
public abstract sealed class Pap
    implements Closure
    permits Pap.C0, Pap.R1, Pap.R2, Pap.W1, Pap.W2,
        Pap.W1R1, Pap.W1R2, Pap.W2R1, Pap.W2R2, Pap.N {
  /**
   * The function entry ({@link Info} of kind {@link Abi#FUNCTION}).
   *
   * <p>Iso-05 sealed-flat split: the base holds ONLY the common header fields
   * ({@link #fun} plus {@link #arityLeft} plus the {@code shapeTag} dispatch
   * byte is 24B under {@code -XX:+UseCompactObjectHeaders}). Every payload
   * lane lives on exactly one subclass, so {@link C0}/{@link R1} are 24B,
   * {@link R2}/{@link W1} are 32B and {@link W1R1} is 40B (down from the 64B
   * monolithic baseline), with {@code final}-field freeze publication
   * preserved per ADR 0013 §3.
   *
   * <p>Wave 28: this sealed base is the single {@link Closure} fast-apply
   * receiver. The six {@code apply1*}/{@code apply2*} entrypoints are
   * {@code public final} on this base (never overridden) and dispatch on
   * {@code tableswitch (this.shapeTag)}, so every typed site stays
   * monomorphic within C2 {@code TypeProfileWidth = 2}.
   *
   * <p>Wave 34AJ: non-final by design while keeping {@code <init>} pure (no
   * static/virtual calls or volatile barriers inside {@code <init>}, preserving
   * Wave 27 pure-init scalar replacement). A Pap built over a lazy import proxy
   * {@link Info} upgrades this field once to the real owner entry via
   * {@link #FUN_VH} release-store (see {@link #resolvedFun}; INV-RTS-004): the
   * target {@link Info} is immutable and published through {@code
   * LazyImportCode.resolvedInfo} ({@code volatile}), every racing writer stores
   * the same entry, and steady-state reads pay a plain load plus one {@code
   * instanceof}.
   */
  public Info fun;
  /** Arguments still required before {@link #fun} can enter. */
  public final int arityLeft;

  /**
   * Sealed-subclass identity as a {@code final byte} so hot paths (e.g.
   * {@code Apply}) can dispatch on it with a {@code tableswitch} instead of
   * megamorphic virtual {@code wordAt}/{@code refAt}/{@code
   * argReps}/{@code copyWordsInto} dispatch (HotSpot C2 {@code
   * TypeProfileWidth=2} cliff). Tags are dense ({@code 0..9}) so {@code
   * javac} emits a single jump table.
   */
  public static final byte TAG_C0 = 0;
  public static final byte TAG_W1 = 1;
  public static final byte TAG_W2 = 2;
  public static final byte TAG_R1 = 3;
  public static final byte TAG_R2 = 4;
  public static final byte TAG_W1R1 = 5;
  public static final byte TAG_W1R2 = 6;
  public static final byte TAG_W2R1 = 7;
  public static final byte TAG_W2R2 = 8;
  public static final byte TAG_N = 9;

  /** Sealed-subclass identity tag; see the {@code TAG_*} constants. */
  public final byte shapeTag;

  protected Pap(Info fun, int arityLeft, byte shapeTag) {
    if (fun == null || fun.kind != Abi.FUNCTION || arityLeft < 1) {
      throw new IllegalArgumentException(
          "PAP fun must be a FUNCTION Info with arityLeft >= 1 (ADR 0018 R-7)");
    }
    this.fun = fun;
    this.arityLeft = arityLeft;
    this.shapeTag = shapeTag;
  }

  /**
   * Wave 34AJ: the effective function entry, upgrading {@link #fun} in place
   * from a lazy import proxy to the real owner entry once the owner's wave
   * has materialized. Idempotent and safe to call on every apply: real
   * entries return themselves through one {@code instanceof}, and a stale
   * proxy upgrades at most once via {@link #FUN_VH} release-store (racing
   * threads store the same immutable entry). Small enough to inline on all hot
   * paths.
   */
  public final Info resolvedFun() {
    Info f = fun;
    Info r = Linker.resolvedImportTarget(f);
    if (r != f) {
      FUN_VH.setRelease(this, r);
    }
    return r;
  }

  /**
   * Construct a PAP over caller-owned env arrays whose <em>elements</em> may
   * still be filled before the PAP escapes (recursive escaping local fun
   * values). The array <em>references</em> are final; only slots are written.
   * Callers must complete every {@code aastore}/{@code lastore}/{@code
   * bastore} and then {@link #seal()} before publishing the PAP beyond the
   * constructing carrier. Generated code is the only intended caller
   * (Loader allowlist is class-granular — IF-10b); hand-written RTS code
   * should prefer the cloning {@link #ofN} factory. The result is always an
   * array-backed {@link N} (flat shapes have no post-construction fill path).
   */
  public static Pap unsafeSharingEnv(
      Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    return new N(info, Linker.resolvedImportTarget(fun), words, refs, argReps, arityLeft, false);
  }

  /**
   * Cloning factory for arbitrary (possibly exotic or wide) captures: the
   * exact successor of the retired public {@code Pap(...)} constructor, with
   * identical validation and defensive-copy semantics. Small lane-only shapes
   * stay flat via the {@code of*} factories; everything else lands in an
   * array-backed {@link N} that preserves exotic reps verbatim.
   */
  public static Pap ofN(
      Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    return new N(info, Linker.resolvedImportTarget(fun), words, refs, argReps, arityLeft);
  }

  /**
   * Wave 26A kill-switch for the sealed flat {@code Pap} split: flat shapes
   * are enabled by default; {@code -Dghcjvm.rts.flatPap=false} makes every
   * {@code of*} factory (and {@link #ofFunction}) return the general
   * array-backed {@link N} instead (same values, same safe publication,
   * more allocation) for clean A/B diagnostics. The specialized wide
   * {@code Con} subclasses stay off by default regardless of this switch.
   *
   * <p>Wave 29A: zero-cost speculation. The flag lives in a {@code static
   * final MutableCallSite} constant-boolean target (initialized once from
   * the system property at class init), so C2 / GraalVM fold every {@code
   * of*} guard to a compile-time constant with zero {@code
   * System.getProperty} lookups on the allocation path. Harnesses toggle
   * via {@link #setFlatPapEnabled}, which re-targets the site and fences
   * it JVM-wide with {@link MutableCallSite#syncAll}; mutating the raw
   * system property afterwards has no effect until the next setter call
   * (or a fresh JVM). The {@code volatile} field is the interpreted /
   * deopt fallback only.
   */
  private static volatile boolean flatPapEnabled =
      Boolean.parseBoolean(System.getProperty("ghcjvm.rts.flatPap", "true"));

  private static final MutableCallSite FLAT_PAP_SITE;

  private static final MethodHandle FLAT_PAP_READER;

  private static final VarHandle FUN_VH;

  static {
    MutableCallSite site =
        new MutableCallSite(MethodHandles.constant(boolean.class, flatPapEnabled));
    FLAT_PAP_SITE = site;
    FLAT_PAP_READER = site.dynamicInvoker();
    try {
      FUN_VH = MethodHandles.lookup().findVarHandle(Pap.class, "fun", Info.class);
    } catch (ReflectiveOperationException e) {
      throw new ExceptionInInitializerError(e);
    }
  }

  public static boolean isFlatPapEnabled() {
    try {
      return (boolean) FLAT_PAP_READER.invokeExact();
    } catch (Throwable t) {
      return flatPapEnabled;
    }
  }

  /**
   * Wave 29A toggle for {@link #isFlatPapEnabled}: flips the volatile flag,
   * re-targets the {@code FLAT_PAP_SITE} constant, and publishes it JVM-wide
   * before returning. Pair with {@code System.setProperty} in harnesses that
   * snapshot the property for diagnostics; the property alone no longer
   * flips factory behavior. Restore the previous value in a {@code finally}
   * block so one JVM can run both A/B legs.
   */
  public static void setFlatPapEnabled(boolean enabled) {
    flatPapEnabled = enabled;
    FLAT_PAP_SITE.setTarget(MethodHandles.constant(boolean.class, enabled));
    MutableCallSite.syncAll(new MutableCallSite[] {FLAT_PAP_SITE});
  }

  /**
   * Release fence after the last env-element store of a recursive PAP group
   * (ADR 0013 amendment proposal). Makes prior stores visible to a carrier
   * that subsequently synchronizes-with this fence.
   */
  public static void seal() {
    VarHandle.releaseFence();
  }

  /** PAP descriptor ({@code kind == Abi#PAP}): derived for flat shapes, stored for {@link N}. */
  public abstract Info info();

  /**
   * Representation of each captured argument, in capture order: the canonical
   * shared instance for flat shapes, the verbatim (possibly exotic) array for
   * {@link N}.
   */
  public abstract byte[] argReps();

  /** Number of captured word-lane arguments. */
  public abstract int wordCount();

  /** Captured word-lane argument at {@code index}. */
  public abstract long wordAt(int index);

  /** Number of captured reference-lane arguments. */
  public abstract int refCount();

  /** Captured reference-lane argument at {@code index}. */
  public abstract Object refAt(int index);

  /** Bulk copy of the captured word lane into {@code dst}. */
  public abstract void copyWordsInto(long[] dst, int dstPos);

  /** Bulk copy of the captured reference lane into {@code dst}. */
  public abstract void copyRefsInto(Object[] dst, int dstPos);

  /** Whether this PAP stores its captures in flat fields (every shape except {@link N}). */
  boolean isFlatEnv() {
    return shapeTag != TAG_N;
  }

  /**
   * Backing word array for zero-copy lane sharing, or the shared {@link
   * #EMPTY_WORDS} singleton when flat (no lane array exists — exactly like
   * the old public {@code words} field). Undersaturated paths use this to
   * preserve the W9-4 zero-growth sharing identity for array-backed sources.
   */
  public long[] arrayWordsOrNull() {
    return EMPTY_WORDS;
  }

  /**
   * Backing reference array for zero-copy lane sharing, or the shared {@link
   * #EMPTY_REFS} singleton when flat (no lane array exists).
   */
  public Object[] arrayRefsOrNull() {
    return EMPTY_REFS;
  }

  /**
   * Derived descriptor for flat shapes: {@code fun.name + "/pap"}. The
   * descriptor table interns by name, so this returns the identical instance
   * the old stored field carried whenever construction used the matching name
   * (every in-repo construction site, and the only name Codegen emits).
   *
   * <p>rem-p2-perf-sub2x: the first call pins that canonical instance on
   * {@code fun.cachedPapDescriptor} (volatile release; benign creation race,
   * last write wins, every writer computes the same canonical instance), so
   * every later flat-PAP {@code info()} call — and every undersaturated
   * {@code Apply} step that re-derives it via {@code infoOf} — pays one
   * volatile read instead of a string concatenation plus a descriptor-cache
   * lookup. No behavior change: the cached value is exactly what the
   * uncached path returns, and per-{@code Info} caching keeps distinct
   * function names on distinct descriptors.
   */
  static Info derivedInfo(Info fun) {
    Info cached = fun.cachedPapDescriptor;
    if (cached != null) {
      return cached;
    }
    return derivedInfoSlow(fun);
  }

  /*
   * Note [B3 Heap Cold Refusal Outlines]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Hot PAP entries (`info()`, `wordAt`/`refAt` on every flat shape, and the
   * cached `derivedInfo` hit) must carry zero string-concatenation bytecode:
   * one `invokedynamic makeConcatWithConstants` in any of them spends the
   * C2 inline budget the saturation fast path needs. The miss/fault tails
   * below build byte-identically the same messages the inline concats built
   * (same class, same text) and run at most once per miss/refusal. Ordering
   * is untouched: the cached hit keeps its single volatile read, the miss
   * keeps the same descriptor-intern plus volatile store, and no lane load
   * or freeze edge moves (INV-RTS-004, INV-STACK-001..005, INV-HEAP-002).
   * Zero new flags, zero workload identity (INV-QUAL-006).
   */

  /*
   * Note [B3 Caf Closure Inline Budget]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The hot apply / PAP fast-entry / CAF already-evaluated fast paths must
   * compile to a small allocation-free straight line so C2
   * (`FreqInlineSize <= 325B`) inlines them completely: saturated and
   * known-arity `Closure.apply1*`/`apply2*` arms, the `enterWith*Known`
   * register tails, `installCaptures`, the `derivedInfo` cached hit, the
   * `canonicalReps`/`concatReps` table hits, the `CafRegistry.get` /
   * `putIfAbsent` staged-probe skips, and the `CafBootstrap.slowGetKeyed`
   * seal peek. Every one of those methods carries zero `invokedynamic`
   * string concatenation and zero temporary `Object[]`/`long[]`/`Map`
   * traffic on its hot line: all refusal text (slow PAP over-application /
   * under-application diagnostics, saturation-capacity faults, unexpected
   * result faults, `ofFunction` / `canonicalReps` / `concatReps` validation,
   * CAF bootstrap type/null and missing-cell refusals, link-stage and
   * registration refusals, heap-descriptor attach conflicts) lives in the
   * cold builders below, which build byte-identically the same exceptions
   * the inline sites built (same class, same text). No safe point,
   * VarHandle ordering, publication freeze, or black-hole state sits between
   * an outlined boundary and its inline twin (INV-STACK-001..005,
   * INV-RTS-002/003/004 unchanged). The `PerfRtsCafClosureB3Check` pins the
   * budgets, the zero-concat shape, the helper presence, and every refusal
   * message. Zero new flags, zero workload-identity special-casing
   * (INV-QUAL-006).
   */

  private static Info derivedInfoSlow(Info fun) {
    Info fresh = descriptor(fun.name + "/pap");
    fun.cachedPapDescriptor = fresh;
    return fresh;
  }

  static IndexOutOfBoundsException papWordFailure(String shape, int index) {
    return new IndexOutOfBoundsException(shape + " carries no word field " + index);
  }

  static IndexOutOfBoundsException papRefFailure(String shape, int index) {
    return new IndexOutOfBoundsException(shape + " carries no reference field " + index);
  }

  /**
   * Cold over-application refusal (See Note [B3 Caf Closure Inline Budget]):
   * applying to a PAP whose {@code arityLeft} already reached 0. The three
   * undersaturated tails ({@link #applyWord}, {@link #applyRef}, {@link
   * #applyVoid}) share this single builder so none of them carries refusal
   * text inline; the message is byte-identical to the inline throw it
   * replaces. Defensive: the constructors require {@code arityLeft >= 1}
   * and each apply decrements toward a {@link Saturated} package, so this
   * fires only on a hand-built or aliased 0-arity PAP.
   */
  private static IllegalStateException alreadySaturated() {
    return new IllegalStateException("PAP is already saturated");
  }

  /**
   * Cold saturation-capacity fault (See Note [B3 Caf Closure Inline
   * Budget]): the saturated image overflows the register file. The eight
   * saturating tails ({@link #enter}, the three {@code enterWith*Known}
   * register tails, and the four {@code apply2*} fast-entry arms) share this
   * single builder; the message is byte-identical to the inline fault it
   * replaces.
   */
  private static int saturationCapacityFault(Fiber f) {
    return f.fault("PAP saturation exceeds register capacity");
  }

  /**
   * Cold under-application diagnostic (See Note [B3 Caf Closure Inline
   * Budget]): a {@code finishUnder} tail received neither a larger {@link
   * Pap} nor a {@link Saturated} package. Message is byte-identical to the
   * inline fault it replaces.
   */
  private static int finishUnderFailure(Fiber f, Object result) {
    return f.fault("PAP apply returned unexpected " + result.getClass().getName());
  }

  /**
   * Cold {@code ofFunction} formal-arity refusal (See Note [B3 Caf Closure
   * Inline Budget]): formal 0 means "entered, never a value" (R-7).
   * Message is byte-identical to the inline throw it replaces.
   */
  private static IllegalArgumentException ofFunctionArityFailure(Info fun) {
    return new IllegalArgumentException(
        "ofFunction requires formal arity >= 1 (formal 0 is entered, never a value): " + fun.name);
  }

  /**
   * Cold {@code canonicalReps} length refusal (See Note [B3 Caf Closure
   * Inline Budget]). Message is byte-identical to the inline throw.
   */
  private static IllegalArgumentException canonicalRepsLenFailure(int len) {
    return new IllegalArgumentException("canonicalReps len out of range 0..8: " + len);
  }

  /**
   * Cold {@code canonicalReps} bitmask refusal (See Note [B3 Caf Closure
   * Inline Budget]). Message is byte-identical to the inline throw.
   */
  private static IllegalArgumentException canonicalRepsMaskFailure(int len, int bitmask) {
    return new IllegalArgumentException(
        "canonicalReps bitmask out of range for len " + len + ": " + bitmask);
  }

  /**
   * Cold {@code concatReps} suffix-length refusal (See Note [B3 Caf Closure
   * Inline Budget]). Message is byte-identical to the inline throw.
   */
  private static IllegalArgumentException concatRepsLenFailure(int suffixLen) {
    return new IllegalArgumentException(
        "concatReps suffixLen out of range 0..8: " + suffixLen);
  }

  /** No captured arguments. 16B under {@code -XX:+UseCompactObjectHeaders}. */
  public static final class C0 extends Pap {
    public C0(Info fun, int arityLeft) {
      super(fun, arityLeft, TAG_C0);
    }

    @Override
    public Info info() {
      return derivedInfo(fun);
    }

    @Override
    public byte[] argReps() {
      return canonicalReps(0, 0);
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public long wordAt(int index) {
      throw papWordFailure("C0", index);
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public Object refAt(int index) {
      throw papRefFailure("C0", index);
    }

    @Override
    public void copyWordsInto(long[] dst, int dstPos) {}

    @Override
    public void copyRefsInto(Object[] dst, int dstPos) {}
  }

  /** One captured reference. 24B under {@code -XX:+UseCompactObjectHeaders}. */
  public static final class R1 extends Pap {
    public final Object r0;

    public R1(Info fun, Object r0, int arityLeft) {
      super(fun, arityLeft, TAG_R1);
      this.r0 = r0;
    }

    @Override
    public Info info() {
      return derivedInfo(fun);
    }

    @Override
    public byte[] argReps() {
      return canonicalReps(1, 1);
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public long wordAt(int index) {
      throw papWordFailure("R1", index);
    }

    @Override
    public int refCount() {
      return 1;
    }

    @Override
    public Object refAt(int index) {
      if (index == 0) {
        return r0;
      }
      throw papRefFailure("R1", index);
    }

    @Override
    public void copyWordsInto(long[] dst, int dstPos) {}

    @Override
    public void copyRefsInto(Object[] dst, int dstPos) {
      dst[dstPos] = r0;
    }
  }

  /** Two captured references. 24B under {@code -XX:+UseCompactObjectHeaders}. */
  public static final class R2 extends Pap {
    public final Object r0;
    public final Object r1;

    public R2(Info fun, Object r0, Object r1, int arityLeft) {
      super(fun, arityLeft, TAG_R2);
      this.r0 = r0;
      this.r1 = r1;
    }

    @Override
    public Info info() {
      return derivedInfo(fun);
    }

    @Override
    public byte[] argReps() {
      return canonicalReps(0b11, 2);
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public long wordAt(int index) {
      throw papWordFailure("R2", index);
    }

    @Override
    public int refCount() {
      return 2;
    }

    @Override
    public Object refAt(int index) {
      return switch (index) {
        case 0 -> r0;
        case 1 -> r1;
        default -> throw papRefFailure("R2", index);
      };
    }

    @Override
    public void copyWordsInto(long[] dst, int dstPos) {}

    @Override
    public void copyRefsInto(Object[] dst, int dstPos) {
      dst[dstPos] = r0;
      dst[dstPos + 1] = r1;
    }
  }

  /** One captured word. 24B under {@code -XX:+UseCompactObjectHeaders}. */
  public static final class W1 extends Pap {
    public final long w0;

    public W1(Info fun, long w0, int arityLeft) {
      super(fun, arityLeft, TAG_W1);
      this.w0 = w0;
    }

    @Override
    public Info info() {
      return derivedInfo(fun);
    }

    @Override
    public byte[] argReps() {
      return canonicalReps(0, 1);
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public long wordAt(int index) {
      if (index == 0) {
        return w0;
      }
      throw papWordFailure("W1", index);
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public Object refAt(int index) {
      throw papRefFailure("W1", index);
    }

    @Override
    public void copyWordsInto(long[] dst, int dstPos) {
      dst[dstPos] = w0;
    }

    @Override
    public void copyRefsInto(Object[] dst, int dstPos) {}
  }

  /** Two captured words. 32B under {@code -XX:+UseCompactObjectHeaders}. */
  public static final class W2 extends Pap {
    public final long w0;
    public final long w1;

    public W2(Info fun, long w0, long w1, int arityLeft) {
      super(fun, arityLeft, TAG_W2);
      this.w0 = w0;
      this.w1 = w1;
    }

    @Override
    public Info info() {
      return derivedInfo(fun);
    }

    @Override
    public byte[] argReps() {
      return canonicalReps(0, 2);
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public long wordAt(int index) {
      return switch (index) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw papWordFailure("W2", index);
      };
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public Object refAt(int index) {
      throw papRefFailure("W2", index);
    }

    @Override
    public void copyWordsInto(long[] dst, int dstPos) {
      dst[dstPos] = w0;
      dst[dstPos + 1] = w1;
    }

    @Override
    public void copyRefsInto(Object[] dst, int dstPos) {}
  }

  /** One captured word plus one reference. 32B under {@code -XX:+UseCompactObjectHeaders}. */
  public static final class W1R1 extends Pap {
    public final long w0;
    public final Object r0;
    final byte[] reps;

    public W1R1(Info fun, long w0, Object r0, byte[] argReps, int arityLeft) {
      super(fun, arityLeft, TAG_W1R1);
      if (argReps == null || argReps.length != 2) {
        throw new IllegalArgumentException("argReps length must equal words+refs");
      }
      this.w0 = w0;
      this.r0 = r0;
      this.reps = argReps;
    }

    @Override
    public Info info() {
      return derivedInfo(fun);
    }

    @Override
    public byte[] argReps() {
      return reps;
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public long wordAt(int index) {
      if (index == 0) {
        return w0;
      }
      throw papWordFailure("W1R1", index);
    }

    @Override
    public int refCount() {
      return 1;
    }

    @Override
    public Object refAt(int index) {
      if (index == 0) {
        return r0;
      }
      throw papRefFailure("W1R1", index);
    }

    @Override
    public void copyWordsInto(long[] dst, int dstPos) {
      dst[dstPos] = w0;
    }

    @Override
    public void copyRefsInto(Object[] dst, int dstPos) {
      dst[dstPos] = r0;
    }
  }

  /** One captured word plus two references. */
  public static final class W1R2 extends Pap {
    public final long w0;
    public final Object r0;
    public final Object r1;
    final byte[] reps;

    public W1R2(Info fun, long w0, Object r0, Object r1, byte[] argReps, int arityLeft) {
      super(fun, arityLeft, TAG_W1R2);
      if (argReps == null || argReps.length != 3) {
        throw new IllegalArgumentException("argReps length must equal words+refs");
      }
      this.w0 = w0;
      this.r0 = r0;
      this.r1 = r1;
      this.reps = argReps;
    }

    @Override
    public Info info() {
      return derivedInfo(fun);
    }

    @Override
    public byte[] argReps() {
      return reps;
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public long wordAt(int index) {
      if (index == 0) {
        return w0;
      }
      throw papWordFailure("W1R2", index);
    }

    @Override
    public int refCount() {
      return 2;
    }

    @Override
    public Object refAt(int index) {
      return switch (index) {
        case 0 -> r0;
        case 1 -> r1;
        default -> throw papRefFailure("W1R2", index);
      };
    }

    @Override
    public void copyWordsInto(long[] dst, int dstPos) {
      dst[dstPos] = w0;
    }

    @Override
    public void copyRefsInto(Object[] dst, int dstPos) {
      dst[dstPos] = r0;
      dst[dstPos + 1] = r1;
    }
  }

  /** Two captured words plus one reference. */
  public static final class W2R1 extends Pap {
    public final long w0;
    public final long w1;
    public final Object r0;
    final byte[] reps;

    public W2R1(Info fun, long w0, long w1, Object r0, byte[] argReps, int arityLeft) {
      super(fun, arityLeft, TAG_W2R1);
      if (argReps == null || argReps.length != 3) {
        throw new IllegalArgumentException("argReps length must equal words+refs");
      }
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
      this.reps = argReps;
    }

    @Override
    public Info info() {
      return derivedInfo(fun);
    }

    @Override
    public byte[] argReps() {
      return reps;
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public long wordAt(int index) {
      return switch (index) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw papWordFailure("W2R1", index);
      };
    }

    @Override
    public int refCount() {
      return 1;
    }

    @Override
    public Object refAt(int index) {
      if (index == 0) {
        return r0;
      }
      throw papRefFailure("W2R1", index);
    }

    @Override
    public void copyWordsInto(long[] dst, int dstPos) {
      dst[dstPos] = w0;
      dst[dstPos + 1] = w1;
    }

    @Override
    public void copyRefsInto(Object[] dst, int dstPos) {
      dst[dstPos] = r0;
    }
  }

  /** Two captured words plus two references. */
  public static final class W2R2 extends Pap {
    public final long w0;
    public final long w1;
    public final Object r0;
    public final Object r1;
    final byte[] reps;

    public W2R2(
        Info fun, long w0, long w1, Object r0, Object r1, byte[] argReps, int arityLeft) {
      super(fun, arityLeft, TAG_W2R2);
      if (argReps == null || argReps.length != 4) {
        throw new IllegalArgumentException("argReps length must equal words+refs");
      }
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
      this.r1 = r1;
      this.reps = argReps;
    }

    @Override
    public Info info() {
      return derivedInfo(fun);
    }

    @Override
    public byte[] argReps() {
      return reps;
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public long wordAt(int index) {
      return switch (index) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw papWordFailure("W2R2", index);
      };
    }

    @Override
    public int refCount() {
      return 2;
    }

    @Override
    public Object refAt(int index) {
      return switch (index) {
        case 0 -> r0;
        case 1 -> r1;
        default -> throw papRefFailure("W2R2", index);
      };
    }

    @Override
    public void copyWordsInto(long[] dst, int dstPos) {
      dst[dstPos] = w0;
      dst[dstPos + 1] = w1;
    }

    @Override
    public void copyRefsInto(Object[] dst, int dstPos) {
      dst[dstPos] = r0;
      dst[dstPos + 1] = r1;
    }
  }

  /**
   * Array-backed shape for wide, exotic, or shared captures: the only
   * subclass carrying lane arrays (plus the stored descriptor and verbatim
   * reps). Recursive {@code unsafeSharingEnv} groups and every undersaturated
   * extension land here, preserving the W9-4 zero-growth sharing identity.
   */
  public static final class N extends Pap {
    private final Info papInfo;
    /** Backing word lane; shared by reference for {@code unsafeSharingEnv} groups. */
    public final long[] words;
    /** Backing reference lane; shared by reference for {@code unsafeSharingEnv} groups. */
    public final Object[] refs;
    private final byte[] reps;

    /**
     * Cloning construction (the exact successor of the retired public {@code
     * Pap(...)} constructor): identical validation, defensive copies.
     */
    public N(
        Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
      this(info, fun, words, refs, argReps, arityLeft, true);
    }

    N(
        Info info,
        Info fun,
        long[] words,
        Object[] refs,
        byte[] argReps,
        int arityLeft,
        boolean cloneArrays) {
      super(fun, arityLeft, TAG_N);
      if (info == null || info.kind != Abi.PAP) {
        throw new IllegalArgumentException("PAP requires a PAP Info");
      }
      if (argReps == null || words == null || refs == null) {
        throw new IllegalArgumentException("PAP requires non-null env arrays");
      }
      if (argReps.length != words.length + refs.length) {
        throw new IllegalArgumentException("argReps length must equal words+refs");
      }
      this.papInfo = info;
      this.words = cloneArrays ? words.clone() : words;
      this.refs = cloneArrays ? refs.clone() : refs;
      this.reps = cloneArrays ? argReps.clone() : argReps;
    }

    @Override
    public Info info() {
      return papInfo;
    }

    @Override
    public byte[] argReps() {
      return reps;
    }

    @Override
    public int wordCount() {
      return words.length;
    }

    @Override
    public long wordAt(int index) {
      return words[index];
    }

    @Override
    public int refCount() {
      return refs.length;
    }

    @Override
    public Object refAt(int index) {
      return refs[index];
    }

    @Override
    public void copyWordsInto(long[] dst, int dstPos) {
      if (words.length > 0) {
        System.arraycopy(words, 0, dst, dstPos, words.length);
      }
    }

    @Override
    public void copyRefsInto(Object[] dst, int dstPos) {
      if (refs.length > 0) {
        System.arraycopy(refs, 0, dst, dstPos, refs.length);
      }
    }

    @Override
    public long[] arrayWordsOrNull() {
      return words;
    }

    @Override
    public Object[] arrayRefsOrNull() {
      return refs;
    }
  }

  static final long[] EMPTY_WORDS = new long[0];
  static final Object[] EMPTY_REFS = new Object[0];
  static final byte[] EMPTY_REPS = new byte[0];

  /**
   * W10-2 canonical immutable {@code argReps} layouts for lengths {@code 0..8}.
   *
   * <p>Every runtime-built {@code argReps} entry is a lane bit: {@link
   * Abi#REP_REF} (reference lane) or a word-lane rep (normalized to {@link
   * Abi#REP_INT}). Length {@code len} therefore has exactly {@code 2^len}
   * layouts ({@code 1 + 2 + 4 + ... + 256 = 511} arrays, under 8 KB total,
   * precomputed once at class init), and every undersaturated extension with
   * {@code total <= 8} captured args reuses the canonical instance instead of
   * allocating a fresh {@code byte[]}. Canonical arrays are never mutated
   * after publication: post-seal PAP payloads are immutable by construction.
   */
  public static final int CANONICAL_REPS_MAX_LEN = 8;

  private static final byte[][][] CANONICAL_REPS;

  static {
    CANONICAL_REPS = new byte[CANONICAL_REPS_MAX_LEN + 1][][];
    for (int len = 0; len <= CANONICAL_REPS_MAX_LEN; len++) {
      int n = 1 << len;
      byte[][] per = new byte[n][];
      for (int mask = 0; mask < n; mask++) {
        if (len == 0) {
          per[mask] = EMPTY_REPS;
        } else {
          byte[] reps = new byte[len];
          for (int i = 0; i < len; i++) {
            reps[i] = ((mask >>> i) & 1) != 0 ? Abi.REP_REF : Abi.REP_INT;
          }
          per[mask] = reps;
        }
      }
      CANONICAL_REPS[len] = per;
    }
  }

  /**
   * The canonical immutable {@code argReps} layout of length {@code len}:
   * bit {@code i} of {@code bitmask} selects {@link Abi#REP_REF} (1) versus
   * the word rep {@link Abi#REP_INT} (0) at index {@code i}. Requires
   * {@code 0 <= len <= 8} and no bits above {@code len}. The returned array
   * is shared and must never be mutated; internal undersaturation paths
   * store it by reference (via {@link #adopt}) with zero allocation.
   */
  public static byte[] canonicalReps(int bitmask, int len) {
    if (len < 0 || len > CANONICAL_REPS_MAX_LEN) {
      throw canonicalRepsLenFailure(len);
    }
    if (bitmask < 0 || (bitmask >>> len) != 0) {
      throw canonicalRepsMaskFailure(len, bitmask);
    }
    return CANONICAL_REPS[len][bitmask];
  }

  /**
   * Lane mask of {@code reps} ({@code 1 << i} iff index {@code i} is {@link
   * Abi#REP_REF}), or {@code -1} when any entry is an exotic non-lane rep
   * that the canonical table cannot represent (external callers may pass
   * arbitrary bytes through the cloning public constructor; every
   * runtime-built prefix is lane-only and maps cleanly). Layouts longer
   * than 31 lanes also map to {@code -1}: an {@code int} mask cannot
   * represent them, and Java {@code int} shifts wrap mod 32, so folding
   * them into a mask would silently corrupt lane 32+ instead of refusing.
   */
  static int repsMaskOrNegative(byte[] reps) {
    if (reps.length > 31) {
      return -1;
    }
    int mask = 0;
    for (int i = 0; i < reps.length; i++) {
      byte b = reps[i];
      if (b == Abi.REP_REF) {
        mask |= (1 << i);
      } else if (b != Abi.REP_INT) {
        return -1;
      }
    }
    return mask;
  }

  /**
   * W10-2 zero-alloc rep extension: {@code prefix} followed by {@code
   * suffixLen} lane reps decoded from {@code suffixMask} (bit {@code i}
   * selects {@link Abi#REP_REF} vs {@link Abi#REP_INT} at {@code
   * prefix.length + i}; only the low {@code suffixLen} bits are read).
   * Returns the canonical shared instance when the total stays within {@code
   * 0..8} and the prefix is lane-only (the runtime-built case: zero
   * allocation); otherwise returns a freshly allocated copy that preserves
   * exotic prefix bytes verbatim. A zero-length suffix shares {@code prefix}
   * exactly as the old grow path did.
   *
   * <p>Requires {@code 0 <= suffixLen <= 8} and refuses anything else with
   * {@link IllegalArgumentException}: every in-repo suffix fits in 8 lanes,
   * so all {@code 1 << i} / {@code mask >>> i} shifts stay below 32 and
   * Java's mod-32 shift wrap is structurally unreachable. Longer suffixes
   * must be filled element-by-element by the caller (see {@code
   * Apply.combineDrained}), never packed into an {@code int} bitmask.
   */
  static byte[] concatReps(byte[] prefix, int suffixMask, int suffixLen) {
    if (suffixLen < 0 || suffixLen > CANONICAL_REPS_MAX_LEN) {
      throw concatRepsLenFailure(suffixLen);
    }
    if (suffixLen == 0) {
      return prefix.length == 0 ? EMPTY_REPS : prefix;
    }
    int total = prefix.length + suffixLen;
    int pm = repsMaskOrNegative(prefix);
    if (pm >= 0 && total <= CANONICAL_REPS_MAX_LEN && (suffixMask >>> suffixLen) == 0) {
      return CANONICAL_REPS[total][pm | (suffixMask << prefix.length)];
    }
    byte[] out = Arrays.copyOf(prefix, total);
    for (int i = 0; i < suffixLen; i++) {
      out[prefix.length + i] = ((suffixMask >>> i) & 1) != 0 ? Abi.REP_REF : Abi.REP_INT;
    }
    return out;
  }
  /**
   * W9-4: pure-performance fast paths (register-lane fill elision and
   * fuel-decrement YIELD/CONTINUE) run when user FFI is allowed <em>or</em>
   * the packaged runtime pre-armed fast mode ({@code -Dghcjvm.fastRuntime=true},
   * set by {@code JarMain}/nofib before RTS classes initialize). The
   * {@code f.checking} guards below stay intact: checking fibers always clear
   * unused register lanes.
   */
  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /**
   * W7-3 interned PAP descriptors: every field of the returned {@link Info}
   * is fixed except {@code name} (null code, kind {@link Abi#PAP}, all
   * counts/tag zero, empty field reps), and PAP-kind infos are never mutated
   * after construction — the {@link Linker} attaches heap descriptors to
   * constructor manifests only, {@code cachedConstructorSizeWords} is set
   * only on the refusing-then-computing constructor path, and {@code
   * cachedFunctionPap} is set only on FUNCTION infos — so one canonical
   * instance per name is safely shared across all PAPs.
   *
   * <p>Bounded O(1) cache: a fixed 4,096-slot {@link AtomicReferenceArray}
   * indexed by {@code ((h ^ (h >>> 16)) & 4095)} retains at most 4,096
   * {@link Info} objects (~128 KB max, forever); evicted entries are GC'd
   * once unreachable, so repeated {@code Linker} runs in long-lived JVMs
   * cannot grow retained memory. A name collision evicts cleanly: lookup
   * checks {@code name.equals(hit.name)} and rebuilds on mismatch, so a
   * colliding slot never returns the wrong name's {@link Info}.
   */
  static final int DESCRIPTOR_CACHE_SIZE = 4096;
  private static final int DESCRIPTOR_CACHE_MASK = DESCRIPTOR_CACHE_SIZE - 1;
  private static final AtomicReferenceArray<Info> DESCRIPTOR_CACHE =
      new AtomicReferenceArray<>(DESCRIPTOR_CACHE_SIZE);
  /** Canonical anonymous descriptor: {@code descriptor(null)} always returns this. */
  private static final Info ANON_DESCRIPTOR =
      new Info(null, 0, Abi.PAP, null, 0, 0, 0, 0, 0, EMPTY_REPS);

  /** A PAP Info with no code (heap object only; apply is runtime). */
  public static Info descriptor(String name) {
    if (name == null) {
      return ANON_DESCRIPTOR;
    }
    int h = name.hashCode();
    int slot = (h ^ (h >>> 16)) & DESCRIPTOR_CACHE_MASK;
    Info cached = DESCRIPTOR_CACHE.getOpaque(slot);
    if (cached != null && name.equals(cached.name)) {
      return cached;
    }
    Info fresh = new Info(null, 0, Abi.PAP, name, 0, 0, 0, 0, 0, EMPTY_REPS);
    Info witness = DESCRIPTOR_CACHE.compareAndExchange(slot, cached, fresh);
    while (true) {
      if (witness == cached) {
        return fresh;
      }
      if (witness != null && name.equals(witness.name)) {
        return witness;
      }
      cached = witness;
      witness = DESCRIPTOR_CACHE.compareAndExchange(slot, cached, fresh);
    }
  }

  /** Slot index for {@code name} in the bounded descriptor cache (test seam). */
  static int descriptorCacheSlot(String name) {
    int h = name.hashCode();
    return (h ^ (h >>> 16)) & DESCRIPTOR_CACHE_MASK;
  }

  /** Fixed number of descriptor cache slots (test seam). */
  static int descriptorCacheCapacity() {
    return DESCRIPTOR_CACHE.length();
  }

  /** Number of currently populated descriptor cache slots (test seam). */
  static int descriptorCacheLiveEntries() {
    int n = 0;
    for (int i = 0; i < DESCRIPTOR_CACHE.length(); i++) {
      if (DESCRIPTOR_CACHE.getOpaque(i) != null) {
        n++;
      }
    }
    return n;
  }

  /**
   * W7-3 package-private adopting construction for callers that just
   * allocated fresh {@code words}/{@code refs}/{@code argReps} arrays which
   * never escape (e.g. {@code Apply.combineDrained} and the {@code
   * applyRR/RW/WR/WW} undersaturation paths). Same validation as the {@link
   * #ofN} factory but stores the arrays by reference instead of cloning them
   * a second time. Callers must not retain or mutate the arrays afterwards;
   * post-construction PAP payloads are never mutated. The {@link #ofN}
   * factory keeps defensive clones for external callers.
   *
   * <p>Flat-preserving extension: lane-only captures that fit a flat shape
   * ({@code R1 + R1 -> ofR2}, {@code W1 + W1 -> ofW2}, {@code W1 + R1 ->
   * ofW1R1}, etc.) land in the flat subclass instead of re-boxing into an
   * array-backed {@link N}; wider and exotic captures still land in {@link
   * N} with identical validation, so every undersaturated multi-step
   * partial application keeps exact lanes, reps, {@code info()}, and {@code
   * arityLeft} while shedding the lane arrays. Respects the {@link
   * #isFlatPapEnabled} kill-switch: disabled means every extension lands
   * in {@link N}, exactly like the factories.
   */
  static Pap adopt(
      Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    if (isFlatPapEnabled()
        && words != null
        && refs != null
        && argReps != null
        && argReps.length == words.length + refs.length
        && repsMaskOrNegative(argReps) >= 0) {
      int nw = words.length;
      int nr = refs.length;
      if (nw == 0 && nr == 0) {
        return of0(info, fun, arityLeft);
      }
      if (nw == 1 && nr == 0) {
        return ofW1(info, fun, words[0], argReps, arityLeft);
      }
      if (nw == 2 && nr == 0) {
        return ofW2(info, fun, words[0], words[1], argReps, arityLeft);
      }
      if (nw == 0 && nr == 1) {
        return ofR1(info, fun, refs[0], argReps, arityLeft);
      }
      if (nw == 0 && nr == 2) {
        return ofR2(info, fun, refs[0], refs[1], argReps, arityLeft);
      }
      if (nw == 1 && nr == 1) {
        return ofW1R1(info, fun, words[0], refs[0], argReps, arityLeft);
      }
      if (nw == 1 && nr == 2) {
        return ofW1R2(info, fun, words[0], refs[0], refs[1], argReps, arityLeft);
      }
      if (nw == 2 && nr == 1) {
        return ofW2R1(info, fun, words[0], words[1], refs[0], argReps, arityLeft);
      }
      if (nw == 2 && nr == 2) {
        return ofW2R2(info, fun, words[0], words[1], refs[0], refs[1], argReps, arityLeft);
      }
    }
    return new N(info, Linker.resolvedImportTarget(fun), words, refs, argReps, arityLeft, false);
  }

  private static void checkSmallCapture(
      Info info, Info fun, byte[] argReps, int arityLeft, int expectReps) {
    if (info == null || info.kind != Abi.PAP) {
      throw new IllegalArgumentException("PAP requires a PAP Info");
    }
    if (fun == null || fun.kind != Abi.FUNCTION || arityLeft < 1) {
      throw new IllegalArgumentException(
          "PAP fun must be a FUNCTION Info with arityLeft >= 1 (ADR 0018 R-7)");
    }
    if (argReps == null) {
      throw new IllegalArgumentException("PAP requires non-null env arrays");
    }
    if (argReps.length != expectReps) {
      throw new IllegalArgumentException("argReps length must equal words+refs");
    }
  }

  /**
   * Lane mask of {@code reps}: bit {@code i} iff index {@code i} holds the
   * reference lane. Non-{@link Abi#REP_REF} entries (every word rep, including
   * exotic ones such as {@link Abi#REP_WORD}) classify as word lane, matching
   * the {@link #concatReps} convention; runtime-built prefixes are lane-only
   * ({@link Abi#REP_REF} vs {@link Abi#REP_INT}) and map exactly.
   */
  private static int laneMask(byte[] reps) {
    int mask = 0;
    for (int i = 0; i < reps.length; i++) {
      if (reps[i] == Abi.REP_REF) {
        mask |= (1 << i);
      }
    }
    return mask;
  }

  /**
   * Iso-05 sealed-subclass factory core: zero {@code long[]} and zero
   * {@code Object[]} allocation. The caller's {@code argReps} is validated
   * for length; pure shapes normalize to the shared {@link #canonicalReps}
   * instance (byte-identical whenever the caller already passed lane-only
   * reps; exotic word reps normalize to {@link Abi#REP_INT}, exactly like
   * {@link #concatReps}), while mixed shapes keep the canonical instance for
   * their exact lane mask (inherited from the W11-5 flat core).
   */
  private static byte[] flatReps(byte[] argReps, int len) {
    return canonicalReps(laneMask(argReps), len);
  }

  /**
   * W11-0 seam: a PAP with no captured arguments ({@code arityLeft} formals
   * left). Sealed {@link C0} storage with zero lane allocation.
   */
  public static Pap of0(Info info, Info fun, int arityLeft) {
    fun = Linker.resolvedImportTarget(fun);
    checkSmallCapture(info, fun, EMPTY_REPS, arityLeft, 0);
    if (!isFlatPapEnabled()) {
      return ofN(info, fun, EMPTY_WORDS, EMPTY_REFS, EMPTY_REPS, arityLeft);
    }
    return new C0(fun, arityLeft);
  }

  /**
   * W11-0 seam: one captured word. Sealed {@link W1} storage with zero lane
   * allocation; {@code argReps} is validated, then normalized to the shared
   * canonical instance.
   */
  public static Pap ofW1(Info info, Info fun, long w0, byte[] argReps, int arityLeft) {
    fun = Linker.resolvedImportTarget(fun);
    checkSmallCapture(info, fun, argReps, arityLeft, 1);
    if (!isFlatPapEnabled()) {
      return ofN(info, fun, new long[] {w0}, EMPTY_REFS, argReps, arityLeft);
    }
    return new W1(fun, w0, arityLeft);
  }

  /** W11-0 seam: two captured words; see {@link #ofW1}. */
  public static Pap ofW2(
      Info info, Info fun, long w0, long w1, byte[] argReps, int arityLeft) {
    fun = Linker.resolvedImportTarget(fun);
    checkSmallCapture(info, fun, argReps, arityLeft, 2);
    if (!isFlatPapEnabled()) {
      return ofN(info, fun, new long[] {w0, w1}, EMPTY_REFS, argReps, arityLeft);
    }
    return new W2(fun, w0, w1, arityLeft);
  }

  /** W11-0 seam: one captured reference; see {@link #ofW1}. */
  public static Pap ofR1(Info info, Info fun, Object r0, byte[] argReps, int arityLeft) {
    fun = Linker.resolvedImportTarget(fun);
    checkSmallCapture(info, fun, argReps, arityLeft, 1);
    if (!isFlatPapEnabled()) {
      return ofN(info, fun, EMPTY_WORDS, new Object[] {r0}, argReps, arityLeft);
    }
    return new R1(fun, r0, arityLeft);
  }

  /** W11-0 seam: two captured references; see {@link #ofW1}. */
  public static Pap ofR2(
      Info info, Info fun, Object r0, Object r1, byte[] argReps, int arityLeft) {
    fun = Linker.resolvedImportTarget(fun);
    checkSmallCapture(info, fun, argReps, arityLeft, 2);
    if (!isFlatPapEnabled()) {
      return ofN(info, fun, EMPTY_WORDS, new Object[] {r0, r1}, argReps, arityLeft);
    }
    return new R2(fun, r0, r1, arityLeft);
  }

  /** W11-0 seam: one captured word plus one reference; see {@link #ofW1}. */
  public static Pap ofW1R1(
      Info info, Info fun, long w0, Object r0, byte[] argReps, int arityLeft) {
    fun = Linker.resolvedImportTarget(fun);
    checkSmallCapture(info, fun, argReps, arityLeft, 2);
    if (!isFlatPapEnabled()) {
      return ofN(info, fun, new long[] {w0}, new Object[] {r0}, argReps, arityLeft);
    }
    return new W1R1(fun, w0, r0, flatReps(argReps, 2), arityLeft);
  }

  /** W11-0 seam: one captured word plus two references; see {@link #ofW1}. */
  public static Pap ofW1R2(
      Info info, Info fun, long w0, Object r0, Object r1, byte[] argReps, int arityLeft) {
    fun = Linker.resolvedImportTarget(fun);
    checkSmallCapture(info, fun, argReps, arityLeft, 3);
    if (!isFlatPapEnabled()) {
      return ofN(info, fun, new long[] {w0}, new Object[] {r0, r1}, argReps, arityLeft);
    }
    return new W1R2(fun, w0, r0, r1, flatReps(argReps, 3), arityLeft);
  }

  /** W11-0 seam: two captured words plus one reference; see {@link #ofW1}. */
  public static Pap ofW2R1(
      Info info, Info fun, long w0, long w1, Object r0, byte[] argReps, int arityLeft) {
    fun = Linker.resolvedImportTarget(fun);
    checkSmallCapture(info, fun, argReps, arityLeft, 3);
    if (!isFlatPapEnabled()) {
      return ofN(info, fun, new long[] {w0, w1}, new Object[] {r0}, argReps, arityLeft);
    }
    return new W2R1(fun, w0, w1, r0, flatReps(argReps, 3), arityLeft);
  }

  /** W11-0 seam: two captured words plus two references; see {@link #ofW1}. */
  public static Pap ofW2R2(
      Info info,
      Info fun,
      long w0,
      long w1,
      Object r0,
      Object r1,
      byte[] argReps,
      int arityLeft) {
    fun = Linker.resolvedImportTarget(fun);
    checkSmallCapture(info, fun, argReps, arityLeft, 4);
    if (!isFlatPapEnabled()) {
      return ofN(info, fun, new long[] {w0, w1}, new Object[] {r0, r1}, argReps, arityLeft);
    }
    return new W2R2(fun, w0, w1, r0, r1, flatReps(argReps, 4), arityLeft);
  }

  /**
   * A function value: a PAP with no captured arguments and {@code arityLeft}
   * equal to the function's formal arity (RepArity, voids included — ADR 0018
   * §1). Faults on formal arity 0 ("entered, never a value", R-7).
   */
  public static Pap ofFunction(Info fun) {
    // Wave 34AJ: unwrap a materialized lazy import proxy before the cache
    // lookup, so post-materialization function values share the real entry's
    // cached Pap (and its compiled direct handle) instead of pinning a
    // stale proxy entry. Null-safe: unresolved proxies keep proxy identity.
    fun = Linker.resolvedImportTarget(fun);
    if (fun == null || fun.kind != Abi.FUNCTION) {
      throw new IllegalArgumentException("ofFunction requires a FUNCTION Info");
    }
    if (fun.formalArity < 1) {
      throw ofFunctionArityFailure(fun);
    }
    // Wave 26A: with the flat split disabled, function values use the
    // general array-backed shape (same values, no cache — the diagnostic
    // path measures allocation, so it must not share).
    if (!isFlatPapEnabled()) {
      return ofN(derivedInfo(fun), fun, EMPTY_WORDS, EMPTY_REFS, EMPTY_REPS, fun.formalArity);
    }
    // W10-2: volatile hit read (acquire-or-stronger) with safe publication
    // via the volatile release below. Benign creation race: equal immutable
    // PAPs, last write wins.
    Pap cached = fun.cachedFunctionPap;
    if (cached != null) {
      return cached;
    }
    // Iso-05: the (0, 0) sealed C0 shape. Observably identical to the old
    // shared-empty arrays (wordCount/refCount read 0, argReps is the same
    // EMPTY_REPS singleton, info() is the same interned descriptor).
    Pap created = new C0(fun, fun.formalArity);
    fun.cachedFunctionPap = created;
    return created;
  }

  /**
   * Result of a saturating apply: the entry to run and the full argument
   * vectors to install on the fiber before continuing.
   */
  public record Saturated(Info fun, long[] words, Object[] refs) {}

  /**
   * Snapshot of the reference lane for an undersaturated extension or a
   * {@link Saturated} package: the backing array shared by reference when
   * array-backed (post-seal payloads are never mutated), a fresh copy when
   * flat (no backing array exists), the shared empty singleton when empty.
   * Preserves the W9-4 zero-growth sharing identity for array-backed sources.
   */
  private Object[] snapshotRefs() {
    // W289: sealed-shapeTag tableswitch readers (same values, same
    // backing-share identity) instead of megamorphic virtual dispatch.
    int n = Apply.refCountOf(this);
    if (n == 0) {
      return EMPTY_REFS;
    }
    Object[] backing = arrayRefsOrNull();
    if (backing != null && backing.length == n) {
      return backing;
    }
    Object[] out = new Object[n];
    Apply.copyRefsInto(this, out, 0);
    return out;
  }

  /** Snapshot of the word lane; sharing discipline mirrors {@link #snapshotRefs}. */
  private long[] snapshotWords() {
    int n = Apply.wordCountOf(this);
    if (n == 0) {
      return EMPTY_WORDS;
    }
    long[] backing = arrayWordsOrNull();
    if (backing != null && backing.length == n) {
      return backing;
    }
    long[] out = new long[n];
    Apply.copyWordsInto(this, out, 0);
    return out;
  }

  /*
   * Note [Slot-12 Flat Undersaturated Extension]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Slot-12 (multi-arg curried over/under-application): the undersaturated
   * tails of {@link #applyWord}/{@link #applyRef}/{@link #applyVoid} used to
   * materialize a grown lane array (plus a virtual lane copy, and for voids
   * up to two arrays) only for {@link #adopt} to discard both when the
   * result stays flat — every flat-to-flat curried step paid one or two
   * stillborn allocations plus megamorphic copy dispatch. The three
   * extend*Flat helpers below build those results field-to-field through
   * the same {@code of*} factories (same validation, same canonical reps,
   * same {@code info()}, same {@code arityLeft}, same flat-PAP kill-switch,
   * same exotic/wide fallback to the general path), so the only observable
   * difference is fewer nursery allocations. Shapes that would leave the
   * flat envelope (third lane of a kind, exotic hand-built reps, {@link N},
   * disabled flat PAPs) return null and ride the untouched general path.
   * The helpers stay under C2 {@code FreqInlineSize} (325 B) so they inline
   * into the single-argument tails.
   */

  /**
   * Slot-12 flat word extension (see Note [Slot-12 Flat Undersaturated
   * Extension]): {@code this} plus one word lane, field-to-field, or null
   * when the result would leave the flat envelope. The caller passes the
   * already-resolved entry and the outstanding arity; behavior (validation,
   * reps, descriptor, kill-switch) matches the {@link #adopt} path exactly.
   */
  private Pap extendWordFlat(long w, int left, Info eff) {
    if (!isFlatPapEnabled()) {
      return null;
    }
    switch (shapeTag) {
      case TAG_C0:
        return ofW1(info(), eff, w, canonicalReps(0, 1), left);
      case TAG_W1:
        return ofW2(info(), eff, ((W1) this).w0, w, canonicalReps(0, 2), left);
      case TAG_R1: {
        Object r0 = ((R1) this).r0;
        return ofW1R1(info(), eff, w, r0, canonicalReps(0b01, 2), left);
      }
      case TAG_R2: {
        R2 p = (R2) this;
        return ofW1R2(info(), eff, w, p.r0, p.r1, canonicalReps(0b011, 3), left);
      }
      default:
        // W294: mixed-reps arms ride the cold twin (mirror of
        // extendVoidFlatMixed) so this hot table stays small.
        return extendWordFlatMixed(w, left, eff);
    }
  }

  /** W294 cold mixed-lane arm of {@link #extendWordFlat}; same contract. */
  private Pap extendWordFlatMixed(long w, int left, Info eff) {
    switch (shapeTag) {
      case TAG_W1R1: {
        W1R1 p = (W1R1) this;
        int pm = repsMaskOrNegative(p.reps);
        if (pm < 0) {
          return null;
        }
        return ofW2R1(info(), eff, p.w0, w, p.r0, canonicalReps(pm, 3), left);
      }
      case TAG_W1R2: {
        W1R2 p = (W1R2) this;
        int pm = repsMaskOrNegative(p.reps);
        if (pm < 0) {
          return null;
        }
        return ofW2R2(info(), eff, p.w0, w, p.r0, p.r1, canonicalReps(pm, 4), left);
      }
      default:
        return null;
    }
  }

  /**
   * Slot-12 flat reference extension (see Note [Slot-12 Flat Undersaturated
   * Extension]): mirror of {@link #extendWordFlat} for one reference lane.
   */
  private Pap extendRefFlat(Object r, int left, Info eff) {
    if (!isFlatPapEnabled()) {
      return null;
    }
    switch (shapeTag) {
      case TAG_C0:
        return ofR1(info(), eff, r, canonicalReps(1, 1), left);
      case TAG_R1: {
        Object r0 = ((R1) this).r0;
        return ofR2(info(), eff, r0, r, canonicalReps(0b11, 2), left);
      }
      case TAG_W1:
        return ofW1R1(info(), eff, ((W1) this).w0, r, canonicalReps(0b10, 2), left);
      case TAG_W2: {
        W2 p = (W2) this;
        return ofW2R1(info(), eff, p.w0, p.w1, r, canonicalReps(0b100, 3), left);
      }
      default:
        // W294: mixed-reps arms ride the cold twin (mirror of
        // extendVoidFlatMixed) so this hot table stays small.
        return extendRefFlatMixed(r, left, eff);
    }
  }

  /** W294 cold mixed-lane arm of {@link #extendRefFlat}; same contract. */
  private Pap extendRefFlatMixed(Object r, int left, Info eff) {
    switch (shapeTag) {
      case TAG_W1R1: {
        W1R1 p = (W1R1) this;
        int pm = repsMaskOrNegative(p.reps);
        if (pm < 0) {
          return null;
        }
        return ofW1R2(info(), eff, p.w0, p.r0, r, canonicalReps(pm | (1 << 2), 3), left);
      }
      case TAG_W2R1: {
        W2R1 p = (W2R1) this;
        int pm = repsMaskOrNegative(p.reps);
        if (pm < 0) {
          return null;
        }
        return ofW2R2(info(), eff, p.w0, p.w1, p.r0, r, canonicalReps(pm | (1 << 3), 4), left);
      }
      default:
        return null;
    }
  }

  /**
   * Slot-12 flat void extension (see Note [Slot-12 Flat Undersaturated
   * Extension]): a void actual consumes no lane, so the result is the same
   * flat shape with one less outstanding formal, rebuilt field-to-field
   * with the shared reps instance. Hand-built shapes with a malformed reps
   * vector return null so the general path reports exactly as before.
   */
  private Pap extendVoidFlat(int left, Info eff) {
    if (!isFlatPapEnabled()) {
      return null;
    }
    switch (shapeTag) {
      case TAG_C0:
        return of0(info(), eff, left);
      case TAG_W1:
        return ofW1(info(), eff, ((W1) this).w0, canonicalReps(0, 1), left);
      case TAG_W2: {
        W2 p = (W2) this;
        return ofW2(info(), eff, p.w0, p.w1, canonicalReps(0, 2), left);
      }
      case TAG_R1:
        return ofR1(info(), eff, ((R1) this).r0, canonicalReps(1, 1), left);
      case TAG_R2: {
        R2 p = (R2) this;
        return ofR2(info(), eff, p.r0, p.r1, canonicalReps(0b11, 2), left);
      }
      default:
        return extendVoidFlatMixed(left, eff);
    }
  }

  /**
   * Slot-12 cold mixed-lane arm of {@link #extendVoidFlat} (see Note [Slot-12
   * Flat Undersaturated Extension]): the four mixed flat shapes ride out of
   * line so the hot pure-shape table above stays under C2 {@code
   * FreqInlineSize} and inlines into {@link #applyVoid}. Same field-to-field
   * contract, same malformed-reps fallback to the general path.
   */
  private Pap extendVoidFlatMixed(int left, Info eff) {
    switch (shapeTag) {
      case TAG_W1R1: {
        W1R1 p = (W1R1) this;
        if (p.reps == null || repsMaskOrNegative(p.reps) < 0) {
          return null;
        }
        return ofW1R1(info(), eff, p.w0, p.r0, p.reps, left);
      }
      case TAG_W1R2: {
        W1R2 p = (W1R2) this;
        if (p.reps == null || repsMaskOrNegative(p.reps) < 0) {
          return null;
        }
        return ofW1R2(info(), eff, p.w0, p.r0, p.r1, p.reps, left);
      }
      case TAG_W2R1: {
        W2R1 p = (W2R1) this;
        if (p.reps == null || repsMaskOrNegative(p.reps) < 0) {
          return null;
        }
        return ofW2R1(info(), eff, p.w0, p.w1, p.r0, p.reps, left);
      }
      case TAG_W2R2: {
        W2R2 p = (W2R2) this;
        if (p.reps == null || repsMaskOrNegative(p.reps) < 0) {
          return null;
        }
        return ofW2R2(info(), eff, p.w0, p.w1, p.r0, p.r1, p.reps, left);
      }
      default:
        return null;
    }
  }

  /**
   * Capture one more word argument. When {@link #arityLeft} becomes 0, returns
   * a {@link Saturated} package; otherwise returns a new PAP.
   *
   * <p>Flat-to-flat undersaturated steps build field-to-field (see Note
   * [Slot-12 Flat Undersaturated Extension]); wider or exotic captures ride
   * the general {@link #adopt} path below: lane-only captures that fit a
   * flat shape stay flat, wider or exotic captures land in array-backed
   * ({@link N}).
   */
  public Object applyWord(long w) {
    if (arityLeft <= 0) {
      throw alreadySaturated();
    }
    int left = arityLeft - 1;
    // Wave 34AJ: resolve once so the saturated package and the extended Pap
    // both carry the real entry after its wave materializes.
    Info eff = resolvedFun();
    if (left == 0) {
      int nw = Apply.wordCountOf(this);
      long[] grown = new long[nw + 1];
      Apply.copyWordsInto(this, grown, 0);
      grown[nw] = w;
      // The reference lane is immutable and unchanged by a word apply: share
      // it instead of cloning (post-seal PAP payloads are never mutated).
      return new Saturated(eff, grown, snapshotRefs());
    }
    Pap flat = extendWordFlat(w, left, eff);
    if (flat != null) {
      return flat;
    }
    // W294: wide/exotic flat-miss tail rides the cold twin below.
    return applyWordGeneral(w, left, eff);
  }

  /** W294 cold general arm of {@link #applyWord}: the adopt tail verbatim. */
  private Object applyWordGeneral(long w, int left, Info eff) {
    int nw = Apply.wordCountOf(this);
    long[] grown = new long[nw + 1];
    Apply.copyWordsInto(this, grown, 0);
    grown[nw] = w;
    // The reference lane is immutable and unchanged by a word apply: share
    // it instead of cloning (post-seal PAP payloads are never mutated).
    Object[] keepRefs = snapshotRefs();
    // W10-2: lane-only prefixes reuse the canonical layout (zero byte[]
    // allocation for total <= 8); exotic external prefixes copy verbatim.
    // W289: tableswitch lane/rep/info readers, no virtual dispatch.
    byte[] nr = concatReps(Apply.argRepsOf(this), 0, 1);
    return adopt(Apply.infoOf(this), eff, grown, keepRefs, nr, left);
  }

  /**
   * Capture one more reference argument. Same saturation rule as
   * {@link #applyWord}.
   */
  public Object applyRef(Object r) {
    if (arityLeft <= 0) {
      throw alreadySaturated();
    }
    int left = arityLeft - 1;
    // The word lane is immutable and unchanged by a reference apply: share
    // it instead of cloning (post-seal PAP payloads are never mutated).
    // Wave 34AJ: resolve once (see applyWord).
    Info eff = resolvedFun();
    if (left == 0) {
      long[] keepWords = snapshotWords();
      int nr = Apply.refCountOf(this);
      Object[] grown = new Object[nr + 1];
      Apply.copyRefsInto(this, grown, 0);
      grown[nr] = r;
      return new Saturated(eff, keepWords, grown);
    }
    // Slot-12: flat-to-flat steps build field-to-field (see Note [Slot-12
    // Flat Undersaturated Extension]); wider or exotic captures ride the
    // general adopt path below.
    Pap flat = extendRefFlat(r, left, eff);
    if (flat != null) {
      return flat;
    }
    // W294: wide/exotic flat-miss tail rides the cold twin below.
    return applyRefGeneral(r, left, eff);
  }

  /** W294 cold general arm of {@link #applyRef}: the adopt tail verbatim. */
  private Object applyRefGeneral(Object r, int left, Info eff) {
    long[] keepWords = snapshotWords();
    int nr = Apply.refCountOf(this);
    Object[] grown = new Object[nr + 1];
    Apply.copyRefsInto(this, grown, 0);
    grown[nr] = r;
    // W10-2: see applyWord for the canonical-layout sharing.
    // W289: tableswitch lane/rep/info readers, no virtual dispatch.
    byte[] nreps = concatReps(Apply.argRepsOf(this), 1, 1);
    return adopt(Apply.infoOf(this), eff, keepWords, grown, nreps, left);
  }

  /**
   * Deliver one void actual (ADR 0018 §1, the {@code stg_ap_v} analogue at the
   * PAP level). Decrements {@link #arityLeft} by exactly one and consumes no
   * payload; entering at 0. Payload arrays stay lane-only.
   */
  public Object applyVoid() {
    if (arityLeft <= 0) {
      throw alreadySaturated();
    }
    int left = arityLeft - 1;
    // Wave 34AJ: resolve once (see applyWord).
    Info eff = resolvedFun();
    if (left == 0) {
      // A void apply changes no payload lane: share every array instead of
      // cloning (post-seal PAP payloads are never mutated). Flat sources
      // materialize (no backing array exists); empty lanes share the singleton.
      return new Saturated(eff, snapshotWords(), snapshotRefs());
    }
    // Slot-12: flat voids rebuild the same shape field-to-field (see Note
    // [Slot-12 Flat Undersaturated Extension]) instead of materializing
    // lane arrays the general path then discards.
    Pap flat = extendVoidFlat(left, eff);
    if (flat != null) {
      return flat;
    }
    // A void apply changes no payload lane: share every array instead of
    // cloning (post-seal PAP payloads are never mutated). Flat sources
    // materialize (no backing array exists); empty lanes share the singleton.
    long[] keepWords = snapshotWords();
    Object[] keepRefs = snapshotRefs();
    byte[] reps0 = Apply.argRepsOf(this);
    byte[] sharedReps = reps0.length == 0 ? EMPTY_REPS : reps0;
    return adopt(Apply.infoOf(this), eff, keepWords, keepRefs, sharedReps, left);
  }

  /** Install saturated arguments onto {@code f} and set {@code f.next}. */
  public static int enter(Fiber f, Saturated sat) {
    long[] w = sat.words();
    Object[] r = sat.refs();
    if (w.length > Abi.REGISTER_CAPACITY || r.length > Abi.REGISTER_CAPACITY) {
      return saturationCapacityFault(f);
    }
    if (w.length > 0) {
      System.arraycopy(w, 0, f.w, 0, w.length);
    }
    if (r.length > 0) {
      System.arraycopy(r, 0, f.r, 0, r.length);
    }
    if (FAST_RUNTIME && !f.checking) {
      if (r.length == 0) {
        f.r[0] = null;
      }
    } else {
      Arrays.fill(f.w, w.length, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, r.length, Abi.REGISTER_CAPACITY, null);
    }
    // Wave 34AJ: a Saturated package built pre-materialization still carries
    // the proxy; resolve at enter so the fiber runs the real entry directly.
    f.next = Linker.resolvedImportTarget(sat.fun());
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  /*
   * Note [Pap Saturated-Enter Devirtualization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The three saturated single-argument enter paths below used to read the
   * capture image through the virtual wordCount()/refCount()/
   * copyWordsInto()/copyRefsInto() accessors: one megamorphic call site per
   * lane across the ten sealed Pap subclasses, past the C2
   * TypeProfileWidth=2 cliff on the hot ApplyFrame.run/enterSaturated tail
   * (JFR: enterWithRef ~3.4% in the exception-catch-unwind profile). They
   * now read Apply.wordCountOf/Apply.refCountOf (the same sealed-shapeTag
   * tableswitch the six Closure saturating arms and the saturating-drain
   * entry already use for their devirtualized counts) and install the captured
   * lanes through the shared installCaptures jump table, so every flat
   * shape installs from final fields with zero virtual dispatch while the
   * array-backed arm keeps the exact same bulk copy via
   * installCapturesSlow. Preserved exactly: install order (captures, then
   * the new argument), the over-capacity fault, lane clearing
   * (FAST_RUNTIME/checking parity), the f.next upgrade via resolvedFun,
   * and the fuel debit/YIELD. Same values and the same (absence of)
   * exceptions on every reachable shape: the tableswitch defaults ride the
   * virtual path for forward compatibility, and no live Haskell state sits
   * in Java locals across the install (INV-STACK-001/002/003: straight-line
   * field/array stores, then f.next is set, then the status returns).
   */
  static int enterWithWord(Fiber f, Pap pap, long w) {
    // See Note [Pap Saturated-Enter Devirtualization]: sealed-shapeTag
    // counts plus the shared installCaptures jump table, no virtual dispatch.
    // See Note [B2 Single-Pass Saturation]: one shared tableswitch pair per
    // saturating apply; the Known entry below reuses it.
    return enterWithWordKnown(
        f, pap, w, Apply.wordCountOf(pap), Apply.refCountOf(pap), pap.resolvedFun());
  }

  /*
   * Note [B2 Single-Pass Saturation]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * A saturating single-argument apply used to read the capture image three
   * times: the caller ({@link Pap#apply1W}, {@link ApplyBootstrap#fastWord}
   * and friends) read the sealed-{@code shapeTag} counts for its own lane
   * check, then the speculative direct probe re-read them, then the
   * hidden-class hook re-read them, then the register tail re-read them —
   * four {@code tableswitch} pairs plus up to three {@code resolvedFun}
   * upgrades per saturated argument. Every re-read is pure (flat fields or
   * array lengths; the upgrade is idempotent and stores the same immutable
   * entry), and no safe point, VarHandle ordering, or black-hole state sits
   * between the reads (INV-STACK-001/002/003, INV-RTS-001/004 unchanged), so
   * the first read on each path is exact for the whole saturating step.
   * The saturating tails below therefore read {@code (cw, cr)} and the real
   * entry once and lend them to the {@code *Known} probes, which never
   * re-read: same values, same faults, same install order, same clearing,
   * same fuel/YIELD, one tableswitch pair and one upgrade per step. The
   * two-argument register tails take the same single-read shape through the
   * shared {@link #installCapturesInto} jump table instead of two virtual
   * lane copies.
   */
  static int enterWithWordKnown(Fiber f, Pap pap, long w, int cw, int cr, Info eff) {
    // See Note [Pap Saturated-Enter Devirtualization]: sealed-shapeTag
    // counts plus the shared installCaptures jump table, no virtual dispatch.
    // See Note [B2 Single-Pass Saturation]: lent (cw, cr, eff), no re-read.
    int nw = cw;
    int rLen = cr;
    int wLen = nw + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return saturationCapacityFault(f);
    }
    pap.installCaptures(f);
    f.w[nw] = w;
    if (FAST_RUNTIME && !f.checking) {
      if (rLen == 0) {
        f.r[0] = null;
      }
    } else {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    // Wave 34AJ: enter the lent real entry (stale proxies upgrade once in
    // the caller, exactly as the inline resolvedFun() did here before).
    f.next = eff;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  static int enterWithRef(Fiber f, Pap pap, Object arg) {
    // See Note [Pap Saturated-Enter Devirtualization]: sealed-shapeTag
    // counts plus the shared installCaptures jump table, no virtual dispatch.
    // See Note [B2 Single-Pass Saturation]: one shared tableswitch pair per
    // saturating apply; the Known entry below reuses it.
    return enterWithRefKnown(
        f, pap, arg, Apply.wordCountOf(pap), Apply.refCountOf(pap), pap.resolvedFun());
  }

  static int enterWithRefKnown(Fiber f, Pap pap, Object arg, int cw, int cr, Info eff) {
    // See Note [Pap Saturated-Enter Devirtualization]: sealed-shapeTag
    // counts plus the shared installCaptures jump table, no virtual dispatch.
    // See Note [B2 Single-Pass Saturation]: lent (cw, cr, eff), no re-read.
    int wLen = cw;
    int nr = cr;
    int rLen = nr + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return saturationCapacityFault(f);
    }
    pap.installCaptures(f);
    f.r[nr] = arg;
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    // Wave 34AJ: enter the lent real entry (see enterWithWordKnown).
    f.next = eff;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  static int enterWithVoid(Fiber f, Pap pap) {
    // See Note [Pap Saturated-Enter Devirtualization]: sealed-shapeTag
    // counts plus the shared installCaptures jump table, no virtual dispatch.
    // Lane-clearing parity (FAST_RUNTIME / f.checking) and the fuel YIELD
    // below are untouched.
    // See Note [B2 Single-Pass Saturation]: one shared tableswitch pair per
    // saturating apply; the Known entry below reuses it.
    return enterWithVoidKnown(
        f, pap, Apply.wordCountOf(pap), Apply.refCountOf(pap), pap.resolvedFun());
  }

  static int enterWithVoidKnown(Fiber f, Pap pap, int cw, int cr, Info eff) {
    // See Note [Pap Saturated-Enter Devirtualization]: sealed-shapeTag
    // counts plus the shared installCaptures jump table, no virtual dispatch.
    // Lane-clearing parity (FAST_RUNTIME / f.checking) and the fuel YIELD
    // below are untouched.
    // See Note [B2 Single-Pass Saturation]: lent (cw, cr, eff), no re-read.
    int wLen = cw;
    int rLen = cr;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return saturationCapacityFault(f);
    }
    pap.installCaptures(f);
    if (FAST_RUNTIME && !f.checking) {
      if (rLen == 0) {
        f.r[0] = null;
      }
    } else {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    // Wave 34AJ: enter the lent real entry (see enterWithWordKnown).
    f.next = eff;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  static int enterFromStack(Fiber f, Pap pap, int headKind, long headW, Object headR) {
    // W32B-2a: shapeTag-devitalized counts and install (no megamorphic
    // wordCount/refCount/copyWordsInto/copyRefsInto dispatch across the 10
    // sealed Pap subclasses); behavior identical to the virtual calls.
    // W43: the two count switches now read the shared sealed tableswitches
    // (Apply.wordCountOf/refCountOf, See Note [W42 Pap Saturation Fast Path])
    // instead of carrying a second inline copy: one call site each keeps this
    // saturating-drain entry under C2 FreqInlineSize so it inlines into
    // Apply.drainApply on hot higher-order-Pap loops. Same values, same
    // (absence of) exceptions, zero dispatch.
    int wIdx = Apply.wordCountOf(pap);
    int rIdx = Apply.refCountOf(pap);
    Info refFrame = ApplyFrame.ref();
    Info wordFrame = ApplyFrame.word();
    int remaining = pap.arityLeft - 1;
    // W290 exact-capacity guard: the former bound (capture lanes plus the
    // whole arityLeft on BOTH lanes) refused void-heavy saturations whose
    // exact lane image fits REGISTER_CAPACITY (e.g. 259 void frames plus
    // one word head). A read-only pre-scan of the current segment -- the
    // same walk combineDrainedGeneral proves before popping --
    // counts the exact final lanes (head plus one lane per word/ref frame;
    // void and unknown frames take no lane, exactly like the pop loop
    // below). Only an exact overflow, or a run that leaves the segment
    // (a ref frame without its argument slot), refuses with -1 before any
    // pop or install, preserving the caller's legacy single-step fallback
    // and leaving the explicit stack untouched (INV-STACK-001/002/003).
    if (exactImageOverflows(f, headKind, wIdx, rIdx, remaining, refFrame, wordFrame)) {
      return -1;
    }
    pap.installCaptures(f);
    if (headKind == Apply.HEAD_WORD) {
      f.w[wIdx++] = headW;
    } else if (headKind == Apply.HEAD_REF) {
      f.r[rIdx++] = headR;
    }
    for (int i = 0; i < remaining; i++) {
      // W287: peek the frame Info, then one fused pop per lane frame (one
      // causal truncate, both slots nulled) instead of a popR Info discard
      // plus a second popR/popW truncate. The peek casts exactly like the
      // old popped-Info cast (ClassCastException on a corrupt stack), void
      // and unknown frames still discard only the Info slot, and lane order
      // is unchanged (INV-STACK-001/002/003).
      Info top = f.topInfo();
      if (top == refFrame) {
        f.r[rIdx++] = f.popRefFrame();
      } else if (top == wordFrame) {
        f.w[wIdx++] = f.popWordFrame();
      } else {
        f.popR();
      }
    }
    if (rIdx == 0) {
      f.r[0] = null;
    }
    // Wave 34AJ: upgrade a stale proxy Pap so the fiber enters the real entry.
    f.next = pap.resolvedFun();
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  /**
   * W290 cold arm of {@link #enterFromStack}'s exact-capacity guard (see
   * the guard comment there): walks {@code remaining} frames in the
   * current segment top-down without mutating anything and reports
   * whether the exact final lane image (captures plus head plus one lane
   * per word/ref frame) exceeds {@link Abi#REGISTER_CAPACITY}, or the run
   * leaves the segment (a ref frame without its argument slot). Outlined
   * so {@code enterFromStack} keeps its C2 inline budget.
   */
  private static boolean exactImageOverflows(
      Fiber f, int headKind, int wIdx, int rIdx, int remaining, Info refFrame, Info wordFrame) {
    int exactW = wIdx + (headKind == Apply.HEAD_WORD ? 1 : 0);
    int exactR = rIdx + (headKind == Apply.HEAD_REF ? 1 : 0);
    int scanP = f.rsp;
    Object[] scanR = f.rs;
    for (int i = 0; i < remaining; i++) {
      if (scanP < 1) {
        return true;
      }
      Object topScan = scanR[scanP - 1];
      if (topScan == refFrame) {
        if (scanP < 2) {
          return true;
        }
        scanP -= 2;
        exactR++;
      } else if (topScan == wordFrame) {
        scanP -= 1;
        exactW++;
      } else {
        scanP -= 1;
      }
      // W291: lane counts are monotonic in the scan, so an exact overflow
      // is final the moment either lane passes capacity -- stop early.
      if (exactW > Abi.REGISTER_CAPACITY || exactR > Abi.REGISTER_CAPACITY) {
        return true;
      }
    }
    return false;
  }

  // ------------------------------------------------- W28 typed fast-apply

  /**
   * Wave 28 {@link Closure#shapeTag}: the sealed {@code shapeTag} field as an
   * {@code int} for the single flat polymorphic dispatcher. Flat shapes use
   * the {@code TAG_*} constants ({@code C0=0, W1=1, W2=2, R1=3, R2=4,
   * W1R1=5, W1R2=6, W2R1=7, W2R2=8}); array-backed captures map to {@code 9}.
   * Callers switch on {@code this.shapeTag} with one flat {@code tableswitch}
   * instead of fanning out across virtual subclasses, so every {@link Closure}
   * site stays monomorphic within C2 {@code TypeProfileWidth = 2} (the base
   * {@code apply1*}/{@code apply2*} methods below are {@code final} and never
   * overridden).
   */
  @Override
  public int shapeTag() {
    return this.shapeTag;
  }

  /*
   * Note [W42 Pap Saturation Fast Path]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * WO-W42 (Wave 41 follow-up: higher-order-pap:fusion and the NoFib lazy
   * AST workloads saturate PAPs in tight higher-order loops). The six
   * Closure saturating arms below (apply1W/apply1R/apply2WW/apply2RR/
   * apply2WR/apply2RW) must inline cleanly under HotSpot C2 FreqInlineSize
   * (325 B, see HotMethodOutliner#FREQ_INLINE_SIZE): two changes keep them
   * there.
   *
   * (1) Devirtualized lane counts. The arms used to read the capture size
   * through the virtual wordCount()/refCount() accessors: a megamorphic
   * call site across the ten sealed Pap subclasses, past the C2
   * TypeProfileWidth=2 cliff the same way the ISO-05 virtual fan-out was
   * (and the same cliff iso-w41-02 blamed for +11% on thunk-sieve when a
   * third Thunk subclass arrived). They now read Apply.wordCountOf/
   * Apply.refCountOf, the same sealed-shapeTag tableswitch Apply and
   * enterFromStack (W32B-2a) already use: dense tags 0..9 select the
   * constant or the N backing-array length, with the virtual call kept
   * only as the unreachable forward-compatibility default. Same values,
   * same (absence of) exceptions, zero dispatch.
   *
   * (2) Outlined bulk install. installCaptures used to carry the
   * array-backed (TAG_N) bulk-copy default arm inline (336 B total, over
   * the cliff, so C2 could never inline it into the six arms and every
   * saturated apply paid a call). The default arm now lives in the cold
   * installCapturesSlow helper (the same two bulk copies, same order,
   * same lane semantics); every flat shape installs from final fields
   * through the one jump table, at/under the budget.
   *
   * Preserved exactly: install order (captures, then new arguments),
   * f.next upgrade via resolvedFun, fuel debit/YIELD, lane clearing
   * (FAST_RUNTIME/checking parity), over-capacity fault, and the
   * undersaturated drainApply/finishUnder tail.
   * Wave42PapSaturationFastpathCheck pins the budgets, the
   * devirtualization, and the end states.
   *
   * <p>Note [W287 Fused Oversaturation and Drain Frame Traffic]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The four two-argument oversaturation arms ({@code arityLeft == 1}) used
   * to push the surplus frame as a slot push plus a separate continuation
   * push: two dispatches, two checking branches, and two rsp/rhw updates
   * per surplus argument, with a refused special frame able to strand the
   * slot. They now push through {@link Stack#pushRefFrame}/
   * {@link Stack#pushWordFrame} (one branch, one update pair, refusal
   * before any mutation on {@code Fiber}). {@link #enterFromStack} likewise
   * drains each frame with one fused pop (one causal truncate) instead of
   * a discard pop plus a lane pop. Every arm keeps its single upfront
   * {@code reserve} verbatim, so bank-overflow and spilling behaviour,
   * safepoint placement (no safe point inside a push/pop), fuel, and lane
   * order are byte-identical to the paired sequences
   * (INV-STACK-001..005, INV-RTS-002/004 unchanged).
   */

  /**
   * W28 single flat polymorphic capture installer (ISO-05): one
   * {@code tableswitch} on {@code this.shapeTag} selects the unrolled install
   * for flat captures or the bulk array install otherwise. Every arm
   * installs exactly the captured lanes at {@code f.w[0..]}/{@code f.r[0..]}
   * and nothing else; new-argument stores, lane clearing, {@code f.next}
   * and fuel are the caller's saturating contract (mirroring {@link
   * #enterWithWord} and friends exactly). Flat arms read their final fields
   * directly (no virtual dispatch); the array-backed arm bulk-copies.
   * See Note [W42 Pap Saturation Fast Path].
   *
   * <p>W42: the array-backed arm is the cold {@link #installCapturesSlow}
   * helper (out of line, at/under C2 {@code FreqInlineSize} for the hot
   * table); behavior is identical to the inline bulk copy it replaces.
   *
   * <p>W294: each multi-field arm casts once into a local instead of one
   * {@code checkcast} per field read, and the mixed-reps arms of {@link
   * #extendWordFlat}/{@link #extendRefFlat} plus the flat-miss adopt tails
   * of {@link #applyWord}/{@link #applyRef} ride cold twins
   * ({@code extendWordFlatMixed}/{@code extendRefFlatMixed}/
   * {@code applyWordGeneral}/{@code applyRefGeneral}, mirroring {@link
   * #extendVoidFlatMixed}). Same stores, order, reps, and faults; the hot
   * tables drop from the 323B cliff edge so Graal/C2 keep them inlined at
   * saturation sites (See Note [W294 Lane-Table Slimming] in {@link Apply}).
   */
  private void installCaptures(Fiber f) {
    // W294: one cast per arm into a local (was one checkcast per field).
    switch (this.shapeTag) {
      case TAG_C0:
        break;
      case TAG_R1:
        f.r[0] = ((R1) this).r0;
        break;
      case TAG_R2: {
        R2 p = (R2) this;
        f.r[0] = p.r0;
        f.r[1] = p.r1;
        break;
      }
      case TAG_W1:
        f.w[0] = ((W1) this).w0;
        break;
      case TAG_W1R1: {
        W1R1 p = (W1R1) this;
        f.w[0] = p.w0;
        f.r[0] = p.r0;
        break;
      }
      case TAG_W1R2: {
        W1R2 p = (W1R2) this;
        f.w[0] = p.w0;
        f.r[0] = p.r0;
        f.r[1] = p.r1;
        break;
      }
      case TAG_W2: {
        W2 p = (W2) this;
        f.w[0] = p.w0;
        f.w[1] = p.w1;
        break;
      }
      case TAG_W2R1: {
        W2R1 p = (W2R1) this;
        f.w[0] = p.w0;
        f.w[1] = p.w1;
        f.r[0] = p.r0;
        break;
      }
      case TAG_W2R2: {
        W2R2 p = (W2R2) this;
        f.w[0] = p.w0;
        f.w[1] = p.w1;
        f.r[0] = p.r0;
        f.r[1] = p.r1;
        break;
      }
      default:
        installCapturesSlow(f);
        break;
    }
  }

  /**
   * W42 cold bulk installer: the array-backed ({@link #TAG_N}) arm of
   * {@link #installCaptures}, out of line so the hot jump table stays
   * under C2 {@code FreqInlineSize} and inlines into the six saturating
   * arms below. Same two bulk copies, same order, same lane semantics as
   * the inline arm it replaces; cold unless C2 elects to inline it when
   * hot. See Note [W42 Pap Saturation Fast Path].
   */
  private void installCapturesSlow(Fiber f) {
    copyWordsInto(f.w, 0);
    copyRefsInto(f.r, 0);
  }

  /**
   * B2 static twin of {@link #installCaptures} for the two-argument register
   * tails ({@link Apply} {@code enterSaturated*} and {@link ApplyBootstrap}
   * {@code enter*Registers}): one {@code tableswitch} on {@code pap.shapeTag}
   * installs the captured lanes at {@code f.w[0..]}/{@code f.r[0..]} with no
   * megamorphic virtual dispatch, exactly the per-shape stores (and the cold
   * array-backed bulk arm) the instance method performs. See Note [B2
   * Single-Pass Saturation].
   */
  static void installCapturesInto(Pap pap, Fiber f) {
    // W294: one cast per arm into a local (was one checkcast per field).
    switch (pap.shapeTag) {
      case TAG_C0:
        break;
      case TAG_R1:
        f.r[0] = ((R1) pap).r0;
        break;
      case TAG_R2: {
        R2 p = (R2) pap;
        f.r[0] = p.r0;
        f.r[1] = p.r1;
        break;
      }
      case TAG_W1:
        f.w[0] = ((W1) pap).w0;
        break;
      case TAG_W1R1: {
        W1R1 p = (W1R1) pap;
        f.w[0] = p.w0;
        f.r[0] = p.r0;
        break;
      }
      case TAG_W1R2: {
        W1R2 p = (W1R2) pap;
        f.w[0] = p.w0;
        f.r[0] = p.r0;
        f.r[1] = p.r1;
        break;
      }
      case TAG_W2: {
        W2 p = (W2) pap;
        f.w[0] = p.w0;
        f.w[1] = p.w1;
        break;
      }
      case TAG_W2R1: {
        W2R1 p = (W2R1) pap;
        f.w[0] = p.w0;
        f.w[1] = p.w1;
        f.r[0] = p.r0;
        break;
      }
      case TAG_W2R2: {
        W2R2 p = (W2R2) pap;
        f.w[0] = p.w0;
        f.w[1] = p.w1;
        f.r[0] = p.r0;
        f.r[1] = p.r1;
        break;
      }
      default:
        pap.installCapturesSlow(f);
        break;
    }
  }

  /**
   * W28 {@link Closure#apply1W}: one word-lane argument. Saturates exactly
   * like {@link Apply#applyWord} on a {@link Pap} target ({@code $direct},
   * hidden-class specialization, then register install); undersaturates to a
   * larger {@link Pap} in {@code f.r[0]} with {@link Abi#RETURN}.
   */
  @Override
  public final int apply1W(Fiber f, long w) {
    if (arityLeft == 1) {
      // W42: sealed-shapeTag counts, no megamorphic dispatch.
      // See Note [W42 Pap Saturation Fast Path].
      // See Note [B2 Single-Pass Saturation]: one tableswitch pair and one
      // upgrade per saturating step, lent to every probe below.
      int cw = Apply.wordCountOf(this);
      int cr = Apply.refCountOf(this);
      // W291: exact-capacity fault BEFORE speculation. An over-capacity
      // image provably declines both probes (direct shapes cap at 3 lanes;
      // the specializer declines above REGISTER_CAPACITY), so the fault
      // the register tail would return is exact here -- same helper, same
      // text, no fuel debit, no profiler observation on a faulting path.
      if (cw + 1 > Abi.REGISTER_CAPACITY || cr > Abi.REGISTER_CAPACITY) {
        return saturationCapacityFault(f);
      }
      boolean gateOpen = Apply.directGateOpen(f);
      Info eff = resolvedFun();
      int direct = Apply.tryDirectWordKnown(f, this, w, cw, cr, eff, gateOpen);
      if (direct != Integer.MIN_VALUE) {
        return direct;
      }
      int specialized = PapSpecializer.tryEnterWordKnown(f, this, w, cw, cr);
      if (specialized != Integer.MIN_VALUE) {
        return specialized;
      }
      return enterWithWordKnown(f, this, w, cw, cr, eff);
    }
    int drained = Apply.drainApply(f, this, Apply.HEAD_WORD, w, null);
    if (drained >= 0) {
      return drained;
    }
    return finishUnder(f, applyWord(w));
  }

  /**
   * W28 {@link Closure#apply1R}: one reference-lane argument. Saturates
   * exactly like {@link Apply#applyRef} on a {@link Pap} target;
   * undersaturates to a larger {@link Pap} in {@code f.r[0]} with {@link
   * Abi#RETURN}.
   */
  @Override
  public final int apply1R(Fiber f, Object r) {
    if (arityLeft == 1) {
      // W42: sealed-shapeTag counts, no megamorphic dispatch.
      // See Note [W42 Pap Saturation Fast Path].
      // See Note [B2 Single-Pass Saturation]: one tableswitch pair and one
      // upgrade per saturating step, lent to every probe below.
      int cw = Apply.wordCountOf(this);
      int cr = Apply.refCountOf(this);
      // W291: exact-capacity fault before speculation (see apply1W).
      if (cw > Abi.REGISTER_CAPACITY || cr + 1 > Abi.REGISTER_CAPACITY) {
        return saturationCapacityFault(f);
      }
      boolean gateOpen = Apply.directGateOpen(f);
      Info eff = resolvedFun();
      int direct = Apply.tryDirectRefKnown(f, this, r, cw, cr, eff, gateOpen);
      if (direct != Integer.MIN_VALUE) {
        return direct;
      }
      int specialized = PapSpecializer.tryEnterRefKnown(f, this, r, cw, cr);
      if (specialized != Integer.MIN_VALUE) {
        return specialized;
      }
      return enterWithRefKnown(f, this, r, cw, cr, eff);
    }
    int drained = Apply.drainApply(f, this, Apply.HEAD_REF, 0L, r);
    if (drained >= 0) {
      return drained;
    }
    return finishUnder(f, applyRef(r));
  }

  /**
   * W28 {@link Closure#apply2WW}: two word-lane arguments. Exact-arity
   * saturation installs both and enters; one outstanding argument pushes
   * the second frame and enters with the head (the {@link Apply#applyWW}
   * over-application protocol); wider undersaturation builds one combined
   * {@link Pap} with {@link Abi#RETURN}.
   */
  @Override
  public final int apply2WW(Fiber f, long w0, long w1) {
    if (arityLeft == 2) {
      // W290: the one saturation cascade lives in Apply.enterSaturated*
      // (direct probe, hidden-class specialization, register install);
      // this arm no longer carries a second copy of it.
      return Apply.enterSaturatedWW(f, this, w0, w1);
    }
    if (arityLeft == 1) {
      if (!f.reserve(1, 1)) {
        return f.reserveFailed();
      }
      // W287: one fused frame push (one checking branch, one rsp/rhw
      // update, one framesPushed increment) replaces the pushW +
      // pushContinuation pair; the upfront reserve above is unchanged, so
      // the overflow guarantee is identical (See the W287 note below).
      f.pushWordFrame(w1, ApplyFrame.word());
      return Pap.enterWithWord(f, this, w0);
    }
    return finishUnder(f, Apply.papExtendWW(this, w0, w1));
  }

  /**
   * W28 {@link Closure#apply2RR}: two reference-lane arguments. Saturation,
   * over-application and combined undersaturation mirror {@link
   * Apply#applyRR} exactly.
   */
  @Override
  public final int apply2RR(Fiber f, Object r0, Object r1) {
    if (arityLeft == 2) {
      // W290: the one saturation cascade lives in Apply.enterSaturated*
      // (direct probe, hidden-class specialization, register install);
      // this arm no longer carries a second copy of it.
      return Apply.enterSaturatedRR(f, this, r0, r1);
    }
    if (arityLeft == 1) {
      if (!f.reserve(0, 2)) {
        return f.reserveFailed();
      }
      // W287: fused frame push (see apply2WW above).
      f.pushRefFrame(r1, ApplyFrame.ref());
      return Pap.enterWithRef(f, this, r0);
    }
    return finishUnder(f, Apply.papExtendRR(this, r0, r1));
  }

  /**
   * W28 {@link Closure#apply2WR}: word then reference. Saturation,
   * over-application and combined undersaturation mirror {@link
   * Apply#applyWR} exactly.
   */
  @Override
  public final int apply2WR(Fiber f, long w0, Object r1) {
    if (arityLeft == 2) {
      // W290: the one saturation cascade lives in Apply.enterSaturated*
      // (direct probe, hidden-class specialization, register install);
      // this arm no longer carries a second copy of it.
      return Apply.enterSaturatedWR(f, this, w0, r1);
    }
    if (arityLeft == 1) {
      if (!f.reserve(0, 2)) {
        return f.reserveFailed();
      }
      // W287: fused frame push (see apply2WW above).
      f.pushRefFrame(r1, ApplyFrame.ref());
      return Pap.enterWithWord(f, this, w0);
    }
    return finishUnder(f, Apply.papExtendWR(this, w0, r1));
  }

  /**
   * W28 {@link Closure#apply2RW}: reference then word. Saturation,
   * over-application and combined undersaturation mirror {@link
   * Apply#applyRW} exactly.
   */
  @Override
  public final int apply2RW(Fiber f, Object r0, long w1) {
    if (arityLeft == 2) {
      // W290: the one saturation cascade lives in Apply.enterSaturated*
      // (direct probe, hidden-class specialization, register install);
      // this arm no longer carries a second copy of it.
      return Apply.enterSaturatedRW(f, this, r0, w1);
    }
    if (arityLeft == 1) {
      if (!f.reserve(1, 1)) {
        return f.reserveFailed();
      }
      // W287: fused frame push (see apply2WW above).
      f.pushWordFrame(w1, ApplyFrame.word());
      return Pap.enterWithRef(f, this, r0);
    }
    return finishUnder(f, Apply.papExtendRW(this, r0, w1));
  }

  /**
   * W28 undersaturation tail: a larger {@link Pap} lands in {@code f.r[0]}
   * with {@link Abi#RETURN}; a {@link Saturated} package (defensive: the
   * callers above only route here with {@code arityLeft} above the supplied
   * count) enters. Mirrors {@link Apply}'s private finish exactly.
   */
  private static int finishUnder(Fiber f, Object result) {
    if (result instanceof Pap pap) {
      f.r[0] = pap;
      return Abi.RETURN;
    }
    if (result instanceof Pap.Saturated sat) {
      return Pap.enter(f, sat);
    }
    return finishUnderFailure(f, result);
  }

  /**
   * Retired under void arity (ADR 0018 §1, R-7): no PAP has {@code arityLeft ==
   * 0}, so this always faults. Callers use {@link Apply#applyVoid} instead.
   */
  public static int enterSaturated(Fiber f, Pap pap) {
    return f.fault("enterSaturated retired under void arity (ADR 0018); use Apply.applyVoid");
  }
}
