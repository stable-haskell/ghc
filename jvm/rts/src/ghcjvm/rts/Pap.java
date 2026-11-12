// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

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
 * <p>{@link #fun} is the {@link Info} of the function being applied; {@link
 * #words} and {@link #refs} hold already-captured arguments in lane order with
 * representations in {@link #argReps}. {@link #arityLeft} is how many further
 * arguments are required before the function can enter.
 *
 * <p>Generic apply: when more arguments arrive, either build a larger PAP or,
 * when saturated, install captured arguments onto a {@link Fiber} and enter
 * {@link #fun}. Oversaturation leaves surplus args for a later APPLY frame
 * (installed by the caller / codegen).
 */
public final class Pap {
  /** Descriptor; kind {@link Abi#PAP}. */
  public final Info info;
  /** The function entry ({@link Info} of kind {@link Abi#FUNCTION}). */
  public final Info fun;
  /** Captured word-lane arguments. */
  public final long[] words;
  /** Captured reference-lane arguments. */
  public final Object[] refs;
  /** Representation of each captured argument, in order. */
  public final byte[] argReps;
  /** Arguments still required before {@link #fun} can enter. */
  public final int arityLeft;

  public Pap(Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    this(info, fun, words, refs, argReps, arityLeft, true);
  }

  /**
   * Construct a PAP over caller-owned env arrays whose <em>elements</em> may
   * still be filled before the PAP escapes (recursive escaping local fun
   * values). The array <em>references</em> are final; only slots are written.
   * Callers must complete every {@code aastore}/{@code lastore}/{@code
   * bastore} and then {@link #seal()} before publishing the PAP beyond the
   * constructing carrier. Generated code is the only intended caller
   * (Loader allowlist is class-granular — IF-10b); hand-written RTS code
   * should prefer the cloning constructor.
   */
  public static Pap unsafeSharingEnv(
      Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    return new Pap(info, fun, words, refs, argReps, arityLeft, false);
  }

  /**
   * Release fence after the last env-element store of a recursive PAP group
   * (ADR 0013 amendment proposal). Makes prior stores visible to a carrier
   * that subsequently synchronizes-with this fence.
   */
  public static void seal() {
    VarHandle.releaseFence();
  }

  private Pap(
      Info info,
      Info fun,
      long[] words,
      Object[] refs,
      byte[] argReps,
      int arityLeft,
      boolean cloneArrays) {
    if (info == null || info.kind != Abi.PAP) {
      throw new IllegalArgumentException("PAP requires a PAP Info");
    }
    if (fun == null || fun.kind != Abi.FUNCTION || arityLeft < 1) {
      throw new IllegalArgumentException("PAP fun must be a FUNCTION Info with arityLeft >= 1 (ADR 0018 R-7)");
    }
    if (argReps == null || words == null || refs == null) {
      throw new IllegalArgumentException("PAP requires non-null env arrays");
    }
    if (argReps.length != words.length + refs.length) {
      throw new IllegalArgumentException("argReps length must equal words+refs");
    }
    this.info = info;
    this.fun = fun;
    this.words = cloneArrays ? words.clone() : words;
    this.refs = cloneArrays ? refs.clone() : refs;
    this.argReps = cloneArrays ? argReps.clone() : argReps;
    this.arityLeft = arityLeft;
  }

  static final long[] EMPTY_WORDS = new long[0];
  static final Object[] EMPTY_REFS = new Object[0];
  static final byte[] EMPTY_REPS = new byte[0];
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
   * applyRR/RW/WR/WW} undersaturation paths). Same validation as the public
   * constructors but stores the arrays by reference instead of cloning them
   * a second time. Callers must not retain or mutate the arrays afterwards;
   * post-construction PAP payloads are never mutated. The public
   * constructors keep their defensive clones for external callers.
   */
  static Pap adopt(
      Info info, Info fun, long[] words, Object[] refs, byte[] argReps, int arityLeft) {
    return new Pap(info, fun, words, refs, argReps, arityLeft, false);
  }

  /**
   * A function value: a PAP with no captured arguments and {@code arityLeft}
   * equal to the function's formal arity (RepArity, voids included — ADR 0018
   * §1). Faults on formal arity 0 ("entered, never a value", R-7).
   */
  public static Pap ofFunction(Info fun) {
    if (fun == null || fun.kind != Abi.FUNCTION) {
      throw new IllegalArgumentException("ofFunction requires a FUNCTION Info");
    }
    if (fun.formalArity < 1) {
      throw new IllegalArgumentException(
          "ofFunction requires formal arity >= 1 (formal 0 is entered, never a value): " + fun.name);
    }
    Pap cached = fun.cachedFunctionPap;
    if (cached != null) {
      return cached;
    }
    Pap created =
        new Pap(
            descriptor(fun.name + "/pap"),
            fun,
            EMPTY_WORDS,
            EMPTY_REFS,
            EMPTY_REPS,
            fun.formalArity,
            false);
    fun.cachedFunctionPap = created;
    return created;
  }

  /**
   * Result of a saturating apply: the entry to run and the full argument
   * vectors to install on the fiber before continuing.
   */
  public record Saturated(Info fun, long[] words, Object[] refs) {}

  /**
   * Capture one more word argument. When {@link #arityLeft} becomes 0, returns
   * a {@link Saturated} package; otherwise returns a new PAP.
   */
  public Object applyWord(long w) {
    if (arityLeft <= 0) {
      throw new IllegalStateException("PAP is already saturated");
    }
    long[] nw = new long[words.length + 1];
    System.arraycopy(words, 0, nw, 0, words.length);
    nw[words.length] = w;
    int left = arityLeft - 1;
    // The reference lane is immutable and unchanged by a word apply: share
    // it instead of cloning (post-seal PAP payloads are never mutated).
    Object[] sharedRefs = refs.length == 0 ? EMPTY_REFS : refs;
    if (left == 0) {
      return new Saturated(fun, nw, sharedRefs);
    }
    byte[] nr = new byte[argReps.length + 1];
    System.arraycopy(argReps, 0, nr, 0, argReps.length);
    nr[argReps.length] = Abi.REP_INT;
    return new Pap(info, fun, nw, sharedRefs, nr, left, false);
  }

  /**
   * Capture one more reference argument. Same saturation rule as
   * {@link #applyWord}.
   */
  public Object applyRef(Object r) {
    if (arityLeft <= 0) {
      throw new IllegalStateException("PAP is already saturated");
    }
    Object[] nrefs = new Object[refs.length + 1];
    System.arraycopy(refs, 0, nrefs, 0, refs.length);
    nrefs[refs.length] = r;
    int left = arityLeft - 1;
    // The word lane is immutable and unchanged by a reference apply: share
    // it instead of cloning (post-seal PAP payloads are never mutated).
    long[] sharedWords = words.length == 0 ? EMPTY_WORDS : words;
    if (left == 0) {
      return new Saturated(fun, sharedWords, nrefs);
    }
    byte[] nr = new byte[argReps.length + 1];
    System.arraycopy(argReps, 0, nr, 0, argReps.length);
    nr[argReps.length] = Abi.REP_REF;
    return new Pap(info, fun, sharedWords, nrefs, nr, left, false);
  }

  /**
   * Deliver one void actual (ADR 0018 §1, the {@code stg_ap_v} analogue at the
   * PAP level). Decrements {@link #arityLeft} by exactly one and consumes no
   * payload; entering at 0. Payload arrays stay lane-only.
   */
  public Object applyVoid() {
    if (arityLeft <= 0) {
      throw new IllegalStateException("PAP is already saturated");
    }
    int left = arityLeft - 1;
    // A void apply changes no payload lane: share every array instead of
    // cloning (post-seal PAP payloads are never mutated).
    long[] sharedWords = words.length == 0 ? EMPTY_WORDS : words;
    Object[] sharedRefs = refs.length == 0 ? EMPTY_REFS : refs;
    if (left == 0) {
      return new Saturated(fun, sharedWords, sharedRefs);
    }
    byte[] sharedReps = argReps.length == 0 ? EMPTY_REPS : argReps;
    return new Pap(info, fun, sharedWords, sharedRefs, sharedReps, left, false);
  }

  /** Install saturated arguments onto {@code f} and set {@code f.next}. */
  public static int enter(Fiber f, Saturated sat) {
    long[] w = sat.words();
    Object[] r = sat.refs();
    if (w.length > Abi.REGISTER_CAPACITY || r.length > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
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
    f.next = sat.fun();
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  static int enterWithWord(Fiber f, Pap pap, long w) {
    long[] pw = pap.words;
    Object[] pr = pap.refs;
    int wLen = pw.length + 1;
    int rLen = pr.length;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    if (pw.length > 0) {
      System.arraycopy(pw, 0, f.w, 0, pw.length);
    }
    f.w[pw.length] = w;
    if (rLen > 0) {
      System.arraycopy(pr, 0, f.r, 0, rLen);
    }
    if (FAST_RUNTIME && !f.checking) {
      if (rLen == 0) {
        f.r[0] = null;
      }
    } else {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = pap.fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  static int enterWithRef(Fiber f, Pap pap, Object arg) {
    long[] pw = pap.words;
    Object[] pr = pap.refs;
    int wLen = pw.length;
    int rLen = pr.length + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    if (wLen > 0) {
      System.arraycopy(pw, 0, f.w, 0, wLen);
    }
    if (pr.length > 0) {
      System.arraycopy(pr, 0, f.r, 0, pr.length);
    }
    f.r[pr.length] = arg;
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = pap.fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  static int enterWithVoid(Fiber f, Pap pap) {
    long[] pw = pap.words;
    Object[] pr = pap.refs;
    int wLen = pw.length;
    int rLen = pr.length;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    if (wLen > 0) {
      System.arraycopy(pw, 0, f.w, 0, wLen);
    }
    if (rLen > 0) {
      System.arraycopy(pr, 0, f.r, 0, rLen);
    }
    if (FAST_RUNTIME && !f.checking) {
      if (rLen == 0) {
        f.r[0] = null;
      }
    } else {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = pap.fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  static int enterFromStack(Fiber f, Pap pap, int headKind, long headW, Object headR) {
    long[] pw = pap.words;
    Object[] pr = pap.refs;
    int wIdx = pw.length;
    int rIdx = pr.length;
    if (wIdx + pap.arityLeft > Abi.REGISTER_CAPACITY || rIdx + pap.arityLeft > Abi.REGISTER_CAPACITY) {
      return -1;
    }
    if (wIdx > 0) {
      System.arraycopy(pw, 0, f.w, 0, wIdx);
    }
    if (rIdx > 0) {
      System.arraycopy(pr, 0, f.r, 0, rIdx);
    }
    if (headKind == 0) {
      f.w[wIdx++] = headW;
    } else if (headKind == 1) {
      f.r[rIdx++] = headR;
    }
    Info refFrame = ApplyFrame.ref();
    Info wordFrame = ApplyFrame.word();
    int remaining = pap.arityLeft - 1;
    for (int i = 0; i < remaining; i++) {
      Info top = f.topInfo();
      f.popR();
      if (top == refFrame) {
        f.r[rIdx++] = f.popR();
      } else if (top == wordFrame) {
        f.w[wIdx++] = f.popW();
      }
    }
    if (rIdx == 0) {
      f.r[0] = null;
    }
    f.next = pap.fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  /**
   * Retired under void arity (ADR 0018 §1, R-7): no PAP has {@code arityLeft ==
   * 0}, so this always faults. Callers use {@link Apply#applyVoid} instead.
   */
  public static int enterSaturated(Fiber f, Pap pap) {
    return f.fault("enterSaturated retired under void arity (ADR 0018); use Apply.applyVoid");
  }
}
