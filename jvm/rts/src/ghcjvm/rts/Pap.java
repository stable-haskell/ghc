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
      throw new IllegalArgumentException("canonicalReps len out of range 0..8: " + len);
    }
    if (bitmask < 0 || (bitmask >>> len) != 0) {
      throw new IllegalArgumentException(
          "canonicalReps bitmask out of range for len " + len + ": " + bitmask);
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
      throw new IllegalArgumentException(
          "concatReps suffixLen out of range 0..8: " + suffixLen);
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
   * W11-0 seam: read the captured lanes through methods instead of the
   * {@link #words}/{@link #refs} fields. Backed by the arrays today; W11-5
   * switches the storage to flat fields behind these exact methods. The
   * fields stay public because recursive {@code unsafeSharingEnv} groups
   * still share them.
   */
  public int wordCount() {
    return words.length;
  }

  /** W11-0 seam: captured word-lane argument at {@code index}. */
  public long wordAt(int index) {
    return words[index];
  }

  /** W11-0 seam: number of captured reference-lane arguments. */
  public int refCount() {
    return refs.length;
  }

  /** W11-0 seam: captured reference-lane argument at {@code index}. */
  public Object refAt(int index) {
    return refs[index];
  }

  /** W11-0 seam: bulk copy of the captured word lane into {@code dst}. */
  public void copyWordsInto(long[] dst, int dstPos) {
    if (words.length > 0) {
      System.arraycopy(words, 0, dst, dstPos, words.length);
    }
  }

  /** W11-0 seam: bulk copy of the captured reference lane into {@code dst}. */
  public void copyRefsInto(Object[] dst, int dstPos) {
    if (refs.length > 0) {
      System.arraycopy(refs, 0, dst, dstPos, refs.length);
    }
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
   * W11-0 seam: a PAP with no captured arguments ({@code arityLeft} formals
   * left). Delegates to {@link #adopt} with the shared empty arrays; W11-5
   * switches the body to zero-array flat storage.
   */
  public static Pap of0(Info info, Info fun, int arityLeft) {
    checkSmallCapture(info, fun, EMPTY_REPS, arityLeft, 0);
    return adopt(info, fun, EMPTY_WORDS, EMPTY_REFS, EMPTY_REPS, arityLeft);
  }

  /**
   * W11-0 seam: one captured word. {@code argReps} is stored by reference
   * (never mutated or cloned): pass an immutable template such as {@link
   * #canonicalReps}. W11-5 switches the body to flat storage.
   */
  public static Pap ofW1(Info info, Info fun, long w0, byte[] argReps, int arityLeft) {
    checkSmallCapture(info, fun, argReps, arityLeft, 1);
    return adopt(info, fun, new long[] {w0}, EMPTY_REFS, argReps, arityLeft);
  }

  /** W11-0 seam: two captured words; see {@link #ofW1}. */
  public static Pap ofW2(
      Info info, Info fun, long w0, long w1, byte[] argReps, int arityLeft) {
    checkSmallCapture(info, fun, argReps, arityLeft, 2);
    return adopt(info, fun, new long[] {w0, w1}, EMPTY_REFS, argReps, arityLeft);
  }

  /** W11-0 seam: one captured reference; see {@link #ofW1}. */
  public static Pap ofR1(Info info, Info fun, Object r0, byte[] argReps, int arityLeft) {
    checkSmallCapture(info, fun, argReps, arityLeft, 1);
    return adopt(info, fun, EMPTY_WORDS, new Object[] {r0}, argReps, arityLeft);
  }

  /** W11-0 seam: two captured references; see {@link #ofW1}. */
  public static Pap ofR2(
      Info info, Info fun, Object r0, Object r1, byte[] argReps, int arityLeft) {
    checkSmallCapture(info, fun, argReps, arityLeft, 2);
    return adopt(info, fun, EMPTY_WORDS, new Object[] {r0, r1}, argReps, arityLeft);
  }

  /** W11-0 seam: one captured word plus one reference; see {@link #ofW1}. */
  public static Pap ofW1R1(
      Info info, Info fun, long w0, Object r0, byte[] argReps, int arityLeft) {
    checkSmallCapture(info, fun, argReps, arityLeft, 2);
    return adopt(info, fun, new long[] {w0}, new Object[] {r0}, argReps, arityLeft);
  }

  /** W11-0 seam: one captured word plus two references; see {@link #ofW1}. */
  public static Pap ofW1R2(
      Info info, Info fun, long w0, Object r0, Object r1, byte[] argReps, int arityLeft) {
    checkSmallCapture(info, fun, argReps, arityLeft, 3);
    return adopt(info, fun, new long[] {w0}, new Object[] {r0, r1}, argReps, arityLeft);
  }

  /** W11-0 seam: two captured words plus one reference; see {@link #ofW1}. */
  public static Pap ofW2R1(
      Info info, Info fun, long w0, long w1, Object r0, byte[] argReps, int arityLeft) {
    checkSmallCapture(info, fun, argReps, arityLeft, 3);
    return adopt(info, fun, new long[] {w0, w1}, new Object[] {r0}, argReps, arityLeft);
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
    checkSmallCapture(info, fun, argReps, arityLeft, 4);
    return adopt(
        info, fun, new long[] {w0, w1}, new Object[] {r0, r1}, argReps, arityLeft);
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
    // W10-2: volatile hit read (acquire-or-stronger) with safe publication
    // via the volatile release below. Benign creation race: equal immutable
    // PAPs, last write wins.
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
    // W10-2: lane-only prefixes reuse the canonical layout (zero byte[]
    // allocation for total <= 8); exotic external prefixes copy verbatim.
    byte[] nr = concatReps(argReps, 0, 1);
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
    // W10-2: see applyWord for the canonical-layout sharing.
    byte[] nr = concatReps(argReps, 1, 1);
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
    // W10-2: unrolled small captured-prefix copies skip the System.arraycopy
    // call overhead on the hot saturating shapes; behavior is identical.
    if (pw.length == 1) {
      f.w[0] = pw[0];
    } else if (pw.length == 2) {
      f.w[0] = pw[0];
      f.w[1] = pw[1];
    } else if (pw.length > 2) {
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
    // W10-2: unrolled small captured-prefix copies; behavior is identical.
    if (wLen == 1) {
      f.w[0] = pw[0];
    } else if (wLen == 2) {
      f.w[0] = pw[0];
      f.w[1] = pw[1];
    } else if (wLen > 2) {
      System.arraycopy(pw, 0, f.w, 0, wLen);
    }
    if (pr.length == 1) {
      f.r[0] = pr[0];
    } else if (pr.length == 2) {
      f.r[0] = pr[0];
      f.r[1] = pr[1];
    } else if (pr.length > 2) {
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
    // W10-2: specialize the common captured shapes (0, 1, 2 captured
    // refs/words with arityLeft == 1, e.g. IO actions State# RealWorld# ->
    // ...) to skip generic loops/branches. Lane-clearing parity
    // (FAST_RUNTIME / f.checking) and the fuel YIELD below are untouched.
    if (wLen == 1) {
      f.w[0] = pw[0];
    } else if (wLen == 2) {
      f.w[0] = pw[0];
      f.w[1] = pw[1];
    } else if (wLen > 2) {
      System.arraycopy(pw, 0, f.w, 0, wLen);
    }
    if (rLen == 1) {
      f.r[0] = pr[0];
    } else if (rLen == 2) {
      f.r[0] = pr[0];
      f.r[1] = pr[1];
    } else if (rLen > 2) {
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
