// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.VarHandle;
import java.util.Arrays;
import java.util.Objects;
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
public final class Pap implements Closure {
  /** Descriptor; kind {@link Abi#PAP}. */
  public final Info info;
  /** The function entry ({@link Info} of kind {@link Abi#FUNCTION}). */
  public final Info fun;
  /**
   * Captured word-lane arguments (array-backed shape only; {@link #EMPTY_WORDS}
   * when {@link #isFlatEnv}). Never null; recursive {@code unsafeSharingEnv}
   * groups share these array references while filling elements post-construction.
   */
  public final long[] words;
  /**
   * Captured reference-lane arguments (array-backed shape only; {@link #EMPTY_REFS}
   * when {@link #isFlatEnv}). Never null; see {@link #words}.
   */
  public final Object[] refs;
  /** Representation of each captured argument, in order. */
  public final byte[] argReps;
  /** Arguments still required before {@link #fun} can enter. */
  public final int arityLeft;

  /**
   * W11-5 flat inline captures for {@code nw <= 2 && nr <= 2}: when {@link #nwFlat}
   * (and {@link #nrFlat}) are {@code >= 0} the captures live in {@link #w0}/{@link #w1}/
   * {@link #r0}/{@link #r1} with zero lane arrays ({@link #words} is {@link #EMPTY_WORDS},
   * {@link #refs} is {@link #EMPTY_REFS}); {@code -1} selects the array-backed shape.
   * The class stays a single monolithic {@code final} class (Loader allowlist is
   * class-granular) and {@link #unsafeSharingEnv} groups stay 100% array-backed.
   */
  private final long w0;
  private final long w1;
  private final Object r0;
  private final Object r1;
  /** Flat word-lane count, or {@code -1} when array-backed. */
  private final byte nwFlat;
  /** Flat reference-lane count, or {@code -1} when array-backed. */
  private final byte nrFlat;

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
    // Array-backed shape: flat fields are inert and the shape tags read -1.
    // The public cloning constructor intentionally stays array-backed (even for
    // tiny lanes): existing checks read pap.words/pap.refs directly (identity,
    // length and element assertions) and exotic reps must survive verbatim.
    this.w0 = 0L;
    this.w1 = 0L;
    this.r0 = null;
    this.r1 = null;
    this.nwFlat = -1;
    this.nrFlat = -1;
  }

  /**
   * W11-5 flat construction: captures live in fields, lane arrays stay the shared
   * empty singletons. Callers must pass an immutable {@code argReps} (the shared
   * {@link #canonicalReps} instances); it is stored by reference, never cloned.
   */
  private Pap(
      Info info,
      Info fun,
      long w0,
      long w1,
      Object r0,
      Object r1,
      byte nwFlat,
      byte nrFlat,
      byte[] argReps,
      int arityLeft) {
    if (info == null || info.kind != Abi.PAP) {
      throw new IllegalArgumentException("PAP requires a PAP Info");
    }
    if (fun == null || fun.kind != Abi.FUNCTION || arityLeft < 1) {
      throw new IllegalArgumentException("PAP fun must be a FUNCTION Info with arityLeft >= 1 (ADR 0018 R-7)");
    }
    if (argReps == null) {
      throw new IllegalArgumentException("PAP requires non-null env arrays");
    }
    if (nwFlat < 0 || nwFlat > 2 || nrFlat < 0 || nrFlat > 2) {
      throw new IllegalArgumentException("flat shape out of range 0..2");
    }
    if (argReps.length != nwFlat + nrFlat) {
      throw new IllegalArgumentException("argReps length must equal words+refs");
    }
    this.info = info;
    this.fun = fun;
    this.words = EMPTY_WORDS;
    this.refs = EMPTY_REFS;
    this.w0 = w0;
    this.w1 = w1;
    this.r0 = r0;
    this.r1 = r1;
    this.nwFlat = nwFlat;
    this.nrFlat = nrFlat;
    this.argReps = argReps;
    this.arityLeft = arityLeft;
  }

  /** Whether this PAP stores its captures in flat fields (no lane arrays). */
  boolean isFlatEnv() {
    return nwFlat >= 0;
  }

  /**
   * Backing word array for zero-copy lane sharing, or {@code null} when flat
   * (no array exists). Same-package undersaturated paths use this to preserve
   * the W9-4 zero-growth sharing identity for array-backed sources.
   */
  long[] arrayWordsOrNull() {
    return nwFlat >= 0 ? null : words;
  }

  /** Backing reference array for zero-copy lane sharing, or {@code null} when flat. */
  Object[] arrayRefsOrNull() {
    return nrFlat >= 0 ? null : refs;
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
   * {@link #words}/{@link #refs} fields. W11-5 flat PAPs ({@code nw <= 2 &&
   * {@code nr <= 2}) serve these from fields with no array traffic; larger
   * and {@code unsafeSharingEnv} PAPs stay array-backed. The fields stay
   * public because recursive {@code unsafeSharingEnv} groups still share them.
   */
  public int wordCount() {
    return nwFlat >= 0 ? nwFlat : words.length;
  }

  /** W11-0 seam: captured word-lane argument at {@code index}. */
  public long wordAt(int index) {
    if (nwFlat >= 0) {
      Objects.checkIndex(index, nwFlat);
      return index == 0 ? w0 : w1;
    }
    return words[index];
  }

  /** W11-0 seam: number of captured reference-lane arguments. */
  public int refCount() {
    return nrFlat >= 0 ? nrFlat : refs.length;
  }

  /** W11-0 seam: captured reference-lane argument at {@code index}. */
  public Object refAt(int index) {
    if (nrFlat >= 0) {
      Objects.checkIndex(index, nrFlat);
      return index == 0 ? r0 : r1;
    }
    return refs[index];
  }

  /** W11-0 seam: bulk copy of the captured word lane into {@code dst}. */
  public void copyWordsInto(long[] dst, int dstPos) {
    if (nwFlat >= 0) {
      // Flat: unrolled field stores, zero array loops and zero arraycopy.
      if (nwFlat >= 1) {
        dst[dstPos] = w0;
      }
      if (nwFlat == 2) {
        dst[dstPos + 1] = w1;
      }
      return;
    }
    if (words.length > 0) {
      System.arraycopy(words, 0, dst, dstPos, words.length);
    }
  }

  /** W11-0 seam: bulk copy of the captured reference lane into {@code dst}. */
  public void copyRefsInto(Object[] dst, int dstPos) {
    if (nrFlat >= 0) {
      // Flat: unrolled field stores, zero array loops and zero arraycopy.
      if (nrFlat >= 1) {
        dst[dstPos] = r0;
      }
      if (nrFlat == 2) {
        dst[dstPos + 1] = r1;
      }
      return;
    }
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
   * W11-5 flat small-capture factory core: zero {@code long[]} and zero
   * {@code Object[]} allocation. The caller's {@code argReps} is validated
   * for length but not stored: the reps are normalized to the shared
   * {@link #canonicalReps} instance (always available since {@code len <= 4}),
   * which is byte-identical whenever the caller already passed lane-only
   * reps ({@link Abi#REP_REF}/{@link Abi#REP_INT}); exotic word reps normalize
   * to {@link Abi#REP_INT}, exactly like {@link #concatReps}.
   */
  private static Pap flatOf(
      Info info, Info fun, long w0, long w1, Object r0, Object r1,
      byte nw, byte nr, byte[] argReps, int arityLeft) {
    checkSmallCapture(info, fun, argReps, arityLeft, nw + nr);
    return new Pap(info, fun, w0, w1, r0, r1, nw, nr,
        canonicalReps(laneMask(argReps), nw + nr), arityLeft);
  }

  /**
   * W11-0 seam: a PAP with no captured arguments ({@code arityLeft} formals
   * left). W11-5 flat storage with zero lane allocation. Flat is unobservable
   * here: the (0, 0) shape keeps the shared {@link #EMPTY_WORDS}/{@link
   * #EMPTY_REFS} singletons either way, and {@link #canonicalReps}(0, 0) is
   * the {@link #EMPTY_REPS} instance.
   */
  public static Pap of0(Info info, Info fun, int arityLeft) {
    checkSmallCapture(info, fun, EMPTY_REPS, arityLeft, 0);
    return new Pap(info, fun, 0L, 0L, null, null, (byte) 0, (byte) 0,
        canonicalReps(0, 0), arityLeft);
  }

  /**
   * W11-0 seam: one captured word. W11-5 flat storage with zero lane
   * allocation; {@code argReps} is validated, then normalized to the shared
   * canonical instance (see {@link #flatOf}).
   */
  public static Pap ofW1(Info info, Info fun, long w0, byte[] argReps, int arityLeft) {
    return flatOf(info, fun, w0, 0L, null, null, (byte) 1, (byte) 0, argReps, arityLeft);
  }

  /** W11-0 seam: two captured words; see {@link #ofW1}. */
  public static Pap ofW2(
      Info info, Info fun, long w0, long w1, byte[] argReps, int arityLeft) {
    return flatOf(info, fun, w0, w1, null, null, (byte) 2, (byte) 0, argReps, arityLeft);
  }

  /** W11-0 seam: one captured reference; see {@link #ofW1}. */
  public static Pap ofR1(Info info, Info fun, Object r0, byte[] argReps, int arityLeft) {
    return flatOf(info, fun, 0L, 0L, r0, null, (byte) 0, (byte) 1, argReps, arityLeft);
  }

  /** W11-0 seam: two captured references; see {@link #ofW1}. */
  public static Pap ofR2(
      Info info, Info fun, Object r0, Object r1, byte[] argReps, int arityLeft) {
    return flatOf(info, fun, 0L, 0L, r0, r1, (byte) 0, (byte) 2, argReps, arityLeft);
  }

  /** W11-0 seam: one captured word plus one reference; see {@link #ofW1}. */
  public static Pap ofW1R1(
      Info info, Info fun, long w0, Object r0, byte[] argReps, int arityLeft) {
    return flatOf(info, fun, w0, 0L, r0, null, (byte) 1, (byte) 1, argReps, arityLeft);
  }

  /** W11-0 seam: one captured word plus two references; see {@link #ofW1}. */
  public static Pap ofW1R2(
      Info info, Info fun, long w0, Object r0, Object r1, byte[] argReps, int arityLeft) {
    return flatOf(info, fun, w0, 0L, r0, r1, (byte) 1, (byte) 2, argReps, arityLeft);
  }

  /** W11-0 seam: two captured words plus one reference; see {@link #ofW1}. */
  public static Pap ofW2R1(
      Info info, Info fun, long w0, long w1, Object r0, byte[] argReps, int arityLeft) {
    return flatOf(info, fun, w0, w1, r0, null, (byte) 2, (byte) 1, argReps, arityLeft);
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
    return flatOf(info, fun, w0, w1, r0, r1, (byte) 2, (byte) 2, argReps, arityLeft);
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
    // W11-5: the (0, 0) flat shape. Observably identical to the old shared-empty
    // arrays (words/refs/argReps all read empty, same EMPTY singletons), but the
    // value now also exercises the flat accessor and saturating-enter paths.
    Pap created =
        new Pap(
            descriptor(fun.name + "/pap"),
            fun,
            0L,
            0L,
            null,
            null,
            (byte) 0,
            (byte) 0,
            canonicalReps(0, 0),
            fun.formalArity);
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
    if (nrFlat >= 0) {
      if (nrFlat == 0) {
        return EMPTY_REFS;
      }
      Object[] out = new Object[nrFlat];
      copyRefsInto(out, 0);
      return out;
    }
    return refs.length == 0 ? EMPTY_REFS : refs;
  }

  /** Snapshot of the word lane; sharing discipline mirrors {@link #snapshotRefs}. */
  private long[] snapshotWords() {
    if (nwFlat >= 0) {
      if (nwFlat == 0) {
        return EMPTY_WORDS;
      }
      long[] out = new long[nwFlat];
      copyWordsInto(out, 0);
      return out;
    }
    return words.length == 0 ? EMPTY_WORDS : words;
  }

  /**
   * Capture one more word argument. When {@link #arityLeft} becomes 0, returns
   * a {@link Saturated} package; otherwise returns a new PAP.
   *
   * <p>W11-5: reads go through the flat/array accessors so flat sources
   * extend correctly. Results stay array-backed: existing checks assert
   * {@code pap.words} length, elements, and lane-sharing identity on
   * undersaturated extensions.
   */
  public Object applyWord(long w) {
    if (arityLeft <= 0) {
      throw new IllegalStateException("PAP is already saturated");
    }
    int nw = wordCount();
    long[] grown = new long[nw + 1];
    copyWordsInto(grown, 0);
    grown[nw] = w;
    int left = arityLeft - 1;
    // The reference lane is immutable and unchanged by a word apply: share
    // it instead of cloning (post-seal PAP payloads are never mutated).
    Object[] keepRefs = snapshotRefs();
    if (left == 0) {
      return new Saturated(fun, grown, keepRefs);
    }
    // W10-2: lane-only prefixes reuse the canonical layout (zero byte[]
    // allocation for total <= 8); exotic external prefixes copy verbatim.
    byte[] nr = concatReps(argReps, 0, 1);
    return new Pap(info, fun, grown, keepRefs, nr, left, false);
  }

  /**
   * Capture one more reference argument. Same saturation rule as
   * {@link #applyWord}.
   */
  public Object applyRef(Object r) {
    if (arityLeft <= 0) {
      throw new IllegalStateException("PAP is already saturated");
    }
    int nr = refCount();
    Object[] grown = new Object[nr + 1];
    copyRefsInto(grown, 0);
    grown[nr] = r;
    int left = arityLeft - 1;
    // The word lane is immutable and unchanged by a reference apply: share
    // it instead of cloning (post-seal PAP payloads are never mutated).
    long[] keepWords = snapshotWords();
    if (left == 0) {
      return new Saturated(fun, keepWords, grown);
    }
    // W10-2: see applyWord for the canonical-layout sharing.
    byte[] nreps = concatReps(argReps, 1, 1);
    return new Pap(info, fun, keepWords, grown, nreps, left, false);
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
    // cloning (post-seal PAP payloads are never mutated). Flat sources
    // materialize (no backing array exists); empty lanes share the singleton.
    long[] keepWords = snapshotWords();
    Object[] keepRefs = snapshotRefs();
    if (left == 0) {
      return new Saturated(fun, keepWords, keepRefs);
    }
    byte[] sharedReps = argReps.length == 0 ? EMPTY_REPS : argReps;
    return new Pap(info, fun, keepWords, keepRefs, sharedReps, left, false);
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
    // W11-5: accessor reads. Flat captures install via unrolled field stores
    // (copyWordsInto/copyRefsInto); larger prefixes keep the arraycopy.
    int nw = pap.wordCount();
    int rLen = pap.refCount();
    int wLen = nw + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    pap.copyWordsInto(f.w, 0);
    f.w[nw] = w;
    pap.copyRefsInto(f.r, 0);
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
    // W11-5: accessor reads; flat captures install via unrolled field stores.
    int wLen = pap.wordCount();
    int nr = pap.refCount();
    int rLen = nr + 1;
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    pap.copyWordsInto(f.w, 0);
    pap.copyRefsInto(f.r, 0);
    f.r[nr] = arg;
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    }
    f.next = pap.fun;
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  static int enterWithVoid(Fiber f, Pap pap) {
    // W11-5: accessor reads; flat captures install via unrolled field stores.
    // Lane-clearing parity (FAST_RUNTIME / f.checking) and the fuel YIELD
    // below are untouched.
    int wLen = pap.wordCount();
    int rLen = pap.refCount();
    if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
      return f.fault("PAP saturation exceeds register capacity");
    }
    pap.copyWordsInto(f.w, 0);
    pap.copyRefsInto(f.r, 0);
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
    // W11-5: accessor reads; flat captured prefixes install via unrolled
    // field stores (copyWordsInto/copyRefsInto), not arraycopy.
    int wIdx = pap.wordCount();
    int rIdx = pap.refCount();
    if (wIdx + pap.arityLeft > Abi.REGISTER_CAPACITY || rIdx + pap.arityLeft > Abi.REGISTER_CAPACITY) {
      return -1;
    }
    pap.copyWordsInto(f.w, 0);
    pap.copyRefsInto(f.r, 0);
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

  // ------------------------------------------------- W28 typed fast-apply

  /**
   * W28 shape tag for the single flat polymorphic dispatcher (ISO-05): flat
   * captures ({@code nw <= 2 && nr <= 2}) map to {@code nw * 3 + nr}
   * ({@code 0..8}); array-backed captures map to {@code 9}. Callers switch
   * on this value with one flat {@code tableswitch} instead of fanning out
   * across virtual subclasses ({@link Pap} stays a single final class, so
   * every {@link Closure} site is monomorphic to C2 within
   * {@code TypeProfileWidth = 2}).
   */
  @Override
  public int shapeTag() {
    int nw = wordCount();
    int nr = refCount();
    if (nw <= 2 && nr <= 2) {
      return nw * 3 + nr;
    }
    return 9;
  }

  /**
   * W28 single flat polymorphic capture installer (ISO-05): one
   * {@code tableswitch} on {@link #shapeTag} selects the unrolled install
   * for flat captures or the bulk array install otherwise. Every arm
   * installs exactly the captured lanes at {@code f.w[0..]}/{@code f.r[0..]}
   * and nothing else; new-argument stores, lane clearing, {@code f.next}
   * and fuel are the caller's saturating contract (mirroring {@link
   * #enterWithWord} and friends exactly). Reads go through {@link
   * #wordAt}/{@link #refAt}, so small array-backed sources landing on a
   * flat tag install identical values.
   */
  private void installCaptures(Fiber f) {
    switch (shapeTag()) {
      case 0:
        break;
      case 1:
        f.r[0] = refAt(0);
        break;
      case 2:
        f.r[0] = refAt(0);
        f.r[1] = refAt(1);
        break;
      case 3:
        f.w[0] = wordAt(0);
        break;
      case 4:
        f.w[0] = wordAt(0);
        f.r[0] = refAt(0);
        break;
      case 5:
        f.w[0] = wordAt(0);
        f.r[0] = refAt(0);
        f.r[1] = refAt(1);
        break;
      case 6:
        f.w[0] = wordAt(0);
        f.w[1] = wordAt(1);
        break;
      case 7:
        f.w[0] = wordAt(0);
        f.w[1] = wordAt(1);
        f.r[0] = refAt(0);
        break;
      case 8:
        f.w[0] = wordAt(0);
        f.w[1] = wordAt(1);
        f.r[0] = refAt(0);
        f.r[1] = refAt(1);
        break;
      default:
        copyWordsInto(f.w, 0);
        copyRefsInto(f.r, 0);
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
  public int apply1W(Fiber f, long w) {
    if (arityLeft == 1) {
      int direct = Apply.tryDirectWord(f, this, w);
      if (direct != Integer.MIN_VALUE) {
        return direct;
      }
      int specialized = PapSpecializer.tryEnterWord(f, this, w);
      if (specialized != Integer.MIN_VALUE) {
        return specialized;
      }
      int nw = wordCount();
      int rLen = refCount();
      int wLen = nw + 1;
      if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
        return f.fault("PAP saturation exceeds register capacity");
      }
      installCaptures(f);
      f.w[nw] = w;
      if (FAST_RUNTIME && !f.checking) {
        if (rLen == 0) {
          f.r[0] = null;
        }
      } else {
        Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
        Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
      }
      f.next = fun;
      return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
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
  public int apply1R(Fiber f, Object r) {
    if (arityLeft == 1) {
      int direct = Apply.tryDirectRef(f, this, r);
      if (direct != Integer.MIN_VALUE) {
        return direct;
      }
      int specialized = PapSpecializer.tryEnterRef(f, this, r);
      if (specialized != Integer.MIN_VALUE) {
        return specialized;
      }
      int wLen = wordCount();
      int nr = refCount();
      int rLen = nr + 1;
      if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
        return f.fault("PAP saturation exceeds register capacity");
      }
      installCaptures(f);
      f.r[nr] = r;
      if (!FAST_RUNTIME || f.checking) {
        Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
        Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
      }
      f.next = fun;
      return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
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
  public int apply2WW(Fiber f, long w0, long w1) {
    if (arityLeft == 2) {
      int direct = Apply.tryDirectWW(f, this, w0, w1);
      if (direct != Integer.MIN_VALUE) {
        return direct;
      }
      int specialized = PapSpecializer.tryEnterWW(f, this, w0, w1);
      if (specialized != Integer.MIN_VALUE) {
        return specialized;
      }
      int nw = wordCount();
      int rLen = refCount();
      int wLen = nw + 2;
      if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
        return f.fault("PAP saturation exceeds register capacity");
      }
      installCaptures(f);
      f.w[nw] = w0;
      f.w[nw + 1] = w1;
      if (!FAST_RUNTIME || f.checking) {
        Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
        Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
      } else if (rLen == 0) {
        f.r[0] = null;
      }
      f.next = fun;
      return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
    }
    if (arityLeft == 1) {
      if (!f.reserve(1, 1)) {
        return f.reserveFailed();
      }
      f.pushW(w1);
      f.pushInfo(ApplyFrame.word());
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
  public int apply2RR(Fiber f, Object r0, Object r1) {
    if (arityLeft == 2) {
      int direct = Apply.tryDirectRR(f, this, r0, r1);
      if (direct != Integer.MIN_VALUE) {
        return direct;
      }
      int specialized = PapSpecializer.tryEnterRR(f, this, r0, r1);
      if (specialized != Integer.MIN_VALUE) {
        return specialized;
      }
      int wLen = wordCount();
      int nr = refCount();
      int rLen = nr + 2;
      if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
        return f.fault("PAP saturation exceeds register capacity");
      }
      installCaptures(f);
      f.r[nr] = r0;
      f.r[nr + 1] = r1;
      if (!FAST_RUNTIME || f.checking) {
        Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
        Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
      }
      f.next = fun;
      return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
    }
    if (arityLeft == 1) {
      if (!f.reserve(0, 2)) {
        return f.reserveFailed();
      }
      f.pushR(r1);
      f.pushInfo(ApplyFrame.ref());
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
  public int apply2WR(Fiber f, long w0, Object r1) {
    if (arityLeft == 2) {
      int direct = Apply.tryDirectWR(f, this, w0, r1);
      if (direct != Integer.MIN_VALUE) {
        return direct;
      }
      int specialized = PapSpecializer.tryEnterWR(f, this, w0, r1);
      if (specialized != Integer.MIN_VALUE) {
        return specialized;
      }
      int nw = wordCount();
      int nr = refCount();
      int wLen = nw + 1;
      int rLen = nr + 1;
      if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
        return f.fault("PAP saturation exceeds register capacity");
      }
      installCaptures(f);
      f.w[nw] = w0;
      f.r[nr] = r1;
      if (!FAST_RUNTIME || f.checking) {
        Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
        Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
      }
      f.next = fun;
      return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
    }
    if (arityLeft == 1) {
      if (!f.reserve(0, 2)) {
        return f.reserveFailed();
      }
      f.pushR(r1);
      f.pushInfo(ApplyFrame.ref());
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
  public int apply2RW(Fiber f, Object r0, long w1) {
    if (arityLeft == 2) {
      int direct = Apply.tryDirectRW(f, this, r0, w1);
      if (direct != Integer.MIN_VALUE) {
        return direct;
      }
      int specialized = PapSpecializer.tryEnterRW(f, this, r0, w1);
      if (specialized != Integer.MIN_VALUE) {
        return specialized;
      }
      int nw = wordCount();
      int nr = refCount();
      int wLen = nw + 1;
      int rLen = nr + 1;
      if (wLen > Abi.REGISTER_CAPACITY || rLen > Abi.REGISTER_CAPACITY) {
        return f.fault("PAP saturation exceeds register capacity");
      }
      installCaptures(f);
      f.w[nw] = w1;
      f.r[nr] = r0;
      if (!FAST_RUNTIME || f.checking) {
        Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
        Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
      }
      f.next = fun;
      return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
    }
    if (arityLeft == 1) {
      if (!f.reserve(1, 1)) {
        return f.reserveFailed();
      }
      f.pushW(w1);
      f.pushInfo(ApplyFrame.word());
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
    return f.fault("PAP apply returned unexpected " + result.getClass().getName());
  }

  /**
   * Retired under void arity (ADR 0018 §1, R-7): no PAP has {@code arityLeft ==
   * 0}, so this always faults. Callers use {@link Apply#applyVoid} instead.
   */
  public static int enterSaturated(Fiber f, Pap pap) {
    return f.fault("enterSaturated retired under void arity (ADR 0018); use Apply.applyVoid");
  }
}
