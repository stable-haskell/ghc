// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.invoke.MethodHandles;
import java.lang.invoke.VarHandle;
import java.lang.ref.ReferenceQueue;
import java.lang.ref.WeakReference;
import java.util.concurrent.ConcurrentHashMap;

/**
 * An evaluated constructor (ADR 0012 section 7).
 *
 * <p>{@code Con} carries exactly one instance field, {@link #info}: the
 * W12-5 slim shape owns no per-constructor {@code guestStatic} or {@code
 * compactOwner} storage. Both associations live in weak-identity side
 * tables below, so {@code C0}/{@code R1} stay 16 bytes and {@code W1}/
 * {@code R2} stay 24 bytes under {@code -XX:+UseCompactObjectHeaders},
 * with zero per-{@code Con} volatile semantics and zero overhead in
 * runs that never create a compact region or a linker static.
 *
 * <p>W19-3 packs a {@code public final int tag} copy into the shapes
 * whose 4-byte alignment slack absorbs it with zero heap growth under
 * {@code -XX:+UseCompactObjectHeaders}: {@code C0} (16B), {@code W1}
 * (24B), {@code W2} (32B), {@code R2} (24B), {@code R4} (32B), {@code
 * W1R2} (32B), {@code W2R2} (40B), {@code R6} (40B), {@code R8} (48B),
 * and {@code ConN} (24B). The shapes with no slack ({@code R1}, {@code R3},
 * {@code R5}, {@code R7}, {@code W1R1}, {@code W2R1}, {@code W2R3}, {@code
 * W3R1}) carry no copy: a base-{@code Con} field would push each over its
 * 8-byte row (e.g. {@code R1} 16B -&gt; 24B), so they inherit the {@link
 * #info} chase. {@link Info#tag} is final, so
 * every inline copy agrees with its descriptor forever.
 *
 * <p>Fields are final. The shape classes below cover up to three word fields
 * and up to eight reference fields ({@code R3}, {@code R4}, {@code W1R2},
 * {@code W2R1}, {@code W2R2}, {@code W2R3} alongside the older shapes) plus
 * the W21-1 cliff shapes {@code W1R3} (1 word + 3 refs: {@code Data.Set}
 * {@code Bin}), {@code W1R4} (1 word + 4 refs: boxed-key {@code Data.Map}
 * {@code Bin}), {@code W3} (3 words: unpacked 3D {@code Double#} vectors),
 * and {@code W4} (4 words), plus the W25 wide-flat shapes {@code W3R1} (3
 * words + 1 ref), {@code R5}/{@code R6}/{@code R7}/{@code R8} (5..8 refs:
 * CSG octrees, wide AST nodes); {@link ConN} covers the rest. Shapes with
 * no alignment slack store fields only (the tag always reads through {@link
 * #info}). Word fields and reference fields are numbered separately, each
 * in declaration order.
 */
public abstract class Con {
  public final Info info;

  /**
   * Weak-identity key for the side tables: a {@link WeakReference} keyed
   * by referent identity ({@code ==} on a live referent) hashed with the
   * referent's {@link System#identityHashCode}. A cleared key never equals
   * a live lookup, so dead entries are invisible to reads even before
   * the next write-side expunge drains them.
   */
  private static final class IdentityWeakCon extends WeakReference<Con> {
    private final int hash;

    IdentityWeakCon(Con referent, ReferenceQueue<Con> queue) {
      super(referent, queue);
      hash = System.identityHashCode(referent);
    }

    @Override
    public int hashCode() {
      return hash;
    }

    @Override
    public boolean equals(Object other) {
      if (this == other) {
        return true;
      }
      if (!(other instanceof IdentityWeakCon that)) {
        return false;
      }
      Con mine = get();
      Con theirs = that.get();
      return mine != null && mine == theirs;
    }
  }

  /**
   * Owning compact region carriers (Goal 0028 compact seam), keyed weakly
   * by constructor identity. The VALUE is a weak reference to the region
   * carrier too: a strong value would root {@code region -> members ->
   * Con} through this static table and pin every dead region forever
   * (the classic weak-key/strong-value ephemeron leak). With weak keys
   * AND weak values the table retains nothing: once a region and its
   * copies go unreachable together, both sides clear and the next write
   * expunges the entries. Guest-semantic retention still flows through
   * the {@link WeakTrace} {@code Con -> region} edge resolved here.
   */
  private static final ConcurrentHashMap<IdentityWeakCon, WeakReference<Object>> COMPACT_OWNERS =
      new ConcurrentHashMap<>();
  /** Queue for cleared {@link #COMPACT_OWNERS} keys; drained on writes. */
  private static final ReferenceQueue<Con> OWNER_QUEUE = new ReferenceQueue<>();
  /** Queue for collected region carriers; drained on writes to trigger a sweep. */
  private static final ReferenceQueue<Object> REGION_QUEUE = new ReferenceQueue<>();

  /**
   * Linker-built static constructors (Goal 0028 compact seam), held as a
   * weak-identity set: only a static constructor with zero GC pointers
   * may elide copying (pinned {@code Compact.cmm:271-280}, adopted by
   * the graph writer). Copied (compacted or freshly allocated)
   * constructors stay dynamic and share the same canonical {@link Info}.
   */
  private static final ConcurrentHashMap<IdentityWeakCon, Boolean> GUEST_STATICS =
      new ConcurrentHashMap<>();
  /** Queue for cleared {@link #GUEST_STATICS} keys; drained on writes. */
  private static final ReferenceQueue<Con> STATIC_QUEUE = new ReferenceQueue<>();

  /**
   * Gate for {@link #compactOwner()}: stays {@code false} until the first
   * {@link #setCompactOwner} of a non-null region, so the 99.999% of runs
   * that never create a compact region pay a single predicted-false
   * volatile read with zero hash lookup and zero memory overhead. Set
   * {@code true} BEFORE inserting into {@link #COMPACT_OWNERS}: any
   * thread that observes the published copy must already observe the
   * gate, and publication of the copy itself (session result, monitor
   * release) carries the map entry.
   */
  private static volatile boolean anyCompactOwners = false;

  /**
   * Gate for {@link #isGuestStatic()}: stays {@code false} until the
   * first {@link #markGuestStatic}, so ordinary allocation pays a single
   * predicted-false volatile read. Set {@code true} BEFORE inserting
   * into {@link #GUEST_STATICS} for the same publication reason as
   * {@link #anyCompactOwners}.
   */
  private static volatile boolean anyGuestStatics = false;

  /**
   * Owning compact region carrier once this constructor is copied into
   * one (Goal 0028 compact seam), else null. Region copies built by
   * {@link #makeOwned} (the {@code CompactOwned} subclasses) carry the
   * owner in a strong per-member field, so any live member retains the
   * whole region across arbitrary {@code System.gc()} cycles; this base
   * implementation keeps the weak side table only as a fallback for
   * direct unit-test writes on non-{@code CompactOwned} instances.
   * Gated by {@link #anyCompactOwners} for zero overhead off the seam.
   *
   * @return the owning region carrier, or null when this constructor was
   *     never copied into a region (or its region was collected)
   */
  public Object compactOwner() {
    if (!anyCompactOwners) {
      return null;
    }
    WeakReference<Object> ref = COMPACT_OWNERS.get(new IdentityWeakCon(this, null));
    return ref == null ? null : ref.get();
  }

  /**
   * Record (or clear) the owning compact region carrier. A null region
   * removes the entry (a safe no-op when the seam was never used).
   * Never records a shared {@code INTLIKE}/{@code CHARLIKE} cache entry
   * (see {@link #isSharedStaticBox}): copies into a region are always
   * freshly constructed carriers (freshness is enforced by {@link
   * #makeOwned} and {@link CompactGraphStorage#addMember}). Overridden
   * by the {@code CompactOwned} subclasses to write the strong
   * per-member owner field.
   */
  public void setCompactOwner(Object region) {
    if (isSharedStaticBox(this)) {
      return;
    }
    if (region == null) {
      if (!anyCompactOwners) {
        return;
      }
      expungeOwners();
      COMPACT_OWNERS.remove(new IdentityWeakCon(this, null));
      return;
    }
    anyCompactOwners = true;
    expungeOwners();
    COMPACT_OWNERS.put(
        new IdentityWeakCon(this, OWNER_QUEUE), new WeakReference<>(region, REGION_QUEUE));
  }

  /**
   * True for linker-built static constructors (Goal 0028 compact seam).
   * Gated by {@link #anyGuestStatics} for zero overhead off the seam.
   */
  public final boolean isGuestStatic() {
    return anyGuestStatics && GUEST_STATICS.containsKey(new IdentityWeakCon(this, null));
  }

  /**
   * Mark this constructor linker-static (publication-time write the
   * linker performs once before publication). Never marks a shared
   * {@code INTLIKE}/{@code CHARLIKE} cache entry (see {@link
   * #isSharedStaticBox}): the linker builds a fresh carrier for such
   * statics first.
   */
  public final void markGuestStatic() {
    if (isSharedStaticBox(this)) {
      return;
    }
    anyGuestStatics = true;
    expungeStatics();
    GUEST_STATICS.put(new IdentityWeakCon(this, STATIC_QUEUE), Boolean.TRUE);
  }

  /**
   * True when {@code con} is a shared per-descriptor {@code INTLIKE}/
   * {@code CHARLIKE} cache entry (an {@link W1} whose payload falls in
   * the cached range and which is the table's current occupant). Such
   * entries are never marked static and never gain an owner edge.
   */
  static boolean isSharedStaticBox(Con con) {
    if (!(con instanceof W1 w)) {
      return false;
    }
    Info info = con.info;
    if (info == null) {
      return false;
    }
    Con.W1[] cache = info.boxedStaticCache;
    if (cache == null) {
      return false;
    }
    if (info.isIntLikeCon) {
      int index = (int) w.w0 + 128;
      return index >= 0 && index < cache.length && cache[index] == con;
    }
    if (info.isCharLikeCon) {
      long payload = w.w0;
      if (payload < 0L || payload > 255L) {
        return false;
      }
      int index = (int) payload;
      return index < cache.length && cache[index] == con;
    }
    return false;
  }

  /**
   * Drain the owner/region queues and, when any side cleared, sweep the
   * table once for dead keys or collected regions. Draining alone cannot
   * locate queued keys (cleared keys compare unequal), so one linear
   * sweep disposes of everything pending. Only runs on writes; bulk
   * copies hold every member strongly, so the queues stay empty and
   * writes stay O(1) on the seam.
   */
  private static void expungeOwners() {
    boolean swept = false;
    while (OWNER_QUEUE.poll() != null) {
      swept = true;
    }
    while (REGION_QUEUE.poll() != null) {
      swept = true;
    }
    if (!swept) {
      return;
    }
    COMPACT_OWNERS.entrySet().removeIf(e -> e.getKey().get() == null || e.getValue().get() == null);
  }

  /** Drain the static queue and sweep dead keys; same discipline as {@link #expungeOwners}. */
  private static void expungeStatics() {
    if (STATIC_QUEUE.poll() == null) {
      return;
    }
    while (STATIC_QUEUE.poll() != null) {
      // Drain fully.
    }
    GUEST_STATICS.entrySet().removeIf(e -> e.getKey().get() == null);
  }

  /**
   * Canonical empty reference payload, shared by every fieldless or
   * word-only constructor instead of a fresh zero-length array per
   * allocation (mirrors {@code Pap}/{@code Thunk}). Never mutated.
   */
  public static final Object[] EMPTY_REFS = new Object[0];

  /**
   * Canonical empty word payload, shared by every fieldless or
   * reference-only constructor. Never mutated.
   */
  public static final long[] EMPTY_WORDS = new long[0];

  /**
   * Anonymous nullary-constructor singletons, one per tag for
   * {@code 0 <= tag < 64}. Each entry is a {@link C0} whose descriptor
   * is anonymous ({@code name == null}, no heap descriptor) with
   * {@link #EMPTY_REFS}/{@link #EMPTY_WORDS} payloads, so {@link #of0}
   * allocates nothing on the hot tag-only paths (unboxed tuples and
   * tag-keyed fast paths in {@code rb-tree-map}/{@code nqueens}/
   * {@code thunk-sieve}/{@code json-parse-render}). The table is filled
   * once at class initialization and never mutated afterwards.
   */
  private static final Con[] OF0_CACHE;

  static {
    Con[] cache = new Con[64];
    for (int tag = 0; tag < cache.length; tag++) {
      cache[tag] = new C0(Info.constructor(null, tag, new byte[0]));
    }
    OF0_CACHE = cache;
  }

  protected Con(Info info) {
    this.info = info;
  }

  /*
   * Note [B3 Heap Cold Refusal Outlines]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every flat-shape `ref(i)`/`word(i)` miss built its message inline, so
   * each of the ~50 miss arms carried its own `invokedynamic
   * makeConcatWithConstants` and each hot accessor paid the C2 inline
   * budget for a path that runs at most once per refusal. The two helpers
   * below build byte-identically the same exceptions (same class, same
   * text); hot accessors keep a single `invoke` + `athrow` with zero
   * concatenation. Same for the `anonInfo` tag guard and the TMC foreign
   * accumulator refusal. No lane load, freeze edge, tag copy, or side
   * table probe moves (INV-RTS-004, INV-STACK-001..005, INV-HEAP-002).
   * Zero new flags, zero workload identity (INV-QUAL-006).
   */

  static IndexOutOfBoundsException conWordFailure(String shape, int i) {
    return new IndexOutOfBoundsException(shape + " carries no word field " + i);
  }

  static IndexOutOfBoundsException conRefFailure(String shape, int i) {
    return new IndexOutOfBoundsException(shape + " carries no reference field " + i);
  }

  private static IllegalArgumentException anonTagFailure(int tag) {
    return new IllegalArgumentException(
        "anonymous constructor tag must be >= 0, got " + tag);
  }

  static IllegalArgumentException tmcForeignFailure(Object acc) {
    return new IllegalArgumentException(
        "tmcSlabPrepend: foreign accumulator " + acc.getClass().getName());
  }

  /**
   * Constructor tag, 1-based (mirrors {@link Info#tag}). The slack-bearing
   * shapes ({@code C0}, {@code W1}, {@code W2}, {@code R2}, {@code R4},
   * {@code W1R2}, {@code W2R2}, {@code ConN}) override this with their
   * inline copy (one load); the rest inherit this two-load chase. Deliberately
   * non-final so the tagged shapes can serve the inline field (W19-3).
   */
  public int tag() {
    return info.tag;
  }

  /** Number of reference (pointer) fields on this constructor. */
  public abstract int refCount();

  /** Number of word (non-pointer) fields on this constructor. */
  public abstract int wordCount();

  /**
   * Reference field {@code i}. Throws {@link IndexOutOfBoundsException}
   * when this shape carries no {@code i}-th reference.
   */
  public abstract Object ref(int i);

  /**
   * Word field {@code i}. Throws {@link IndexOutOfBoundsException} when
   * this shape carries no {@code i}-th word.
   */
  public abstract long word(int i);

  /*
   * Note [W288 Con Fixed-Accessor Devirtualization]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The fixed accessors below were {@code final} delegators to the
   * virtual {@link #ref(int)}/{@link #word(int)} switches, so every hot
   * {@code ref0()}/{@code ref1()}/{@code word0()} call paid two
   * dispatches plus a {@code tableswitch} on the constant index (and
   * carried the refusal throw in the switch tail). They are now
   * deliberately non-final: every flat shape overrides the three
   * accessors it can serve with a single direct {@code final}-field
   * load (one dispatch, zero switch, zero index arithmetic) and
   * overrides the rest with the same cold {@link #conRefFailure}/
   * {@link #conWordFailure} refusal the generic accessor throws, with
   * the identical shape/index message. {@link ConN} serves the fixed
   * accessors from its arrays (same {@code ArrayIndexOutOfBounds}
   * refusal as {@link ConN#ref}/{@link ConN#word} on an empty lane);
   * {@link TmcSlab} replicates the slot-then-{@code prev} rule for the
   * fixed indices. The generic {@code ref(i)}/{@code word(i)} switches
   * are unchanged for indexed callers. Tag reads are unchanged: slack
   * shapes already serve the inline {@code tag} copy and no-slack
   * shapes inherit the single {@link #info} chase (INV-RTS-004: final
   * fields publish through the JLS 17.5 freeze; no new volatile,
   * fence, or layout byte is introduced anywhere on this path).
   * Zero new flags, zero workload identity (INV-QUAL-006).
   */

  /** First reference field; throws when this shape carries none. */
  public Object ref0() {
    return ref(0);
  }

  /** Second reference field; throws when this shape carries fewer than two. */
  public Object ref1() {
    return ref(1);
  }

  /** First word field; throws when this shape carries none. */
  public long word0() {
    return word(0);
  }

  /** The shape classes, chosen by word and reference field counts. */
  public enum Shape { C0, W1, W2, W3, W4, R1, R2, R3, R4, W1R1, W1R2, W1R3, W1R4, W2R1, W2R2, W2R3, W3R1, R5, R6, R7, R8, N }

  /** The one rule both the compiler and the linker use to pick a shape. */
  public static Shape shape(int words, int refs) {
    if (words == 0 && refs == 0) {
      return Shape.C0;
    }
    if (words == 1 && refs == 0) {
      return Shape.W1;
    }
    if (words == 2 && refs == 0) {
      return Shape.W2;
    }
    // W21-1 cliff shapes: unpacked 3D/4D word vectors (Double# tuples,
    // bounds) stop falling onto Shape.N (ConN + 2 array allocations).
    if (words == 3 && refs == 0) {
      return Shape.W3;
    }
    if (words == 4 && refs == 0) {
      return Shape.W4;
    }
    if (words == 0 && refs == 1) {
      return Shape.R1;
    }
    if (words == 0 && refs == 2) {
      return Shape.R2;
    }
    if (words == 0 && refs == 3) {
      return Shape.R3;
    }
    if (words == 0 && refs == 4) {
      return Shape.R4;
    }
    if (words == 1 && refs == 1) {
      return Shape.W1R1;
    }
    if (words == 1 && refs == 2) {
      return Shape.W1R2;
    }
    // W21-1 cliff shapes: Data.Set Bin (!Size !a !(Set a) !(Set a)) and
    // boxed-key Data.Map Bin (!Size !k a !(Map k a) !(Map k a)) stop
    // falling onto Shape.N (ConN + 5 heap allocations per Bin node).
    if (words == 1 && refs == 3) {
      return Shape.W1R3;
    }
    if (words == 1 && refs == 4) {
      return Shape.W1R4;
    }
    if (words == 2 && refs == 1) {
      return Shape.W2R1;
    }
    if (words == 2 && refs == 2) {
      return Shape.W2R2;
    }
    if (words == 2 && refs == 3) {
      return Shape.W2R3;
    }
    // W25 wide-flat shapes: (3,1) mixed 3D-plus-child nodes, (0,5..8)
    // wide reference nodes (CSG octrees, wide AST constructors) stop
    // falling onto Shape.N (ConN + 2 array allocations).
    if (words == 3 && refs == 1) {
      return Shape.W3R1;
    }
    if (words == 0 && refs == 5) {
      return Shape.R5;
    }
    if (words == 0 && refs == 6) {
      return Shape.R6;
    }
    if (words == 0 && refs == 7) {
      return Shape.R7;
    }
    if (words == 0 && refs == 8) {
      return Shape.R8;
    }
    return Shape.N;
  }

  /**
   * Static-pointer hook: a {@code StaticPtr} closure carries its 16-byte
   * fingerprint in its first two word fields. Registration is idempotent
   * ({@code putIfAbsent}); the table owns no GC roots beyond the closures
   * themselves (INV-HEAP-002: the registered {@code Con} is already live).
   * The unit-qualified form ({@code ghc-internal:...}) matches too.
   *
   * <p>W27: deliberately NOT called from any {@code Con} constructor. Every
   * constructor performs only pure {@code final}-field stores so HotSpot C2
   * {@code -XX:+DoEscapeAnalysis} and Graal Partial Escape Analysis can
   * scalar-replace non-escaping allocations (no {@code invokestatic}, no
   * escaping-{@code this}, no fence inside {@code <init>}). Factories that
   * build two-or-more-word constructors ({@link #make}, {@link #makeOwned},
   * {@link #ofTrustedArrays}) invoke this explicitly after construction
   * completes; generated code emits a compile-time-gated {@link
   * MallocOps#registerStaticPtr} call only for the {@code StaticPtr}
   * constructor itself, so every other shape keeps a pure allocation path.
   */
  static void noteConstructed(Con c, long w0, long w1) {
    Info i = c.info;
    if (i != null && i.isStaticPtrCon) {
      MallocOps.registerStaticPtr(w0, w1, c);
    }
  }

  /**
   * Iso-05 part 2: true for module-private wide-constructor companions
   * ({@code <Module>$Con_w<W>r<R>}, direct {@link Con} subclasses admitted by
   * the strict loader rule). The sealed shapes and {@link ConN} take their
   * own branches; this covers exactly the loader-verified companions.
   *
   * <p>Wave 34T: also true for the worker-private {@link TmcSlab} chain.
   * {@code TmcSlab} is a direct {@link Con} subclass whose live references
   * ({@code elems[0..len)} plus {@link TmcSlab#prev}) are exactly what
   * {@link #refCount()}/{@link #ref(int)} report, so the single {@code
   * WeakTrace} caller of this predicate traces every element and the whole
   * chain through the {@code Con} virtuals with no per-shape branch.
   */
  static boolean isWideCompanion(Con c) {
    if (c instanceof TmcSlab) {
      return true;
    }
    Class<?> k = c.getClass();
    return k.getSuperclass() == Con.class && k.getName().contains("$Con_w");
  }

  /** Build a constructor of the shape its field counts select. An anonymous
   * nullary request (no name, no heap descriptor, no payload) aliases the
   * {@link #of0} singleton instead of minting a fresh {@link C0}, so
   * production {@code make} callers on tag-only paths allocate nothing;
   * named or heap-described nullaries keep their own carrier.
   *
   * <p>B3 (perf-con-info-b3) Note [Lane-kind family dispatch]: this hot
   * entry dispatches on the lane-kind family ({@link #shapeFamily}) into
   * three small single-lane-kind helpers plus the degenerate nullary
   * {@code C0} default arm, instead of one 22-arm shape switch, so every
   * method on the hot allocation path stays under HotSpot C2 {@code
   * FreqInlineSize} (325 B) and the whole chain inlines into
   * generated-code callers. Each helper defaults to {@link ConN} exactly
   * where {@link #shape} answers {@code N}, so the mapping is identical
   * to the old switch arm for arm.
   */
  public static Con make(Info info, long[] w, Object[] r) {
    long[] words = (w == null || w.length == 0) ? EMPTY_WORDS : w;
    Object[] refs = (r == null || r.length == 0) ? EMPTY_REFS : r;
    if (words.length == 0
        && refs.length == 0
        && info != null
        && info.name == null
        && info.heapInfo() == null) {
      return of0(info.tag);
    }
    if (words.length == 1 && refs.length == 0 && info != null) {
      if (info.isIntLikeCon) {
        return boxInt(info, words[0]);
      }
      if (info.isCharLikeCon) {
        return boxChar(info, words[0]);
      }
    }
    Con c =
        switch (shapeFamily(words.length, refs.length)) {
          case 0 -> makeWords(info, words, refs);
          case 1 -> makeRefs(info, words, refs);
          case 2 -> makeMixed(info, words, refs);
          default -> new C0(info);
        };
    // See Note [W27 Post-Construction Registration]: constructors stay
    // pure for C2/Graal escape analysis; the static-pointer fingerprint
    // registers here, after construction.
    if (c.wordCount() >= 2) {
      noteConstructed(c, c.word(0), c.word(1));
    }
    return c;
  }

  /**
   * B3 lane-kind family of a {@code (words, refs)} count pair (see Note
   * [Lane-kind family dispatch] on {@link #make}): {@code 0} word-only,
   * {@code 1} reference-only, {@code 2} mixed, {@code 3} degenerate
   * nullary. Unbounded counts stay inside their lane-kind family: the
   * per-family helpers default to {@link ConN} exactly where {@link
   * #shape} answers {@code N}.
   */
  private static int shapeFamily(int words, int refs) {
    if (words == 0 && refs == 0) {
      return 3;
    }
    if (refs == 0) {
      return 0;
    }
    return words == 0 ? 1 : 2;
  }

  /**
   * B3 word-only {@link #make} arm (see Note [Lane-kind family dispatch]):
   * the single-word {@code I#}/{@code C#} boxing fast path is handled by
   * the {@link #make} prologue before this helper runs, so arm {@code 1}
   * is a plain carrier for every other descriptor. Defaults to {@link
   * ConN} exactly where {@link #shape} answers {@code N}.
   */
  private static Con makeWords(Info info, long[] words, Object[] refs) {
    return switch (words.length) {
      case 1 -> new W1(info, words[0]);
      case 2 -> new W2(info, words[0], words[1]);
      case 3 -> new W3(info, words[0], words[1], words[2]);
      case 4 -> new W4(info, words[0], words[1], words[2], words[3]);
      default -> new ConN(info, words, refs);
    };
  }

  /**
   * B3 reference-only {@link #make} arm (see Note [Lane-kind family
   * dispatch]). Defaults to {@link ConN} exactly where {@link #shape}
   * answers {@code N}.
   */
  private static Con makeRefs(Info info, long[] words, Object[] refs) {
    return switch (refs.length) {
      case 1 -> new R1(info, refs[0]);
      case 2 -> new R2(info, refs[0], refs[1]);
      case 3 -> new R3(info, refs[0], refs[1], refs[2]);
      case 4 -> new R4(info, refs[0], refs[1], refs[2], refs[3]);
      case 5 -> new R5(info, refs[0], refs[1], refs[2], refs[3], refs[4]);
      case 6 -> new R6(info, refs[0], refs[1], refs[2], refs[3], refs[4], refs[5]);
      case 7 -> new R7(info, refs[0], refs[1], refs[2], refs[3], refs[4], refs[5], refs[6]);
      case 8 -> new R8(
          info, refs[0], refs[1], refs[2], refs[3], refs[4], refs[5], refs[6], refs[7]);
      default -> new ConN(info, words, refs);
    };
  }

  /**
   * B3 mixed-lane {@link #make} arm (see Note [Lane-kind family
   * dispatch]). Defaults to {@link ConN} exactly where {@link #shape}
   * answers {@code N}.
   */
  private static Con makeMixed(Info info, long[] words, Object[] refs) {
    if (words.length == 1) {
      return switch (refs.length) {
        case 1 -> new W1R1(info, words[0], refs[0]);
        case 2 -> new W1R2(info, words[0], refs[0], refs[1]);
        case 3 -> new W1R3(info, words[0], refs[0], refs[1], refs[2]);
        case 4 -> new W1R4(info, words[0], refs[0], refs[1], refs[2], refs[3]);
        default -> new ConN(info, words, refs);
      };
    }
    if (words.length == 2) {
      return switch (refs.length) {
        case 1 -> new W2R1(info, words[0], words[1], refs[0]);
        case 2 -> new W2R2(info, words[0], words[1], refs[0], refs[1]);
        case 3 -> new W2R3(info, words[0], words[1], refs[0], refs[1], refs[2]);
        default -> new ConN(info, words, refs);
      };
    }
    if (words.length == 3 && refs.length == 1) {
      return new W3R1(info, words[0], words[1], words[2], refs[0]);
    }
    return new ConN(info, words, refs);
  }

  /*
   * Note [W27 Post-Construction Registration]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Every Con constructor performs only pure final-field stores (no
   * invokestatic, no fence, no registration call), so HotSpot C2 escape
   * analysis and Graal Partial Escape Analysis can scalar-replace
   * non-escaping allocations. The static-pointer fingerprint therefore
   * registers post-construction: make, makeOwned, and ofTrustedArrays
   * each spell the two-or-more-words tail inline, so the Wave27 pure
   * init leg observes the direct post-construction edge in each
   * factory's bytecode. noteConstructedIfMultiWord below preserves the
   * identical tail as one outlined copy, measured under the B3 hot-method
   * inline budget alongside its callers.
   */

  /**
   * Outlined copy of the post-construction static-pointer registration
   * tail (See Note [W27 Post-Construction Registration]): the
   * two-or-more-words guard with the same two virtual lane reads the
   * three factories spell inline. Retained as one small measured method
   * under the B3 hot-method inline budget.
   */
  private static void noteConstructedIfMultiWord(Con c) {
    if (c.wordCount() >= 2) {
      noteConstructed(c, c.word(0), c.word(1));
    }
  }

  /**
   * Build a region-owned copy of the shape the field counts select (Goal
   * 0028 compact seam; used by {@link CompactCopySession}). Unlike {@link
   * #make}, this ALWAYS allocates a fresh owned carrier (a {@code
   * CompactOwned} subclass, or a same-nest {@code *Owned} carrier for the
   * W21-1 cliff shapes — see {@link W1R3Owned}) with a strong per-member
   * {@code owner} edge at {@code owner}: it never aliases the {@link #of0}
   * singleton or the {@code INTLIKE}/{@code CHARLIKE} static boxes, so
   * shared static boxes stay 100% pristine (never marked, never owned)
   * while every copied member — including {@code I# 7} and {@code C# 'A'}
   * — is a distinct owned carrier with the same canonical {@link Info}.
   */
  static Con makeOwned(Info info, long[] w, Object[] r, Object owner) {
    long[] words = (w == null || w.length == 0) ? EMPTY_WORDS : w;
    Object[] refs = (r == null || r.length == 0) ? EMPTY_REFS : r;
    // B3: same lane-kind family dispatch as {@link #make} (see Note
    // [Lane-kind family dispatch]) so the region-copy path stays under
    // FreqInlineSize too. Region copies never alias the {@link #of0}
    // singleton or the static boxes: every arm mints a fresh owned
    // carrier, exactly like the old switch.
    Con c =
        switch (shapeFamily(words.length, refs.length)) {
          case 0 -> makeOwnedWords(info, words, refs, owner);
          case 1 -> makeOwnedRefs(info, words, refs, owner);
          case 2 -> makeOwnedMixed(info, words, refs, owner);
          default -> new CompactOwned.C0(info, owner);
        };
    // See Note [W27 Post-Construction Registration]: constructors stay
    // pure for C2/Graal escape analysis; the static-pointer fingerprint
    // registers here, after construction.
    if (c.wordCount() >= 2) {
      noteConstructed(c, c.word(0), c.word(1));
    }
    return c;
  }

  /** B3 word-only {@link #makeOwned} arm; defaults to the owned {@link ConN}. */
  private static Con makeOwnedWords(Info info, long[] words, Object[] refs, Object owner) {
    return switch (words.length) {
      case 1 -> new CompactOwned.W1(info, words[0], owner);
      case 2 -> new CompactOwned.W2(info, words[0], words[1], owner);
      case 3 -> new W3Owned(info, words[0], words[1], words[2], owner);
      case 4 -> new W4Owned(info, words[0], words[1], words[2], words[3], owner);
      default -> new CompactOwned.ConN(info, words, refs, owner);
    };
  }

  /** B3 reference-only {@link #makeOwned} arm; defaults to the owned {@link ConN}. */
  private static Con makeOwnedRefs(Info info, long[] words, Object[] refs, Object owner) {
    return switch (refs.length) {
      case 1 -> new CompactOwned.R1(info, refs[0], owner);
      case 2 -> new CompactOwned.R2(info, refs[0], refs[1], owner);
      case 3 -> new CompactOwned.R3(info, refs[0], refs[1], refs[2], owner);
      case 4 -> new CompactOwned.R4(info, refs[0], refs[1], refs[2], refs[3], owner);
      case 5 -> new CompactOwned.R5(info, refs[0], refs[1], refs[2], refs[3], refs[4], owner);
      case 6 -> new CompactOwned.R6(
          info, refs[0], refs[1], refs[2], refs[3], refs[4], refs[5], owner);
      case 7 -> new CompactOwned.R7(
          info, refs[0], refs[1], refs[2], refs[3], refs[4], refs[5], refs[6], owner);
      case 8 -> new CompactOwned.R8(
          info, refs[0], refs[1], refs[2], refs[3], refs[4], refs[5], refs[6], refs[7], owner);
      default -> new CompactOwned.ConN(info, words, refs, owner);
    };
  }

  /** B3 mixed-lane {@link #makeOwned} arm; defaults to the owned {@link ConN}. */
  private static Con makeOwnedMixed(Info info, long[] words, Object[] refs, Object owner) {
    if (words.length == 1) {
      return switch (refs.length) {
        case 1 -> new CompactOwned.W1R1(info, words[0], refs[0], owner);
        case 2 -> new CompactOwned.W1R2(info, words[0], refs[0], refs[1], owner);
        case 3 -> new W1R3Owned(info, words[0], refs[0], refs[1], refs[2], owner);
        case 4 -> new W1R4Owned(
            info, words[0], refs[0], refs[1], refs[2], refs[3], owner);
        default -> new CompactOwned.ConN(info, words, refs, owner);
      };
    }
    if (words.length == 2) {
      return switch (refs.length) {
        case 1 -> new CompactOwned.W2R1(info, words[0], words[1], refs[0], owner);
        case 2 -> new CompactOwned.W2R2(info, words[0], words[1], refs[0], refs[1], owner);
        case 3 -> new CompactOwned.W2R3(
            info, words[0], words[1], refs[0], refs[1], refs[2], owner);
        default -> new CompactOwned.ConN(info, words, refs, owner);
      };
    }
    if (words.length == 3 && refs.length == 1) {
      return new CompactOwned.W3R1(info, words[0], words[1], words[2], refs[0], owner);
    }
    return new CompactOwned.ConN(info, words, refs, owner);
  }

  /**
   * Anonymous descriptor for the tag-keyed factories below: constructor
   * kind, the given tag, pointer lanes first (one {@link Abi#REP_REF}
   * per reference field) then word lanes (one {@link Abi#REP_WORD} per
   * word field), no semantic tags, no heap descriptor. Anonymous values
   * never replace linked constructors with canonical descriptors; they
   * serve tag-keyed fast paths that carry no static identity.
   */
  private static Info anonInfo(int tag, int refs, int words) {
    if (tag < 0) {
      throw anonTagFailure(tag);
    }
    byte[] reps = new byte[refs + words];
    for (int i = 0; i < refs; i++) {
      reps[i] = Abi.REP_REF;
    }
    for (int i = 0; i < words; i++) {
      reps[refs + i] = Abi.REP_WORD;
    }
    return Info.constructor(null, tag, reps);
  }

  /**
   * Zero-allocation anonymous nullary constructor for
   * {@code 0 <= tag < 64} (the {@link #OF0_CACHE} singleton); a fresh
   * anonymous {@link C0} for tags above the cache range. Negative tags
   * are refused: constructor tags are {@code >= 0} (see {@link Info#tag}).
   */
  public static Con of0(int tag) {
    if (tag >= 0 && tag < OF0_CACHE.length) {
      return OF0_CACHE[tag];
    }
    return new C0(anonInfo(tag, 0, 0));
  }

  /**
   * Anonymous constructor of the shape the field counts select. A
   * fieldless call routes to {@link #of0}, so
   * {@code of(tag, EMPTY_REFS, EMPTY_WORDS) == of0(tag)}. Null or
   * zero-length payloads canonicalize to {@link #EMPTY_REFS}/
   * {@link #EMPTY_WORDS}; non-empty payloads are referenced as given
   * for the specialized shapes and cloned for {@link ConN}.
   */
  public static Con of(int tag, Object[] refs, long[] words) {
    Object[] r = (refs == null || refs.length == 0) ? EMPTY_REFS : refs;
    long[] w = (words == null || words.length == 0) ? EMPTY_WORDS : words;
    if (r.length == 0 && w.length == 0) {
      return of0(tag);
    }
    return make(anonInfo(tag, r.length, w.length), w, r);
  }

  /** Anonymous one-reference constructor. */
  public static Con ofRef1(int tag, Object r0) {
    return new R1(anonInfo(tag, 1, 0), r0);
  }

  /** Anonymous two-reference constructor. */
  public static Con ofRef2(int tag, Object r0, Object r1) {
    return new R2(anonInfo(tag, 2, 0), r0, r1);
  }

  /**
   * ISO-06 TMC empty-loop marker: the initial {@code tmcHead}/{@code
   * tmcPrev} value. An identity-compared sentinel (never a list cell and
   * never {@code null}) so loop state carried through Fiber registers and
   * explicit-stack frames never holds Java {@code null}, which register
   * and frame scanners are not required to tolerate.
   */
  public static final Object TMC_EMPTY = new Object();

  /**
   * ISO-06 TMC cell allocation: a fresh {@link TmcR2} carrying {@code info}
   * with {@code head} in {@code r0} and a null tail. The cell is strictly
   * thread-local until {@link #tmcSeal} publishes the finished spine;
   * never expose it to another thread before the seal. Ordinary {@link
   * R2} cells keep exact JLS §17.5 constructor-return freeze semantics
   * (both fields final, no fence); only TMC cells use the explicit-link
   * plus single-seal-fence protocol below.
   */
  public static TmcR2 tmcCell(Info info, Object head) {
    return new TmcR2(info, head, null);
  }

  /**
   * ISO-06 TMC prepend cell: a fresh {@link TmcR2} carrying {@code info}
   * with {@code head} in {@code r0} and the already-built private spine in
   * {@code r1}. The cell is strictly thread-local until the spine is
   * published by the in-place TMC-spine flip (newest-first to oldest-first
   * with a single {@link VarHandle#storeStoreFence()}); never expose it to
   * another thread before that seal. Construction performs plain stores
   * only, so the same thread that built the spine observes every link.
   */
  public static TmcR2 tmcPrepend(Info info, Object head, Object tail) {
    return new TmcR2(info, head, tail);
  }

  private static boolean tmcIsEmpty(Object v) {
    return v == null || v == TMC_EMPTY;
  }

  /**
   * ISO-06 TMC link step: appends {@code cell} after {@code prev} (unless
   * {@code prev} is still {@link #TMC_EMPTY}) and answers the spine head
   * ({@code cell} for the first link, otherwise {@code head}). Both links
   * and the head stay thread-local until {@link #tmcSeal}; discarding them
   * (for example when an async exception unwinds the loop) frees the
   * partial spine without publishing anything.
   */
  public static Object tmcLink(Object head, Object prev, Object cell) {
    if (!tmcIsEmpty(prev)) {
      ((TmcR2) prev).setTailTmc(cell);
    }
    return tmcIsEmpty(head) ? cell : head;
  }

  /**
   * ISO-06 TMC seal: links the finished {@code tail} after {@code prev}
   * (unless {@code prev} is still {@link #TMC_EMPTY}) and publishes the
   * spine. Returns {@code tail} unchanged when no cell was built (empty
   * input: nothing to publish); otherwise executes exactly one {@link
   * VarHandle#storeStoreFence()} so cross-thread readers observe every
   * {@code r0}/{@code r1} frozen with no reader fence (ADR 0013 §1
   * publication, equivalent to constructor-return freeze).
   */
  public static Object tmcSeal(Object head, Object prev, Object tail) {
    if (!tmcIsEmpty(prev)) {
      ((TmcR2) prev).setTailTmc(tail);
    }
    if (tmcIsEmpty(head)) {
      return tail;
    }
    VarHandle.storeStoreFence();
    return head;
  }

  /**
   * ISO-06 TMC chunked-accumulator prepend: records {@code elem} in the
   * worker-private accumulator {@code acc}. The accumulator is a small state
   * machine over three shapes, all genuine {@link Con} values so the
   * finished chain materializes through {@code materializeTmcSlab} with no
   * STG-visible distinction:
   *
   * <ul>
   *   <li>Empty (null, {@link #TMC_EMPTY}, or the genuine source-level {@code
   *       []} nil cell the rewritten worker loop is entered with): a genuine
   *       {@code []} mints the exact 1-element {@link R2} cell directly (one
   *       24 B object, no slab, no array); a null/{@code TMC_EMPTY} sentinel
   *       (synthetic tests only) mints the root {@link TmcSlab} instead.</li>
   *   <li>One element (a same-{@code info} {@link R2} whose tail is a {@link
   *       C0}): the second element converts the cell into a root {@link
   *       TmcSlab} holding both heads ({@code len == 2}), so short benchmark
   *       and combinator lists never pay slab overhead per element.</li>
   *   <li>Two or more elements (a same-{@code info} {@link TmcSlab}): an
   *       unsealed slab with a free slot appends in place (no allocation,
   *       and in particular no per-element {@link R2}); a full or sealed
   *       slab chains a fresh slab down the 8/32/256 geometric ladder.</li>
   * </ul>
   *
   * <p>The slab chain is strictly thread-local until materialization, exactly
   * like the {@code TmcR2} spine protocol ({@link #tmcCell}, {@link #tmcLink},
   * {@link #tmcSeal}); never expose it to another thread first. A slab that
   * fills up is sealed (volatile release) at fill time, which freezes its
   * {@code len} and publishes its slots; appending never touches a sealed
   * slab. {@code elem} must be a non-null WHNF value (registers never hold
   * null; see {@link #TMC_EMPTY}).
   *
   * @throws IllegalArgumentException when {@code acc} is none of the three
   *     shapes above (a compiler-pipeline bug: the worker register holds a
   *     foreign accumulator such as a multi-element spine or a thunk)
   */
  public static Con tmcSlabPrepend(Info info, Object elem, Object acc) {
    // B3 (perf-con-info-b3): the steady-state in-place append stays inline
    // in this hot entry (under FreqInlineSize); every allocating arm moves
    // to tmcSlabPrependSlow, which runs at most once per slab/list.
    if (acc instanceof TmcSlab s && s.info == info && !s.sealed && s.len < s.cap) {
      s.elems[s.len++] = elem;
      if (s.len == s.cap) {
        s.sealed = true;
      }
      return s;
    }
    return tmcSlabPrependSlow(info, elem, acc);
  }

  /**
   * B3 cold arm of {@link #tmcSlabPrepend}: slab chaining, the 1-element
   * {@code R2} to root-slab conversion, genuine-nil and synthetic-empty
   * entry, and the foreign-accumulator refusal. Runs at most once per
   * slab or list (never on the steady-state append path), so it may
   * exceed FreqInlineSize without costing the hot loop any inline
   * budget. Behavior is identical to the old fall-through arms.
   */
  private static Con tmcSlabPrependSlow(Info info, Object elem, Object acc) {
    if (acc instanceof TmcSlab s && s.info == info) {
      TmcSlab slab = new TmcSlab(info, s, s.baseCount + s.len, TmcSlab.nextCap(s));
      slab.elems[slab.len++] = elem;
      if (slab.len == slab.cap) {
        slab.sealed = true;
      }
      return slab;
    }
    if (acc instanceof R2 r2 && r2.info == info && r2.r1 instanceof C0) {
      // Second element: convert the 1-element fast-path cell into a root
      // slab holding both heads oldest-first. Plain stores on a
      // thread-local chain; the R2's final fields are safely readable.
      TmcSlab slab = new TmcSlab(info, null, 0, TmcSlab.nextCap(null));
      slab.elems[slab.len++] = r2.r0;
      slab.elems[slab.len++] = elem;
      if (slab.len == slab.cap) {
        slab.sealed = true;
      }
      return slab;
    }
    if (acc instanceof C0 nil) {
      // First element of a real loop: the exact 1-element spine cell. If
      // the loop exits here, materialization returns this cell untouched.
      return new R2(info, elem, nil);
    }
    if (tmcIsEmpty(acc)) {
      // Synthetic-test entry without a genuine nil cell: mint the root slab
      // directly so null/TMC_EMPTY harnesses keep working.
      TmcSlab slab = new TmcSlab(info, null, 0, TmcSlab.nextCap(null));
      slab.elems[slab.len++] = elem;
      return slab;
    }
    throw tmcForeignFailure(acc);
  }

  /** Anonymous three-reference constructor. */
  public static Con ofRef3(int tag, Object r0, Object r1, Object r2) {
    return new R3(anonInfo(tag, 3, 0), r0, r1, r2);
  }

  /** Anonymous four-reference constructor. */
  public static Con ofRef4(int tag, Object r0, Object r1, Object r2, Object r3) {
    return new R4(anonInfo(tag, 4, 0), r0, r1, r2, r3);
  }

  /** Anonymous five-reference constructor (W25: wide AST nodes). */
  public static Con ofRef5(
      int tag, Object r0, Object r1, Object r2, Object r3, Object r4) {
    return new R5(anonInfo(tag, 5, 0), r0, r1, r2, r3, r4);
  }

  /** Anonymous six-reference constructor (W25). */
  public static Con ofRef6(
      int tag, Object r0, Object r1, Object r2, Object r3, Object r4, Object r5) {
    return new R6(anonInfo(tag, 6, 0), r0, r1, r2, r3, r4, r5);
  }

  /** Anonymous seven-reference constructor (W25). */
  public static Con ofRef7(int tag, Object r0, Object r1, Object r2, Object r3,
      Object r4, Object r5, Object r6) {
    return new R7(anonInfo(tag, 7, 0), r0, r1, r2, r3, r4, r5, r6);
  }

  /** Anonymous eight-reference constructor (W25: CSG octrees). */
  public static Con ofRef8(int tag, Object r0, Object r1, Object r2, Object r3,
      Object r4, Object r5, Object r6, Object r7) {
    return new R8(anonInfo(tag, 8, 0), r0, r1, r2, r3, r4, r5, r6, r7);
  }

  /** Anonymous one-word constructor. */
  public static Con ofWord1(int tag, long w0) {
    return new W1(anonInfo(tag, 0, 1), w0);
  }

  /** Anonymous two-word constructor. */
  public static Con ofWord2(int tag, long w0, long w1) {
    return new W2(anonInfo(tag, 0, 2), w0, w1);
  }

  /** Anonymous one-word plus one-reference constructor. */
  public static Con ofRef1Word1(int tag, Object r0, long w0) {
    return new W1R1(anonInfo(tag, 1, 1), w0, r0);
  }

  /** Anonymous one-word plus two-reference constructor. */
  public static Con ofRef2Word1(int tag, Object r0, Object r1, long w0) {
    return new W1R2(anonInfo(tag, 2, 1), w0, r0, r1);
  }

  /** Anonymous one-word plus two-reference constructor (word-first spelling). */
  public static Con ofWord1Ref2(int tag, long w0, Object r0, Object r1) {
    return new W1R2(anonInfo(tag, 2, 1), w0, r0, r1);
  }

  /** Anonymous two-word plus one-reference constructor. */
  public static Con ofWord2Ref1(int tag, long w0, long w1, Object r0) {
    return new W2R1(anonInfo(tag, 1, 2), w0, w1, r0);
  }

  /** Anonymous two-word plus two-reference constructor. */
  public static Con ofWord2Ref2(int tag, long w0, long w1, Object r0, Object r1) {
    return new W2R2(anonInfo(tag, 2, 2), w0, w1, r0, r1);
  }

  /** Anonymous two-word plus three-reference constructor. */
  public static Con ofWord2Ref3(
      int tag, long w0, long w1, Object r0, Object r1, Object r2) {
    return new W2R3(anonInfo(tag, 3, 2), w0, w1, r0, r1, r2);
  }

  /** Anonymous three-word constructor (W21-1: unpacked 3D vectors/bounds). */
  public static Con ofWord3(int tag, long w0, long w1, long w2) {
    return new W3(anonInfo(tag, 0, 3), w0, w1, w2);
  }

  /** Anonymous four-word constructor (W21-1). */
  public static Con ofWord4(int tag, long w0, long w1, long w2, long w3) {
    return new W4(anonInfo(tag, 0, 4), w0, w1, w2, w3);
  }

  /** Anonymous one-word plus three-reference constructor (W21-1: Set Bin). */
  public static Con ofWord1Ref3(int tag, long w0, Object r0, Object r1, Object r2) {
    return new W1R3(anonInfo(tag, 3, 1), w0, r0, r1, r2);
  }

  /** Anonymous one-word plus four-reference constructor (W21-1: Map Bin). */
  public static Con ofWord1Ref4(
      int tag, long w0, Object r0, Object r1, Object r2, Object r3) {
    return new W1R4(anonInfo(tag, 4, 1), w0, r0, r1, r2, r3);
  }

  /** Anonymous three-word plus one-reference constructor (W25: 3D-plus-child). */
  public static Con ofWord3Ref1(int tag, long w0, long w1, long w2, Object r0) {
    return new W3R1(anonInfo(tag, 1, 3), w0, w1, w2, r0);
  }

  /** No fields. */
  public static sealed class C0 extends Con permits CompactOwned.C0 {
    /** W19-3 inline tag: fits the 4B alignment slack, C0 stays 16B. */
    public final int tag;

    public C0(Info info) {
      super(info);
      this.tag = info != null ? info.tag : 0;
    }

    @Override
    public int tag() {
      return tag;
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      throw conRefFailure("C0", i);
    }

    @Override
    public long word(int i) {
      throw conWordFailure("C0", i);
    }

    @Override
    public Object ref0() {
      throw conRefFailure("C0", 0);
    }

    @Override
    public Object ref1() {
      throw conRefFailure("C0", 1);
    }

    @Override
    public long word0() {
      throw conWordFailure("C0", 0);
    }
  }

  /** One word field. */
  public static sealed class W1 extends Con permits CompactOwned.W1 {
    /** W19-3 inline tag: fits the 4B alignment slack, W1 stays 24B. */
    public final int tag;
    public final long w0;

    public W1(Info info, long w0) {
      super(info);
      this.tag = info != null ? info.tag : 0;
      this.w0 = w0;
    }

    @Override
    public int tag() {
      return tag;
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public Object ref(int i) {
      throw conRefFailure("W1", i);
    }

    @Override
    public long word(int i) {
      if (i == 0) {
        return w0;
      }
      throw conWordFailure("W1", i);
    }

    @Override
    public Object ref0() {
      throw conRefFailure("W1", 0);
    }

    @Override
    public Object ref1() {
      throw conRefFailure("W1", 1);
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /** Two word fields. */
  public static sealed class W2 extends Con permits CompactOwned.W2 {
    /** W19-3 inline tag: fits the 4B alignment slack, W2 stays 32B. */
    public final int tag;
    public final long w0;
    public final long w1;

    public W2(Info info, long w0, long w1) {
      super(info);
      this.tag = info != null ? info.tag : 0;
      this.w0 = w0;
      this.w1 = w1;
    }

    @Override
    public int tag() {
      return tag;
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public Object ref(int i) {
      throw conRefFailure("W2", i);
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw conWordFailure("W2", i);
      };
    }

    @Override
    public Object ref0() {
      throw conRefFailure("W2", 0);
    }

    @Override
    public Object ref1() {
      throw conRefFailure("W2", 1);
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /** One reference field. */
  public static sealed class R1 extends Con permits CompactOwned.R1 {
    public final Object r0;

    public R1(Info info, Object r0) {
      super(info);
      this.r0 = r0;
    }

    @Override
    public int refCount() {
      return 1;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      if (i == 0) {
        return r0;
      }
      throw conRefFailure("R1", i);
    }

    @Override
    public long word(int i) {
      throw conWordFailure("R1", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      throw conRefFailure("R1", 1);
    }

    @Override
    public long word0() {
      throw conWordFailure("R1", 0);
    }
  }

  /**
   * Two reference fields.
   *
   * <p>Both fields are {@code final}: ordinary construction publishes
   * through the exact JLS §17.5 constructor-return freeze with zero
   * fences and full C2 final-field folding. The ISO-06 TMC
   * destination-passing loop never mutates this class; it links through
   * {@link TmcR2} and publishes with the single {@link Con#tmcSeal} fence.
   * The W19-3 inline tag keeps its declaration order, name, and descriptor,
   * so separate JARs link and lay out identically (still 24 bytes under
   * {@code -XX:+UseCompactObjectHeaders}).
   */
  public static sealed class R2 extends Con permits CompactOwned.R2 {
    /** W19-3 inline tag: fits the 4B alignment slack, R2 stays 24B. */
    public final int tag;
    public final Object r0;
    public final Object r1;

    public R2(Info info, Object r0, Object r1) {
      super(info);
      this.tag = info != null ? info.tag : 0;
      this.r0 = r0;
      this.r1 = r1;
    }

    @Override
    public int tag() {
      return tag;
    }

    @Override
    public int refCount() {
      return 2;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        default -> throw conRefFailure("R2", i);
      };
    }

    @Override
    public long word(int i) {
      throw conWordFailure("R2", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      throw conWordFailure("R2", 0);
    }
  }

  /**
   * ISO-06 (Tail Modulo Cons) destination-passing cell: a two-reference
   * constructor like {@link R2}, except the tail slot is a package-private
   * mutable link used exclusively by the thread-local TMC spine protocol
   * ({@link Con#tmcCell}, {@link Con#tmcLink}, {@link Con#tmcSeal}).
   *
   * <p>Cells under construction are strictly thread-local and unescaped;
   * each tail slot is stored exactly once (opaque, never a per-link
   * fence) and the finished spine is published by the single {@link
   * VarHandle#storeStoreFence()} in {@link Con#tmcSeal} before the head
   * escapes. Never publish a {@code TmcR2} by any other path: unlike
   * {@link R2}, this class has no JLS §17.5 freeze covering the tail
   * slot. The head field stays final and the layout stays 24 bytes under
   * {@code -XX:+UseCompactObjectHeaders}, so sealed spines trace and copy
   * exactly like {@link R2}.
   */
  public static final class TmcR2 extends Con {
    public final Object r0;
    /** TMC tail link: written once pre-seal, read after the seal fence. */
    Object r1;

    /** Opaque access to {@link #r1} for the TMC link protocol. */
    private static final VarHandle R1_VH;

    static {
      try {
        R1_VH = MethodHandles.lookup().findVarHandle(TmcR2.class, "r1", Object.class);
      } catch (ReflectiveOperationException e) {
        throw new ExceptionInInitializerError(e);
      }
    }

    public TmcR2(Info info, Object r0, Object r1) {
      super(info);
      this.r0 = r0;
      this.r1 = r1;
    }

    /**
     * ISO-06 TMC tail link: stores {@code next} into this cell's tail slot.
     * Call only while the spine under construction is strictly thread-local
     * and unescaped (the destination-passing loop phase); once per cell.
     * An opaque store keeps concurrent reads coherent; cross-thread
     * publication is established later by the single {@code tmcSeal} fence
     * over the whole spine, never by per-link fences.
     */
    void setTailTmc(Object next) {
      R1_VH.setOpaque(this, next);
    }

    @Override
    public int refCount() {
      return 2;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        default -> throw conRefFailure("TmcR2", i);
      };
    }

    @Override
    public long word(int i) {
      throw conWordFailure("TmcR2", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      throw conWordFailure("TmcR2", 0);
    }
  }

  /**
   * ISO-06 (Tail Modulo Cons) chunked accumulator: a chain of geometrically
   * sized slabs that replaces the one-cell-per-element {@link TmcR2}
   * accumulator. Each slab holds up to {@link #cap} heads newest-last in
   * {@link #elems} and links the previous slab through {@link #prev}; {@link
   * #baseCount} counts every element in the older slabs, so {@link
   * #totalCount()} is {@code baseCount + len} with no chain walk.
   *
   * <p>Geometric ladder ({@link #nextCap}): the root slab holds {@link
   * #SLAB_ROOT} elements, the next {@link #SLAB_NEXT}, then every further
   * slab {@link #SLAB_SIZE}. Short 1..40-element lists (the common
   * benchmark/combinator shape) therefore pay one small array instead of a
   * 256-slot zero-fill, while 462,610-element parsers still amortize to one
   * slab object plus one array per 256 elements.
   *
   * <p>Slabs are strictly thread-local while under construction (see {@link
   * #tmcSlabPrepend}); a slab that fills up is {@link #sealed} exactly once
   * (volatile release over its slots) and never appended to again. The
   * finished chain materializes into a genuine {@link R2} spine (see {@code
   * materializeTmcSlab}); the materializer publishes with a single {@link
   * VarHandle#storeStoreFence()}, so unlike {@link R2} this class carries no
   * JLS §17.5 constructor-return freeze and must never escape before
   * materialization.
   *
   * <p>Reachability: {@link #refCount()} covers the {@code len} live slots
   * plus the {@link #prev} link, and {@link #ref(int)} reads slots {@code
   * 0..len} (slots first, then {@code prev}), so tracers that read through
   * the {@code Con} virtuals observe every element and the whole chain.
   * {@code cap} adds no references.
   */
  public static final class TmcSlab extends Con {
    /** Steady-state slab capacity; one slab object plus one array per 256 elements. */
    public static final int SLAB_SIZE = 256;
    /** Root-slab capacity: short lists never allocate a 256-slot array. */
    public static final int SLAB_ROOT = 8;
    /** Second-slab capacity on the 8/32/256 ladder. */
    public static final int SLAB_NEXT = 32;

    /**
     * Capacity ladder for a fresh slab chained after {@code prev}: root 8,
     * then 32, then steady-state 256. Pure function of the chain shape, so
     * every thread computes the same ladder with no coordination.
     */
    public static int nextCap(TmcSlab prev) {
      if (prev == null) {
        return SLAB_ROOT;
      }
      if (prev.cap <= SLAB_ROOT) {
        return SLAB_NEXT;
      }
      return SLAB_SIZE;
    }

    /** Slot store, sized {@code cap}; only {@code elems[0..len)} are live. */
    public final Object[] elems;
    /** Older slabs, null at the bottom of the chain. */
    public final TmcSlab prev;
    /** Elements in {@link #prev} and older (frozen at construction). */
    public final int baseCount;
    /** Slab capacity (frozen at construction): one of 8, 32, 256. */
    public final int cap;
    /** Live slots in {@link #elems}; frozen once {@link #sealed} is set. */
    int len;
    /**
     * Fill marker: set (volatile release) exactly when the slab fills up
     * ({@code len == cap}). A sealed slab is immutable; prepending chains a
     * fresh slab instead.
     */
    volatile boolean sealed;

    public TmcSlab(Info info, TmcSlab prev, int baseCount) {
      this(info, prev, baseCount, SLAB_SIZE);
    }

    public TmcSlab(Info info, TmcSlab prev, int baseCount, int cap) {
      super(info);
      this.elems = new Object[cap];
      this.prev = prev;
      this.baseCount = baseCount;
      this.cap = cap;
    }

    /** Elements in this chain ({@link #baseCount} plus the live slots). */
    public long totalCount() {
      return (long) baseCount + (long) len;
    }

    @Override
    public int refCount() {
      return len + (prev != null ? 1 : 0);
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      if (i >= 0 && i < len) {
        return elems[i];
      }
      if (i == len && prev != null) {
        return prev;
      }
      throw conRefFailure("TmcSlab", i);
    }

    @Override
    public long word(int i) {
      throw conWordFailure("TmcSlab", i);
    }

    @Override
    public Object ref0() {
      if (len > 0) {
        return elems[0];
      }
      if (prev != null) {
        return prev;
      }
      throw conRefFailure("TmcSlab", 0);
    }

    @Override
    public Object ref1() {
      if (len > 1) {
        return elems[1];
      }
      if (len == 1 && prev != null) {
        return prev;
      }
      throw conRefFailure("TmcSlab", 1);
    }

    @Override
    public long word0() {
      throw conWordFailure("TmcSlab", 0);
    }
  }

  /** One word field and one reference field. */
  public static sealed class W1R1 extends Con permits CompactOwned.W1R1 {
    public final long w0;
    public final Object r0;

    public W1R1(Info info, long w0, Object r0) {
      super(info);
      this.w0 = w0;
      this.r0 = r0;
    }

    @Override
    public int refCount() {
      return 1;
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public Object ref(int i) {
      if (i == 0) {
        return r0;
      }
      throw conRefFailure("W1R1", i);
    }

    @Override
    public long word(int i) {
      if (i == 0) {
        return w0;
      }
      throw conWordFailure("W1R1", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      throw conRefFailure("W1R1", 1);
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /** Three reference fields. */
  public static sealed class R3 extends Con permits CompactOwned.R3 {
    public final Object r0;
    public final Object r1;
    public final Object r2;

    public R3(Info info, Object r0, Object r1, Object r2) {
      super(info);
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
    }

    @Override
    public int refCount() {
      return 3;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        default -> throw conRefFailure("R3", i);
      };
    }

    @Override
    public long word(int i) {
      throw conWordFailure("R3", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      throw conWordFailure("R3", 0);
    }
  }

  /** Four reference fields. */
  public static sealed class R4 extends Con permits CompactOwned.R4 {
    /** W19-3 inline tag: fits the 4B alignment slack, R4 stays 32B. */
    public final int tag;
    public final Object r0;
    public final Object r1;
    public final Object r2;
    public final Object r3;

    public R4(Info info, Object r0, Object r1, Object r2, Object r3) {
      super(info);
      this.tag = info != null ? info.tag : 0;
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
      this.r3 = r3;
    }

    @Override
    public int tag() {
      return tag;
    }

    @Override
    public int refCount() {
      return 4;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        case 3 -> r3;
        default -> throw conRefFailure("R4", i);
      };
    }

    @Override
    public long word(int i) {
      throw conWordFailure("R4", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      throw conWordFailure("R4", 0);
    }
  }

  /** One word field and two reference fields. */
  public static sealed class W1R2 extends Con permits CompactOwned.W1R2 {
    /** W19-3 inline tag: fits the 4B alignment slack, W1R2 stays 32B. */
    public final int tag;
    public final long w0;
    public final Object r0;
    public final Object r1;

    public W1R2(Info info, long w0, Object r0, Object r1) {
      super(info);
      this.tag = info != null ? info.tag : 0;
      this.w0 = w0;
      this.r0 = r0;
      this.r1 = r1;
    }

    @Override
    public int tag() {
      return tag;
    }

    @Override
    public int refCount() {
      return 2;
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        default -> throw conRefFailure("W1R2", i);
      };
    }

    @Override
    public long word(int i) {
      if (i == 0) {
        return w0;
      }
      throw conWordFailure("W1R2", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /** Two word fields and one reference field. */
  public static sealed class W2R1 extends Con permits CompactOwned.W2R1 {
    public final long w0;
    public final long w1;
    public final Object r0;

    public W2R1(Info info, long w0, long w1, Object r0) {
      super(info);
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
    }

    @Override
    public int refCount() {
      return 1;
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public Object ref(int i) {
      if (i == 0) {
        return r0;
      }
      throw conRefFailure("W2R1", i);
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw conWordFailure("W2R1", i);
      };
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      throw conRefFailure("W2R1", 1);
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /** Two word fields and two reference fields. */
  public static sealed class W2R2 extends Con permits CompactOwned.W2R2 {
    /** W19-3 inline tag: fits the 4B alignment slack, W2R2 stays 40B. */
    public final int tag;
    public final long w0;
    public final long w1;
    public final Object r0;
    public final Object r1;

    public W2R2(Info info, long w0, long w1, Object r0, Object r1) {
      super(info);
      this.tag = info != null ? info.tag : 0;
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
      this.r1 = r1;
    }

    @Override
    public int tag() {
      return tag;
    }

    @Override
    public int refCount() {
      return 2;
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        default -> throw conRefFailure("W2R2", i);
      };
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw conWordFailure("W2R2", i);
      };
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /** Two word fields and three reference fields. */
  public static sealed class W2R3 extends Con permits CompactOwned.W2R3 {
    public final long w0;
    public final long w1;
    public final Object r0;
    public final Object r1;
    public final Object r2;

    public W2R3(Info info, long w0, long w1, Object r0, Object r1, Object r2) {
      super(info);
      this.w0 = w0;
      this.w1 = w1;
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
    }

    @Override
    public int refCount() {
      return 3;
    }

    @Override
    public int wordCount() {
      return 2;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        default -> throw conRefFailure("W2R3", i);
      };
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        default -> throw conWordFailure("W2R3", i);
      };
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /**
   * Three word fields plus one reference field (W25 wide-flat shape:
   * 3D-plus-child nodes). One heap object, zero {@code long[]}/{@code
   * Object[]} (previously {@link Shape#N} with 2 array allocations).
   * W27: {@code <init>} stays pure for C2/Graal escape analysis; static-pointer
   * fingerprint registration runs post-construction in factories. No inline tag:
   * at 40B the 4-byte copy would push the row to 48B, so the tag reads
   * through {@link #info} like the other no-slack siblings.
   */
  public static sealed class W3R1 extends Con permits CompactOwned.W3R1 {
    public final long w0;
    public final long w1;
    public final long w2;
    public final Object r0;

    public W3R1(Info info, long w0, long w1, long w2, Object r0) {
      super(info);
      this.w0 = w0;
      this.w1 = w1;
      this.w2 = w2;
      this.r0 = r0;
    }

    @Override
    public int refCount() {
      return 1;
    }

    @Override
    public int wordCount() {
      return 3;
    }

    @Override
    public Object ref(int i) {
      if (i == 0) {
        return r0;
      }
      throw conRefFailure("W3R1", i);
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        case 2 -> w2;
        default -> throw conWordFailure("W3R1", i);
      };
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      throw conRefFailure("W3R1", 1);
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /**
   * Five reference fields (W25 wide-flat shape: wide AST nodes). No
   * inline tag: at 32B the copy would push the row to 40B.
   */
  public static sealed class R5 extends Con permits CompactOwned.R5 {
    public final Object r0;
    public final Object r1;
    public final Object r2;
    public final Object r3;
    public final Object r4;

    public R5(Info info, Object r0, Object r1, Object r2, Object r3, Object r4) {
      super(info);
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
      this.r3 = r3;
      this.r4 = r4;
    }

    @Override
    public int refCount() {
      return 5;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        case 3 -> r3;
        case 4 -> r4;
        default -> throw conRefFailure("R5", i);
      };
    }

    @Override
    public long word(int i) {
      throw conWordFailure("R5", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      throw conWordFailure("R5", 0);
    }
  }

  /**
   * Six reference fields (W25 wide-flat shape). The 4-byte alignment
   * slack absorbs the inline tag with zero heap growth ({@code R6}
   * stays 40B under {@code -XX:+UseCompactObjectHeaders}).
   */
  public static sealed class R6 extends Con permits CompactOwned.R6 {
    /** W25 inline tag: fits the 4B alignment slack, R6 stays 40B. */
    public final int tag;
    public final Object r0;
    public final Object r1;
    public final Object r2;
    public final Object r3;
    public final Object r4;
    public final Object r5;

    public R6(Info info, Object r0, Object r1, Object r2, Object r3, Object r4,
        Object r5) {
      super(info);
      this.tag = info != null ? info.tag : 0;
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
      this.r3 = r3;
      this.r4 = r4;
      this.r5 = r5;
    }

    @Override
    public int tag() {
      return tag;
    }

    @Override
    public int refCount() {
      return 6;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        case 3 -> r3;
        case 4 -> r4;
        case 5 -> r5;
        default -> throw conRefFailure("R6", i);
      };
    }

    @Override
    public long word(int i) {
      throw conWordFailure("R6", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      throw conWordFailure("R6", 0);
    }
  }

  /**
   * Seven reference fields (W25 wide-flat shape). No inline tag: at
   * 40B the copy would push the row to 48B.
   */
  public static sealed class R7 extends Con permits CompactOwned.R7 {
    public final Object r0;
    public final Object r1;
    public final Object r2;
    public final Object r3;
    public final Object r4;
    public final Object r5;
    public final Object r6;

    public R7(Info info, Object r0, Object r1, Object r2, Object r3, Object r4,
        Object r5, Object r6) {
      super(info);
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
      this.r3 = r3;
      this.r4 = r4;
      this.r5 = r5;
      this.r6 = r6;
    }

    @Override
    public int refCount() {
      return 7;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        case 3 -> r3;
        case 4 -> r4;
        case 5 -> r5;
        case 6 -> r6;
        default -> throw conRefFailure("R7", i);
      };
    }

    @Override
    public long word(int i) {
      throw conWordFailure("R7", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      throw conWordFailure("R7", 0);
    }
  }

  /**
   * Eight reference fields (W25 wide-flat shape: CSG octrees). The
   * 4-byte alignment slack absorbs the inline tag with zero heap
   * growth ({@code R8} stays 48B under {@code
   * -XX:+UseCompactObjectHeaders}).
   */
  public static sealed class R8 extends Con permits CompactOwned.R8 {
    /** W25 inline tag: fits the 4B alignment slack, R8 stays 48B. */
    public final int tag;
    public final Object r0;
    public final Object r1;
    public final Object r2;
    public final Object r3;
    public final Object r4;
    public final Object r5;
    public final Object r6;
    public final Object r7;

    public R8(Info info, Object r0, Object r1, Object r2, Object r3, Object r4,
        Object r5, Object r6, Object r7) {
      super(info);
      this.tag = info != null ? info.tag : 0;
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
      this.r3 = r3;
      this.r4 = r4;
      this.r5 = r5;
      this.r6 = r6;
      this.r7 = r7;
    }

    @Override
    public int tag() {
      return tag;
    }

    @Override
    public int refCount() {
      return 8;
    }

    @Override
    public int wordCount() {
      return 0;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        case 3 -> r3;
        case 4 -> r4;
        case 5 -> r5;
        case 6 -> r6;
        case 7 -> r7;
        default -> throw conRefFailure("R8", i);
      };
    }

    @Override
    public long word(int i) {
      throw conWordFailure("R8", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      throw conWordFailure("R8", 0);
    }
  }

  /**
   * One word field plus three reference fields (W21-1 cliff shape: {@code
   * Data.Set.Internal.Bin !Size !a !(Set a) !(Set a)}). One heap object,
   * zero {@code long[]}/{@code Object[]} (previously 5 allocations on
   * {@link Shape#N}). No inline tag: like every sibling flat shape on this
   * branch the tag reads through {@link #info}.
   */
  public static sealed class W1R3 extends Con permits W1R3Owned {
    public final long w0;
    public final Object r0;
    public final Object r1;
    public final Object r2;

    public W1R3(Info info, long w0, Object r0, Object r1, Object r2) {
      super(info);
      this.w0 = w0;
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
    }

    @Override
    public int refCount() {
      return 3;
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        default -> throw conRefFailure("W1R3", i);
      };
    }

    @Override
    public long word(int i) {
      if (i == 0) {
        return w0;
      }
      throw conWordFailure("W1R3", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /**
   * One word field plus four reference fields (W21-1 cliff shape: {@code
   * Data.Map.Internal.Bin !Size !k a !(Map k a) !(Map k a)} for every
   * boxed key {@code k}). One heap object, zero arrays. No inline tag.
   */
  public static sealed class W1R4 extends Con permits W1R4Owned {
    public final long w0;
    public final Object r0;
    public final Object r1;
    public final Object r2;
    public final Object r3;

    public W1R4(Info info, long w0, Object r0, Object r1, Object r2, Object r3) {
      super(info);
      this.w0 = w0;
      this.r0 = r0;
      this.r1 = r1;
      this.r2 = r2;
      this.r3 = r3;
    }

    @Override
    public int refCount() {
      return 4;
    }

    @Override
    public int wordCount() {
      return 1;
    }

    @Override
    public Object ref(int i) {
      return switch (i) {
        case 0 -> r0;
        case 1 -> r1;
        case 2 -> r2;
        case 3 -> r3;
        default -> throw conRefFailure("W1R4", i);
      };
    }

    @Override
    public long word(int i) {
      if (i == 0) {
        return w0;
      }
      throw conWordFailure("W1R4", i);
    }

    @Override
    public Object ref0() {
      return r0;
    }

    @Override
    public Object ref1() {
      return r1;
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /**
   * Three word fields (W21-1 cliff shape: unpacked 3D {@code (Double#,
   * Double#, Double#)} vectors/bounds). One heap object, zero arrays. Like
   * the other multi-word siblings the static-pointer fingerprint registers
   * when present ({@link #noteConstructed}).
   */
  public static sealed class W3 extends Con permits W3Owned {
    public final long w0;
    public final long w1;
    public final long w2;

    public W3(Info info, long w0, long w1, long w2) {
      super(info);
      this.w0 = w0;
      this.w1 = w1;
      this.w2 = w2;
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public int wordCount() {
      return 3;
    }

    @Override
    public Object ref(int i) {
      throw conRefFailure("W3", i);
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        case 2 -> w2;
        default -> throw conWordFailure("W3", i);
      };
    }

    @Override
    public Object ref0() {
      throw conRefFailure("W3", 0);
    }

    @Override
    public Object ref1() {
      throw conRefFailure("W3", 1);
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /**
   * Four word fields (W21-1 cliff shape). One heap object, zero arrays.
   * Static-pointer fingerprint registers like the other multi-word
   * siblings.
   */
  public static sealed class W4 extends Con permits W4Owned {
    public final long w0;
    public final long w1;
    public final long w2;
    public final long w3;

    public W4(Info info, long w0, long w1, long w2, long w3) {
      super(info);
      this.w0 = w0;
      this.w1 = w1;
      this.w2 = w2;
      this.w3 = w3;
    }

    @Override
    public int refCount() {
      return 0;
    }

    @Override
    public int wordCount() {
      return 4;
    }

    @Override
    public Object ref(int i) {
      throw conRefFailure("W4", i);
    }

    @Override
    public long word(int i) {
      return switch (i) {
        case 0 -> w0;
        case 1 -> w1;
        case 2 -> w2;
        case 3 -> w3;
        default -> throw conWordFailure("W4", i);
      };
    }

    @Override
    public Object ref0() {
      throw conRefFailure("W4", 0);
    }

    @Override
    public Object ref1() {
      throw conRefFailure("W4", 1);
    }

    @Override
    public long word0() {
      return w0;
    }
  }

  /**
   * W21-1 region-owned carriers for the four cliff shapes, built by {@link
   * #makeOwned} (never aliased to the singletons or the {@code
   * INTLIKE}/{@code CHARLIKE} static boxes, same rule as {@link
   * CompactOwned}). They live in this nest — rather than alongside the
   * older shapes in {@link CompactOwned} — so the W21-1 slice touches only
   * its owned files while keeping every existing carrier census green; an
   * integration follow-up that owns the compact seam may relocate them to
   * {@link CompactOwned} (updating the four {@code permits} clauses and
   * the four {@link #makeOwned} arms) with zero behavioral change. Each
   * carries the same strong per-member {@code owner} edge, so any live
   * member retains the whole region across arbitrary {@code System.gc()}
   * cycles; ordinary (non-region) allocations never set an owner and never
   * trip the compact switchpoints.
   */
  static final class W1R3Owned extends W1R3 {
    private volatile Object owner;

    W1R3Owned(Info info, long w0, Object r0, Object r1, Object r2, Object owner) {
      super(info, w0, r0, r1, r2);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Region-owned {@link W1R4} carrier; see {@link W1R3Owned}. */
  static final class W1R4Owned extends W1R4 {
    private volatile Object owner;

    W1R4Owned(Info info, long w0, Object r0, Object r1, Object r2, Object r3, Object owner) {
      super(info, w0, r0, r1, r2, r3);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Region-owned {@link W3} carrier; see {@link W1R3Owned}. */
  static final class W3Owned extends W3 {
    private volatile Object owner;

    W3Owned(Info info, long w0, long w1, long w2, Object owner) {
      super(info, w0, w1, w2);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Region-owned {@link W4} carrier; see {@link W1R3Owned}. */
  static final class W4Owned extends W4 {
    private volatile Object owner;

    W4Owned(Info info, long w0, long w1, long w2, long w3, Object owner) {
      super(info, w0, w1, w2, w3);
      this.owner = owner;
    }

    @Override
    public Object compactOwner() {
      return owner;
    }

    @Override
    public void setCompactOwner(Object region) {
      owner = region;
    }
  }

  /** Any other shape. The arrays are never written after construction. */
  public static sealed class ConN extends Con permits CompactOwned.ConN {
    /** W19-3 inline tag: fits the 4B alignment slack, ConN stays 24B. */
    public final int tag;
    private final long[] w;
    private final Object[] r;

    public ConN(Info info, long[] w, Object[] r) {
      this(info, w, r, false);
    }

    /**
     * W21-1 ownership-taking constructor behind {@link #ofTrustedArrays}.
     * With {@code trusted} the caller arrays install directly (no clone);
     * otherwise the public defensive-clone behavior runs unchanged.
     */
    private ConN(Info info, long[] w, Object[] r, boolean trusted) {
      super(info);
      this.tag = info != null ? info.tag : 0;
      this.w = (w == null || w.length == 0) ? EMPTY_WORDS : (trusted ? w : w.clone());
      this.r = (r == null || r.length == 0) ? EMPTY_REFS : (trusted ? r : r.clone());
    }

    @Override
    public int tag() {
      return tag;
    }

    public long w(int i) {
      return w[i];
    }

    public Object r(int i) {
      return r[i];
    }

    @Override
    public int refCount() {
      return r.length;
    }

    @Override
    public int wordCount() {
      return w.length;
    }

    @Override
    public Object ref(int i) {
      return r[i];
    }

    @Override
    public long word(int i) {
      return w[i];
    }

    @Override
    public Object ref0() {
      return r[0];
    }

    @Override
    public Object ref1() {
      return r[1];
    }

    @Override
    public long word0() {
      return w[0];
    }
  }

  /**
   * W21-1 trusted {@link Shape#N} factory for freshly allocated lanes.
   * Returns a plain {@link ConN} (so every {@code instanceof ConN}
   * consumer keeps working) that takes direct ownership of {@code
   * words}/{@code refs} WITHOUT cloning: the caller must hand over arrays
   * it freshly allocated and never shares (exactly what {@code
   * Codegen.allocate} emits: {@code new long[w]} / {@code new Object[r]}
   * filled once), so the {@code ConN} build costs one object instead of
   * cloning both arrays a second time. Null or empty lanes canonicalize
   * to the shared {@link #EMPTY_WORDS}/{@link #EMPTY_REFS} (never mutated
   * after construction, same as {@link #make}). Generated code may
   * reference this seam (Loader allowlists {@code ghcjvm/rts/Con}, which
   * covers it).
   *
   * <p>Unlike the public {@link ConN#ConN(Info, long[], Object[])}
   * constructor — which keeps its defensive clones for external/test
   * callers — this factory must never receive an array the caller keeps.
   */
  public static ConN ofTrustedArrays(Info info, long[] words, Object[] refs) {
    ConN c = new ConN(info, words, refs, true);
    // See Note [W27 Post-Construction Registration]: the constructor
    // stays pure for C2/Graal escape analysis; the static-pointer
    // fingerprint registers here, after construction.
    if (c.wordCount() >= 2) {
      noteConstructed(c, c.word(0), c.word(1));
    }
    return c;
  }

  /**
   * W12-0/W12-5 canonical {@code GHC.Internal.Types.I#} boxing seam: values
   * in {@code -128..255} share the per-descriptor static table (384
   * entries, allocated lazily on first hit and published with volatile
   * release; concurrent racers build equal tables and last write wins,
   * exactly like {@code Info.cachedFunctionPap}). Cached entries are
   * immutable values: they are never marked static and never gain an
   * owner edge. Out-of-range payloads (and null/non-{@code I#}
   * descriptors) allocate a fresh {@link W1} every call.
   *
   * <p>W16-6: the 384-entry lazy fill loop is outlined into {@link
   * #initIntCacheSlow} so this hot seam carries no internal loop or
   * allocation merge: HotSpot C2 inlines this method without seeing a
   * {@code Phi(cachedBox, new W1)} allocation merge, and generated code
   * never routes dynamic (non-constant) payloads through here at all
   * (see {@code Codegen.allocate}: dynamic {@code I#} values compile to
   * a direct {@code new Con.W1(info, w0)} so C2 scalar-replaces
   * short-lived boxes instead of propagating the cache's {@code
   * GlobalEscape} across the merge).
   */
  public static Con boxInt(Info info, long w0) {
    if (info != null && info.isIntLikeCon && w0 >= -128L && w0 <= 255L) {
      Con.W1[] cache = info.boxedStaticCache;
      if (cache == null) {
        cache = initIntCacheSlow(info);
      }
      return cache[(int) w0 + 128];
    }
    return new W1(info, w0);
  }

  /**
   * W16-6 concrete-typed {@code I#} boxing seam: identical cache
   * semantics and table sharing to {@link #boxInt}, but declared to
   * return the concrete {@link W1} so call sites keep an exact static
   * type (no abstract-{@code Con} merge, no downstream checkcast, better
   * C2 type precision). Codegen emits this seam only for compile-time
   * literals inside the cached range; dynamic payloads compile to a
   * direct {@code new Con.W1(info, w0)} instead.
   */
  public static Con.W1 boxIntW1(Info info, long w0) {
    if (info != null && info.isIntLikeCon && w0 >= -128L && w0 <= 255L) {
      Con.W1[] cache = info.boxedStaticCache;
      if (cache == null) {
        cache = initIntCacheSlow(info);
      }
      return cache[(int) w0 + 128];
    }
    return new W1(info, w0);
  }

  /**
   * W16-6 cold {@code INTLIKE} table fill: builds the 384-entry {@code
   * -128..255} per-descriptor table off the hot {@link #boxInt} /
   * {@link #boxIntW1} path. Runs at most once per descriptor in practice
   * (benign-race duplicates build equal tables and last write
   * wins via the volatile {@code Info.boxedStaticCache} release).
   */
  private static Con.W1[] initIntCacheSlow(Info info) {
    Con.W1[] fresh = new Con.W1[384];
    for (int i = 0; i < fresh.length; i++) {
      fresh[i] = new W1(info, (long) i - 128L);
    }
    info.boxedStaticCache = fresh;
    return fresh;
  }

  /**
   * W12-0/W12-5 canonical {@code GHC.Internal.Types.C#} boxing seam: code
   * points in {@code 0..255} share the per-descriptor static table (256
   * entries, same lazy benign-race publication as {@link #boxInt}).
   * Cached entries are immutable values: they are never marked static
   * and never gain an owner edge. Out-of-range payloads (and null/
   * non-{@code C#} descriptors) allocate a fresh {@link W1} every call.
   *
   * <p>W16-6: the 256-entry lazy fill loop is outlined into {@link
   * #initCharCacheSlow} for the same C2 escape-analysis reason as {@link
   * #boxInt}; generated code routes dynamic {@code C#} payloads to a
   * direct {@code new Con.W1(info, w0)} instead of this seam.
   */
  public static Con boxChar(Info info, long w0) {
    // Wave 34AO: single unsigned range check (identical to 0 <= w0 <= 255).
    if (info != null && info.isCharLikeCon && Long.compareUnsigned(w0, 256L) < 0) {
      Con.W1[] cache = info.boxedStaticCache;
      if (cache == null) {
        cache = initCharCacheSlow(info);
      }
      return cache[(int) w0];
    }
    return new W1(info, w0);
  }

  /**
   * W16-6 concrete-typed {@code C#} boxing seam: identical cache
   * semantics and table sharing to {@link #boxChar} with a concrete
   * {@link W1} return. Codegen emits this seam only for compile-time
   * literals inside the cached range.
   */
  public static Con.W1 boxCharW1(Info info, long w0) {
    // Wave 34AO: single unsigned range check (identical to 0 <= w0 <= 255).
    if (info != null && info.isCharLikeCon && Long.compareUnsigned(w0, 256L) < 0) {
      Con.W1[] cache = info.boxedStaticCache;
      if (cache == null) {
        cache = initCharCacheSlow(info);
      }
      return cache[(int) w0];
    }
    return new W1(info, w0);
  }

  /**
   * W16-6 cold {@code CHARLIKE} table fill: builds the 256-entry {@code
   * 0..255} per-descriptor table off the hot {@link #boxChar} /
   * {@link #boxCharW1} path (same benign-race publication as {@link
   * #initIntCacheSlow}).
   */
  private static Con.W1[] initCharCacheSlow(Info info) {
    Con.W1[] fresh = new Con.W1[256];
    for (int i = 0; i < fresh.length; i++) {
      fresh[i] = new W1(info, (long) i);
    }
    info.boxedStaticCache = fresh;
    return fresh;
  }
}
