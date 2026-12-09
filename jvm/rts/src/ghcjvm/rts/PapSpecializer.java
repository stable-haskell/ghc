// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.DynamicConstantDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.Arrays;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReferenceArray;
import java.util.concurrent.atomic.LongAdder;

/**
 * W15-1: hot {@code (Pap.fun, captured dictionary/closure)} shape profiler
 * with GC-unloadable hidden-class specialization (TODO.md line 33, second
 * half).
 *
 * <p>Hot-shape profiling: every saturating {@link Apply} / {@link
 * ApplyBootstrap} fast path reports its {@link Pap} here. Invocation counts
 * are kept per {@code (fun, capturedWords, capturedRefs)} plus the optional
 * captured constant {@code Con}/{@code Pap} dictionary identity (only when
 * {@code capturedRefs == 1} and {@code r0} is an immutable {@link Con}
 * dictionary or a static {@link Pap}). Once a shape crosses {@link
 * #HOT_THRESHOLD} calls, a tiny hidden class is synthesized with {@link
 * java.lang.classfile.ClassFile} and defined via {@link
 * MethodHandles.Lookup#defineHiddenClass} <em>without</em> {@code STRONG},
 * so the JVM unloads it as soon as its {@link MethodHandle}/{@code
 * CallSite} holders are collected.
 *
 * <p>Each hidden class carries one static entrypoint per apply site arity
 * ({@code enterVoid/enterRef/enterWord/enterRR/enterRW/enterWR/enterWW}),
 * customized to the exact {@code (nwCap, nrCap)} with zero loops: captured
 * lanes are read with constant-index {@link Pap#wordAt}/{@link Pap#refAt}
 * calls and installed straight into {@code f.w}/{@code f.r} alongside the
 * call arguments, {@code f.next} is set to {@code pap.fun}, and the shared
 * {@link #finishEnter} tail replicates the {@link Pap#enterWithVoid} family
 * lane-clearing/fuel discipline exactly. Generated classes have no fields,
 * no {@code <clinit>} and no mutable static state (INV-RTS-003); they bind
 * no {@link Info} (the fun is read off the {@link Pap} at enter time), so a
 * collected specialization retains no guest state.
 *
 * <p>Bounds (docs/operations/RESOURCE-BUDGETS.md class-emission cap):
 * profiling tracks at most {@link #MAX_TRACKED_SHAPES} distinct shapes and
 * the JVM emits at most {@link #MAX_SPECIALIZATIONS} hidden classes; past
 * the cap every shape falls back to the unspecialized {@link Apply} /
 * {@code fast*} paths refusal-free. Counters use identity semantics
 * throughout (a {@link Con} dictionary is keyed by reference, never by
 * value).
 */
public final class PapSpecializer {
  private PapSpecializer() {}

  /** Saturating calls per shape before a hidden class is synthesized. */
  public static final int HOT_THRESHOLD = 512;

  /**
   * Hard cap on synthesized hidden classes per JVM. Adversarial dynamic
   * shapes can never cause unbounded metaspace growth: past the cap every
   * shape keeps the unspecialized path.
   */
  public static final int MAX_SPECIALIZATIONS = 256;

  /** Bound on distinct profiled shapes (heap only; emits no classes). */
  static final int MAX_TRACKED_SHAPES = 1024;

  /** Miss sentinel for the {@code tryEnter*} hooks (matches Apply convention). */
  public static final int MISS = Integer.MIN_VALUE;

  /** Apply-site ids, one per hidden-class entrypoint / fast path. */
  public static final int SITE_VOID = 0;
  public static final int SITE_REF = 1;
  public static final int SITE_WORD = 2;
  public static final int SITE_RR = 3;
  public static final int SITE_RW = 4;
  public static final int SITE_WR = 5;
  public static final int SITE_WW = 6;

  private static final String[] SITE_METHOD =
      {"enterVoid", "enterRef", "enterWord", "enterRR", "enterRW", "enterWR", "enterWW"};

  private static final String[] SITE_FAST =
      {"fastVoid", "fastRef", "fastWord", "fastRR", "fastRW", "fastWR", "fastWW"};

  private static final String[] SITE_APPLY =
      {"applyVoid", "applyRef", "applyWord", "applyRR", "applyRW", "applyWR", "applyWW"};

  /*
   * Note [B3 Site-Refusal Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The per-site lane tables above run on every saturating apply, so they
   * stay allocation-free on the valid legs: every `bad site` refusal rides
   * the cold `refuseBadSite` builder below (message byte-identical), and
   * the valid legs carry zero `invokedynamic` string concatenation.
   */
  /** Cold `bad site` refusal (See Note [B3 Site-Refusal Outlining]). */
  private static IllegalArgumentException refuseBadSite(int site) {
    return new IllegalArgumentException("bad site " + site);
  }

  /** New formal arguments each site supplies: words. */
  private static int siteNewWords(int site) {
    return switch (site) {
      case SITE_VOID, SITE_REF, SITE_RR -> 0;
      case SITE_WORD, SITE_RW, SITE_WR -> 1;
      case SITE_WW -> 2;
      default -> throw refuseBadSite(site);
    };
  }

  /** New formal arguments each site supplies: refs. */
  private static int siteNewRefs(int site) {
    return switch (site) {
      case SITE_VOID, SITE_WORD, SITE_WW -> 0;
      case SITE_REF, SITE_RW, SITE_WR -> 1;
      case SITE_RR -> 2;
      default -> throw refuseBadSite(site);
    };
  }

  /** Formal arguments each site supplies (saturating arityLeft). */
  static int siteArity(int site) {
    return switch (site) {
      case SITE_VOID, SITE_REF, SITE_WORD -> 1;
      case SITE_RR, SITE_RW, SITE_WR, SITE_WW -> 2;
      default -> throw refuseBadSite(site);
    };
  }

  /** Map an {@link ApplyBootstrap} fast-path name to its site id, or -1. */
  public static int siteForFastName(String fastName) {
    for (int i = 0; i < SITE_FAST.length; i++) {
      if (SITE_FAST[i].equals(fastName)) {
        return i;
      }
    }
    return -1;
  }

  // ------------------------------------------------------------ profiling

  /**
   * One profiled shape: identity on {@code fun} and the optional captured
   * dictionary, value equality on the lane counts.
   *
   * <p>P2: the captured dictionary is held weakly (identity hash stored
   * alongside) so an otherwise unreachable guest heap graph never survives
   * GC via the profiler/specialization tables. Cleared entries are skipped
   * and evicted on lookup/insertion; they never match a live dictionary.
   */
  private static final class HotKey {
    final Info fun;
    final int cw;
    final int cr;
    final java.lang.ref.WeakReference<Object> dictRef;
    /**
     * Strong dictionary hold, set only on transient lookup probes (never
     * stored in {@link #COUNTERS}/{@link #REFUSED}): every lookup skips the
     * per-call {@link java.lang.ref.WeakReference} allocation while still
     * comparing by reference identity.
     */
    final Object probeDict;
    final int dictHash;
    private final int hash;

    HotKey(Info fun, int cw, int cr, Object dict) {
      this.fun = fun;
      this.cw = cw;
      this.cr = cr;
      this.dictRef = dict == null ? null : new java.lang.ref.WeakReference<>(dict);
      this.probeDict = null;
      this.dictHash = dict == null ? 0 : System.identityHashCode(dict);
      int h = System.identityHashCode(fun);
      h = h * 31 + cw;
      h = h * 31 + cr;
      h = h * 31 + dictHash;
      this.hash = h;
    }

    private HotKey(Info fun, int cw, int cr, Object dict, boolean probe) {
      this.fun = fun;
      this.cw = cw;
      this.cr = cr;
      this.dictRef = null;
      this.probeDict = dict;
      this.dictHash = dict == null ? 0 : System.identityHashCode(dict);
      int h = System.identityHashCode(fun);
      h = h * 31 + cw;
      h = h * 31 + cr;
      h = h * 31 + dictHash;
      this.hash = h;
    }

    /**
     * Transient lookup key: allocates no {@link java.lang.ref.WeakReference}.
     * Must never be stored in {@link #COUNTERS}/{@link #REFUSED}.
     */
    static HotKey probe(Info fun, int cw, int cr, Object dict) {
      return new HotKey(fun, cw, cr, dict, true);
    }

    /** Live dictionary referent, or null when absent/cleared. */
    Object dict() {
      if (dictRef != null) {
        return dictRef.get();
      }
      return probeDict;
    }

    /** True when this key names a cleared (collected) dictionary. */
    boolean dictCleared() {
      return dictRef != null && dictRef.get() == null;
    }

    ClassKey classKey() {
      return new ClassKey(fun, cw, cr);
    }

    @Override
    public int hashCode() {
      return hash;
    }

    @Override
    public boolean equals(Object o) {
      if (!(o instanceof HotKey k)) {
        return false;
      }
      if (k.fun != fun || k.cw != cw || k.cr != cr || k.dictHash != dictHash) {
        return false;
      }
      Object d0 = dict();
      Object d1 = k.dict();
      if (d0 == null || d1 == null) {
        // Both absent (null dictionary) match; a cleared entry never matches
        // (it is evicted, not reused). A probe is never cleared: its
        // dictionary is held strongly for the duration of the lookup.
        return d0 == null && d1 == null && dictRef == null && k.dictRef == null;
      }
      return d0 == d1;
    }
  }

  /** Hidden-class identity: one class per captured shape, shared across dictionaries. */
  private record ClassKey(Info fun, int cw, int cr) {}

  /** One synthesized specialization: the unloadable class plus raw per-site handles. */
  private static final class Specialization {
    final ClassKey key;
    final Class<?> clazz;
    final MethodHandle[] sites;
    /**
     * W16-2: the bound {@code b<label>$direct} handle held as this hidden
     * class's live {@code classData} (never a guest heap object: it is bound
     * to the {@link Code} receiver), or null when this shape has no
     * exact-typed direct entry and every site uses the register-install tail.
     */
    final MethodHandle directEntry;

    Specialization(ClassKey key, Class<?> clazz, MethodHandle[] sites, MethodHandle directEntry) {
      this.key = key;
      this.clazz = clazz;
      this.sites = sites;
      this.directEntry = directEntry;
    }

    MethodHandle siteHandle(int site) {
      return sites[site];
    }
  }

  private static final ConcurrentHashMap<HotKey, AtomicLong> COUNTERS = new ConcurrentHashMap<>();
  private static final ConcurrentHashMap<ClassKey, Specialization> SPECS = new ConcurrentHashMap<>();
  private static final Set<HotKey> REFUSED = ConcurrentHashMap.newKeySet();
  private static final LongAdder SPECIALIZED_INVOCATIONS = new LongAdder();
  private static final AtomicLong NEXT_CLASS_ID = new AtomicLong();
  private static final Object GEN_LOCK = new Object();

  /**
   * W16-2: single-entry hot-shape fast path. Repeat observations of a fully
   * hot shape skip every map/atomic profiler op (one volatile read plus
   * identity compares); misses fall through to the table path. Set exactly
   * when a shape's counter crosses {@link #HOT_THRESHOLD} (one volatile
   * write per hot transition, never per call). The key is a storing
   * {@link HotKey}: a captured dictionary is held weakly, so this fast path
   * never retains guest heap.
   */
  private static volatile HotKey HOT_SHAPE;

  /** Set once {@link #MAX_SPECIALIZATIONS} classes exist; later shapes stay unspecialized. */
  private static volatile boolean capExhausted;


  /**
   * Single-entry specialization cache: repeat observations of one hot shape
   * (the common loop case) skip even the {@link ClassKey} allocation.
   * Benign races only (volatile, last write wins); cleared in
   * {@link #resetForTests} and on {@link #releaseShape}.
   */
  private static volatile Specialization LAST_SPEC;

  /*
   * Note [W263c Direct-Mapped Spec Cache]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * LAST_SPEC alone thrashes under alternating hot shapes: every call
   * then allocates a ClassKey record and does a ConcurrentHashMap lookup
   * (plus a volatile LAST_SPEC ping-pong write), the allocation +
   * megamorphic-table shape GraalVM penalises far more than HotSpot
   * escape analysis does. SPEC_CACHE is a 16-slot direct-mapped cache
   * keyed by identity hash of (fun, cw, cr): slot hits are zero-alloc
   * identity compares, slot misses fall back to SPECS and refill the
   * slot. Benign races only (AtomicReferenceArray, last write wins),
   * exactly like LAST_SPEC; a stale slot entry is revalidated by
   * identity on every hit, and releaseShape/resetForTests clear slots.
   */
  private static final AtomicReferenceArray<Specialization> SPEC_CACHE =
      new AtomicReferenceArray<>(16);

  private static int specSlot(Info fun, int cw, int cr) {
    int h = System.identityHashCode(fun);
    h ^= h >>> 16;
    h = h * 31 + cw;
    h = h * 31 + cr;
    return h & (SPEC_CACHE.length() - 1);
  }

  private static void cacheSpec(Specialization s) {
    LAST_SPEC = s;
    SPEC_CACHE.set(specSlot(s.key.fun(), s.key.cw(), s.key.cr()), s);
  }

  /**
   * Overflow-miss counter throttling {@link #purgeClearedDicts} past
   * {@link #MAX_TRACKED_SHAPES}: the O(n) sweep runs at most once per 4096
   * overflow misses, never once per call.
   */
  private static final AtomicLong OVERFLOW_MISSES = new AtomicLong();

  private static final boolean FAST_RUNTIME =
      Boolean.getBoolean("ghcjvm.allowUserFfi") || Boolean.getBoolean("ghcjvm.fastRuntime");

  /**
   * W30B: {@code tableswitch (pap.shapeTag)} lane readers mirroring {@link
   * Apply}: a single jump table over the dense {@code 0..9} tags instead of
   * megamorphic virtual dispatch across the 10 sealed {@code Pap} subclasses.
   * Values are identical to the virtual accessors on every shape; the {@code
   * default} arms keep the virtual fallback for forward compatibility.
   */
  private static int wordCountOf(Pap pap) {
    return switch (pap.shapeTag) {
      case Pap.TAG_C0, Pap.TAG_R1, Pap.TAG_R2 -> 0;
      case Pap.TAG_W1, Pap.TAG_W1R1, Pap.TAG_W1R2 -> 1;
      case Pap.TAG_W2, Pap.TAG_W2R1, Pap.TAG_W2R2 -> 2;
      case Pap.TAG_N -> ((Pap.N) pap).words.length;
      default -> pap.wordCount();
    };
  }

  private static int refCountOf(Pap pap) {
    return switch (pap.shapeTag) {
      case Pap.TAG_C0, Pap.TAG_W1, Pap.TAG_W2 -> 0;
      case Pap.TAG_R1, Pap.TAG_W1R1, Pap.TAG_W2R1 -> 1;
      case Pap.TAG_R2, Pap.TAG_W1R2, Pap.TAG_W2R2 -> 2;
      case Pap.TAG_N -> ((Pap.N) pap).refs.length;
      default -> pap.refCount();
    };
  }

  private static Object refAt(Pap pap, int index) {
    return switch (pap.shapeTag) {
      case Pap.TAG_R1 -> index == 0 ? ((Pap.R1) pap).r0 : pap.refAt(index);
      case Pap.TAG_R2 ->
          index == 0 ? ((Pap.R2) pap).r0 : index == 1 ? ((Pap.R2) pap).r1 : pap.refAt(index);
      case Pap.TAG_W1R1 -> index == 0 ? ((Pap.W1R1) pap).r0 : pap.refAt(index);
      case Pap.TAG_W2R1 -> index == 0 ? ((Pap.W2R1) pap).r0 : pap.refAt(index);
      case Pap.TAG_W1R2 ->
          index == 0 ? ((Pap.W1R2) pap).r0 : index == 1 ? ((Pap.W1R2) pap).r1 : pap.refAt(index);
      case Pap.TAG_W2R2 ->
          index == 0 ? ((Pap.W2R2) pap).r0 : index == 1 ? ((Pap.W2R2) pap).r1 : pap.refAt(index);
      case Pap.TAG_N -> ((Pap.N) pap).refs[index];
      default -> pap.refAt(index);
    };
  }

  /**
   * The captured constant dictionary identity for {@code pap}: the
   * reference in {@code r0} when exactly one reference is captured and it
   * is a constant dictionary that actually carries reference fields, or a
   * zero-capture function {@link Pap}, otherwise null. Scalar wrapper
   * {@link Con}s ({@code C0}/{@code W1}/{@code W2}, or a {@link Con.ConN}
   * with no references) and ephemeral multi-capture stream/step closures
   * are never dictionaries: they allocate fresh instances on every step, so
   * tracking them would burn a profiler slot per instance. Keyed by
   * reference identity, never retained beyond the bounded
   * profiler/specialization tables.
   */
  public static Object dictionaryOf(Pap pap) {
    if (refCountOf(pap) == 1) {
      Object r0 = refAt(pap, 0);
      if (r0 instanceof Pap rp) {
        // Zero-capture function values (typeclass method Paps): constant
        // identity, safe to profile weakly. Anything capturing lanes is an
        // ephemeral closure: never a dictionary.
        return wordCountOf(rp) == 0 && refCountOf(rp) == 0 ? r0 : null;
      }
      if (r0 instanceof Con) {
        // Scalar wrappers carry no reference fields: never dictionaries.
        // (W21-1: W3/W4 are word-only too; they were ConN-with-no-refs,
        // hence null, before the cliff shapes landed.)
        if (r0 instanceof Con.C0 || r0 instanceof Con.W1 || r0 instanceof Con.W2
            || r0 instanceof Con.W3 || r0 instanceof Con.W4) {
          return null;
        }
        if (r0 instanceof Con.ConN cn) {
          return cn.refCount() > 0 ? r0 : null;
        }
        return r0;
      }
    }
    return null;
  }

  /** Evict profiler/refusal entries whose weakly-held dictionary was collected. */
  private static void purgeClearedDicts() {
    COUNTERS.keySet().removeIf(HotKey::dictCleared);
    REFUSED.removeIf(HotKey::dictCleared);
  }

  /** Count one saturating observation of {@code pap}'s shape, synthesizing at threshold. */
  public static void observe(Pap pap) {
    if (capExhausted || pap == null) {
      return;
    }
    Info fun = pap.fun;
    if (fun == null) {
      return;
    }
    observeKnown(pap, fun, wordCountOf(pap), refCountOf(pap), false);
  }

  /**
   * Single-pass twin of {@link #observe} (See Note [W263c Direct-Mapped
   * Spec Cache]): the capture image arrives precomputed, so a
   * {@code tryEnter*} miss neither re-reads {@code (cw, cr)} nor
   * re-derives the dictionary twice. {@code specAbsent} skips the
   * redundant {@link #specFor} re-resolution the caller just performed.
   */
  private static void observeKnown(Pap pap, Info fun, int cw, int cr, boolean specAbsent) {
    if (capExhausted) {
      return;
    }
    Object dict = dictionaryOf(pap);
    // W16-2: stabilized hot-shape fast path: a repeat observation of the
    // fully hot shape returns here with zero map/atomic profiler ops (one
    // volatile read plus identity compares). Anything else falls through to
    // the table path, which no-ops cheaply past the threshold.
    HotKey hot = HOT_SHAPE;
    if (hot != null && hot.fun == fun && hot.cw == cw && hot.cr == cr) {
      Object hd = hot.dict();
      if (hd == null ? dict == null : hd == dict) {
        return;
      }
    }
    // W16-2: feed the combinator-clone profiler where r0 is a dictionary
    // Con whose fields may hold function Paps (never stores guest heap).
    // W20-6: cheap pre-call arity/capture gate (the callee's own filter, so
    // non-combinator callsites skip the helper invocation completely). Every
    // ApplyBootstrap fast/fallback path reaches observePap through here.
    if (CombinatorSpecializer.isCombinatorShape(pap)) {
      CombinatorSpecializer.observePap(pap);
    }
    if (!specAbsent && dict == null && specFor(fun, cw, cr) != null) {
      // Already specialized on (fun, cw, cr): nothing left to count.
      return;
    }
    countHot(fun, cw, cr, dict, HotKey.probe(fun, cw, cr, dict));
  }

  /**
   * Bump the {@code (fun, cw, cr, dict)} counter found via the
   * allocation-light {@code probe}, inserting a storing key only on first
   * sight, and synthesize the shared {@code (fun, cw, cr)} hidden class
   * exactly at {@link #HOT_THRESHOLD}. Past-threshold shapes return without
   * incrementing; past {@link #MAX_TRACKED_SHAPES} the cleared-dict sweep
   * runs at most once per 4096 overflow misses, never once per call.
   */
  private static void countHot(Info fun, int cw, int cr, Object dict, HotKey probe) {
    AtomicLong c = COUNTERS.get(probe);
    if (c == null) {
      if (COUNTERS.size() >= MAX_TRACKED_SHAPES) {
        if ((OVERFLOW_MISSES.incrementAndGet() & 0xFFFL) != 0) {
          return;
        }
        purgeClearedDicts();
        if (COUNTERS.size() >= MAX_TRACKED_SHAPES) {
          return;
        }
        c = COUNTERS.get(probe);
      }
      if (c == null) {
        AtomicLong fresh = new AtomicLong();
        AtomicLong raced = COUNTERS.putIfAbsent(new HotKey(fun, cw, cr, dict), fresh);
        c = raced != null ? raced : fresh;
      }
    }
    if (c.get() >= HOT_THRESHOLD) {
      return;
    }
    long n = c.incrementAndGet();
    if (n == HOT_THRESHOLD) {
      // W16-2: arm the stabilized fast path (one volatile write per hot
      // transition; the storing key holds a captured dictionary weakly).
      HOT_SHAPE = new HotKey(fun, cw, cr, dict);
      ensureSpecialized(new ClassKey(fun, cw, cr), new HotKey(fun, cw, cr, dict));
    }
  }

  /**
   * Cached specialization lookup (See Note [W263c Direct-Mapped Spec
   * Cache]): {@link #LAST_SPEC} serves the monomorphic loop case, then
   * the zero-alloc {@link #SPEC_CACHE} slot serves alternating shapes;
   * only a slot miss allocates a {@link ClassKey} for the table lookup
   * (and refills the slot on hit).
   */
  private static Specialization specFor(Info fun, int cw, int cr) {
    if (fun == null) {
      return null;
    }
    Specialization s = LAST_SPEC;
    if (s != null && s.key.fun() == fun && s.key.cw() == cw && s.key.cr() == cr) {
      return s;
    }
    s = SPEC_CACHE.get(specSlot(fun, cw, cr));
    if (s != null && s.key.fun() == fun && s.key.cw() == cw && s.key.cr() == cr) {
      return s;
    }
    s = SPECS.get(new ClassKey(fun, cw, cr));
    if (s != null) {
      cacheSpec(s);
    }
    return s;
  }

  /** Count one observation of an unknown apply target (no-op unless it is a {@link Pap}). */
  public static void observeTarget(Object target) {
    if (target instanceof Pap pap) {
      observe(pap);
    } else if (target instanceof Info info && info.kind == Abi.FUNCTION) {
      observeFun(info);
    }
  }

  /** Count one observation of a bare function value (zero captures, no dictionary). */
  public static void observeFun(Info fun) {
    if (capExhausted || fun == null) {
      return;
    }
    if (specFor(fun, 0, 0) != null) {
      return;
    }
    countHot(fun, 0, 0, null, HotKey.probe(fun, 0, 0, null));
  }

  private static void ensureSpecialized(ClassKey ck, HotKey refusedKey) {
    if (REFUSED.contains(refusedKey)) {
      return;
    }
    synchronized (GEN_LOCK) {
      if (SPECS.containsKey(ck) || REFUSED.contains(refusedKey)) {
        return;
      }
      if (capExhausted || SPECS.size() >= MAX_SPECIALIZATIONS) {
        capExhausted = true;
        REFUSED.add(refusedKey);
        return;
      }
      try {
        Specialization s = synthesize(ck);
        SPECS.put(ck, s);
        cacheSpec(s);
      } catch (Throwable t) {
        REFUSED.add(refusedKey);
      }
    }
  }

  // ------------------------------------------------- hidden-class synthesis

  private static final ClassDesc FIBER_CD = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc PAP_CD = ClassDesc.of("ghcjvm.rts.Pap");
  private static final ClassDesc INFO_CD = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc SPEC_CD = ClassDesc.of("ghcjvm.rts.PapSpecializer");
  private static final ClassDesc METHODHANDLE_CD = ClassDesc.of("java.lang.invoke.MethodHandle");
  private static final ClassDesc THROWABLE_CD = ClassDesc.of("java.lang.Throwable");
  private static final ClassDesc OBJECT_CD = ClassDesc.of("java.lang.Object");
  private static final ClassDesc LONG_ARR_CD = ClassDesc.ofDescriptor("[J");
  private static final ClassDesc REF_ARR_CD = ClassDesc.ofDescriptor("[Ljava/lang/Object;");
  private static final ClassDesc INT_CD = ClassDesc.ofDescriptor("I");

  /**
   * W16-2: the trusted {@code classData} constant loaded by every direct
   * entrypoint: the bound {@code b<label>$direct} handle for this hidden
   * class's function. Bound to the {@link Code} receiver, never to guest
   * heap, so the hidden class pins zero guest objects and unloads cleanly.
   * C2/GraalVM treat it as a trusted JIT compile-time constant and inline
   * the callee straight across the call site, for any {@code (tw, tr)} lane
   * image (not just the fixed scalar trampoline shapes).
   */
  private static final DynamicConstantDesc<MethodHandle> CLASS_DATA_MH =
      DynamicConstantDesc.ofNamed(
          ConstantDescs.BSM_CLASS_DATA,
          ConstantDescs.DEFAULT_NAME,
          ConstantDescs.CD_MethodHandle);

  private static final MethodTypeDesc DRAIN_GATE_MTD =
      MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;)Z");
  private static final MethodTypeDesc TRY_ENTER_MTD = MethodTypeDesc.ofDescriptor("()Z");
  private static final MethodTypeDesc LEAVE_MTD = MethodTypeDesc.ofDescriptor("()V");

  private static final String[] SITE_DESC = {
    "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;)I",
    "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;Ljava/lang/Object;)I",
    "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;J)I",
    "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;Ljava/lang/Object;Ljava/lang/Object;)I",
    "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;Ljava/lang/Object;J)I",
    "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;JLjava/lang/Object;)I",
    "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Pap;JJ)I",
  };

  private static final MethodType[] SITE_RAW_TYPE = {
    MethodType.methodType(int.class, Fiber.class, Pap.class),
    MethodType.methodType(int.class, Fiber.class, Pap.class, Object.class),
    MethodType.methodType(int.class, Fiber.class, Pap.class, long.class),
    MethodType.methodType(int.class, Fiber.class, Pap.class, Object.class, Object.class),
    MethodType.methodType(int.class, Fiber.class, Pap.class, Object.class, long.class),
    MethodType.methodType(int.class, Fiber.class, Pap.class, long.class, Object.class),
    MethodType.methodType(int.class, Fiber.class, Pap.class, long.class, long.class),
  };

  private static final MethodTypeDesc WORD_AT_MTD = MethodTypeDesc.ofDescriptor("(I)J");
  private static final MethodTypeDesc REF_AT_MTD =
      MethodTypeDesc.ofDescriptor("(I)Ljava/lang/Object;");
  private static final MethodTypeDesc FINISH_MTD =
      MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;II)I");

  private static void pushInt(CodeBuilder cob, int v) {
    switch (v) {
      case 0 -> cob.iconst_0();
      case 1 -> cob.iconst_1();
      case 2 -> cob.iconst_2();
      case 3 -> cob.iconst_3();
      case 4 -> cob.iconst_4();
      case 5 -> cob.iconst_5();
      default -> {
        if (v >= -128 && v <= 127) {
          cob.bipush(v);
        } else {
          cob.sipush(v);
        }
      }
    }
  }

  /**
   * W16-2: the bound {@code b<label>$direct} entry for {@code fun} when its
   * saturated lane image has an exact-typed handle ({@code entry.type() ==
   * {@code (Fiber, long * wordArgs, Object * refArgs)int}), else null. The
   * handle is bound to the {@link Code} receiver, so holding it as hidden
   * class {@code classData} pins zero guest heap objects.
   */
  private static MethodHandle directTargetFor(Info fun) {
    if (fun == null || fun.wordArgs < 0 || fun.refArgs < 0) {
      return null;
    }
    if (fun.wordArgs > Abi.REGISTER_CAPACITY || fun.refArgs > Abi.REGISTER_CAPACITY) {
      return null;
    }
    MethodHandle e;
    try {
      e = fun.directEntry();
    } catch (RuntimeException | LinkageError ex) {
      return null;
    }
    if (e == null || !e.type().equals(directEntryType(fun.wordArgs, fun.refArgs))) {
      return null;
    }
    return e;
  }

  /** Exact {@code (Fiber, long * words, Object * refs)int} entry type. */
  private static MethodType directEntryType(int words, int refs) {
    Class<?>[] ptypes = new Class<?>[1 + words + refs];
    ptypes[0] = Fiber.class;
    Arrays.fill(ptypes, 1, 1 + words, long.class);
    Arrays.fill(ptypes, 1 + words, ptypes.length, Object.class);
    return MethodType.methodType(int.class, ptypes);
  }

  /** Exact {@code invokeExact} descriptor for a {@code (tw, tr)} lane image. */
  private static MethodTypeDesc directCallDesc(int words, int refs) {
    StringBuilder sb = new StringBuilder("(Lghcjvm/rts/Fiber;");
    for (int i = 0; i < words; i++) {
      sb.append('J');
    }
    for (int i = 0; i < refs; i++) {
      sb.append("Ljava/lang/Object;");
    }
    sb.append(")I");
    return MethodTypeDesc.ofDescriptor(sb.toString());
  }

  /**
   * New word-lane local slots per site in descriptor order (longs occupy
   * two slots). Emitted words-first for the {@code invokeExact} lane image.
   */
  private static int[] siteWordSlots(int site) {
    return switch (site) {
      case SITE_VOID, SITE_REF, SITE_RR -> new int[0];
      case SITE_WORD, SITE_WR -> new int[] {2};
      case SITE_RW -> new int[] {3};
      case SITE_WW -> new int[] {2, 4};
      default -> throw refuseBadSite(site);
    };
  }

  /** New reference-lane local slots per site in descriptor order. */
  private static int[] siteRefSlots(int site) {
    return switch (site) {
      case SITE_VOID, SITE_WORD, SITE_WW -> new int[0];
      case SITE_REF, SITE_RW -> new int[] {2};
      case SITE_RR -> new int[] {2, 3};
      case SITE_WR -> new int[] {4};
      default -> throw refuseBadSite(site);
    };
  }

  private static Specialization synthesize(ClassKey ck) throws Throwable {
    int id = (int) (NEXT_CLASS_ID.getAndIncrement() & 0x7fffffff);
    // W16-2: resolve the exact-typed direct entry once per shape (cold path
    // only); saturating sites then invoke it straight from hidden bytecode.
    MethodHandle targetDirect = directTargetFor(ck.fun());
    ClassDesc name = ClassDesc.of("ghcjvm.rts.PapSpec" + id);
    byte[] bytes =
        ClassFile.of()
            .build(
                name,
                clb -> {
                  clb.withFlags(0x0010 | 0x0020);
                  clb.withSuperclass(OBJECT_CD);
                  // Private no-arg constructor (well-formedness; the class is never instantiated).
                  clb.withMethod(
                      "<init>",
                      MethodTypeDesc.ofDescriptor("()V"),
                      0x0002,
                      mb ->
                          mb.withCode(
                              cob -> {
                                cob.aload(0);
                                cob.invokespecial(
                                    OBJECT_CD, "<init>", MethodTypeDesc.ofDescriptor("()V"));
                                cob.return_();
                              }));
                  for (int site = 0; site < 7; site++) {
                    int s = site;
                    clb.withMethod(
                        SITE_METHOD[s],
                        MethodTypeDesc.ofDescriptor(SITE_DESC[s]),
                        0x0001 | 0x0008,
                        mb ->
                            mb.withCode(
                                cob -> emitEnter(cob, s, ck.cw(), ck.cr(), ck.fun(), targetDirect)));
                  }
                });
    // No ClassOption.STRONG: unloadable as soon as the handles below are collected.
    // W16-2: the direct entry is Code-bound (zero guest heap pinned), so it
    // is safe live classData; it keeps the hidden class alive exactly while
    // the specialization's CallSite handles are reachable.
    MethodHandles.Lookup hidden =
        targetDirect != null
            ? MethodHandles.lookup().defineHiddenClassWithClassData(bytes, targetDirect, true)
            : MethodHandles.lookup().defineHiddenClass(bytes, true);
    Class<?> clazz = hidden.lookupClass();
    MethodHandle[] handles = new MethodHandle[7];
    for (int site = 0; site < 7; site++) {
      handles[site] = hidden.findStatic(clazz, SITE_METHOD[site], SITE_RAW_TYPE[site]);
    }
    return new Specialization(ck, clazz, handles, targetDirect);
  }

  /**
   * Emit one {@code enter*} body. Saturating sites with an exact-typed
   * {@code $direct} entry ({@code targetDirect != null}) first try the
   * constant-handle direct invocation below; every other site (and any grant
   * or gate refusal) takes the shared register-install tail
   * ({@link #emitEnterFallback}), which replicates the {@link Pap#enterWithVoid}
   * family lane-clearing/fuel discipline exactly.
   */
  private static void emitEnter(
      CodeBuilder cob, int site, int cw, int cr, Info fun, MethodHandle targetDirect) {
    int tw = cw + siteNewWords(site);
    int tr = cr + siteNewRefs(site);
    boolean direct =
        targetDirect != null
            && fun != null
            && tw == fun.wordArgs
            && tr == fun.refArgs
            && tw <= Abi.REGISTER_CAPACITY
            && tr <= Abi.REGISTER_CAPACITY;
    if (!direct) {
      emitEnterFallback(cob, site, cw, cr);
      return;
    }
    // W16-2: guarded direct invocation. The constant MethodHandle loads via
    // the trusted classData ldc (zero fields on the class, zero <clinit>),
    // lanes install in exact (Fiber, long * tw, Object * tr) order, and the
    // BLOCK/exception direct-depth discipline mirrors ApplyBootstrap.tryDirect*:
    // BLOCK returns immediately without touching f (park already zeroed the
    // depth and released f); every other status leaves the grant; a Throwable
    // unwinds the grant (the guarded region covers the post-grant lane loads
    // as well as the call, exactly like the Java-level try) and rethrows.
    java.lang.classfile.Label fallback = cob.newLabel();
    java.lang.classfile.Label leave = cob.newLabel();
    java.lang.classfile.Label handler = cob.newLabel();
    java.lang.classfile.Label guardedStart = cob.newLabel();
    java.lang.classfile.Label guardedEnd = cob.newLabel();
    cob.aload(0);
    cob.invokestatic(SPEC_CD, "drainGateOpenForSpec", DRAIN_GATE_MTD);
    cob.ifeq(fallback);
    cob.aload(0);
    cob.invokevirtual(FIBER_CD, "tryEnterDirect", TRY_ENTER_MTD);
    cob.ifeq(fallback);
    cob.labelBinding(guardedStart);
    cob.ldc(CLASS_DATA_MH);
    cob.aload(0);
    for (int i = 0; i < cw; i++) {
      cob.aload(1);
      pushInt(cob, i);
      cob.invokevirtual(PAP_CD, "wordAt", WORD_AT_MTD);
    }
    for (int ws : siteWordSlots(site)) {
      cob.lload(ws);
    }
    for (int i = 0; i < cr; i++) {
      cob.aload(1);
      pushInt(cob, i);
      cob.invokevirtual(PAP_CD, "refAt", REF_AT_MTD);
    }
    for (int rs : siteRefSlots(site)) {
      cob.aload(rs);
    }
    cob.invokevirtual(METHODHANDLE_CD, "invokeExact", directCallDesc(tw, tr));
    cob.labelBinding(guardedEnd);
    cob.dup();
    pushInt(cob, Abi.BLOCK);
    cob.if_icmpne(leave);
    // st == BLOCK: return immediately without touching f.
    cob.ireturn();
    cob.labelBinding(leave);
    cob.aload(0);
    cob.invokevirtual(FIBER_CD, "leaveDirect", LEAVE_MTD);
    cob.ireturn();
    cob.labelBinding(handler);
    cob.aload(0);
    cob.invokevirtual(FIBER_CD, "leaveDirect", LEAVE_MTD);
    cob.athrow();
    cob.labelBinding(fallback);
    emitEnterFallback(cob, site, cw, cr);
    cob.exceptionCatch(guardedStart, guardedEnd, handler, THROWABLE_CD);
  }

  /**
   * Emit one {@code enter*} register-install body: unrolled constant-index
   * installs of the {@code cw}/{@code cr} captured lanes plus this site's new
   * arguments, {@code f.next = pap.fun}, then the shared {@link #finishEnter}
   * tail. Straight-line code: no branches, no loops, no static reads.
   */
  private static void emitEnterFallback(CodeBuilder cob, int site, int cw, int cr) {
    for (int i = 0; i < cw; i++) {
      cob.aload(0);
      cob.getfield(FIBER_CD, "w", LONG_ARR_CD);
      pushInt(cob, i);
      cob.aload(1);
      pushInt(cob, i);
      cob.invokevirtual(PAP_CD, "wordAt", WORD_AT_MTD);
      cob.lastore();
    }
    for (int i = 0; i < cr; i++) {
      cob.aload(0);
      cob.getfield(FIBER_CD, "r", REF_ARR_CD);
      pushInt(cob, i);
      cob.aload(1);
      pushInt(cob, i);
      cob.invokevirtual(PAP_CD, "refAt", REF_AT_MTD);
      cob.aastore();
    }
    int slot = 2;
    int wi = cw;
    int ri = cr;
    int nw = siteNewWords(site);
    int nr = siteNewRefs(site);
    // New-lane application order per site: RR/RW/WR/WW carry two lanes.
    boolean[] isWord = siteLaneKinds(site);
    for (boolean wordLane : isWord) {
      if (wordLane) {
        cob.aload(0);
        cob.getfield(FIBER_CD, "w", LONG_ARR_CD);
        pushInt(cob, wi++);
        cob.lload(slot);
        slot += 2;
        cob.lastore();
      } else {
        cob.aload(0);
        cob.getfield(FIBER_CD, "r", REF_ARR_CD);
        pushInt(cob, ri++);
        cob.aload(slot);
        slot += 1;
        cob.aastore();
      }
    }
    cob.aload(0);
    cob.aload(1);
    cob.getfield(PAP_CD, "fun", INFO_CD);
    cob.putfield(FIBER_CD, "next", INFO_CD);
    cob.aload(0);
    pushInt(cob, cw + nw);
    pushInt(cob, cr + nr);
    cob.invokestatic(SPEC_CD, "finishEnter", FINISH_MTD);
    cob.ireturn();
  }

  /**
   * W16-2: public gate trampoline for hidden-class bytecode. Same check as
   * {@link Apply#drainGateOpen}: the async/checking discipline that keeps the
   * direct path out of the way while any of those guards is armed.
   */
  public static boolean drainGateOpenForSpec(Fiber f) {
    return Apply.drainGateOpen(f);
  }

  /** New-lane kinds in application order for each site (true = word lane). */
  private static boolean[] siteLaneKinds(int site) {
    return switch (site) {
      case SITE_VOID -> new boolean[0];
      case SITE_REF -> new boolean[] {false};
      case SITE_WORD -> new boolean[] {true};
      case SITE_RR -> new boolean[] {false, false};
      case SITE_RW -> new boolean[] {false, true};
      case SITE_WR -> new boolean[] {true, false};
      case SITE_WW -> new boolean[] {true, true};
      default -> throw refuseBadSite(site);
    };
  }

  /**
   * Register-install tail shared by every hidden entrypoint: replicates the
   * {@link Pap#enterWithVoid} family lane-clearing and fuel discipline
   * exactly (fast mode debits one fuel and yields at zero; checking or
   * default mode clears the unused tail; fast non-checking nulls
   * {@code r[0]} when no reference lane is live).
   */
  public static int finishEnter(Fiber f, int wLen, int rLen) {
    if (!FAST_RUNTIME || f.checking) {
      Arrays.fill(f.w, wLen, Abi.REGISTER_CAPACITY, 0L);
      Arrays.fill(f.r, rLen, Abi.REGISTER_CAPACITY, null);
    } else if (rLen == 0) {
      f.r[0] = null;
    }
    return FAST_RUNTIME && --f.fuel <= 0 ? Abi.YIELD : Abi.CONTINUE;
  }

  // ------------------------------------------------------- hot-path hooks

  private static boolean usableSite(
      Pap pap, Info fun, int site, int cw, int cr) {
    if (pap.arityLeft != siteArity(site)) {
      return false;
    }
    int tw = cw + siteNewWords(site);
    int tr = cr + siteNewRefs(site);
    if (tw != fun.wordArgs || tr != fun.refArgs) {
      return false;
    }
    return tw <= Abi.REGISTER_CAPACITY && tr <= Abi.REGISTER_CAPACITY;
  }

  /**
   * W16-2: shared throw policy for the {@code tryEnter*} hooks. The hidden
   * handler already paired {@code leaveDirect} before a callee throw reaches
   * here, so unchecked throws propagate exactly like
   * {@link Apply} direct calls (a callee exception must never be masked as a
   * register-install {@code MISS}); only linkage-grade failures refuse the
   * shape.
   */
  private static int refused(HotKey key) {
    REFUSED.add(key);
    return MISS;
  }

  /**
   * W30B: post-specialization observe gate for the {@code tryEnter*} hooks.
   * Called only when a live specialization already serves {@code (fun, cw,
   * cr)} and {@code dict} is non-null. Returns false (skip {@link #observe})
   * exactly when observing would be profiler-neutral:
   * <ul>
   *   <li>{@link #HOT_SHAPE} names this exact shape: {@code observe} would
   *       hit its own hot fast path and return before any profiling.</li>
   *   <li>{@link #capExhausted} is set: {@code observe} early-returns on the
   *       same flag before counting or feeding anything.</li>
   *   <li>This dictionary's counter already reached {@link #HOT_THRESHOLD}
   *       and the shape is not combinator-eligible: {@code observe} would
   *       only re-bump a saturated counter (a no-op past the threshold).</li>
   * </ul>
   * A combinator-eligible shape past the threshold still observes: every
   * such call feeds the {@link CombinatorSpecializer} clone profiler until
   * its own clone settles, exactly as before. Warming shapes (counter below
   * the threshold) always observe, so threshold crossing, {@link
   * #HOT_SHAPE} arming, hidden-class synthesis, and {@link #countFor}
   * trajectories are unchanged; {@link #SPECIALIZED_INVOCATIONS} still
   * increments on every served specialization.
   */
  private static boolean dictNeedsObserve(Pap pap, Info fun, int cw, int cr, Object dict) {
    HotKey hot = HOT_SHAPE;
    if (hot != null && hot.fun == fun && hot.cw == cw && hot.cr == cr && hot.dict() == dict) {
      return false;
    }
    if (capExhausted) {
      return false;
    }
    HotKey probe = HotKey.probe(fun, cw, cr, dict);
    AtomicLong c = COUNTERS.get(probe);
    if (c == null || c.get() < HOT_THRESHOLD) {
      return true;
    }
    return CombinatorSpecializer.isCombinatorShape(pap);
  }

  /** Saturating void apply through the hot specialization, or {@link #MISS}. */
  public static int tryEnterVoid(Fiber f, Pap pap) {
    return tryEnterVoidKnown(f, pap, wordCountOf(pap), refCountOf(pap));
  }

  /**
   * See Note [B2 Single-Pass Saturation] in {@link Pap}: the single-pass
   * twin of {@link #tryEnterVoid}; the capture image arrives precomputed
   * from the caller and is never re-read.
   */
  public static int tryEnterVoidKnown(Fiber f, Pap pap, int cw, int cr) {
    Info fun = pap.fun;
    Specialization s = specFor(fun, cw, cr);
    if (s == null) {
      observeKnown(pap, fun, cw, cr, true);
      s = specFor(fun, cw, cr);
      if (s == null) {
        return MISS;
      }
    } else {
      // W30B: this shape already serves a live specialization; only a
      // not-yet-hot (or combinator-eligible) dictionary still needs its
      // per-call observation. Hot, capped and refused shapes skip observe()
      // here (zero map/atomic profiler ops); dictionary-free shapes are done.
      Object dict = dictionaryOf(pap);
      if (dict != null && dictNeedsObserve(pap, fun, cw, cr, dict)) {
        observeKnown(pap, fun, cw, cr, false);
      }
    }
    if (!usableSite(pap, fun, SITE_VOID, cw, cr)) {
      return MISS;
    }
    try {
      int st = (int) s.siteHandle(SITE_VOID).invokeExact(f, pap);
      SPECIALIZED_INVOCATIONS.increment();
      return st;
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      return refused(new HotKey(fun, cw, cr, dictionaryOf(pap)));
    }
  }

  /** Saturating reference apply through the hot specialization, or {@link #MISS}. */
  public static int tryEnterRef(Fiber f, Pap pap, Object arg) {
    return tryEnterRefKnown(f, pap, arg, wordCountOf(pap), refCountOf(pap));
  }

  /**
   * See Note [B2 Single-Pass Saturation] in {@link Pap}: the single-pass
   * twin of {@link #tryEnterRef}; the capture image arrives precomputed
   * from the caller and is never re-read.
   */
  public static int tryEnterRefKnown(Fiber f, Pap pap, Object arg, int cw, int cr) {
    Info fun = pap.fun;
    // W16-2: dictionary-method extraction clone first (stricter guard, direct
    // combinator chain). W20-6: widened to (cw <= 1, 1 <= cr <= 2) handler
    // and dictionary-pair shapes. MISS falls through to the shared-class
    // path below; a callee throw propagates (never masked as MISS).
    // See Note [B3 Hot-Path Bytecode Budget] in CombinatorSpecializer: the
    // precomputed (cw, cr) image feeds the single-pass twin directly, so a
    // saturated combinator call never re-reads the Pap image.
    if (cw <= 1 && cr >= 1 && cr <= 2) {
      int extracted = CombinatorSpecializer.tryExtractRefKnown(f, pap, arg, cw, cr);
      if (extracted != MISS) {
        return extracted;
      }
    }
    Specialization s = specFor(fun, cw, cr);
    if (s == null) {
      observeKnown(pap, fun, cw, cr, true);
      s = specFor(fun, cw, cr);
      if (s == null) {
        return MISS;
      }
    } else {
      // W30B: this shape already serves a live specialization; only a
      // not-yet-hot (or combinator-eligible) dictionary still needs its
      // per-call observation. Hot, capped and refused shapes skip observe()
      // here (zero map/atomic profiler ops); dictionary-free shapes are done.
      Object dict = dictionaryOf(pap);
      if (dict != null && dictNeedsObserve(pap, fun, cw, cr, dict)) {
        observeKnown(pap, fun, cw, cr, false);
      }
    }
    if (!usableSite(pap, fun, SITE_REF, cw, cr)) {
      return MISS;
    }
    try {
      int st = (int) s.siteHandle(SITE_REF).invokeExact(f, pap, arg);
      SPECIALIZED_INVOCATIONS.increment();
      return st;
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      return refused(new HotKey(fun, cw, cr, dictionaryOf(pap)));
    }
  }

  /** Saturating word apply through the hot specialization, or {@link #MISS}. */
  public static int tryEnterWord(Fiber f, Pap pap, long w) {
    return tryEnterWordKnown(f, pap, w, wordCountOf(pap), refCountOf(pap));
  }

  /**
   * See Note [B2 Single-Pass Saturation] in {@link Pap}: the single-pass
   * twin of {@link #tryEnterWord}; the capture image arrives precomputed
   * from the caller and is never re-read.
   */
  public static int tryEnterWordKnown(Fiber f, Pap pap, long w, int cw, int cr) {
    Info fun = pap.fun;
    Specialization s = specFor(fun, cw, cr);
    if (s == null) {
      observeKnown(pap, fun, cw, cr, true);
      s = specFor(fun, cw, cr);
      if (s == null) {
        return MISS;
      }
    } else {
      // W30B: this shape already serves a live specialization; only a
      // not-yet-hot (or combinator-eligible) dictionary still needs its
      // per-call observation. Hot, capped and refused shapes skip observe()
      // here (zero map/atomic profiler ops); dictionary-free shapes are done.
      Object dict = dictionaryOf(pap);
      if (dict != null && dictNeedsObserve(pap, fun, cw, cr, dict)) {
        observeKnown(pap, fun, cw, cr, false);
      }
    }
    if (!usableSite(pap, fun, SITE_WORD, cw, cr)) {
      return MISS;
    }
    try {
      int st = (int) s.siteHandle(SITE_WORD).invokeExact(f, pap, w);
      SPECIALIZED_INVOCATIONS.increment();
      return st;
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      return refused(new HotKey(fun, cw, cr, dictionaryOf(pap)));
    }
  }

  /** Saturating RR apply through the hot specialization, or {@link #MISS}. */
  public static int tryEnterRR(Fiber f, Pap pap, Object a0, Object a1) {
    Info fun = pap.fun;
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    Specialization s = specFor(fun, cw, cr);
    if (s == null) {
      observeKnown(pap, fun, cw, cr, true);
      s = specFor(fun, cw, cr);
      if (s == null) {
        return MISS;
      }
    } else {
      // W30B: this shape already serves a live specialization; only a
      // not-yet-hot (or combinator-eligible) dictionary still needs its
      // per-call observation. Hot, capped and refused shapes skip observe()
      // here (zero map/atomic profiler ops); dictionary-free shapes are done.
      Object dict = dictionaryOf(pap);
      if (dict != null && dictNeedsObserve(pap, fun, cw, cr, dict)) {
        observeKnown(pap, fun, cw, cr, false);
      }
    }
    if (!usableSite(pap, fun, SITE_RR, cw, cr)) {
      return MISS;
    }
    try {
      int st = (int) s.siteHandle(SITE_RR).invokeExact(f, pap, a0, a1);
      SPECIALIZED_INVOCATIONS.increment();
      return st;
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      return refused(new HotKey(fun, cw, cr, dictionaryOf(pap)));
    }
  }

  /** Saturating RW apply through the hot specialization, or {@link #MISS}. */
  public static int tryEnterRW(Fiber f, Pap pap, Object a0, long a1) {
    Info fun = pap.fun;
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    Specialization s = specFor(fun, cw, cr);
    if (s == null) {
      observeKnown(pap, fun, cw, cr, true);
      s = specFor(fun, cw, cr);
      if (s == null) {
        return MISS;
      }
    } else {
      // W30B: this shape already serves a live specialization; only a
      // not-yet-hot (or combinator-eligible) dictionary still needs its
      // per-call observation. Hot, capped and refused shapes skip observe()
      // here (zero map/atomic profiler ops); dictionary-free shapes are done.
      Object dict = dictionaryOf(pap);
      if (dict != null && dictNeedsObserve(pap, fun, cw, cr, dict)) {
        observeKnown(pap, fun, cw, cr, false);
      }
    }
    if (!usableSite(pap, fun, SITE_RW, cw, cr)) {
      return MISS;
    }
    try {
      int st = (int) s.siteHandle(SITE_RW).invokeExact(f, pap, a0, a1);
      SPECIALIZED_INVOCATIONS.increment();
      return st;
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      return refused(new HotKey(fun, cw, cr, dictionaryOf(pap)));
    }
  }

  /** Saturating WR apply through the hot specialization, or {@link #MISS}. */
  public static int tryEnterWR(Fiber f, Pap pap, long a0, Object a1) {
    Info fun = pap.fun;
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    Specialization s = specFor(fun, cw, cr);
    if (s == null) {
      observeKnown(pap, fun, cw, cr, true);
      s = specFor(fun, cw, cr);
      if (s == null) {
        return MISS;
      }
    } else {
      // W30B: this shape already serves a live specialization; only a
      // not-yet-hot (or combinator-eligible) dictionary still needs its
      // per-call observation. Hot, capped and refused shapes skip observe()
      // here (zero map/atomic profiler ops); dictionary-free shapes are done.
      Object dict = dictionaryOf(pap);
      if (dict != null && dictNeedsObserve(pap, fun, cw, cr, dict)) {
        observeKnown(pap, fun, cw, cr, false);
      }
    }
    if (!usableSite(pap, fun, SITE_WR, cw, cr)) {
      return MISS;
    }
    try {
      int st = (int) s.siteHandle(SITE_WR).invokeExact(f, pap, a0, a1);
      SPECIALIZED_INVOCATIONS.increment();
      return st;
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      return refused(new HotKey(fun, cw, cr, dictionaryOf(pap)));
    }
  }

  /** Saturating WW apply through the hot specialization, or {@link #MISS}. */
  public static int tryEnterWW(Fiber f, Pap pap, long a0, long a1) {
    Info fun = pap.fun;
    int cw = wordCountOf(pap);
    int cr = refCountOf(pap);
    Specialization s = specFor(fun, cw, cr);
    if (s == null) {
      observeKnown(pap, fun, cw, cr, true);
      s = specFor(fun, cw, cr);
      if (s == null) {
        return MISS;
      }
    } else {
      // W30B: this shape already serves a live specialization; only a
      // not-yet-hot (or combinator-eligible) dictionary still needs its
      // per-call observation. Hot, capped and refused shapes skip observe()
      // here (zero map/atomic profiler ops); dictionary-free shapes are done.
      Object dict = dictionaryOf(pap);
      if (dict != null && dictNeedsObserve(pap, fun, cw, cr, dict)) {
        observeKnown(pap, fun, cw, cr, false);
      }
    }
    if (!usableSite(pap, fun, SITE_WW, cw, cr)) {
      return MISS;
    }
    try {
      int st = (int) s.siteHandle(SITE_WW).invokeExact(f, pap, a0, a1);
      SPECIALIZED_INVOCATIONS.increment();
      return st;
    } catch (RuntimeException | Error e) {
      throw e;
    } catch (Throwable t) {
      return refused(new HotKey(fun, cw, cr, dictionaryOf(pap)));
    }
  }

  // ------------------------------------------------- PIC guard-chain targets

  /**
   * Full shape tests for guarded {@link ApplyBootstrap} guard-chain targets:
   * the Pap shape plus the entry's bound dictionary identity and saturating
   * arity. Extra site arguments are ignored.
   *
   * <p>P2: the bound dictionary is a {@link java.lang.ref.WeakReference}
   * (or null when the shape carries no dictionary), so the guard chain
   * never strongly roots the captured guest heap. A cleared reference
   * misses cleanly to the {@link Apply} fallback with identical semantics.
   */
  private static Object unwrapDict(Object dict) {
    if (dict == null) {
      return null;
    }
    if (dict instanceof java.lang.ref.WeakReference<?> ref) {
      return ref.get();
    }
    return dict;
  }

  private static boolean dictMatches(Pap p, Object boundDict) {
    if (boundDict == null) {
      return true;
    }
    Object live = unwrapDict(boundDict);
    if (live == null) {
      return false;
    }
    return refCountOf(p) == 1 && refAt(p, 0) == live;
  }

  public static boolean testArityVoid(Fiber f, Object t, Object dict, int arity) {
    if (!(t instanceof Pap p) || p.arityLeft != arity) {
      return false;
    }
    return dictMatches(p, dict);
  }

  public static boolean testArityRef(Fiber f, Object t, Object a, Object dict, int arity) {
    if (!(t instanceof Pap p) || p.arityLeft != arity) {
      return false;
    }
    return dictMatches(p, dict);
  }

  public static boolean testArityWord(Fiber f, Object t, long w, Object dict, int arity) {
    if (!(t instanceof Pap p) || p.arityLeft != arity) {
      return false;
    }
    return dictMatches(p, dict);
  }

  public static boolean testArityRR(
      Fiber f, Object t, Object a0, Object a1, Object dict, int arity) {
    if (!(t instanceof Pap p) || p.arityLeft != arity) {
      return false;
    }
    return dictMatches(p, dict);
  }

  public static boolean testArityRW(
      Fiber f, Object t, Object a0, long a1, Object dict, int arity) {
    if (!(t instanceof Pap p) || p.arityLeft != arity) {
      return false;
    }
    return dictMatches(p, dict);
  }

  public static boolean testArityWR(
      Fiber f, Object t, long a0, Object a1, Object dict, int arity) {
    if (!(t instanceof Pap p) || p.arityLeft != arity) {
      return false;
    }
    return dictMatches(p, dict);
  }

  public static boolean testArityWW(
      Fiber f, Object t, long a0, long a1, Object dict, int arity) {
    if (!(t instanceof Pap p) || p.arityLeft != arity) {
      return false;
    }
    return dictMatches(p, dict);
  }

  /**
   * The guarded guard-chain target for a hot shape on the named fast site,
   * or null when no specialization serves it. The returned handle has
   * exactly the site type: on a full-shape hit it runs the hidden class,
   * otherwise it delegates to the matching {@link Apply} entrypoint with
   * identical semantics. Installing it in the {@link ApplyBootstrap} PIC
   * guard chain constant-folds the hidden {@link MethodHandle} for C2.
   */
  public static MethodHandle siteTargetFor(
      String fastName, Info fun, int cw, int cr, Object dict, int arityLeft, MethodType siteType) {
    int site = siteForFastName(fastName);
    if (site < 0 || arityLeft != siteArity(site)) {
      return null;
    }
    int tw = cw + siteNewWords(site);
    int tr = cr + siteNewRefs(site);
    if (fun == null || tw != fun.wordArgs || tr != fun.refArgs) {
      return null;
    }
    if (tw > Abi.REGISTER_CAPACITY || tr > Abi.REGISTER_CAPACITY) {
      return null;
    }
    Specialization s = specFor(fun, cw, cr);
    if (s == null) {
      return null;
    }
    try {
      MethodHandles.Lookup lookup = MethodHandles.lookup();
      MethodHandle raw = s.siteHandle(site).asType(siteType);
      MethodHandle test =
          lookup.findStatic(PapSpecializer.class, guardTestName(site), testTypeFor(site));
      // P2: bind a weak dictionary handle so the guard chain never strongly
      // roots the captured guest heap; the test compares via get().
      Object boundDict = dict == null ? null : new java.lang.ref.WeakReference<>(dict);
      // Bind the trailing (dict, arityLeft), whatever the site arity is.
      MethodHandle boundTest = MethodHandles.insertArguments(
          test, test.type().parameterCount() - 2, boundDict, arityLeft);
      MethodHandle fallback = lookup.findStatic(Apply.class, SITE_APPLY[site], siteType);
      return MethodHandles.guardWithTest(boundTest, raw, fallback);
    } catch (ReflectiveOperationException | RuntimeException | LinkageError e) {
      return null;
    }
  }

  /**
   * Guard-test type for one site: {@code (Fiber, pap, new lanes..., dict,
   * arityLeft) boolean}. Built programmatically from {@link #siteLaneKinds}
   * (same shapes, same order, equal {@link MethodType}s); the seven literal
   * builders disappear and the method stays on the C2 fast path. Bad sites
   * refuse exactly as before.
   */
  private static MethodType testTypeFor(int site) {
    boolean[] lanes = siteLaneKinds(site);
    Class<?>[] params = new Class<?>[4 + lanes.length];
    params[0] = Fiber.class;
    params[1] = Object.class;
    for (int i = 0; i < lanes.length; i++) {
      params[2 + i] = lanes[i] ? long.class : Object.class;
    }
    params[params.length - 2] = Object.class;
    params[params.length - 1] = int.class;
    return MethodType.methodType(boolean.class, params);
  }

  /**
   * Cold guard-test name for {@link #siteTargetFor} (See Note [B3
   * Site-Refusal Outlining]): the only string concatenation on the guard
   * install path lives here, never in the hot entries. Name byte-identical
   * to the inline expression.
   */
  private static String guardTestName(int site) {
    return "testArity" + SITE_METHOD[site].substring("enter".length());
  }

  // ----------------------------------------------------------------- seams

  /** Whether a hot specialization currently serves {@code (fun, cw, cr)}. */
  public static boolean isSpecialized(Info fun, int cw, int cr) {
    if (fun == null) {
      return false;
    }
    return specFor(fun, cw, cr) != null;
  }

  /**
   * W16-2: whether the {@code (fun, cw, cr)} specialization invokes the
   * bound {@code $direct} entry from hidden bytecode (test seam).
   */
  public static boolean hasDirectTargetForTests(Info fun, int cw, int cr) {
    if (fun == null) {
      return false;
    }
    Specialization s = specFor(fun, cw, cr);
    return s != null && s.directEntry != null;
  }

  /** The hidden class serving {@code (fun, cw, cr)}, or null. */
  public static Class<?> hiddenClassFor(Info fun, int cw, int cr) {
    if (fun == null) {
      return null;
    }
    Specialization s = specFor(fun, cw, cr);
    return s == null ? null : s.clazz;
  }

  /** Live observation count for a shape (dictionary-aware). */
  public static long countFor(Info fun, int cw, int cr, Object dict) {
    if (fun == null) {
      return 0L;
    }
    AtomicLong c = COUNTERS.get(HotKey.probe(fun, cw, cr, dict));
    return c == null ? 0L : c.get();
  }

  /** Number of synthesized hidden classes currently retained. */
  public static int specializationCount() {
    return SPECS.size();
  }

  /** Number of distinct shapes currently profiled. */
  public static int trackedShapeCount() {
    return COUNTERS.size();
  }

  /** Whether the {@link #MAX_SPECIALIZATIONS} cap has been reached. */
  public static boolean capExhausted() {
    return capExhausted;
  }

  /** Hidden-class invocations served so far (test observable). */
  public static long specializedHits() {
    return SPECIALIZED_INVOCATIONS.sum();
  }

  /** Drop one shape's specialization (models CallSite collection for unload tests). */
  public static void releaseShape(Info fun, int cw, int cr, Object dict) {
    if (fun == null) {
      return;
    }
    ClassKey ck = new ClassKey(fun, cw, cr);
    SPECS.remove(ck);
    Specialization cached = LAST_SPEC;
    if (cached != null && cached.key.equals(ck)) {
      LAST_SPEC = null;
    }
    int slot = specSlot(fun, cw, cr);
    Specialization slotted = SPEC_CACHE.get(slot);
    if (slotted != null && slotted.key.equals(ck)) {
      SPEC_CACHE.compareAndSet(slot, slotted, null);
    }
    REFUSED.remove(new HotKey(fun, cw, cr, dict));
    purgeClearedDicts();
  }

  /** Clear all profiler and specialization state (test seam). */
  public static void resetForTests() {
    synchronized (GEN_LOCK) {
      COUNTERS.clear();
      SPECS.clear();
      REFUSED.clear();
      SPECIALIZED_INVOCATIONS.reset();
      OVERFLOW_MISSES.set(0);
      LAST_SPEC = null;
      for (int i = 0; i < SPEC_CACHE.length(); i++) {
        SPEC_CACHE.set(i, null);
      }
      HOT_SHAPE = null;
      capExhausted = false;
    }
  }

}
