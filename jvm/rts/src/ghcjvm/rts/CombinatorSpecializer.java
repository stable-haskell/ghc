// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.Label;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.DynamicConstantDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.List;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.LongAdder;

/**
 * W16-2/W17-3: runtime {@code defineHiddenClassWithClassData} template
 * specializer for hot higher-order combinator and dictionary-dispatch chains
 * (TODO.md lines 59 second half and 68).
 *
 * <p>Hot-shape profiling watches saturating {@code Pap(fun, r0 = Con dict)}
 * applications whose dictionary fields hold function {@link Pap}s. Once a
 * {@code (combinatorFun, dictInfo, slotIndex, methodFun)} pattern crosses the
 * threshold, a tiny hidden class is synthesized with
 * {@link java.lang.classfile.ClassFile} and defined via
 * {@link MethodHandles.Lookup#defineHiddenClassWithClassData} <em>without</em>
 * {@code STRONG}, so the JVM unloads it as soon as its {@link MethodHandle}
 * holders are collected.
 *
 * <p>Each hidden class carries its pair of bound {@code $direct} entries plus
 * the expected dictionary/method metadata as live {@code classData}:
 * {@code List.of(combinatorDirectMH, stepDirectMH, dictInfo, methodFun)}.
 * Bytecode loads the entries via trusted {@code BSM_CLASS_DATA_AT}
 * {@code ldc} constants (zero fields, zero {@code <clinit>}, INV-RTS-003), so
 * HotSpot C2/GraalVM inline BOTH the combinator loop and the concrete
 * step/continuation body together across dynamic JAR boundaries -- the runtime
 * dynamic-linking equivalent of GHC's cross-module {@code SpecConstr} plus
 * inliner. Guards ({@code dict.info == expectedDictInfo &&
 * methodPap.fun == methodFun}) run in small static helpers over the same
 * trusted list; a mismatch returns {@link #MISS} and the caller falls back
 * with identical semantics.
 *
 * <p>Guest-heap safety: profiler keys and clone records hold only
 * {@link Info} metadata (function/dictionary descriptors, never {@link Con}
 * or {@link Pap} instances), so a live clone pins zero guest heap objects --
 * an unreachable captured dictionary still collects while its clone stays
 * reachable. Bounds: at most {@link #MAX_CLONES} hidden classes per JVM; past
 * the cap every shape keeps the unspecialized path refusal-free.
 */
public final class CombinatorSpecializer {
  private CombinatorSpecializer() {}

  /** Hard cap on synthesized hidden clone classes per JVM. */
  public static final int MAX_CLONES = 256;

  /** Miss sentinel for the {@code tryExtract*} hooks (matches Apply convention). */
  public static final int MISS = Integer.MIN_VALUE;

  /** Clone template shapes. */
  public enum Kind {
    /** Dictionary-method extractor + direct combinator dispatch. */
    EXTRACT,
    /** Fused unary step: {@code step(x)} then {@code comb(dict, x)}. */
    UNARY_STEP,
    /** Fused binary fold: {@code step(acc, x)} then {@code comb(dict, acc, x)}. */
    BINARY_FOLD,
    /** Fused bind/handler chain: {@code step(x, k)} then {@code comb(dict, x, k)}. */
    BIND,
  }

  /**
   * One profiled/specialized pattern: all metadata, never guest heap.
   *
   * <p>W20-6: the key carries the combinator {@link Pap}'s captured shape
   * ({@code cw} word lanes and {@code cr} reference lanes). The legacy
   * dictionary-dispatch shape is {@code (0, 1)}; widened handler shapes add
   * {@code (0, 2)}, {@code (1, 1)} and {@code (1, 2)}. Application order
   * needs no key bit: the clone invokes the combinator's grouped
   * words-then-refs {@code $direct} entry with the captured lanes verbatim
   * (reference ordinal 0 is the {@link Con} dictionary itself, exactly as
   * {@link Pap#enterWithRef} passes it), so every lane order shares one
   * clone per {@code (cw, cr)}. The guard still checks both {@code
   * dict.info} and {@code dict.ref(slot).fun}.
   */
  private record CloneKey(
      Kind kind, Info combinator, Info dictInfo, int slot, Info method, int cw, int cr) {}

  /** One synthesized clone: the unloadable class plus its entry handle. */
  private static final class Clone {
    final CloneKey key;
    final Class<?> clazz;
    final MethodHandle run;

    Clone(CloneKey key, Class<?> clazz, MethodHandle run) {
      this.key = key;
      this.clazz = clazz;
      this.run = run;
    }
  }

  private static final ConcurrentHashMap<CloneKey, AtomicLong> COUNTS = new ConcurrentHashMap<>();
  private static final ConcurrentHashMap<CloneKey, Clone> CLONES = new ConcurrentHashMap<>();
  private static final ConcurrentHashMap<Info, CopyOnWriteArrayList<Clone>> BY_COMBINATOR =
      new ConcurrentHashMap<>();
  private static final LongAdder CLONE_HITS = new LongAdder();
  private static final AtomicLong NEXT_CLASS_ID = new AtomicLong();
  private static final Object GEN_LOCK = new Object();

  /** Set once {@link #MAX_CLONES} classes exist; later shapes stay uncloned. */
  private static volatile boolean capExhausted;



  /**
   * Single-entry hot-pattern fast path: repeat observations of a fully hot
   * pattern skip every map/atomic profiler op. All key components are
   * {@link Info} metadata, so this never retains guest heap.
   */
  private static volatile CloneKey HOT;

  /** Bound on distinct profiled patterns (heap only; emits no classes). */
  static final int MAX_TRACKED_KEYS = 1024;

  // ------------------------------------------------------------ observe path

  /**
   * W20-6 cheap pre-call arity/capture filter for the combinator profiler:
   * true when {@code pap} has a combinator-eligible captured shape ({@code
   * cw <= 1}, {@code 1 <= cr <= 2}) with a {@link Con} head. Allocation-free
   * (a few field reads): callers inline this before invoking {@link
   * #observePap} so non-combinator callsites skip the helper invocation
   * completely. A false result guarantees {@link #observePap} would no-op.
   */
  public static boolean isCombinatorShape(Pap pap) {
    if (pap == null || pap.fun == null) {
      return false;
    }
    int cw = pap.wordCount();
    int cr = pap.refCount();
    if (cw > 1 || cr < 1 || cr > 2) {
      return false;
    }
    return pap.refAt(0) instanceof Con;
  }

  /**
   * Count one saturating observation of {@code Pap(combinator, r0 = Con)}
   * where the dictionary may hold function {@link Pap}s. W20-6: captures up
   * to {@code (cw <= 1, 1 <= cr <= 2)} with a reference-carrying {@link Con}
   * head scan dictionary slots (at most 8); every other shape returns on a
   * few field reads. Zero-capture method {@link Pap}s feed the {@link
   * Kind#EXTRACT} pattern counter.
   */
  public static void observePap(Pap pap) {
    if (capExhausted || pap == null) {
      return;
    }
    Info comb = pap.fun;
    if (comb == null) {
      return;
    }
    int cw = pap.wordCount();
    int cr = pap.refCount();
    if (cw > 1 || cr < 1 || cr > 2) {
      return;
    }
    Object r0 = pap.refAt(0);
    if (!(r0 instanceof Con dict) || dict.info == null || dict.refCount() <= 0) {
      return;
    }
    int n = Math.min(dict.refCount(), 8);
    for (int s = 0; s < n; s++) {
      Object m = dict.ref(s);
      if (m instanceof Pap mp && mp.wordCount() == 0 && mp.refCount() == 0 && mp.fun != null) {
        observeCombinatorKey(new CloneKey(Kind.EXTRACT, comb, dict.info, s, mp.fun, cw, cr));
      }
    }
  }

  /** Count one observation of an explicit {@code (combinator, dict, slot, method)} pattern. */
  public static void observeCombinator(Info comb, Info dictInfo, int slot, Info method) {
    if (capExhausted || comb == null || dictInfo == null || method == null || slot < 0) {
      return;
    }
    observeCombinatorKey(new CloneKey(Kind.EXTRACT, comb, dictInfo, slot, method, 0, 1));
  }

  /**
   * W20-6: count one observation of an explicit combinator pattern with its
   * captured shape. Shapes the profiler cannot synthesize (no exact-typed
   * {@code $direct} entry) never consume profiler state.
   */
  public static void observeCombinatorWide(
      Info comb, Info dictInfo, int slot, Info method, int cw, int cr) {
    if (capExhausted || comb == null || dictInfo == null || method == null || slot < 0) {
      return;
    }
    if (cw > 1 || cr < 1 || cr > 2) {
      return;
    }
    observeCombinatorKey(new CloneKey(Kind.EXTRACT, comb, dictInfo, slot, method, cw, cr));
  }

  /** Shared counting tail for the legacy and widened observation entry points. */
  private static void observeCombinatorKey(CloneKey key) {
    if (key.equals(HOT)) {
      return;
    }
    if (CLONES.containsKey(key)) {
      return;
    }
    if (resolvePair(key) == null) {
      // Ineligible (no exact-typed $direct entry): never consumes profiler state.
      return;
    }
    countHot(key);
  }

  private static void countHot(CloneKey key) {
    AtomicLong c = COUNTS.get(key);
    if (c == null) {
      if (COUNTS.size() >= MAX_TRACKED_KEYS) {
        return;
      }
      AtomicLong fresh = new AtomicLong();
      AtomicLong raced = COUNTS.putIfAbsent(key, fresh);
      c = raced != null ? raced : fresh;
    }
    if (c.get() >= PapSpecializer.HOT_THRESHOLD) {
      return;
    }
    long n = c.incrementAndGet();
    if (n == PapSpecializer.HOT_THRESHOLD) {
      HOT = key;
      ensureClone(key);
    }
  }

  private static void ensureClone(CloneKey key) {
    cloneOrNull(key);
  }

  /**
   * Return the existing clone for {@code key}, synthesizing it under
   * {@link #GEN_LOCK} when absent and eligible. Null when disabled, capped,
   * ineligible, or on synthesis failure (refusal-free: the caller falls back
   * with identical semantics).
   */
  private static Clone cloneOrNull(CloneKey key) {
    Clone existing = CLONES.get(key);
    if (existing != null) {
      return existing;
    }
    if (capExhausted) {
      return null;
    }
    synchronized (GEN_LOCK) {
      existing = CLONES.get(key);
      if (existing != null) {
        return existing;
      }
      if (capExhausted || CLONES.size() >= MAX_CLONES) {
        capExhausted = true;
        return null;
      }
      MethodHandle[] pair = resolvePair(key);
      if (pair == null) {
        return null;
      }
      Clone c;
      try {
        c = synthesize(key, pair[0], pair[1]);
      } catch (Throwable t) {
        return null;
      }
      if (c == null) {
        return null;
      }
      CLONES.put(key, c);
      BY_COMBINATOR.computeIfAbsent(key.combinator(), k -> new CopyOnWriteArrayList<>()).add(c);
      return c;
    }
  }

  // ---------------------------------------------------------- template API

  /**
   * Synthesize (or reuse) the fused unary-step clone for
   * {@code (combinator, dictInfo, slot, step)} and return its
   * {@code runUnary(Fiber, dict, x)} handle, or null when ineligible/capped.
   */
  public static MethodHandle specializeUnaryStep(Info comb, Info dictInfo, int slot, Info step) {
    if (comb == null || dictInfo == null || step == null || slot < 0) {
      return null;
    }
    Clone c = cloneOrNull(new CloneKey(Kind.UNARY_STEP, comb, dictInfo, slot, step, 0, 1));
    return c == null ? null : c.run;
  }

  /**
   * Synthesize (or reuse) the fused binary-fold clone for
   * {@code (combinator, dictInfo, slot, step)} and return its
   * {@code runFold(Fiber, dict, acc, x)} handle, or null when
   * ineligible/capped.
   */
  public static MethodHandle specializeBinaryFold(Info comb, Info dictInfo, int slot, Info step) {
    if (comb == null || dictInfo == null || step == null || slot < 0) {
      return null;
    }
    Clone c = cloneOrNull(new CloneKey(Kind.BINARY_FOLD, comb, dictInfo, slot, step, 0, 1));
    return c == null ? null : c.run;
  }

  /**
   * Synthesize (or reuse) the fused bind/handler-continuation clone for
   * {@code (combinator, dictInfo, slot, step)} and return its
   * {@code runBind(Fiber, dict, x, k)} handle, or null when
   * ineligible/capped.
   */
  public static MethodHandle specializeBindChain(Info comb, Info dictInfo, int slot, Info step) {
    if (comb == null || dictInfo == null || step == null || slot < 0) {
      return null;
    }
    Clone c = cloneOrNull(new CloneKey(Kind.BIND, comb, dictInfo, slot, step, 0, 1));
    return c == null ? null : c.run;
  }

  // ------------------------------------------------------- hot-path consult

  // Note [B3 Hot-Path Bytecode Budget]
  //
  // Every per-saturated-call method in this file (the observe/isCombinatorShape
  // profiler gates, tryExtractRef/tryExtractRefKnown, the scanExtract loop and
  // the guard helpers) stays at most 325 bytes of bytecode
  // (-XX:FreqInlineSize=325), verified from real compiled .class bytes by
  // PerfCombinatorSpecB3Check. Cold fallback, synthesis, emission and
  // cap/gen-lock paths (synthesize, synthesizeWide, emit*, resolvePair,
  // cloneOrNull, countHot) are already out of line and stay there: growth in
  // a hot method is fixed by outlining its slow/exception arms into a new
  // private helper, never by growing the hot method. tryExtractRefKnown is
  // the single-pass twin of tryExtractRef (see Note [B2 Single-Pass
  // Saturation] in Pap): callers that already hold the (cw, cr) image call
  // it directly instead of re-reading the Pap.

  /**
   * Dictionary-method extraction dispatch for a saturating
   * {@code Pap(combinator, r0 = dict)} plus one new reference argument, or
   * {@link #MISS}. W20-6: serves captured shapes up to {@code (cw <= 1,
   * 1 <= cr <= 2)}; the legacy {@code (0, 1)} shape keeps its {@code
   * (fiber, dict, arg)} entry while wider shapes run a {@code (fiber, pap,
   * arg)} entry that unpacks the extra captured lanes. In both cases
   * reference ordinal 0 passes the {@link Con} dictionary itself, exactly
   * as {@link Pap#enterWithRef} does (the guard additionally verifies
   * {@code dict.ref(slot).fun}). On a guard hit the
   * clone invokes the combinator's {@code $direct} entry straight across
   * the hidden {@code invokedynamic} boundary (zero Dispatcher bounce); a
   * callee throw propagates (never masked as {@link #MISS}).
   */
  public static int tryExtractRef(Fiber f, Pap pap, Object arg) {
    if (pap == null) {
      return MISS;
    }
    return tryExtractRefKnown(f, pap, arg, pap.wordCount(), pap.refCount());
  }

  /**
   * Single-pass twin of {@link #tryExtractRef}: the capture image arrives
   * precomputed from the caller and is never re-read (see Note [B2
   * Single-Pass Saturation] in {@link Pap} and Note [B3 Hot-Path Bytecode
   * Budget] above). Only the clone-scan loop lives out of line in {@link
   * #scanExtract}, so this entry stays well under the 325B inline budget.
   */
  public static int tryExtractRefKnown(Fiber f, Pap pap, Object arg, int cw, int cr) {
    Info comb = pap.fun;
    if (comb == null) {
      return MISS;
    }
    if (cw > 1 || cr < 1 || cr > 2) {
      return MISS;
    }
    Object r0 = pap.refAt(0);
    if (!(r0 instanceof Con dict) || dict.info == null) {
      return MISS;
    }
    List<Clone> list = BY_COMBINATOR.get(comb);
    if (list == null || list.isEmpty()) {
      return MISS;
    }
    return scanExtract(f, pap, arg, cw, cr, list, dict);
  }

  /**
   * Outlined clone-scan loop for {@link #tryExtractRefKnown} (see Note [B3
   * Hot-Path Bytecode Budget]): the per-clone guard chain plus the single
   * {@code invokeExact} live here so the entry stays under 325B. Semantics
   * match the entry exactly: first guard hit runs the clone, a callee throw
   * propagates, anything else falls through to {@link #MISS}.
   */
  private static int scanExtract(
      Fiber f, Pap pap, Object arg, int cw, int cr, List<Clone> list, Con dict) {
    Info gotInfo = dict.info;
    int refCount = dict.refCount();
    for (Clone c : list) {
      if (c.key.kind() != Kind.EXTRACT) {
        continue;
      }
      if (c.key.cw() != cw || c.key.cr() != cr) {
        continue;
      }
      if (gotInfo != c.key.dictInfo()) {
        continue;
      }
      int s = c.key.slot();
      if (s < 0 || s >= refCount) {
        continue;
      }
      Object m = dict.ref(s);
      // Zero-capture shape only (see Note [Typed HOF captured-lane guard]).
      if (!(m instanceof Pap mp) || mp.fun != c.key.method()
          || mp.wordCount() != 0 || mp.refCount() != 0) {
        continue;
      }
      try {
        int st;
        if (cw == 0 && cr == 1) {
          st = (int) c.run.invokeExact(f, (Object) dict, arg);
        } else {
          st = (int) c.run.invokeExact(f, (Object) pap, arg);
        }
        CLONE_HITS.increment();
        return st;
      } catch (RuntimeException | Error e) {
        throw e;
      } catch (Throwable t) {
        return MISS;
      }
    }
    return MISS;
  }

  // ------------------------------------------------------------- eligibility

  private static MethodType mt(Class<?>... ptypes) {
    return MethodType.methodType(int.class, ptypes);
  }

  private static MethodType tFO() {
    return mt(Fiber.class, Object.class);
  }

  private static MethodType tFOO() {
    return mt(Fiber.class, Object.class, Object.class);
  }

  private static MethodType tFOOO() {
    return mt(Fiber.class, Object.class, Object.class, Object.class);
  }

  /** The exact-typed bound {@code $direct} entry, or null. */
  private static MethodHandle exactEntry(Info fun, MethodType want) {
    if (fun == null) {
      return null;
    }
    MethodHandle e;
    try {
      e = fun.directEntry();
    } catch (RuntimeException | LinkageError ex) {
      return null;
    }
    return e != null && e.type().equals(want) ? e : null;
  }

  /**
   * Resolve {@code [combinatorMH, stepMH]} with the kind's exact lane types,
   * or null when either entry is missing or mistyped. Calling convention per
   * kind: {@code EXTRACT}/{@code UNARY_STEP} use
   * {@code comb(Fiber, Object, Object)} with {@code step(Fiber, Object)};
   * {@code BINARY_FOLD}/{@code BIND} use
   * {@code comb(Fiber, Object, Object, Object)} with
   * {@code step(Fiber, Object, Object)}.
   *
   * <p>W20-6: a widened {@code EXTRACT} shape resolves only its combinator
   * entry for the exact full lane image {@code (cw words, cr + 1 refs)}: the
   * clone invokes the combinator alone (the method is guarded by identity
   * and passed as data, never invoked), so the step probe is dropped for
   * shapes the legacy {@code (Fiber, Object)} probe cannot describe.
   */
  private static MethodHandle[] resolvePair(CloneKey key) {
    if (key.kind() == Kind.EXTRACT && !(key.cw() == 0 && key.cr() == 1)) {
      MethodHandle comb = exactEntry(key.combinator(), wideCombType(key.cw(), key.cr() + 1));
      return comb == null ? null : new MethodHandle[] {comb, null};
    }
    if (key.kind() == Kind.EXTRACT || key.kind() == Kind.UNARY_STEP) {
      MethodHandle comb = exactEntry(key.combinator(), tFOO());
      MethodHandle step = exactEntry(key.method(), tFO());
      return comb != null && step != null ? new MethodHandle[] {comb, step} : null;
    }
    MethodHandle comb = exactEntry(key.combinator(), tFOOO());
    MethodHandle step = exactEntry(key.method(), tFOO());
    return comb != null && step != null ? new MethodHandle[] {comb, step} : null;
  }

  /** Exact {@code (Fiber, words..., refs...)int} type for a widened combinator image. */
  private static MethodType wideCombType(int tw, int tr) {
    Class<?>[] params = new Class<?>[1 + tw + tr];
    params[0] = Fiber.class;
    for (int i = 0; i < tw; i++) {
      params[1 + i] = long.class;
    }
    for (int i = 0; i < tr; i++) {
      params[1 + tw + i] = Object.class;
    }
    return MethodType.methodType(int.class, params);
  }

  // ------------------------------------------------------------ synthesis

  private static final ClassDesc FIBER_CD = ClassDesc.of("ghcjvm.rts.Fiber");
  private static final ClassDesc PAP_CD = ClassDesc.of("ghcjvm.rts.Pap");
  private static final ClassDesc CON_CD = ClassDesc.of("ghcjvm.rts.Con");
  private static final ClassDesc INFO_CD = ClassDesc.of("ghcjvm.rts.Info");
  private static final ClassDesc SPEC_CD = ClassDesc.of("ghcjvm.rts.CombinatorSpecializer");
  private static final ClassDesc PAP_SPEC_CD = ClassDesc.of("ghcjvm.rts.PapSpecializer");
  private static final ClassDesc MH_CD = ClassDesc.of("java.lang.invoke.MethodHandle");
  private static final ClassDesc LIST_CD = ClassDesc.of("java.util.List");
  private static final ClassDesc THROWABLE_CD = ClassDesc.of("java.lang.Throwable");
  private static final ClassDesc OBJECT_CD = ClassDesc.of("java.lang.Object");

  private static final MethodTypeDesc DRAIN_GATE_MTD =
      MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;)Z");
  private static final MethodTypeDesc TRY_ENTER_MTD = MethodTypeDesc.ofDescriptor("()Z");
  private static final MethodTypeDesc LEAVE_MTD = MethodTypeDesc.ofDescriptor("()V");
  private static final MethodTypeDesc GUARD_DICT_MTD =
      MethodTypeDesc.ofDescriptor("(Ljava/util/List;Ljava/lang/Object;I)Z");
  private static final MethodTypeDesc GUARD_WIDE_MTD =
      MethodTypeDesc.ofDescriptor("(Ljava/util/List;Ljava/lang/Object;III)Z");
  private static final MethodTypeDesc REF_AT_MTD =
      MethodTypeDesc.ofDescriptor("(I)Ljava/lang/Object;");
  private static final MethodTypeDesc WORD_AT_MTD = MethodTypeDesc.ofDescriptor("(I)J");
  private static final MethodTypeDesc METHOD_OF_MTD =
      MethodTypeDesc.ofDescriptor("(Ljava/util/List;Ljava/lang/Object;I)Lghcjvm/rts/Pap;");
  private static final MethodTypeDesc GUARD_KONT_MTD =
      MethodTypeDesc.ofDescriptor("(Ljava/lang/Object;Ljava/lang/Object;)Z");

  private static DynamicConstantDesc<MethodHandle> condyMH(int index) {
    return DynamicConstantDesc.ofNamed(
        ConstantDescs.BSM_CLASS_DATA_AT,
        ConstantDescs.DEFAULT_NAME,
        ConstantDescs.CD_MethodHandle,
        Integer.valueOf(index));
  }

  private static DynamicConstantDesc<Info> condyInfo(int index) {
    return DynamicConstantDesc.ofNamed(
        ConstantDescs.BSM_CLASS_DATA_AT,
        ConstantDescs.DEFAULT_NAME,
        INFO_CD,
        Integer.valueOf(index));
  }

  private static DynamicConstantDesc<List<?>> condyList() {
    return DynamicConstantDesc.ofNamed(
        ConstantDescs.BSM_CLASS_DATA, ConstantDescs.DEFAULT_NAME, LIST_CD);
  }

  /** Exact {@code invokeExact} descriptor for a {@code (tw, tr)} lane image. */
  private static MethodTypeDesc callDesc(int words, int refs) {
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

  private static Clone synthesize(CloneKey key, MethodHandle combMH, MethodHandle stepMH)
      throws Throwable {
    // W20-6: widened EXTRACT shapes synthesize the pap-unpacking template
    // (the legacy template only serves the (0, 1) shape).
    if (key.kind() == Kind.EXTRACT && !(key.cw() == 0 && key.cr() == 1)) {
      return synthesizeWide(key, combMH);
    }
    int id = (int) (NEXT_CLASS_ID.getAndIncrement() & 0x7fffffff);
    ClassDesc name = ClassDesc.of("ghcjvm.rts.CombClone" + id);
    // Trusted constants: both direct entries plus the expected metadata.
    // Indexes 0/1 are the inlining substrate; 2/3 feed the guards.
    List<Object> classData = List.of(combMH, stepMH, key.dictInfo(), key.method());
    String runName =
        switch (key.kind()) {
          case EXTRACT -> "runExtract";
          case UNARY_STEP -> "runUnary";
          case BINARY_FOLD -> "runFold";
          case BIND -> "runBind";
        };
    boolean wide = key.kind() == Kind.BINARY_FOLD || key.kind() == Kind.BIND;
    MethodTypeDesc runDesc =
        MethodTypeDesc.ofDescriptor(
            wide
                ? "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)I"
                : "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I");
    MethodType runType =
        wide
            ? mt(Fiber.class, Object.class, Object.class, Object.class)
            : mt(Fiber.class, Object.class, Object.class);
    DynamicConstantDesc<MethodHandle> combCondy = condyMH(0);
    DynamicConstantDesc<MethodHandle> stepCondy = condyMH(1);
    DynamicConstantDesc<List<?>> listCondy = condyList();
    DynamicConstantDesc<Info> methCondy = condyInfo(3);
    int slot = key.slot();
    Kind kind = key.kind();
    byte[] bytes =
        ClassFile.of()
            .build(
                name,
                clb -> {
                  clb.withFlags(0x0010 | 0x0020);
                  clb.withSuperclass(OBJECT_CD);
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
                  clb.withMethod(
                      runName,
                      runDesc,
                      0x0001 | 0x0008,
                      mb ->
                          mb.withCode(
                              cob -> {
                                switch (kind) {
                                  case EXTRACT -> emitExtract(cob, slot, listCondy, combCondy);
                                  case UNARY_STEP ->
                                      emitUnary(cob, slot, listCondy, stepCondy, combCondy);
                                  case BINARY_FOLD ->
                                      emitFold(cob, slot, listCondy, stepCondy, combCondy);
                                  case BIND ->
                                      emitBind(
                                          cob, slot, listCondy, methCondy, stepCondy, combCondy);
                                }
                              }));
                });
    // No ClassOption.STRONG: unloadable as soon as the run handle below is collected.
    MethodHandles.Lookup hidden =
        MethodHandles.lookup().defineHiddenClassWithClassData(bytes, classData, true);
    Class<?> clazz = hidden.lookupClass();
    MethodHandle run = hidden.findStatic(clazz, runName, runType);
    return new Clone(key, clazz, run);
  }

  /**
   * W20-6: synthesize the widened dictionary-method extractor for a {@code
   * (cw, cr)} capture. The entry
   * takes {@code (Fiber, pap, arg)}: the guard re-validates the pap shape,
   * the dictionary identity and the method identity; the combinator's bound
   * {@code $direct} entry is then invoked with the full lane image (the
   * pap's word lanes, then its captured reference lanes verbatim with the
   * {@link Con} dictionary itself at ordinal 0 per {@link
   * Pap#enterWithRef}, plus the new argument). Class data carries only
   * the bound combinator handle plus expected metadata ({@code
   * [combMH, dictInfo, methodFun, combInfo]}), never guest heap.
   */
  private static Clone synthesizeWide(CloneKey key, MethodHandle combMH) throws Throwable {
    int id = (int) (NEXT_CLASS_ID.getAndIncrement() & 0x7fffffff);
    ClassDesc name = ClassDesc.of("ghcjvm.rts.CombClone" + id);
    List<Object> classData = List.of(combMH, key.dictInfo(), key.method(), key.combinator());
    String runName = "runExtractWide";
    MethodTypeDesc runDesc =
        MethodTypeDesc.ofDescriptor("(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I");
    MethodType runType = mt(Fiber.class, Object.class, Object.class);
    DynamicConstantDesc<MethodHandle> combCondy = condyMH(0);
    DynamicConstantDesc<List<?>> listCondy = condyList();
    int slot = key.slot();
    int cw = key.cw();
    int cr = key.cr();
    byte[] bytes =
        ClassFile.of()
            .build(
                name,
                clb -> {
                  clb.withFlags(0x0010 | 0x0020);
                  clb.withSuperclass(OBJECT_CD);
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
                  clb.withMethod(
                      runName,
                      runDesc,
                      0x0001 | 0x0008,
                      mb ->
                          mb.withCode(
                              cob -> {
                                emitExtractWide(cob, cw, cr, slot, listCondy, combCondy);
                              }));
                });
    // No ClassOption.STRONG: unloadable as soon as the run handle below is collected.
    MethodHandles.Lookup hidden =
        MethodHandles.lookup().defineHiddenClassWithClassData(bytes, classData, true);
    Class<?> clazz = hidden.lookupClass();
    MethodHandle run = hidden.findStatic(clazz, runName, runType);
    return new Clone(key, clazz, run);
  }

  // ------------------------------------------------------------- emitters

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
    };
  }

  private static void pushSlot(CodeBuilder cob, int slot) {
    if (slot >= -128 && slot <= 127) {
      cob.bipush(slot);
    } else if (slot >= -32768 && slot <= 32767) {
      cob.sipush(slot);
    } else {
      cob.ldc(Integer.valueOf(slot));
    }
  }

  /** Async/checking gate plus direct-entry grant; jumps to {@code miss} when refused. */
  private static void emitGrant(CodeBuilder cob, Label miss) {
    cob.aload(0);
    cob.invokestatic(PAP_SPEC_CD, "drainGateOpenForSpec", DRAIN_GATE_MTD);
    cob.ifeq(miss);
    cob.aload(0);
    cob.invokevirtual(FIBER_CD, "tryEnterDirect", TRY_ENTER_MTD);
    cob.ifeq(miss);
  }

  /** Dictionary/method guard over the trusted classData list; jumps to {@code miss}. */
  private static void emitGuardDict(
      CodeBuilder cob, int dictVar, int slot, DynamicConstantDesc<List<?>> listCondy, Label miss) {
    cob.ldc(listCondy);
    cob.aload(dictVar);
    pushSlot(cob, slot);
    cob.invokestatic(SPEC_CD, "guardDict", GUARD_DICT_MTD);
    cob.ifeq(miss);
  }

  /**
   * Shared BLOCK/exception tail for a guarded region ending in one direct
   * call: the operand stack holds {@code [st]}. BLOCK returns immediately
   * without touching the fiber (park already zeroed the direct depth);
   * otherwise the grant is released and {@code st} returns; a
   * {@link Throwable} unwinds the grant and rethrows.
   */
  private static void emitTail(CodeBuilder cob, Label leave, Label handler, Label guardedEnd) {
    cob.labelBinding(guardedEnd);
    cob.dup();
    pushInt(cob, Abi.BLOCK);
    cob.if_icmpne(leave);
    cob.ireturn();
    cob.labelBinding(leave);
    cob.aload(0);
    cob.invokevirtual(FIBER_CD, "leaveDirect", LEAVE_MTD);
    cob.ireturn();
    cob.labelBinding(handler);
    cob.aload(0);
    cob.invokevirtual(FIBER_CD, "leaveDirect", LEAVE_MTD);
    cob.athrow();
  }

  private static void emitMiss(
      CodeBuilder cob, Label miss, Label guardedStart, Label guardedEnd, Label handler) {
    cob.labelBinding(miss);
    cob.ldc(Integer.valueOf(MISS));
    cob.ireturn();
    cob.exceptionCatch(guardedStart, guardedEnd, handler, THROWABLE_CD);
  }

  /**
   * W20-6 widened dictionary-method extractor. The combinator's {@code
   * $direct} entry takes grouped words-then-refs lanes, so the call packs
   * the pap's word lanes first, then its captured reference lanes verbatim
   * (reference ordinal 0 passes the {@link Con} dictionary itself, exactly
   * as {@link Pap#enterWithRef} does), then the new argument. The guard
   * still verifies both {@code dict.info} and {@code dict.ref(slot).fun},
   * so each {@code (combinator, dictInfo, slot, methodFun, cw, cr)} keeps
   * its own dedicated clone while preserving STG argument semantics.
   * Same single-grant and BLOCK/exception discipline as {@link
   * #emitExtract}.
   */
  private static void emitExtractWide(
      CodeBuilder cob,
      int cw,
      int cr,
      int slot,
      DynamicConstantDesc<List<?>> listCondy,
      DynamicConstantDesc<MethodHandle> combCondy) {
    Label miss = cob.newLabel();
    Label leave = cob.newLabel();
    Label handler = cob.newLabel();
    Label guardedStart = cob.newLabel();
    Label guardedEnd = cob.newLabel();
    cob.ldc(listCondy);
    cob.aload(1);
    pushInt(cob, cw);
    pushInt(cob, cr);
    pushSlot(cob, slot);
    cob.invokestatic(SPEC_CD, "guardWidePap", GUARD_WIDE_MTD);
    cob.ifeq(miss);
    emitGrant(cob, miss);
    cob.labelBinding(guardedStart);
    cob.ldc(combCondy);
    cob.aload(0);
    for (int w = 0; w < cw; w++) {
      // The entry takes the pap as Object: re-check the guarded shape so
      // the verifier sees a Pap receiver on every lane call.
      cob.aload(1);
      cob.checkcast(PAP_CD);
      pushInt(cob, w);
      cob.invokevirtual(PAP_CD, "wordAt", WORD_AT_MTD);
    }
    for (int r = 0; r < cr; r++) {
      // Verbatim captured lanes: ordinal 0 is the Con dictionary itself
      // (STG/Pap.enterWithRef semantics; the guard already verified
      // dict.info and dict.ref(slot).fun), never dict.ref(slot).
      cob.aload(1);
      cob.checkcast(PAP_CD);
      pushInt(cob, r);
      cob.invokevirtual(PAP_CD, "refAt", REF_AT_MTD);
    }
    cob.aload(2);
    cob.invokevirtual(MH_CD, "invokeExact", callDesc(cw, cr + 1));
    emitTail(cob, leave, handler, guardedEnd);
    emitMiss(cob, miss, guardedStart, guardedEnd, handler);
  }

  /**
   * Dictionary-method extractor: {@code comb(dict, arg)} with a direct
   * chain. Reference ordinal 0 passes the guarded {@link Con} dictionary
   * itself (matching {@link Pap#enterWithRef} and the non-FAST register
   * path, which installs {@code f.r[0] == dict}); the guard already
   * verified {@code dict.info} and {@code dict.ref(slot).fun}, so the
   * specialization win (dedicated unloadable clone, direct {@code
   * $direct} dispatch, no Dispatcher bounce) is fully preserved without
   * substituting {@code dict.ref(slot)} for the dictionary.
   */
  private static void emitExtract(
      CodeBuilder cob,
      int slot,
      DynamicConstantDesc<List<?>> listCondy,
      DynamicConstantDesc<MethodHandle> combCondy) {
    Label miss = cob.newLabel();
    Label leave = cob.newLabel();
    Label handler = cob.newLabel();
    Label guardedStart = cob.newLabel();
    Label guardedEnd = cob.newLabel();
    emitGuardDict(cob, 1, slot, listCondy, miss);
    emitGrant(cob, miss);
    cob.labelBinding(guardedStart);
    cob.ldc(combCondy);
    cob.aload(0);
    // The guarded Con dictionary itself (verified above); STG semantics
    // pass r0 == dict, never dict.ref(slot).
    cob.aload(1);
    cob.aload(2);
    cob.invokevirtual(MH_CD, "invokeExact", callDesc(0, 2));
    emitTail(cob, leave, handler, guardedEnd);
    emitMiss(cob, miss, guardedStart, guardedEnd, handler);
  }

  /**
   * Fused unary step: {@code step(x)}, then on {@code RETURN} {@code comb(dict, x)}. One grant
   * covers both sequential calls (never nested, so the depth cap still bounds Java stack): a
   * non-RETURN step status short-circuits with the grant released.
   */
  private static void emitUnary(
      CodeBuilder cob,
      int slot,
      DynamicConstantDesc<List<?>> listCondy,
      DynamicConstantDesc<MethodHandle> stepCondy,
      DynamicConstantDesc<MethodHandle> combCondy) {
    Label miss = cob.newLabel();
    Label leave = cob.newLabel();
    Label shortCircuit = cob.newLabel();
    Label handler = cob.newLabel();
    Label guardedStart = cob.newLabel();
    Label guardedEnd = cob.newLabel();
    emitGuardDict(cob, 1, slot, listCondy, miss);
    emitGrant(cob, miss);
    cob.labelBinding(guardedStart);
    cob.ldc(stepCondy);
    cob.aload(0);
    cob.aload(2);
    cob.invokevirtual(MH_CD, "invokeExact", callDesc(0, 1));
    cob.dup();
    pushInt(cob, Abi.RETURN);
    cob.if_icmpne(shortCircuit);
    cob.pop();
    cob.ldc(combCondy);
    cob.aload(0);
    cob.aload(1);
    cob.aload(2);
    cob.invokevirtual(MH_CD, "invokeExact", callDesc(0, 2));
    emitTail(cob, leave, handler, guardedEnd);
    cob.labelBinding(shortCircuit);
    cob.aload(0);
    cob.invokevirtual(FIBER_CD, "leaveDirect", LEAVE_MTD);
    cob.ireturn();
    emitMiss(cob, miss, guardedStart, guardedEnd, handler);
  }

  /**
   * Fused binary fold: {@code step(acc, x)}, then on {@code RETURN} {@code comb(dict, acc, x)}.
   * Same single-grant discipline as {@link #emitUnary}.
   */
  private static void emitFold(
      CodeBuilder cob,
      int slot,
      DynamicConstantDesc<List<?>> listCondy,
      DynamicConstantDesc<MethodHandle> stepCondy,
      DynamicConstantDesc<MethodHandle> combCondy) {
    Label miss = cob.newLabel();
    Label leave = cob.newLabel();
    Label shortCircuit = cob.newLabel();
    Label handler = cob.newLabel();
    Label guardedStart = cob.newLabel();
    Label guardedEnd = cob.newLabel();
    emitGuardDict(cob, 1, slot, listCondy, miss);
    emitGrant(cob, miss);
    cob.labelBinding(guardedStart);
    cob.ldc(stepCondy);
    cob.aload(0);
    cob.aload(2);
    cob.aload(3);
    cob.invokevirtual(MH_CD, "invokeExact", callDesc(0, 2));
    cob.dup();
    pushInt(cob, Abi.RETURN);
    cob.if_icmpne(shortCircuit);
    cob.pop();
    cob.ldc(combCondy);
    cob.aload(0);
    cob.aload(1);
    cob.aload(2);
    cob.aload(3);
    cob.invokevirtual(MH_CD, "invokeExact", callDesc(0, 3));
    emitTail(cob, leave, handler, guardedEnd);
    cob.labelBinding(shortCircuit);
    cob.aload(0);
    cob.invokevirtual(FIBER_CD, "leaveDirect", LEAVE_MTD);
    cob.ireturn();
    emitMiss(cob, miss, guardedStart, guardedEnd, handler);
  }

  /**
   * Fused bind/handler chain: the continuation lane {@code k} is guarded to the expected method,
   * then {@code step(x, k)} runs and on {@code RETURN} {@code comb(dict, x, k)}. Same
   * single-grant discipline as {@link #emitUnary}.
   */
  private static void emitBind(
      CodeBuilder cob,
      int slot,
      DynamicConstantDesc<List<?>> listCondy,
      DynamicConstantDesc<Info> methCondy,
      DynamicConstantDesc<MethodHandle> stepCondy,
      DynamicConstantDesc<MethodHandle> combCondy) {
    Label miss = cob.newLabel();
    Label leave = cob.newLabel();
    Label shortCircuit = cob.newLabel();
    Label handler = cob.newLabel();
    Label guardedStart = cob.newLabel();
    Label guardedEnd = cob.newLabel();
    emitGuardDict(cob, 1, slot, listCondy, miss);
    // Argument order follows the descriptor (k, expectedFun): the lane first.
    cob.aload(3);
    cob.ldc(methCondy);
    cob.invokestatic(SPEC_CD, "guardKont", GUARD_KONT_MTD);
    cob.ifeq(miss);
    emitGrant(cob, miss);
    cob.labelBinding(guardedStart);
    cob.ldc(stepCondy);
    cob.aload(0);
    cob.aload(2);
    cob.aload(3);
    cob.invokevirtual(MH_CD, "invokeExact", callDesc(0, 2));
    cob.dup();
    pushInt(cob, Abi.RETURN);
    cob.if_icmpne(shortCircuit);
    cob.pop();
    cob.ldc(combCondy);
    cob.aload(0);
    cob.aload(1);
    cob.aload(2);
    cob.aload(3);
    cob.invokevirtual(MH_CD, "invokeExact", callDesc(0, 3));
    emitTail(cob, leave, handler, guardedEnd);
    cob.labelBinding(shortCircuit);
    cob.aload(0);
    cob.invokevirtual(FIBER_CD, "leaveDirect", LEAVE_MTD);
    cob.ireturn();
    emitMiss(cob, miss, guardedStart, guardedEnd, handler);
  }

  // --------------------------------------------------------- guard helpers

  // Note [Typed HOF captured-lane guard]
  //
  // Clone templates invoke the class-data step/combinator $direct handles
  // directly, bypassing the slot Pap's own captures. A typed $hofspec
  // method Pap carrying captured word lanes (e.g.
  // Data.Binary.Class.$fBinaryChar2$hofspec10 with a captured Char lane)
  // therefore must never match a clone synthesized for the zero-capture
  // profiled shape: fun identity alone would misapply the entry with the
  // captured formal still supplied. Every hit guard (guardDict,
  // guardWidePap, scanExtract, methodOf, guardKont) re-checks the
  // zero-capture method shape the profiler required at observe time;
  // mismatch misses to the generic path with identical semantics.
  // W276-s2a: guardKont was the one guard left open -- a bind-chain
  // continuation Pap carrying captured lanes (containers/binary HOF
  // continuations capture their accumulator/buffer lanes) hit the fused
  // clone and bypassed those captures; methodOf likewise returned any
  // zero-capture Pap at the slot without dict-info/method-fun identity.
  /**
   * Bytecode-reachable guard: {@code dictObj} is a {@link Con} with
   * {@code info == classData[2]} whose {@code slot} holds a zero-capture
   * {@link Pap} with {@code fun == classData[3]} (see Note [Typed HOF
   * captured-lane guard]). Reads trusted metadata only; never retains
   * guest heap. Public so hidden-class bytecode links without a nestmate.
   */
  public static boolean guardDict(List<Object> data, Object dictObj, int slot) {
    if (!(dictObj instanceof Con dict)) {
      return false;
    }
    if (dict.info != data.get(2)) {
      return false;
    }
    if (slot < 0 || slot >= dict.refCount()) {
      return false;
    }
    Object m = dict.ref(slot);
    return m instanceof Pap mp && mp.fun == data.get(3)
        && mp.wordCount() == 0 && mp.refCount() == 0;
  }

  /**
   * W20-6 widened shape/dictionary/method guard: {@code papObj} is a {@link
   * Pap} of the expected combinator with {@code (cw, cr)} captures whose
   * first reference lane is a {@link Con} of the expected dictionary {@link
   * Info} holding the expected method {@link Pap} at {@code slot}. Reads
   * trusted metadata only; never retains guest heap. Public so hidden-class
   * bytecode links without a nestmate. Class data layout: {@code [combMH,
   * dictInfo, methodFun, combInfo]}.
   */
  public static boolean guardWidePap(
      List<Object> data, Object papObj, int cw, int cr, int slot) {
    if (!(papObj instanceof Pap p) || p.fun != data.get(3)) {
      return false;
    }
    if (p.wordCount() != cw || p.refCount() != cr) {
      return false;
    }
    if (slot < 0 || p.refCount() <= 0) {
      return false;
    }
    Object head = p.refAt(0);
    if (!(head instanceof Con dict) || dict.info != data.get(1)) {
      return false;
    }
    if (slot >= dict.refCount()) {
      return false;
    }
    Object m = dict.ref(slot);
    return m instanceof Pap mp && mp.fun == data.get(2)
        && mp.wordCount() == 0 && mp.refCount() == 0;
  }

  /**
   * Re-fetch the guarded method {@link Pap} (immutable {@link Con} field).
   * Same class-data layout as {@link #guardDict}: {@code data[2]} is the
   * dictionary {@link Info}, {@code data[3]} the method fun; both are
   * re-verified here so an unguarded caller cannot mis-fetch a sibling
   * slot (see Note [Typed HOF captured-lane guard]). Public so
   * hidden-class bytecode links without a nestmate.
   */
  public static Pap methodOf(List<Object> data, Object dictObj, int slot) {
    if (!(dictObj instanceof Con dict)) {
      return null;
    }
    if (dict.info != data.get(2)) {
      return null;
    }
    if (slot < 0 || slot >= dict.refCount()) {
      return null;
    }
    Object m = dict.ref(slot);
    // Zero-capture + fun identity: see Note [Typed HOF captured-lane guard].
    return m instanceof Pap mp && mp.fun == data.get(3)
        && mp.wordCount() == 0 && mp.refCount() == 0 ? mp : null;
  }

  /**
   * Bytecode-reachable continuation guard: {@code k} is a zero-capture
   * {@link Pap} targeting the expected method (see Note [Typed HOF
   * captured-lane guard]). Public so hidden-class bytecode links without
   * a nestmate.
   */
  public static boolean guardKont(Object k, Object expectedFun) {
    return k instanceof Pap kp && kp.fun == expectedFun
        && kp.wordCount() == 0 && kp.refCount() == 0;
  }

  // ----------------------------------------------------------------- seams

  /** The hidden class serving {@code key}, or null. */
  public static Class<?> hiddenClassFor(
      Kind kind, Info comb, Info dictInfo, int slot, Info method) {
    return hiddenClassFor(kind, comb, dictInfo, slot, method, 0, 1);
  }

  /** W20-6: the hidden class serving a widened {@code (cw, cr)} shape, or null. */
  public static Class<?> hiddenClassFor(
      Kind kind, Info comb, Info dictInfo, int slot, Info method, int cw, int cr) {
    if (kind == null || comb == null) {
      return null;
    }
    Clone c = CLONES.get(new CloneKey(kind, comb, dictInfo, slot, method, cw, cr));
    return c == null ? null : c.clazz;
  }

  /** The hidden entry handle serving {@code key}, or null. */
  public static MethodHandle runHandleFor(
      Kind kind, Info comb, Info dictInfo, int slot, Info method) {
    return runHandleFor(kind, comb, dictInfo, slot, method, 0, 1);
  }

  /** W20-6: the hidden entry handle serving a widened {@code (cw, cr)} shape, or null. */
  public static MethodHandle runHandleFor(
      Kind kind, Info comb, Info dictInfo, int slot, Info method, int cw, int cr) {
    if (kind == null || comb == null) {
      return null;
    }
    Clone c = CLONES.get(new CloneKey(kind, comb, dictInfo, slot, method, cw, cr));
    return c == null ? null : c.run;
  }

  /** Live observation count for an {@link Kind#EXTRACT} pattern. */
  public static long countFor(Kind kind, Info comb, Info dictInfo, int slot, Info method) {
    return countFor(kind, comb, dictInfo, slot, method, 0, 1);
  }

  /** W20-6: live observation count for a widened {@code (cw, cr)} pattern. */
  public static long countFor(
      Kind kind, Info comb, Info dictInfo, int slot, Info method, int cw, int cr) {
    if (kind == null || comb == null) {
      return 0L;
    }
    AtomicLong c = COUNTS.get(new CloneKey(kind, comb, dictInfo, slot, method, cw, cr));
    return c == null ? 0L : c.get();
  }

  /** Number of synthesized hidden clone classes currently retained. */
  public static int cloneCount() {
    return CLONES.size();
  }

  /** Hidden-clone invocations served so far (test observable). */
  public static long cloneHits() {
    return CLONE_HITS.sum();
  }

  /** Whether the {@link #MAX_CLONES} cap has been reached. */
  public static boolean capExhausted() {
    return capExhausted;
  }

  /** Drop one clone (models CallSite collection for unload tests). */
  public static void releaseClone(Kind kind, Info comb, Info dictInfo, int slot, Info method) {
    releaseClone(kind, comb, dictInfo, slot, method, 0, 1);
  }

  /** W20-6: drop one widened-shape clone (models CallSite collection for unload tests). */
  public static void releaseClone(
      Kind kind, Info comb, Info dictInfo, int slot, Info method, int cw, int cr) {
    if (kind == null || comb == null) {
      return;
    }
    CloneKey key = new CloneKey(kind, comb, dictInfo, slot, method, cw, cr);
    CLONES.remove(key);
    List<Clone> list = BY_COMBINATOR.get(comb);
    if (list != null) {
      list.removeIf(c -> c.key.equals(key));
    }
    if (key.equals(HOT)) {
      HOT = null;
    }
  }

  /** Clear all profiler and clone state (test seam). */
  public static void resetForTests() {
    synchronized (GEN_LOCK) {
      COUNTS.clear();
      CLONES.clear();
      BY_COMBINATOR.clear();
      CLONE_HITS.reset();
      NEXT_CLASS_ID.set(0);
      HOT = null;
      capExhausted = false;
    }
  }
}
