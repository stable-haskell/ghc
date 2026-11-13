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

  /** One profiled/specialized pattern: all metadata, never guest heap. */
  private record CloneKey(Kind kind, Info combinator, Info dictInfo, int slot, Info method) {}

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

  /** Master switch (startup A/B and test seam); default on. */
  private static volatile boolean enabled =
      Boolean.parseBoolean(System.getProperty("ghcjvm.combSpec", "true"));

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
   * Count one saturating observation of {@code Pap(combinator, r0 = Con)}
   * where the dictionary may hold function {@link Pap}s. Only
   * {@code (0, 1)} captures with a reference-carrying {@link Con} head scan
   * dictionary slots (at most 8); every other shape returns on a few field
   * reads. Zero-capture method {@link Pap}s feed the {@link Kind#EXTRACT}
   * pattern counter.
   */
  public static void observePap(Pap pap) {
    if (!enabled || capExhausted || pap == null) {
      return;
    }
    Info comb = pap.fun;
    if (comb == null || pap.wordCount() != 0 || pap.refCount() != 1) {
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
        observeCombinator(comb, dict.info, s, mp.fun);
      }
    }
  }

  /** Count one observation of an explicit {@code (combinator, dict, slot, method)} pattern. */
  public static void observeCombinator(Info comb, Info dictInfo, int slot, Info method) {
    if (!enabled || capExhausted || comb == null || dictInfo == null || method == null || slot < 0) {
      return;
    }
    CloneKey hot = HOT;
    if (hot != null
        && hot.kind() == Kind.EXTRACT
        && hot.combinator() == comb
        && hot.dictInfo() == dictInfo
        && hot.slot() == slot
        && hot.method() == method) {
      return;
    }
    CloneKey key = new CloneKey(Kind.EXTRACT, comb, dictInfo, slot, method);
    if (CLONES.containsKey(key)) {
      return;
    }
    if (resolvePair(key) == null) {
      // Ineligible (no exact-typed $direct pair): never consumes profiler state.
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
    if (!enabled || capExhausted) {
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
    Clone c = cloneOrNull(new CloneKey(Kind.UNARY_STEP, comb, dictInfo, slot, step));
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
    Clone c = cloneOrNull(new CloneKey(Kind.BINARY_FOLD, comb, dictInfo, slot, step));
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
    Clone c = cloneOrNull(new CloneKey(Kind.BIND, comb, dictInfo, slot, step));
    return c == null ? null : c.run;
  }

  // ------------------------------------------------------- hot-path consult

  /**
   * Dictionary-method extraction dispatch for a saturating
   * {@code Pap(combinator, r0 = dict)} plus one new reference argument, or
   * {@link #MISS}. On a guard hit the clone invokes the combinator's
   * {@code $direct} entry straight across the hidden {@code invokedynamic}
   * boundary (zero Dispatcher bounce); a callee throw propagates (never
   * masked as {@link #MISS}).
   */
  public static int tryExtractRef(Fiber f, Pap pap, Object arg) {
    if (!enabled || pap == null) {
      return MISS;
    }
    Info comb = pap.fun;
    if (comb == null || pap.wordCount() != 0 || pap.refCount() != 1) {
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
    Info gotInfo = dict.info;
    int refCount = dict.refCount();
    for (Clone c : list) {
      if (c.key.kind() != Kind.EXTRACT) {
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
      if (!(m instanceof Pap mp) || mp.fun != c.key.method()) {
        continue;
      }
      try {
        int st = (int) c.run.invokeExact(f, (Object) dict, arg);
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
   */
  private static MethodHandle[] resolvePair(CloneKey key) {
    if (key.kind() == Kind.EXTRACT || key.kind() == Kind.UNARY_STEP) {
      MethodHandle comb = exactEntry(key.combinator(), tFOO());
      MethodHandle step = exactEntry(key.method(), tFO());
      return comb != null && step != null ? new MethodHandle[] {comb, step} : null;
    }
    MethodHandle comb = exactEntry(key.combinator(), tFOOO());
    MethodHandle step = exactEntry(key.method(), tFOO());
    return comb != null && step != null ? new MethodHandle[] {comb, step} : null;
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

  /** Dictionary-method extractor: {@code comb(methodPap, arg)} with a direct chain. */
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
    // Re-fetch the guarded method Pap (immutable Con field; verified above).
    cob.ldc(listCondy);
    cob.aload(1);
    pushSlot(cob, slot);
    cob.invokestatic(SPEC_CD, "methodOf", METHOD_OF_MTD);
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

  /**
   * Bytecode-reachable guard: {@code dictObj} is a {@link Con} with
   * {@code info == classData[2]} whose {@code slot} holds a {@link Pap} with
   * {@code fun == classData[3]}. Reads trusted metadata only; never retains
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
    return m instanceof Pap mp && mp.fun == data.get(3);
  }

  /**
   * Re-fetch the guarded method {@link Pap} (immutable {@link Con} field).
   * Public so hidden-class bytecode links without a nestmate.
   */
  public static Pap methodOf(List<Object> data, Object dictObj, int slot) {
    if (!(dictObj instanceof Con dict)) {
      return null;
    }
    if (slot < 0 || slot >= dict.refCount()) {
      return null;
    }
    Object m = dict.ref(slot);
    return m instanceof Pap mp ? mp : null;
  }

  /**
   * Bytecode-reachable continuation guard: {@code k} targets the expected method. Public so
   * hidden-class bytecode links without a nestmate.
   */
  public static boolean guardKont(Object k, Object expectedFun) {
    return k instanceof Pap kp && kp.fun == expectedFun;
  }

  // ----------------------------------------------------------------- seams

  /** The hidden class serving {@code key}, or null. */
  public static Class<?> hiddenClassFor(
      Kind kind, Info comb, Info dictInfo, int slot, Info method) {
    if (kind == null || comb == null) {
      return null;
    }
    Clone c = CLONES.get(new CloneKey(kind, comb, dictInfo, slot, method));
    return c == null ? null : c.clazz;
  }

  /** The hidden entry handle serving {@code key}, or null. */
  public static MethodHandle runHandleFor(
      Kind kind, Info comb, Info dictInfo, int slot, Info method) {
    if (kind == null || comb == null) {
      return null;
    }
    Clone c = CLONES.get(new CloneKey(kind, comb, dictInfo, slot, method));
    return c == null ? null : c.run;
  }

  /** Live observation count for an {@link Kind#EXTRACT} pattern. */
  public static long countFor(Kind kind, Info comb, Info dictInfo, int slot, Info method) {
    if (kind == null || comb == null) {
      return 0L;
    }
    AtomicLong c = COUNTS.get(new CloneKey(kind, comb, dictInfo, slot, method));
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
    if (kind == null || comb == null) {
      return;
    }
    CloneKey key = new CloneKey(kind, comb, dictInfo, slot, method);
    CLONES.remove(key);
    List<Clone> list = BY_COMBINATOR.get(comb);
    if (list != null) {
      list.removeIf(c -> c.key.equals(key));
    }
    if (key.equals(HOT)) {
      HOT = null;
    }
  }

  /** Enable or disable clone profiling/synthesis (test seam). */
  public static void setEnabledForTests(boolean on) {
    enabled = on;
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
      enabled = Boolean.parseBoolean(System.getProperty("ghcjvm.combSpec", "true"));
    }
  }
}
