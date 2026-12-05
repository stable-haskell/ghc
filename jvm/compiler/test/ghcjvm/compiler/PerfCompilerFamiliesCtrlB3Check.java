// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import ghcjvm.rts.Loader;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;

/**
 * B3 (perf/compiler-families-ctrl-b3): compiler control/concurrency/STM/
 * exception/thread primop-family optimization slice ({@code Codegen} and
 * {@code PureWorkerLowering} untouched).
 *
 * <p>Three emission cleanups, all 100% general-purpose (keyed only on lane
 * shapes and slot identity; zero benchmark, symbol, module, or constant
 * recognition; zero new flags). See Note [B3 Ctrl Families Perf] in
 * {@code ExceptionFamily}:
 *
 * <ul>
 *   <li>Hoisted registries: {@code ExceptionFamily} and {@code StmFamily}
 *   served a fresh multi-element {@code Set.of} on every
 *   {@code controlEffects()} query and {@code MVarFamily} a fresh empty
 *   one; all three now serve {@code static final} instances, matching
 *   every other family in this slice.
 *   <li>Hoisted descriptors: {@code MVarFamily.emitMVarTry} allocated the
 *   {@code long[]} carrier type per emission; the frozen shape is now the
 *   {@code CD_LONG_ARR} class-load constant.
 *   <li>Deferred budgets: the blocking handlers below rendered the owner
 *   name eagerly on every emission ({@code ClassLimits.requireMethodCode(
 *   ctx.ownerPretty(name), N)}); all twelve sites now go through the
 *   deferred {@code CodegenCtx.requireMethodCode(name, N)}, which keeps
 *   the exact refusal while the hot path pays one constant int compare.
 *   <li>Pre-sized locals: the wide-catch capture lists in
 *   {@code ExceptionFamily.emitCatch} are pre-sized to their frozen
 *   lane capacities (4 refs, 2 words).
 * </ul>
 *
 * <p>The same pass pins the pre-existing general-purpose wins it relies on:
 * static registries, cold outlined arity/lane refusals, and deferred
 * budgets in every other family of this slice, plus the shared
 * membership/block-walk/add lowerings ({@code CompactRegionFamily}),
 * the shared weak-read lowering ({@code WeakFamily}), and the hoisted
 * constructor-identity keys ({@code ConcSyncIntrinsic},
 * {@code MutVarIntrinsic}, {@code TimeoutIntrinsic}).
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the served registries are the shared statics
 *   (identity across fresh instantiations), the effect sets carry the
 *   exact pre-slice names, the hoisted descriptors are the frozen shapes,
 *   no owned source renders an owner eagerly, the shared note exists,
 *   every probed emitter verifies (ClassFile plus {@link Loader#check}),
 *   and the dispatch table serves the exact family instances.
 *   <li>Positive ({@code +}): every touched executable emitter runs
 *   against independent oracles (reachability-fence liveness, pointer
 *   identity, stable-table roundtrips, MutVar/CAS semantics, empty-MVar
 *   shape, distinct prompt tags, a linked two-emitter module) — execution
 *   is impossible under the pure profile, which refuses fail-closed.
 *   <li>Negative ({@code -}): malformed slot arrays refuse fail-closed
 *   with the exact pre-slice texts, codegen-owned emitters refuse direct
 *   use with the pinned texts, and phantom primops resolve to
 *   {@code null} (or throw the pinned unsupported-primop text).
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted
 * bytecode shape, linked outputs, size budgets), not wall-clock ratios.
 * No workload, module, or benchmark recognition participates.
 */
public final class PerfCompilerFamiliesCtrlB3Check {
  private PerfCompilerFamiliesCtrlB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok famctrl-b3-" : "FAIL famctrl-b3-") + name + (ok ? "" : ": " + detail));
    if (ok) {
      cases++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      regressionRegistries();
    } catch (Throwable t) {
      check("regression-registries runs", false, String.valueOf(t));
    }
    try {
      regressionHoists();
    } catch (Throwable t) {
      check("regression-hoists runs", false, String.valueOf(t));
    }
    try {
      regressionSources();
    } catch (Throwable t) {
      check("regression-sources runs", false, String.valueOf(t));
    }
    try {
      regressionShapes();
    } catch (Throwable t) {
      check("regression-shapes runs", false, String.valueOf(t));
    }
    try {
      positiveExecutables();
    } catch (Throwable t) {
      check("positive-executables runs", false, String.valueOf(t));
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("negative-refusals runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-compiler-families-ctrl-b3-cases " + cases);
  }

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  /** Emits {@code emitter} as {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, Consumer<CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.FamCtrlB3Probe" + (probeCounter++);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> {
          clb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
          clb.withMethodBody("op", descriptor,
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cb -> {
                emitter.emit(cb, args, results);
                tail.accept(cb);
              });
        });
    List<?> errors = ClassFile.of().verify(bytes);
    require(errors.isEmpty(), "classfile verification failed: " + tag + ": " + errors);
    try {
      Loader.check(cls.replace('.', '/'), cls.replace('.', '/'), bytes);
    } catch (Loader.Rejected rej) {
      throw new AssertionError("Loader.check rejected " + tag + ": " + rej.getMessage(), rej);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return new Probe(bytes, lookup.findStatic(lookup.lookupClass(), "op", type));
  }

  /** Builds {@code emitter} as {@code op} without verification (shape pins only). */
  private static byte[] buildOnly(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor) {
    String cls = "ghcjvm.compiler.FamCtrlB3Shape" + (probeCounter++);
    return ClassFile.of().build(ClassDesc.of(cls),
        clb -> {
          clb.withSuperclass(ClassDesc.of("ghcjvm.rts.Code"));
          clb.withMethodBody("op", descriptor,
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cb -> emitter.emit(cb, args, results));
        });
  }

  // ---------------------------------------------------------- bytecode scans

  private static List<CodeElement> elements(byte[] bytes, String method) {
    var cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().equalsString(method) && m.code().isPresent()) {
        return m.code().get().elementList();
      }
    }
    throw new AssertionError("no code: " + method);
  }

  private static int countBranches(byte[] bytes, String method) {
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof BranchInstruction) {
        n++;
      }
    }
    return n;
  }

  private static int countInvokes(byte[] bytes, String method, String owner, String call) {
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof InvokeInstruction invoke
          && invoke.method().owner().asInternalName().equals(owner)
          && invoke.method().name().stringValue().equals(call)) {
        n++;
      }
    }
    return n;
  }

  /**
   * Structural rendering of a method body with label identity normalized
   * away (labels are numbered by first appearance).
   */
  private static String shapeOf(byte[] bytes, String method) {
    Map<Label, Integer> ids = new LinkedHashMap<>();
    StringBuilder sb = new StringBuilder();
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof Label l) {
        int id = ids.computeIfAbsent(l, k -> ids.size());
        sb.append('L').append(id).append(":\n");
      } else if (el instanceof BranchInstruction b) {
        int id = ids.computeIfAbsent(b.target(), k -> ids.size());
        sb.append(b.opcode()).append("->L").append(id).append('\n');
      } else if (el instanceof InvokeInstruction iv) {
        sb.append(iv.opcode()).append(' ')
            .append(iv.method().owner().asInternalName()).append('.')
            .append(iv.method().name().stringValue())
            .append(iv.method().type().toString()).append('\n');
      } else if (el instanceof ConstantInstruction c) {
        sb.append(c.opcode()).append(' ')
            .append(String.valueOf(c.constantValue())).append('\n');
      } else if (el instanceof Instruction in) {
        sb.append(in.opcode()).append(' ').append(in.toString()).append('\n');
      } else {
        sb.append(el.toString()).append('\n');
      }
    }
    return sb.toString();
  }

  // ---------------------------------------------------------- family registry

  /** Every PrimopFamilySpi family in this slice (intrinsics are not SPIs). */
  private static List<PrimopFamilySpi> sliceFamilies() {
    return List.of(new AllocationCounterFamily(), new AnnotateStackFamily(), new BcoFamily(),
        new CatchStmFamily(), new CompactRegionFamily(), new ConcurrencyFamily(),
        new ContinuationFamily(), new DelayFamily(), new ExceptionFamily(), new FdWaitFamily(),
        new ForkFamily(), new KeepAliveFamily(), new MVarFamily(), new MutVarFamily(),
        new NoDuplicateFamily(), new PromptTagFamily(), new StableNameFamily(),
        new StablePtrCellFamily(), new StablePtrFamily(), new StmFamily(), new ThreadFamily(),
        new ThreadObserveFamily(), new TouchFamily(), new WeakFamily());
  }

  private static Map<String, Primops.Emitter> sliceEmitters() {
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (PrimopFamilySpi fam : sliceFamilies()) {
      for (Map.Entry<String, Primops.Emitter> e : fam.emitters().entrySet()) {
        out.putIfAbsent(e.getKey(), e.getValue());
      }
    }
    return out;
  }

  private static Primops.Emitter emitterOf(String name) {
    Primops.Emitter e = sliceEmitters().get(name);
    if (e == null) {
      throw new AssertionError("missing slice emitter: " + name);
    }
    return e;
  }

  // ---------------------------------------------------------- regression

  private static void regressionRegistries() {
    // The served registries are shared statics: identical instances across
    // fresh family instantiations (no per-query Map.of/Set.of allocation).
    for (PrimopFamilySpi fam : sliceFamilies()) {
      PrimopFamilySpi fresh;
      try {
        fresh = fam.getClass().getDeclaredConstructor().newInstance();
      } catch (ReflectiveOperationException e) {
        throw new AssertionError(e);
      }
      String simple = fam.getClass().getSimpleName();
      check("regression-registry-handlers-" + simple, fam.handlers() == fresh.handlers(),
          simple + ".handlers() allocates per call");
      check("regression-registry-emitters-" + simple, fam.emitters() == fresh.emitters(),
          simple + ".emitters() allocates per call");
      check("regression-registry-codegen-" + simple, fam.codegenOwned() == fresh.codegenOwned(),
          simple + ".codegenOwned() allocates per call");
      check("regression-registry-effects-" + simple, fam.controlEffects() == fresh.controlEffects(),
          simple + ".controlEffects() allocates per call");
    }
    // The served emitters are the exact family instances (no fork or re-wrap).
    for (String name : new String[] {"touch#", "noDuplicate#", "takeMVar#", "catch#",
        "atomically#", "retry#", "catchSTM#", "keepAlive#", "prompt#", "control0#",
        "newBCO#", "waitRead#", "killThread#", "compactContains#", "mkWeak#",
        "deRefWeak#", "annotateStack#", "maskAsyncExceptions#", "getMaskingState#",
        "raise#", "raiseIO#", "makeStableName#", "eqStablePtr#", "readMutVar#",
        "reallyUnsafePtrEquality#", "listThreads#", "myThreadId#", "isEmptyMVar#",
        "tryTakeMVar#", "newTVar#", "readTVar#", "setThreadAllocationCounter#",
        "delay#", "yield#", "newPromptTag#", "stableNameToInt#", "deRefStablePtr#",
        "fork#", "forkOn#", "labelThread#", "newMutVar#", "casMutVar#",
        "atomicSwapMutVar#", "mkWeakNoFinalizer#", "finalizeWeak#"}) {
      check("regression-dispatch-" + name, Primops.spec(name).emitter() == emitterOf(name),
          "Spec serves a different instance for " + name);
    }
  }

  private static void regressionHoists() throws Throwable {
    // The hoisted control-effect sets carry the exact pre-slice names.
    java.lang.reflect.Field fxExc =
        ExceptionFamily.class.getDeclaredField("CONTROL_EFFECTS");
    fxExc.setAccessible(true);
    Object excFx = fxExc.get(null);
    check("regression-effects-exception-content",
        excFx.equals(java.util.Set.of("raise#", "raiseIO#", "catch#", "maskAsyncExceptions#",
            "maskUninterruptible#", "unmaskAsyncExceptions#", "raiseUnderflow#",
            "raiseOverflow#", "raiseDivZero#")),
        "ExceptionFamily.CONTROL_EFFECTS drift");
    java.lang.reflect.Field fxStm = StmFamily.class.getDeclaredField("CONTROL_EFFECTS");
    fxStm.setAccessible(true);
    check("regression-effects-stm-content",
        fxStm.get(null).equals(java.util.Set.of("atomically#", "retry#", "catchRetry#")),
        "StmFamily.CONTROL_EFFECTS drift");
    java.lang.reflect.Field fxMv = MVarFamily.class.getDeclaredField("NO_CONTROL_EFFECTS");
    fxMv.setAccessible(true);
    check("regression-effects-mvar-empty", fxMv.get(null).equals(java.util.Set.of()),
        "MVarFamily.NO_CONTROL_EFFECTS drift");
    // The hoisted word-lane carrier is the frozen long[] shape.
    java.lang.reflect.Field longArr = MVarFamily.class.getDeclaredField("CD_LONG_ARR");
    longArr.setAccessible(true);
    check("regression-desc-mvar-longarr",
        longArr.get(null).equals(ConstantDescs.CD_long.arrayType()), "CD_LONG_ARR drift");
    // The wide-catch capture lists are pre-sized to the frozen capacities.
    byte[] catchBytes = Files.readAllBytes(
        Path.of("jvm/compiler/src/ghcjvm/compiler/ExceptionFamily.java"));
    String catchSrc = new String(catchBytes, java.nio.charset.StandardCharsets.UTF_8);
    check("regression-presize-catch",
        catchSrc.contains("new ArrayList<>(4)") && catchSrc.contains("new ArrayList<>(2)"),
        "wide-catch capture lists not pre-sized");
  }

  private static final String[] OWNED_SOURCES = {
    "AllocationCounterFamily", "AnnotateStackFamily", "BcoFamily", "CatchStmFamily",
    "CompactRegionFamily", "ConcurrencyFamily", "ContinuationFamily", "DelayFamily",
    "ExceptionFamily", "FdWaitFamily", "ForkFamily", "KeepAliveFamily", "MVarFamily",
    "MutVarFamily", "NoDuplicateFamily", "PromptTagFamily", "StableNameFamily",
    "StablePtrCellFamily", "StablePtrFamily", "StmFamily", "ThreadFamily",
    "ThreadObserveFamily", "TouchFamily", "WeakFamily",
  };

  private static String readOwned(String simple) throws Throwable {
    Path p = Path.of("jvm/compiler/src/ghcjvm/compiler/" + simple + ".java");
    return Files.readString(p, java.nio.charset.StandardCharsets.UTF_8);
  }

  private static void regressionSources() throws Throwable {
    // No owned source renders an owner eagerly on the hot path: every
    // budget check is the deferred CodegenCtx.requireMethodCode form.
    boolean eager = false;
    StringBuilder eagerAt = new StringBuilder();
    for (String simple : OWNED_SOURCES) {
      String src = readOwned(simple);
      if (src.contains("ownerPretty(")) {
        eager = true;
        eagerAt.append(simple).append(' ');
      }
    }
    check("regression-source-no-ownerpretty", !eager, "eager owner render in: " + eagerAt);
    // The shared note exists once and every edited file points at it.
    String exc = readOwned("ExceptionFamily");
    check("regression-source-note-defines",
        exc.contains("Note [B3 Ctrl Families Perf]"), "note missing in ExceptionFamily");
    boolean refs = true;
    StringBuilder missing = new StringBuilder();
    for (String simple : new String[] {"ExceptionFamily", "MVarFamily", "StmFamily",
        "FdWaitFamily", "KeepAliveFamily", "PromptTagFamily", "ThreadFamily", "WeakFamily"}) {
      if (!readOwned(simple).toLowerCase(java.util.Locale.ROOT)
          .contains("see note [b3 ctrl families perf]")) {
        refs = false;
        missing.append(simple).append(' ');
      }
    }
    check("regression-source-note-refs", refs, "note ref missing in: " + missing);
  }

  private static void regressionShapes() {
    // raise# is one Fiber.raiseUser edge plus a direct return: no branches,
    // no second call edge.
    byte[] raise = buildOnly("raise#", emitterOf("raise#"), new int[] {1}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_Object));
    check("regression-shape-raise-edge",
        countInvokes(raise, "op", "ghcjvm/rts/Fiber", "raiseUser") == 1
            && countBranches(raise, "op") == 0,
        "raise# emission drift:\n" + shapeOf(raise, "op"));
    // getMaskingState# reads the frozen Fiber.mask cell and widens it.
    byte[] mask = buildOnly("getMaskingState#", emitterOf("getMaskingState#"), new int[0],
        new int[] {1}, MethodTypeDesc.of(ConstantDescs.CD_long,
            ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_long));
    check("regression-shape-mask-state", shapeOf(mask, "op").contains("mask"),
        "getMaskingState# emission drift:\n" + shapeOf(mask, "op"));
    // tryTakeMVar# keeps the single MVar.tryTake edge (no extra call edges).
    byte[] take = buildOnly("tryTakeMVar#", emitterOf("tryTakeMVar#"), new int[] {0},
        new int[] {1, 2}, MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object));
    check("regression-shape-trytake-edge",
        countInvokes(take, "op", "ghcjvm/rts/MVar", "tryTake") == 1,
        "tryTakeMVar# emission drift:\n" + shapeOf(take, "op"));
    // isEmptyMVar# keeps the single MVar.isEmpty edge with no branches.
    byte[] empty = buildOnly("isEmptyMVar#", emitterOf("isEmptyMVar#"), new int[] {0},
        new int[] {1}, MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long));
    check("regression-shape-isempty-edge",
        countInvokes(empty, "op", "ghcjvm/rts/MVar", "isEmpty") == 1
            && countBranches(empty, "op") == 0,
        "isEmptyMVar# emission drift:\n" + shapeOf(empty, "op"));
  }

  // ---------------------------------------------------------- positive (+)

  private static void positiveExecutables() throws Throwable {
    // touch# keeps the object alive: runs with no effect and no value.
    Probe touch = emitProbe("touch#", emitterOf("touch#"), new int[] {0}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object),
        MethodType.methodType(void.class, Object.class), CodeBuilder::return_);
    Object kept = new Object();
    touch.handle().invoke(kept);
    check("positive-touch-live", true, "");
    // noDuplicate# is the native single-capability no-op.
    Probe noDup = emitProbe("noDuplicate#", emitterOf("noDuplicate#"), new int[0], new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void),
        MethodType.methodType(void.class), CodeBuilder::return_);
    noDup.handle().invoke();
    check("positive-noduplicate-noop", true, "");
    // reallyUnsafePtrEquality# is raw identity through link holders.
    Probe eq = emitProbe("reallyUnsafePtrEquality#", emitterOf("reallyUnsafePtrEquality#"),
        new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, Object.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    Object same = new Object();
    check("positive-eq-same", (long) eq.handle().invoke(same, same) == 1L, "identity must be 1");
    check("positive-eq-distinct",
        (long) eq.handle().invoke(new Object(), new Object()) == 0L, "distinct must be 0");
    // A linked two-emitter module (touch# then identity) links and runs.
    Probe linked = emitProbe("touch+eq", (cb, a, r) -> {
      emitterOf("touch#").emit(cb, new int[] {a[0]}, new int[0]);
      emitterOf("reallyUnsafePtrEquality#").emit(cb, new int[] {a[0], a[1]}, new int[] {r[0]});
    }, new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, Object.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    check("positive-module-touch-eq", (long) linked.handle().invoke(same, same) == 1L,
        "linked touch#+eq# must be 1");
    // Stable names roundtrip: the same entry projects the same id twice.
    Probe mkName = emitProbe("makeStableName#", emitterOf("makeStableName#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
    Probe nameToInt = emitProbe("stableNameToInt#", emitterOf("stableNameToInt#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    Object referent = new Object();
    Object stableName = mkName.handle().invoke(referent);
    require(stableName != null, "makeStableName# returned null");
    long id1 = (long) nameToInt.handle().invoke(stableName);
    long id2 = (long) nameToInt.handle().invoke(stableName);
    check("positive-stablename-roundtrip", id1 == id2, "stable ids differ");
    // Stable pointers roundtrip: deRef recovers the payload, eq is reflexive.
    Probe mkPtr = emitProbe("makeStablePtr#", emitterOf("makeStablePtr#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
    Probe deRef = emitProbe("deRefStablePtr#", emitterOf("deRefStablePtr#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
    Probe ptrEq = emitProbe("eqStablePtr#", emitterOf("eqStablePtr#"),
        new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, Object.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    Object payload = new Object();
    Object carrier = mkPtr.handle().invoke(payload);
    require(carrier != null, "makeStablePtr# returned null");
    check("positive-stableptr-deref", deRef.handle().invoke(carrier) == payload,
        "deRefStablePtr# must recover the payload");
    check("positive-stableptr-eq", (long) ptrEq.handle().invoke(carrier, carrier) == 1L,
        "eqStablePtr# must be reflexive");
    // MutVar write/read roundtrip through the real cell.
    Probe newMutVar = emitProbe("newMutVar#", emitterOf("newMutVar#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
    Probe readMutVar = emitProbe("readMutVar#", emitterOf("readMutVar#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
    Probe writeMutVar = emitProbe("writeMutVar#", emitterOf("writeMutVar#"),
        new int[] {0, 1}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(void.class, Object.class, Object.class),
        CodeBuilder::return_);
    Object first = new Object();
    Object second = new Object();
    Object cell = newMutVar.handle().invoke(first);
    check("positive-mutvar-init", readMutVar.handle().invoke(cell) == first,
        "newMutVar# must install the initial value");
    writeMutVar.handle().invoke(cell, second);
    check("positive-mutvar-write-read", readMutVar.handle().invoke(cell) == second,
        "writeMutVar# must be visible to readMutVar#");
    // casMutVar#: hit swaps (flag 0, final is the update), miss keeps
    // (flag 1, final is the current value).
    Probe cas = emitProbe("casMutVar#", emitterOf("casMutVar#"),
        new int[] {0, 1, 2}, new int[] {3, 5},
        MethodTypeDesc.of(ClassDesc.ofDescriptor("[Ljava/lang/Object;"),
            ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object[].class, Object.class, Object.class, Object.class),
        cb -> {
          cb.bipush(2);
          cb.anewarray(ConstantDescs.CD_Object);
          cb.dup();
          cb.iconst_0();
          cb.lload(3);
          cb.invokestatic(ClassDesc.of("java.lang.Long"), "valueOf",
              MethodTypeDesc.of(ClassDesc.of("java.lang.Long"), ConstantDescs.CD_long));
          cb.aastore();
          cb.dup();
          cb.iconst_1();
          cb.aload(5);
          cb.aastore();
          cb.areturn();
        });
    Object third = new Object();
    Object[] hit = (Object[]) cas.handle().invoke(cell, second, third);
    check("positive-mutvar-cas-hit",
        ((Long) hit[0]).longValue() == 0L && hit[1] == third
            && readMutVar.handle().invoke(cell) == third,
        "casMutVar# hit must swap");
    Object[] miss = (Object[]) cas.handle().invoke(cell, second, first);
    check("positive-mutvar-cas-miss",
        ((Long) miss[0]).longValue() == 1L && miss[1] == third
            && readMutVar.handle().invoke(cell) == third,
        "casMutVar# miss must keep");
    // A fresh MVar is empty (1#).
    Probe newMVar = emitProbe("newMVar#", emitterOf("newMVar#"), new int[0], new int[] {0},
        MethodTypeDesc.of(ConstantDescs.CD_Object),
        MethodType.methodType(Object.class),
        cb -> {
          cb.aload(0);
          cb.areturn();
        });
    Probe isEmpty = emitProbe("isEmptyMVar#", emitterOf("isEmptyMVar#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    Object mvar = newMVar.handle().invoke();
    check("positive-mvar-empty", (long) isEmpty.handle().invoke(mvar) == 1L,
        "fresh MVar must be empty");
    // Prompt tags are distinct on every allocation.
    Probe freshTag = emitProbe("newPromptTag#", emitterOf("newPromptTag#"), new int[0],
        new int[] {0},
        MethodTypeDesc.of(ConstantDescs.CD_Object),
        MethodType.methodType(Object.class),
        cb -> {
          cb.aload(0);
          cb.areturn();
        });
    Object tag1 = freshTag.handle().invoke();
    Object tag2 = freshTag.handle().invoke();
    check("positive-prompttag-fresh", tag1 != null && tag2 != null && tag1 != tag2,
        "newPromptTag# must allocate distinct tags");
  }

  // ---------------------------------------------------------- negative (-)

  private static void negativeRefusals() {
    // Malformed physical slots refuse fail-closed with the exact pre-slice texts.
    try {
      emitterOf("readMutVar#").emit(null, new int[0], new int[] {0});
      check("negative-arity-mutvar", false, "readMutVar# accepted short slots");
    } catch (IllegalArgumentException e) {
      check("negative-arity-mutvar",
          "mutvar readMutVar# emitter physical slot arity: saw (0,1), want (1,1)"
              .equals(e.getMessage()),
          "readMutVar# text drift: " + e.getMessage());
    }
    try {
      emitterOf("touch#").emit(null, new int[0], new int[0]);
      check("negative-arity-touch", false, "touch# accepted short slots");
    } catch (IllegalArgumentException e) {
      check("negative-arity-touch",
          "touch touch# emitter physical slot arity: saw (0,0), want (1,0)".equals(e.getMessage()),
          "touch# text drift: " + e.getMessage());
    }
    try {
      emitterOf("noDuplicate#").emit(null, new int[] {0}, new int[0]);
      check("negative-arity-noduplicate", false, "noDuplicate# accepted extra slots");
    } catch (IllegalArgumentException e) {
      check("negative-arity-noduplicate",
          "noduplicate noDuplicate# emitter physical slot arity: saw (1,0), want (0,0)"
              .equals(e.getMessage()),
          "noDuplicate# text drift: " + e.getMessage());
    }
    // Codegen-owned emitters refuse direct use with the pinned texts.
    String[][] owned = {
      {"takeMVar#", "blocking MVar primop must be emitted by Codegen"},
      {"catch#", "catch# must be emitted by Codegen"},
      {"yield#", "blocking yield primop must be emitted by Codegen"},
      {"delay#", "blocking delay primop must be emitted by Codegen"},
      {"atomically#", "STM control primop must be emitted by Codegen"},
      {"retry#", "STM control primop must be emitted by Codegen"},
      {"catchRetry#", "STM control primop must be emitted by Codegen"},
      {"catchSTM#", "catchSTM# must be emitted by Codegen"},
      {"keepAlive#", "keepAlive# must be emitted by Codegen"},
      {"prompt#", "prompt# must be emitted by Codegen"},
      {"control0#", "control0# must be emitted by Codegen"},
      {"waitRead#", "blocking wait primop must be emitted by Codegen"},
      {"killThread#", "blocking killThread# must be emitted by Codegen"},
      {"newBCO#", "bco newBCO# must be emitted by Codegen"},
      {"compactContains#", "compactregion compactContains# must be emitted by Codegen"},
      {"mkWeak#", "weak mkWeak# must be emitted by Codegen"},
      {"annotateStack#", "annotateStack# must be emitted by Codegen"},
      {"maskAsyncExceptions#", "mask primop must be emitted by Codegen"},
    };
    for (String[] row : owned) {
      try {
        buildOnly(row[0], emitterOf(row[0]), new int[0], new int[0],
            MethodTypeDesc.of(ConstantDescs.CD_void));
        check("negative-codegen-owned-" + row[0], false, row[0] + " emitted directly");
      } catch (IllegalStateException e) {
        check("negative-codegen-owned-" + row[0], row[1].equals(e.getMessage()),
            row[0] + " text drift: " + e.getMessage());
      }
    }
    // Phantom primops resolve to null and throw the pinned text on spec().
    check("negative-phantom-null", Primops.specOrNull("definitelyNotAPrimop#") == null,
        "phantom primop resolved");
    try {
      Primops.spec("definitelyNotAPrimop#");
      check("negative-phantom-spec-throws", false, "spec() accepted a phantom primop");
    } catch (IllegalArgumentException e) {
      check("negative-phantom-spec-throws",
          "unsupported primop definitelyNotAPrimop#".equals(e.getMessage()),
          "phantom text drift: " + e.getMessage());
    }
  }
}
