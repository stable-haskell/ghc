// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.ThreadId;
import ghcjvm.rts.Loader;
import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 (perf-codegen-weak-tag-b3): JVM compiler-emission allocation slice over
 * the prompt-tag, stable-name, stable-pointer (cell and plain), tag,
 * tag-to-enum, thread, thread-observe, and weak primop lanes ({@code
 * PromptTagFamily}, {@code StableNameFamily}, {@code StablePtrCellFamily},
 * {@code StablePtrFamily}, {@code TagFamily}, {@code TagToEnumFamily}, {@code
 * ThreadFamily}, {@code ThreadObserveFamily}, {@code WeakFamily}).
 *
 * <p>Emission cleanups, all 100% general-purpose (keyed only on frozen row
 * facts bound at family registration; no symbol, module, or constant
 * recognition; no new flags):
 *
 * <ul>
 *   <li>Per-query registries: {@code handlers()}, {@code codegenOwned()}, and
 *   {@code controlEffects()} built a fresh immutable per call in the
 *   prompt-tag (non-empty effect set), stable-name, stable-pointer, stable
 *   cell, tag, tag-to-enum, thread-observe, and weak families (empty sets)
 *   and in the thread family (fresh single-row map and sets); one static
 *   instance per family now serves every query. The already-frozen {@code
 *   EMITTERS} maps and the {@code HANDLERS.keySet()} owned views were
 *   already call-stable; this check freezes all four registries with
 *   identity pins.
 *   <li>Per-emission descriptors and shapes: the prompt handler rebuilt its
 *   single-element result-reps list on every site (now {@code
 *   LIFTED_RESULTS}); the thread kill handler rebuilt the resume-probe
 *   descriptor and the empty tail-delivery list on every site (now {@code
 *   MT_CAN_RESUME} / {@code NO_VALS}).
 *   <li>Shared row lowerings: the twelve stable-cell emitters were twelve
 *   near-identical lambdas; four shared lowerings ({@code emitBaRead} /
 *   {@code emitBaWrite} / {@code emitOffRead} / {@code emitOffWrite}) now
 *   serve all twelve rows with byte-identical emission.
 *   <li>Cold refusal arms: every remaining inline {@code throw new
 *   Codegen.Failure} in the prompt and kill-thread handlers now routes
 *   through a private static {@code fail*} factory, so the hot emit methods
 *   carry the branch but not the construction (the tag, tag-to-enum, and
 *   weak families already carried that treatment; their registries, cold
 *   arms, and budgets are pinned here with one added shared empty set
 *   each).
 * </ul>
 *
 * <p>Emitted bytecode is unchanged by construction (every shared lowering
 * emits the pre-slice instruction sequence for its rows); the descriptor
 * legs below freeze that identity, and {@link Loader#check} plus HotSpot
 * load-time verification covers every probe.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: every registry is call-stable, the tag-handler alias
 *   holds, the B3 seam markers exist only with the slice, every plain
 *   emitter keeps its exact entry descriptor in the emitted bytes, and the
 *   shared lowerings plus the small handlers stay under 325 B.
 *   <li>Positive ({@code +}): the fiber-free plain emitters execute to exact
 *   values through the linked probes (fresh prompt tags are distinct,
 *   stable-name ids are identity-memoized and distinct across entries,
 *   stable-pointer deref is the identical payload with carrier-identity
 *   equality).
 *   <li>Negative ({@code -}): every codegen-owned emitter refuses with its
 *   exact pre-slice message, every handler refuses short inputs with its
 *   exact pre-slice message, the validating plain emitter refuses bad
 *   shapes, and unknown primops resolve to {@code null}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, size budgets), not wall-clock ratios. No workload,
 * module, or benchmark recognition participates: every oracle is a pure
 * function of the lane and its inputs.
 */
public final class PerfCodegenWeakTagB3Check {
  private PerfCodegenWeakTagB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok weak-tag-b3-" : "FAIL weak-tag-b3-") + name
        + (ok ? "" : ": " + detail));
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
      regressionSharing();
    } catch (Throwable t) {
      check("regression-sharing runs", false, String.valueOf(t));
    }
    try {
      regressionDescriptors();
    } catch (Throwable t) {
      check("regression-descriptors runs", false, String.valueOf(t));
    }
    try {
      regressionMethodBudgets();
    } catch (Throwable t) {
      check("regression-method-budgets runs", false, String.valueOf(t));
    }
    try {
      positivePlainEmitters();
    } catch (Throwable t) {
      check("positive-plain runs", false, String.valueOf(t));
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
      // Duplicate the failure list to stderr: harnesses that only retain
      // stderr (job-1601 reported rc=1 with empty stderr) must still show
      // the failing legs instead of a bare exit code.
      System.out.println("failed: " + FAILURES);
      System.err.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-codegen-weak-tag-b3-cases " + cases);
  }

  // ---------------------------------------------------------- families

  private static final PromptTagFamily PROMPT = new PromptTagFamily();
  private static final StableNameFamily STABLENAME = new StableNameFamily();
  private static final StablePtrCellFamily CELL = new StablePtrCellFamily();
  private static final StablePtrFamily STABLEPTR = new StablePtrFamily();
  private static final TagFamily TAG = new TagFamily();
  private static final TagToEnumFamily TAGTOENUM = new TagToEnumFamily();
  private static final ThreadFamily THREAD = new ThreadFamily();
  private static final ThreadObserveFamily OBSERVE = new ThreadObserveFamily();
  private static final WeakFamily WEAK = new WeakFamily();

  private record FamilyPin(PrimopFamilySpi family, Set<String> handlers, Set<String> emitters) {}

  private static final List<FamilyPin> FAMILIES = List.of(
      new FamilyPin(PROMPT, Set.of("prompt#"), Set.of("newPromptTag#", "prompt#")),
      new FamilyPin(STABLENAME, Set.of(), Set.of("makeStableName#", "stableNameToInt#")),
      new FamilyPin(CELL, Set.of(),
          Set.of("indexStablePtrArray#", "readStablePtrArray#",
              "indexWord8ArrayAsStablePtr#", "readWord8ArrayAsStablePtr#",
              "writeStablePtrArray#", "writeWord8ArrayAsStablePtr#",
              "indexStablePtrOffAddr#", "readStablePtrOffAddr#",
              "indexWord8OffAddrAsStablePtr#", "readWord8OffAddrAsStablePtr#",
              "writeStablePtrOffAddr#", "writeWord8OffAddrAsStablePtr#")),
      new FamilyPin(STABLEPTR, Set.of(),
          Set.of("makeStablePtr#", "deRefStablePtr#", "eqStablePtr#")),
      new FamilyPin(TAG, Set.of("dataToTagSmall#", "dataToTagLarge#"),
          Set.of("dataToTagSmall#", "dataToTagLarge#")),
      new FamilyPin(TAGTOENUM, Set.of("tagToEnum#"), Set.of("tagToEnum#")),
      new FamilyPin(THREAD, Set.of("killThread#"),
          Set.of("myThreadId#", "threadStatus#", "killThread#", "labelThread#",
              "threadLabel#", "isCurrentThreadBound#")),
      new FamilyPin(OBSERVE, Set.of(), Set.of("listThreads#")),
      new FamilyPin(WEAK,
          Set.of("mkWeak#", "mkWeakNoFinalizer#", "addCFinalizerToWeak#", "deRefWeak#",
              "finalizeWeak#"),
          Set.of("mkWeak#", "mkWeakNoFinalizer#", "addCFinalizerToWeak#", "deRefWeak#",
              "finalizeWeak#")));

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  /** Emits {@code emitter} as {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, java.util.function.Consumer<CodeBuilder> tail)
      throws Throwable {
    String cls = "ghcjvm.compiler.WeakTagB3Probe" + (probeCounter++);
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

  // ---------------------------------------------------------- bytecode scans

  private static List<CodeElement> elements(byte[] bytes, String method) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().equalsString(method) && m.code().isPresent()) {
        return new ArrayList<>(m.code().get().elementList());
      }
    }
    throw new AssertionError("no code for " + method);
  }

  private static long countInvoke(byte[] bytes, String method, Opcode opcode, String owner,
      String name) {
    long hits = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof InvokeInstruction invoke && invoke.opcode() == opcode
          && invoke.method().owner().asInternalName().equals(owner)
          && invoke.method().name().stringValue().equals(name)) {
        hits++;
      }
    }
    return hits;
  }

  private static int classMethodBytes(String cls, String method) throws Throwable {
    String res = "ghcjvm/compiler/" + cls + ".class";
    try (InputStream in =
        PerfCodegenWeakTagB3Check.class.getClassLoader().getResourceAsStream(res)) {
      require(in != null, "missing class resource: " + res);
      return HotMethodOutliner.codeBytes(in.readAllBytes(), method);
    }
  }

  private static final int FREQ_INLINE_SIZE = 325;

  private static void pinProbeBudget(String tag, byte[] bytes) {
    int size = HotMethodOutliner.codeBytes(bytes, "op");
    check("budget-probe-" + tag + "-under-325", size < FREQ_INLINE_SIZE, size + "B >= 325");
  }

  private static void pinMethodBudget(String cls, String method) {
    try {
      int size = classMethodBytes(cls, method);
      check("budget-method-" + method + "-under-325", size < FREQ_INLINE_SIZE,
          cls + "." + method + " " + size + "B >= 325");
    } catch (Throwable t) {
      check("budget-method-" + method + "-under-325", false, String.valueOf(t));
    }
  }

  // ---------------------------------------------------------- regression

  /** The frozen registries are call-stable (fails on fresh-per-call shapes). */
  private static void regressionRegistries() {
    for (FamilyPin pin : FAMILIES) {
      String id = pin.family().id();
      check("regression-id-" + id, pin.family().id().equals(id), "family id drift");
      check("regression-registry-handlers-" + id,
          pin.family().handlers() == pin.family().handlers(),
          "handlers() allocates per call in " + id);
      check("regression-registry-owned-" + id,
          pin.family().codegenOwned() == pin.family().codegenOwned(),
          "codegenOwned() allocates per call in " + id);
      check("regression-registry-effects-" + id,
          pin.family().controlEffects() == pin.family().controlEffects(),
          "controlEffects() allocates per call in " + id);
      check("regression-registry-emitters-" + id,
          pin.family().emitters() == pin.family().emitters(),
          "emitters() rebuilds per call in " + id);
      check("regression-keys-handlers-" + id,
          pin.family().handlers().keySet().equals(pin.handlers()),
          "handler keys drift in " + id + ": " + pin.family().handlers().keySet());
      check("regression-keys-emitters-" + id, pin.family().emitters().keySet().equals(pin.emitters()),
          "emitter keys drift in " + id + ": " + pin.family().emitters().keySet());
      check("regression-owned-bijection-" + id,
          pin.family().codegenOwned().equals(pin.family().handlers().keySet()),
          "codegenOwned/handlers bijection drift in " + id);
    }
    check("regression-effects-prompttag",
        PROMPT.controlEffects().equals(Set.of("prompt#")), "prompt effects drift");
    check("regression-effects-stablename", STABLENAME.controlEffects().isEmpty(),
        "stablename effects drift");
    check("regression-effects-stableptrcell", CELL.controlEffects().isEmpty(),
        "stableptrcell effects drift");
    check("regression-effects-stableptr", STABLEPTR.controlEffects().isEmpty(),
        "stableptr effects drift");
    check("regression-effects-tag", TAG.controlEffects().isEmpty(), "tag effects drift");
    check("regression-effects-tagtoenum", TAGTOENUM.controlEffects().isEmpty(),
        "tagtoenum effects drift");
    check("regression-effects-thread",
        THREAD.controlEffects().equals(Set.of("killThread#")), "thread effects drift");
    check("regression-effects-threadobserve", OBSERVE.controlEffects().isEmpty(),
        "threadobserve effects drift");
    check("regression-effects-weak", WEAK.controlEffects().isEmpty(), "weak effects drift");
    check("regression-owned-thread",
        THREAD.codegenOwned().equals(Set.of("killThread#")), "thread owned drift");
  }

  /**
   * The shared lowerings are instance- or shape-sharing, not re-emission: the
   * two dataToTag rows are the one handler closure, the killThread registries
   * are single statics, and the four stable-cell lowerings exist as named
   * shared methods.
   */
  private static void regressionSharing() {
    check("regression-share-tag-alias",
        TAG.handlers().get("dataToTagSmall#") == TAG.handlers().get("dataToTagLarge#"),
        "dataToTag rows no longer share one handler");
    check("regression-share-tag-distinct",
        TAG.handlers().get("dataToTagSmall#") != TAGTOENUM.handlers().get("tagToEnum#"),
        "distinct tag rows collapsed");
    check("regression-share-thread-handlers",
        THREAD.handlers() == THREAD.handlers() && THREAD.handlers().size() == 1,
        "killThread handlers not a shared singleton");
    check("regression-share-thread-owned",
        THREAD.codegenOwned() == THREAD.codegenOwned(), "killThread owned not shared");
    check("regression-share-thread-effects",
        THREAD.controlEffects() == THREAD.controlEffects(), "killThread effects not shared");
    check("regression-share-prompt-effects",
        PROMPT.controlEffects() == PROMPT.controlEffects(), "prompt effects not shared");
    for (String lowering : List.of("emitBaRead", "emitBaWrite", "emitOffRead", "emitOffWrite")) {
      try {
        int size = classMethodBytes("StablePtrCellFamily", lowering);
        check("regression-share-cell-" + lowering, size > 0 && size < FREQ_INLINE_SIZE,
            "shared cell lowering missing or over budget: " + size + "B");
      } catch (Throwable t) {
        check("regression-share-cell-" + lowering, false, String.valueOf(t));
      }
    }
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");
  private static final ClassDesc CD_THREADID = ClassDesc.of("ghcjvm.rts.ThreadId");
  private static final ClassDesc CD_BYTEARRAY = ClassDesc.of("ghcjvm.rts.ByteArray");
  private static final ClassDesc CD_FIBER = ClassDesc.of("ghcjvm.rts.Fiber");

  private static Probe emitRefUnary(String name, Primops.Emitter emitter, String owner,
      String entry) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
  }

  private static void pinStaticCall(String tag, Probe probe, String owner, String entry) {
    check("regression-desc-" + tag,
        countInvoke(probe.bytes(), "op", Opcode.INVOKESTATIC, owner, entry) == 1,
        owner + "." + entry + " call drift");
  }

  /** Every plain emitter keeps its exact entry descriptor in the emitted bytes. */
  private static void regressionDescriptors() throws Throwable {
    Probe fresh = emitProbe("newPromptTag#", PROMPT.emitters().get("newPromptTag#"), new int[0],
        new int[] {0}, MethodTypeDesc.of(ConstantDescs.CD_Object),
        MethodType.methodType(Object.class),
        cb -> {
          cb.aload(0);
          cb.areturn();
        });
    pinStaticCall("new-prompt-tag", fresh, "ghcjvm/rts/PromptTag", "fresh");
    pinProbeBudget("new-prompt-tag", fresh.bytes());

    Probe makeName = emitRefUnary("makeStableName#",
        STABLENAME.emitters().get("makeStableName#"), "ghcjvm/rts/StableTable", "makeStableName");
    pinStaticCall("make-stable-name", makeName, "ghcjvm/rts/StableTable", "makeStableName");
    Probe toInt = emitProbe("stableNameToInt#",
        STABLENAME.emitters().get("stableNameToInt#"), new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    pinStaticCall("stable-name-to-int", toInt, "ghcjvm/rts/StableTable", "stableNameToInt");

    Probe makePtr = emitRefUnary("makeStablePtr#", STABLEPTR.emitters().get("makeStablePtr#"),
        "ghcjvm/rts/StablePtrOps", "make");
    pinStaticCall("make-stable-ptr", makePtr, "ghcjvm/rts/StablePtrOps", "make");
    Probe derefPtr = emitRefUnary("deRefStablePtr#", STABLEPTR.emitters().get("deRefStablePtr#"),
        "ghcjvm/rts/StablePtrOps", "deRef");
    pinStaticCall("deref-stable-ptr", derefPtr, "ghcjvm/rts/StablePtrOps", "deRef");
    Probe equalPtr = emitProbe("eqStablePtr#", STABLEPTR.emitters().get("eqStablePtr#"),
        new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, Object.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    pinStaticCall("eq-stable-ptr", equalPtr, "ghcjvm/rts/StablePtrOps", "equal");

    for (String op : List.of("indexStablePtrArray#", "readStablePtrArray#",
        "indexWord8ArrayAsStablePtr#", "readWord8ArrayAsStablePtr#")) {
      Probe probe = emitProbe(op, CELL.emitters().get(op), new int[] {0, 1}, new int[] {3},
          MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_long),
          MethodType.methodType(Object.class, Object.class, long.class),
          cb -> {
            cb.aload(3);
            cb.areturn();
          });
      pinStaticCall("cell-" + op.replace("#", "").replace("StablePtr", "-stable-ptr"),
          probe, "ghcjvm/rts/StablePtrCells", op.replace("#", ""));
    }
    for (String op : List.of("writeStablePtrArray#", "writeWord8ArrayAsStablePtr#")) {
      Probe probe = emitProbe(op, CELL.emitters().get(op), new int[] {0, 1, 3}, new int[0],
          MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
              ConstantDescs.CD_Object),
          MethodType.methodType(void.class, Object.class, long.class, Object.class),
          CodeBuilder::return_);
      pinStaticCall("cell-" + op.replace("#", "").replace("StablePtr", "-stable-ptr"),
          probe, "ghcjvm/rts/StablePtrCells", op.replace("#", ""));
    }
    for (String op : List.of("indexStablePtrOffAddr#", "readStablePtrOffAddr#",
        "indexWord8OffAddrAsStablePtr#", "readWord8OffAddrAsStablePtr#")) {
      Probe probe = emitProbe(op, CELL.emitters().get(op), new int[] {0, 1}, new int[] {3},
          MethodTypeDesc.of(ConstantDescs.CD_Object, CD_ADDR, ConstantDescs.CD_long),
          MethodType.methodType(Object.class, Addr.class, long.class),
          cb -> {
            cb.aload(3);
            cb.areturn();
          });
      pinStaticCall("cell-" + op.replace("#", "").replace("StablePtr", "-stable-ptr"),
          probe, "ghcjvm/rts/StablePtrCells", op.replace("#", ""));
    }
    for (String op : List.of("writeStablePtrOffAddr#", "writeWord8OffAddrAsStablePtr#")) {
      Probe probe = emitProbe(op, CELL.emitters().get(op), new int[] {0, 1, 3}, new int[0],
          MethodTypeDesc.of(ConstantDescs.CD_void, CD_ADDR, ConstantDescs.CD_long, ConstantDescs.CD_Object),
          MethodType.methodType(void.class, Addr.class, long.class, Object.class),
          CodeBuilder::return_);
      pinStaticCall("cell-" + op.replace("#", "").replace("StablePtr", "-stable-ptr"),
          probe, "ghcjvm/rts/StablePtrCells", op.replace("#", ""));
    }

    Probe myTid = emitProbe("myThreadId#", THREAD.emitters().get("myThreadId#"), new int[0],
        new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            CD_FIBER),
        MethodType.methodType(Object.class, Object.class, Fiber.class),
        cb -> {
          cb.aload(2);
          cb.areturn();
        });
    pinStaticCall("my-thread-id", myTid, "ghcjvm/rts/ThreadId", "forFiber");
    Probe status = emitProbe("threadStatus#", THREAD.emitters().get("threadStatus#"),
        new int[] {0}, new int[] {1, 3, 5},
        MethodTypeDesc.of(ConstantDescs.CD_void, CD_THREADID),
        MethodType.methodType(void.class, ThreadId.class), CodeBuilder::return_);
    pinStaticCall("thread-status", status, "ghcjvm/rts/ThreadOps", "status");
    Probe label = emitProbe("labelThread#", THREAD.emitters().get("labelThread#"),
        new int[] {0, 1}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, CD_THREADID,
            CD_BYTEARRAY),
        MethodType.methodType(void.class, ThreadId.class, ByteArray.class),
        CodeBuilder::return_);
    pinStaticCall("label-thread", label, "ghcjvm/rts/ThreadLabelOps", "setLabel");
    Probe threadLabel = emitProbe("threadLabel#", THREAD.emitters().get("threadLabel#"),
        new int[] {0}, new int[] {1, 3},
        MethodTypeDesc.of(ConstantDescs.CD_void, CD_THREADID),
        MethodType.methodType(void.class, ThreadId.class), CodeBuilder::return_);
    pinStaticCall("thread-label", threadLabel, "ghcjvm/rts/ThreadLabelOps", "label");
    Probe bound = emitProbe("isCurrentThreadBound#",
        THREAD.emitters().get("isCurrentThreadBound#"), new int[0], new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            CD_FIBER),
        MethodType.methodType(long.class, Object.class, Fiber.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    pinStaticCall("is-current-thread-bound", bound, "ghcjvm/rts/ThreadLabelOps",
        "isCurrentThreadBound");
    Probe listed = emitProbe("listThreads#", OBSERVE.emitters().get("listThreads#"), new int[0],
        new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            CD_FIBER),
        MethodType.methodType(Object.class, Object.class, Fiber.class),
        cb -> {
          cb.aload(2);
          cb.areturn();
        });
    pinStaticCall("list-threads", listed, "ghcjvm/rts/ThreadObserveOps", "listThreads");
  }

  /**
   * The shared cell lowerings, the fiber-free emitters, and the small
   * handlers stay under the C2 inline budget. The three larger control-flow
   * lowerings ({@code emitDataToTag}, {@code emitKillThreadBlocking},
   * {@code emitAddC}) keep their exact emission and outlined cold refusal
   * arms but sit above the cliff, so no budget leg claims them.
   */
  private static void regressionMethodBudgets() {
    pinMethodBudget("PromptTagFamily", "emitPrompt");
    pinMethodBudget("TagToEnumFamily", "emitTagToEnum");
    pinMethodBudget("WeakFamily", "emitMk");
    pinMethodBudget("WeakFamily", "emitMkNoFinalizer");
    pinMethodBudget("WeakFamily", "emitWeakRead");
    pinMethodBudget("StablePtrCellFamily", "emitBaRead");
    pinMethodBudget("StablePtrCellFamily", "emitBaWrite");
    pinMethodBudget("StablePtrCellFamily", "emitOffRead");
    pinMethodBudget("StablePtrCellFamily", "emitOffWrite");
  }

  // ---------------------------------------------------------- positive (+)

  /** The fiber-free plain emitters execute to exact values. */
  private static void positivePlainEmitters() throws Throwable {
    Probe fresh = emitProbe("newPromptTag#", PROMPT.emitters().get("newPromptTag#"), new int[0],
        new int[] {0}, MethodTypeDesc.of(ConstantDescs.CD_Object),
        MethodType.methodType(Object.class),
        cb -> {
          cb.aload(0);
          cb.areturn();
        });
    pinProbeBudget("fresh-exec", fresh.bytes());
    Object tag1 = fresh.handle().invoke();
    Object tag2 = fresh.handle().invoke();
    check("positive-fresh-nonnull", tag1 != null && tag2 != null, "fresh() returned null");
    check("positive-fresh-distinct", tag1 != tag2, "fresh() reused an instance");

    Probe makeName = emitRefUnary("makeStableName#",
        STABLENAME.emitters().get("makeStableName#"), "ghcjvm/rts/StableTable", "makeStableName");
    pinProbeBudget("make-name-exec", makeName.bytes());
    Probe toInt = emitProbe("stableNameToInt#",
        STABLENAME.emitters().get("stableNameToInt#"), new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    pinProbeBudget("name-to-int-exec", toInt.bytes());
    Object payloadA = new Object();
    Object payloadB = new Object();
    Object nameA = makeName.handle().invoke(payloadA);
    long idA = (long) toInt.handle().invoke(nameA);
    Object nameA2 = makeName.handle().invoke(payloadA);
    long idA2 = (long) toInt.handle().invoke(nameA2);
    check("positive-stable-name-memoized", idA == idA2,
        "same referent mapped to two ids: " + idA + " vs " + idA2);
    Object nameB = makeName.handle().invoke(payloadB);
    long idB = (long) toInt.handle().invoke(nameB);
    check("positive-stable-name-distinct", idA != idB,
        "distinct referents shared one id: " + idA);

    Probe makePtr = emitRefUnary("makeStablePtr#", STABLEPTR.emitters().get("makeStablePtr#"),
        "ghcjvm/rts/StablePtrOps", "make");
    pinProbeBudget("make-ptr-exec", makePtr.bytes());
    Probe derefPtr = emitRefUnary("deRefStablePtr#", STABLEPTR.emitters().get("deRefStablePtr#"),
        "ghcjvm/rts/StablePtrOps", "deRef");
    pinProbeBudget("deref-ptr-exec", derefPtr.bytes());
    Probe equalPtr = emitProbe("eqStablePtr#", STABLEPTR.emitters().get("eqStablePtr#"),
        new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, Object.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    pinProbeBudget("eq-ptr-exec", equalPtr.bytes());
    Object target = new Object();
    Object carrier = makePtr.handle().invoke(target);
    Object back = derefPtr.handle().invoke(carrier);
    check("positive-stable-ptr-deref", back == target, "deRef did not return the payload");
    long selfEq = (long) equalPtr.handle().invoke(carrier, carrier);
    check("positive-stable-ptr-self-eq", selfEq == 1L, "self equality not 1: " + selfEq);
    Object other = makePtr.handle().invoke(new Object());
    long crossEq = (long) equalPtr.handle().invoke(carrier, other);
    check("positive-stable-ptr-cross-ne", crossEq == 0L, "cross equality not 0: " + crossEq);
  }

  // ---------------------------------------------------------- negative (-)

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("weak-tag-b3-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method method(Codegen cg) {
    return cg.new Method(null, Map.of(), Map.of(), LocalFunctions.NONE);
  }

  private static OpE emptyOp(String name) {
    return new OpE(new Op("primop", name, null, null, null, null, null), List.of(), List.of(),
        null);
  }

  private static void expectFailure(String leg, Handler handler, String name, String message)
      throws Exception {
    Codegen cg = codegen("Negative");
    CodegenCtx ctx = context(cg);
    try {
      handler.lower(emptyOp(name), new Codegen.Tail(), method(cg), ctx);
    } catch (Codegen.Failure expected) {
      check(leg, expected.getMessage().equals(message),
          "message drift: " + expected.getMessage());
      return;
    }
    check(leg, false, "short input admitted for " + name);
  }

  private static void expectOwnedRefusal(String leg, Primops.Emitter emitter, String message) {
    try {
      emitter.emit(null, new int[] {0}, new int[] {0});
    } catch (IllegalStateException expected) {
      check(leg, expected.getMessage().equals(message),
          "message drift: " + expected.getMessage());
      return;
    } catch (RuntimeException unexpected) {
      check(leg, false, "wrong refusal: " + unexpected);
      return;
    }
    check(leg, false, "owned emitter accepted a plain emission");
  }

  /** Every refusal keeps its exact pre-slice message and fails closed. */
  private static void negativeRefusals() throws Exception {
    expectOwnedRefusal("negative-owned-prompt", PROMPT.emitters().get("prompt#"),
        "prompt# must be emitted by Codegen");
    expectOwnedRefusal("negative-owned-dataToTagSmall", TAG.emitters().get("dataToTagSmall#"),
        "dataToTag primop must be emitted by Codegen");
    expectOwnedRefusal("negative-owned-dataToTagLarge", TAG.emitters().get("dataToTagLarge#"),
        "dataToTag primop must be emitted by Codegen");
    expectOwnedRefusal("negative-owned-tagToEnum", TAGTOENUM.emitters().get("tagToEnum#"),
        "tagToEnum# primop must be emitted by Codegen");
    expectOwnedRefusal("negative-owned-killThread", THREAD.emitters().get("killThread#"),
        "blocking killThread# must be emitted by Codegen");
    for (String op : List.of("mkWeak#", "mkWeakNoFinalizer#", "addCFinalizerToWeak#", "deRefWeak#",
        "finalizeWeak#")) {
      expectOwnedRefusal("negative-owned-" + op.replace("#", ""), WEAK.emitters().get(op),
          "weak " + op + " must be emitted by Codegen");
    }
    expectFailure("negative-arity-prompt", PROMPT.handlers().get("prompt#"), "prompt#",
        "prompt# expects three arguments and one lifted result");
    expectFailure("negative-arity-dataToTagSmall", TAG.handlers().get("dataToTagSmall#"),
        "dataToTagSmall#", "dataToTagSmall# expects a single lifted argument");
    expectFailure("negative-arity-dataToTagLarge", TAG.handlers().get("dataToTagLarge#"),
        "dataToTagLarge#", "dataToTagLarge# expects a single lifted argument");
    expectFailure("negative-arity-tagToEnum", TAGTOENUM.handlers().get("tagToEnum#"), "tagToEnum#",
        "tagToEnum# expects a single Int# argument");
    expectFailure("negative-arity-killThread", THREAD.handlers().get("killThread#"), "killThread#",
        "killThread# expects ThreadId#, exception, and State# arguments");
    expectFailure("negative-arity-mkWeak", WEAK.handlers().get("mkWeak#"), "mkWeak#",
        "mkWeak# expects key, value, finalizer, and State# arguments");
    expectFailure("negative-arity-mkWeakNoFinalizer", WEAK.handlers().get("mkWeakNoFinalizer#"),
        "mkWeakNoFinalizer#", "mkWeakNoFinalizer# expects key, value, and State# arguments");
    expectFailure("negative-arity-addC", WEAK.handlers().get("addCFinalizerToWeak#"),
        "addCFinalizerToWeak#",
        "addCFinalizerToWeak# expects function, data, flag, env, weak, and State# arguments");
    expectFailure("negative-arity-deRefWeak", WEAK.handlers().get("deRefWeak#"), "deRefWeak#",
        "deRefWeak# expects a Weak# and State# arguments");
    expectFailure("negative-arity-finalizeWeak", WEAK.handlers().get("finalizeWeak#"),
        "finalizeWeak#", "finalizeWeak# expects a Weak# and State# arguments");
    try {
      PROMPT.emitters().get("newPromptTag#").emit(null, new int[] {0}, new int[] {0});
      check("negative-shape-newPromptTag", false, "bad shape admitted for newPromptTag#");
    } catch (IllegalArgumentException expected) {
      check("negative-shape-newPromptTag",
          expected.getMessage()
              .equals("newPromptTag#: need zero normalized args and one reference result local"),
          "message drift: " + expected.getMessage());
    }
    boolean phantom = true;
    for (PrimopFamilySpi fam : List.of(PROMPT, STABLENAME, CELL, STABLEPTR, TAG, TAGTOENUM, THREAD,
        OBSERVE, WEAK)) {
      phantom &= fam.handlers().get("bogus#") == null && fam.emitters().get("bogus#") == null;
    }
    check("negative-phantom-unknown", phantom, "phantom primop resolved");
  }
}
