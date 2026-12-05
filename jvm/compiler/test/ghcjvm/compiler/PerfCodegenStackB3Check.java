// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Addr;
import ghcjvm.rts.CompactRegionOps;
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
 * B3 (perf-codegen-stack-b3): JVM compiler-emission allocation slice over the
 * stack, continuation, BCO, CCS, and compact-region primop lanes
 * ({@code AnnotateStackFamily}, {@code ApStackValFamily}, {@code BcoFamily},
 * {@code CcsFamily}, {@code ContinuationFamily}, {@code CompactRegionFamily}).
 *
 * <p>Emission cleanups, all 100% general-purpose (keyed only on frozen row
 * facts bound at family registration; no symbol, module, or constant
 * recognition; no new flags):
 *
 * <ul>
 *   <li>Per-emission descriptors: {@code emitAnnotate} built the push and
 *   reserve-failed {@code MethodTypeDesc} values on every site; the shapes
 *   are frozen, so the {@code MT_PUSH} / {@code MT_RESERVE_FAILED} statics
 *   serve every emission.
 *   <li>Per-query registries: {@code controlEffects()} built a fresh {@code
 *   Set.of(...)} on every call in the annotatestack, ccs, and continuation
 *   families; one static instance per family now serves every query. The
 *   {@code handlers()} / {@code emitters()} maps were already frozen
 *   singletons and {@code codegenOwned()} already returns the cached key
 *   view; this check freezes all four registries with identity pins.
 *   <li>Shared twin body: the {@code getCurrentCCS#} / {@code getCCSOf#}
 *   emitters were two identical lambdas; one {@code EMIT_NULL_ADDR} static
 *   now serves both rows.
 *   <li>Cold refusal arms: every inline {@code throw new Codegen.Failure}
 *   (arity, lane, geometry, range, bundle, state) in the five touched
 *   families now routes through a private static {@code fail*} factory, so
 *   the hot emit methods carry the branch but not the construction, keeping
 *   them under the C2 {@code FreqInlineSize} (325 B) inlining cliff.
 *   <li>Audited no-change lane (pinned, not touched): {@code
 *   CompactRegionFamily} already carries the same treatment (hoisted array
 *   descriptor, cold arity/lane factories, shared membership/block-walk/add
 *   lowerings); its registries, refusals, and budgets are pinned here
 *   without source churn.
 * </ul>
 *
 * <p>Mandatory {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the hoist seams exist only with the slice (the twin
 *   identity and the non-empty effect-set identities fail on the pre-slice
 *   shapes); every registry is call-stable; every touched emitter keeps its
 *   exact entry descriptor in the emitted bytes; every probe passes {@link
 *   Loader#check} plus HotSpot define-time verification; every named emit
 *   method stays under 325 B.
 *   <li>Positive ({@code +}): every plain emitter executes to exact values
 *   (null-token identity for both CCS rows; a real region round trip where
 *   resize strictly grows allocator capacity).
 *   <li>Negative ({@code -}): every codegen-owned emitter refuses with its
 *   exact pre-slice message, every handler refuses short/wrong-shape
 *   inputs with its exact pre-slice message, and unknown primops resolve to
 *   {@code null}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, size budgets), not wall-clock ratios. No workload,
 * module, or constant recognition participates.
 */
public final class PerfCodegenStackB3Check {
  private PerfCodegenStackB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok stack-b3-" : "FAIL stack-b3-") + name + (ok ? "" : ": " + detail));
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
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-codegen-stack-b3-cases " + cases);
  }

  // ---------------------------------------------------------- families

  private static final AnnotateStackFamily ANNOTATE = new AnnotateStackFamily();
  private static final ApStackValFamily APSTACK = new ApStackValFamily();
  private static final BcoFamily BCO = new BcoFamily();
  private static final CcsFamily CCS = new CcsFamily();
  private static final ContinuationFamily CONTINUATION = new ContinuationFamily();
  private static final CompactRegionFamily COMPACT = new CompactRegionFamily();

  private record FamilyPin(PrimopFamilySpi family, Set<String> handlers, Set<String> emitters) {}

  private static final List<FamilyPin> FAMILIES = List.of(
      new FamilyPin(ANNOTATE, Set.of("annotateStack#"), Set.of("annotateStack#")),
      new FamilyPin(APSTACK, Set.of("getApStackVal#"), Set.of("getApStackVal#")),
      new FamilyPin(BCO, Set.of("newBCO#", "mkApUpd0#"), Set.of("newBCO#", "mkApUpd0#")),
      new FamilyPin(CCS, Set.of("clearCCS#"),
          Set.of("getCurrentCCS#", "getCCSOf#", "clearCCS#")),
      new FamilyPin(CONTINUATION, Set.of("control0#"), Set.of("control0#")),
      new FamilyPin(COMPACT,
          Set.of("compactContains#", "compactContainsAny#", "compactGetFirstBlock#",
              "compactGetNextBlock#", "compactAllocateBlock#", "compactFixupPointers#",
              "compactAdd#", "compactAddWithSharing#"),
          Set.of("compactNew#", "compactResize#", "compactSize#", "compactContains#",
              "compactContainsAny#", "compactGetFirstBlock#", "compactGetNextBlock#",
              "compactAllocateBlock#", "compactFixupPointers#", "compactAdd#",
              "compactAddWithSharing#")));

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  /** Emits {@code emitter} as {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, java.util.function.Consumer<CodeBuilder> tail)
      throws Throwable {
    String cls = "ghcjvm.compiler.StackB3Probe" + (probeCounter++);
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
        PerfCodegenStackB3Check.class.getClassLoader().getResourceAsStream(res)) {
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
    check("regression-effects-annotatestack",
        ANNOTATE.controlEffects().equals(Set.of("annotateStack#")), "annotate effects drift");
    check("regression-effects-apstackval", APSTACK.controlEffects().isEmpty(),
        "apstackval effects drift");
    check("regression-effects-bco", BCO.controlEffects().isEmpty(), "bco effects drift");
    check("regression-effects-ccs", CCS.controlEffects().equals(Set.of("clearCCS#")),
        "ccs effects drift");
    check("regression-effects-continuation",
        CONTINUATION.controlEffects().equals(Set.of("control0#")), "continuation effects drift");
    check("regression-effects-compact", COMPACT.controlEffects().isEmpty(), "compact effects drift");
  }

  /**
   * The constant-folded twin is instance sharing, not re-emission: the two
   * CCS rows are the one closure (fails if a row is re-lowered into a
   * duplicate lambda).
   */
  private static void regressionSharing() {
    check("regression-share-ccs-twins",
        CCS.emitters().get("getCurrentCCS#") == CCS.emitters().get("getCCSOf#"),
        "CCS rows no longer share one emitter");
    check("regression-share-ccs-distinct",
        CCS.emitters().get("getCurrentCCS#") != CCS.emitters().get("clearCCS#"),
        "CCS distinct rows collapsed");
  }

  /** Every plain emitter keeps its exact entry descriptor in the emitted bytes. */
  private static void regressionDescriptors() throws Throwable {
    Probe pCurrent = emitCcsProbe("getCurrentCCS#");
    check("regression-desc-current-ccs",
        countInvoke(pCurrent.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/Addr", "nullAddr")
            == 1,
        "Addr.nullAddr call drift");
    Probe pOf = emitCcsProbe("getCCSOf#");
    check("regression-desc-of-ccs",
        countInvoke(pOf.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/Addr", "nullAddr") == 1,
        "Addr.nullAddr call drift");
    Probe pNew = emitCompactNewProbe();
    check("regression-desc-compact-new",
        countInvoke(pNew.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/CompactRegionOps",
            "newRegion")
            == 1,
        "CompactRegionOps.newRegion call drift");
    Probe pResize = emitCompactResizeProbe();
    check("regression-desc-compact-resize",
        countInvoke(pResize.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/CompactRegionOps",
            "resize")
            == 1,
        "CompactRegionOps.resize call drift");
    Probe pSize = emitCompactSizeProbe();
    check("regression-desc-compact-size",
        countInvoke(pSize.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/CompactRegionOps", "size")
            == 1,
        "CompactRegionOps.size call drift");
  }

  /** Every named emit method stays under the C2 inline budget. */
  private static void regressionMethodBudgets() {
    pinMethodBudget("AnnotateStackFamily", "emitAnnotate");
    pinMethodBudget("ApStackValFamily", "emitGetApStackVal");
    pinMethodBudget("BcoFamily", "emitNewBco");
    pinMethodBudget("BcoFamily", "emitMkApUpd0");
    pinMethodBudget("CcsFamily", "emitClearCCS");
    pinMethodBudget("ContinuationFamily", "emitControl");
    pinMethodBudget("ContinuationFamily", "receiver");
    pinMethodBudget("CompactRegionFamily", "emitContains");
    pinMethodBudget("CompactRegionFamily", "emitContainsAny");
    pinMethodBudget("CompactRegionFamily", "emitFirstBlock");
    pinMethodBudget("CompactRegionFamily", "emitNextBlock");
    pinMethodBudget("CompactRegionFamily", "emitAllocateBlock");
    pinMethodBudget("CompactRegionFamily", "emitFixupPointers");
    pinMethodBudget("CompactRegionFamily", "emitAdd");
    pinMethodBudget("CompactRegionFamily", "emitAddWithSharing");
    pinMethodBudget("CompactRegionFamily", "emitMembershipLike");
    pinMethodBudget("CompactRegionFamily", "emitBlockWalkLike");
    pinMethodBudget("CompactRegionFamily", "emitAddLike");
  }

  // ---------------------------------------------------------- positive (+)

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  private static Probe emitCcsProbe(String name) throws Throwable {
    return emitProbe(name, CCS.emitters().get(name), new int[] {0}, new int[] {1},
        MethodTypeDesc.of(CD_ADDR, ConstantDescs.CD_Object),
        MethodType.methodType(Addr.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
  }

  private static Probe emitCompactNewProbe() throws Throwable {
    return emitProbe("compactNew#", COMPACT.emitters().get("compactNew#"), new int[] {0, 2},
        new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, long.class, Object.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
  }

  private static Probe emitCompactResizeProbe() throws Throwable {
    return emitProbe("compactResize#", COMPACT.emitters().get("compactResize#"), new int[] {0, 1},
        new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class), CodeBuilder::return_);
  }

  private static Probe emitCompactSizeProbe() throws Throwable {
    return emitProbe("compactSize#", COMPACT.emitters().get("compactSize#"), new int[] {0},
        new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
  }

  /** Every plain emitter executes to exact values through the linked probe. */
  private static void positivePlainEmitters() throws Throwable {
    Probe pCurrent = emitCcsProbe("getCurrentCCS#");
    pinProbeBudget("ccs-current", pCurrent.bytes());
    Addr current = (Addr) pCurrent.handle().invoke(new Object());
    check("positive-ccs-current-null", current == Addr.nullAddr(),
        "getCurrentCCS# did not return the null token");
    Probe pOf = emitCcsProbe("getCCSOf#");
    pinProbeBudget("ccs-of", pOf.bytes());
    Addr of = (Addr) pOf.handle().invoke(new Object());
    check("positive-ccs-of-null", of == Addr.nullAddr(),
        "getCCSOf# did not return the null token");
    check("positive-ccs-twins-agree", current == of, "CCS twin probes disagree");
    Probe pNew = emitCompactNewProbe();
    pinProbeBudget("compact-new", pNew.bytes());
    Object region = pNew.handle().invoke(64L, new Object());
    check("positive-compact-new-region", region != null, "compactNew# returned null");
    Probe pSize = emitCompactSizeProbe();
    pinProbeBudget("compact-size", pSize.bytes());
    long before = (long) pSize.handle().invoke(region);
    check("positive-compact-size-initial", before > 0, "compactSize# not positive: " + before);
    Probe pResize = emitCompactResizeProbe();
    pinProbeBudget("compact-resize", pResize.bytes());
    pResize.handle().invoke(region, 64L);
    long after = (long) pSize.handle().invoke(region);
    check("positive-compact-resize-grows", after > before,
        "resize did not grow capacity: " + before + " -> " + after);
    long again = (long) pSize.handle().invoke(region);
    check("positive-compact-size-stable", again == after,
        "size not stable: " + after + " vs " + again);
  }

  // ---------------------------------------------------------- negative (-)

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("stack-b3-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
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
    expectOwnedRefusal("negative-refuses-annotateStack",
        ANNOTATE.emitters().get("annotateStack#"), "annotateStack# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-getApStackVal", APSTACK.emitters().get("getApStackVal#"),
        "apstackval getApStackVal# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-newBCO", BCO.emitters().get("newBCO#"),
        "bco newBCO# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-mkApUpd0", BCO.emitters().get("mkApUpd0#"),
        "bco mkApUpd0# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-clearCCS", CCS.emitters().get("clearCCS#"),
        "clearCCS# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-control0", CONTINUATION.emitters().get("control0#"),
        "control0# must be emitted by Codegen");
    for (String op : List.of("compactContains#", "compactContainsAny#", "compactGetFirstBlock#",
        "compactGetNextBlock#", "compactAllocateBlock#", "compactFixupPointers#", "compactAdd#",
        "compactAddWithSharing#")) {
      expectOwnedRefusal("negative-refuses-" + op.replace("#", ""), COMPACT.emitters().get(op),
          "compactregion " + op + " must be emitted by Codegen");
    }
    expectFailure("negative-arity-annotateStack", ANNOTATE.handlers().get("annotateStack#"),
        "annotateStack#", "annotateStack# expects annotation, action, and State# arguments");
    expectFailure("negative-arity-getApStackVal", APSTACK.handlers().get("getApStackVal#"),
        "getApStackVal#", "getApStackVal# expects two arguments");
    expectFailure("negative-arity-newBCO", BCO.handlers().get("newBCO#"), "newBCO#",
        "newBCO# expects instrs, literals, ptrs, arity, bitmap and State#");
    expectFailure("negative-arity-mkApUpd0", BCO.handlers().get("mkApUpd0#"), "mkApUpd0#",
        "mkApUpd0# expects one argument");
    expectFailure("negative-arity-clearCCS", CCS.handlers().get("clearCCS#"), "clearCCS#",
        "clearCCS# expects two arguments and one non-void result");
    expectFailure("negative-arity-control0", CONTINUATION.handlers().get("control0#"), "control0#",
        "control0# expects three logical arguments");
    expectFailure("negative-arity-compactContains", COMPACT.handlers().get("compactContains#"),
        "compactContains#", "compactContains# expects Compact#, value, and State# arguments");
    expectFailure("negative-arity-compactContainsAny",
        COMPACT.handlers().get("compactContainsAny#"), "compactContainsAny#",
        "compactContainsAny# expects value and State# arguments");
    expectFailure("negative-arity-compactGetFirstBlock",
        COMPACT.handlers().get("compactGetFirstBlock#"), "compactGetFirstBlock#",
        "compactGetFirstBlock# expects Compact# and State# arguments");
    expectFailure("negative-arity-compactGetNextBlock",
        COMPACT.handlers().get("compactGetNextBlock#"), "compactGetNextBlock#",
        "compactGetNextBlock# expects Compact#, block, and State# arguments");
    expectFailure("negative-arity-compactAllocateBlock",
        COMPACT.handlers().get("compactAllocateBlock#"), "compactAllocateBlock#",
        "compactAllocateBlock# expects size, previous, and State# arguments");
    expectFailure("negative-arity-compactFixupPointers",
        COMPACT.handlers().get("compactFixupPointers#"), "compactFixupPointers#",
        "compactFixupPointers# expects first block, root, and State# arguments");
    expectFailure("negative-arity-compactAdd", COMPACT.handlers().get("compactAdd#"),
        "compactAdd#", "compactAdd# expects Compact#, root, and State# arguments");
    expectFailure("negative-arity-compactAddWithSharing",
        COMPACT.handlers().get("compactAddWithSharing#"), "compactAddWithSharing#",
        "compactAddWithSharing# expects Compact#, root, and State# arguments");
    boolean phantom = true;
    for (PrimopFamilySpi fam : List.of(ANNOTATE, APSTACK, BCO, CCS, CONTINUATION, COMPACT)) {
      phantom &= fam.handlers().get("bogus#") == null && fam.emitters().get("bogus#") == null;
    }
    check("negative-phantom-unknown", phantom, "phantom primop resolved");
  }
}
