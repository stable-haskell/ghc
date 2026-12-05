// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.rts.Addr;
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
 * B3 (perf-codegen-closure-b3): JVM compiler-emission allocation slice over
 * the closure-adjacent primop lanes ({@code AllocationCounterFamily}, {@code
 * AnnotateStackFamily}, {@code ApStackValFamily}, {@code ArrayFamily}, {@code
 * BcoFamily}, {@code BulkFamily}, {@code CatchStmFamily}, {@code CcsFamily},
 * {@code CompactRegionFamily}, {@code ConcurrencyFamily}, {@code
 * ContinuationFamily}, {@code DelayFamily}).
 *
 * <p>Emission cleanups, all 100% general-purpose (keyed only on frozen row
 * facts bound at family registration; no symbol, module, or constant
 * recognition; no new flags):
 *
 * <ul>
 *   <li>Per-query registries: {@code controlEffects()} built a fresh {@code
 *   Set.of(...)} on every call in the allocationcounter, apstackval, bco,
 *   catchstm, and compactregion families; one static instance per family now
 *   serves every query. The {@code handlers()} / {@code emitters()} maps
 *   were already frozen singletons and {@code codegenOwned()} already
 *   returns the cached key view; this check freezes all four registries
 *   with identity pins.
 *   <li>Per-emission delivery: {@code emitGetApStackVal} built a growable
 *   {@code ArrayList} for its fixed two-lane tail delivery; one immutable
 *   {@code List.of} pair now serves every emission.
 *   <li>Deferred budget checks: every hot handler rendered its owner string
 *   eagerly via {@code ClassLimits.requireMethodCode(ctx.ownerPretty(name),
 *   N)}; the frozen {@code CodegenCtx.requireMethodCode} default now keeps
 *   the exact refusal while the hot path pays one constant int compare.
 *   <li>Cold refusal arms: every inline {@code throw new Codegen.Failure}
 *   in the allocationcounter family now routes through a private static
 *   {@code failAllocation*} factory, so the hot emit methods carry the
 *   branch but not the construction, keeping them under the C2 {@code
 *   FreqInlineSize} (325 B) inlining cliff.
 *   <li>Audited no-change lanes (pinned, not touched): {@code ArrayFamily},
 *   {@code BulkFamily}, and {@code ConcurrencyFamily} already carry the
 *   same treatment (frozen empty registries, shared emitter bodies, cold
 *   refusal factories, deferred budget checks); their registries, twins,
 *   descriptors, refusals, and budgets are pinned here without source
 *   churn.
 * </ul>
 *
 * <p>Mandatory {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the hoist seams exist only with the slice (the twin
 *   identities and the non-empty effect-set identities fail on the
 *   pre-slice shapes); every registry is call-stable; every touched
 *   emitter keeps its exact entry descriptor in the emitted bytes; every
 *   probe passes {@link Loader#check} plus HotSpot define-time
 *   verification; every named emit method stays under 325 B.
 *   <li>Positive ({@code +}): every executed plain emitter round-trips
 *   exact values (array new/write/read/sizeof/copy/cas/shrink/freeze/index
 *   through linked probes; null-token identity for both CCS rows; a real
 *   compact-region round trip where resize strictly grows allocator
 *   capacity).
 *   <li>Negative ({@code -}): every codegen-owned emitter refuses with its
 *   exact pre-slice message, every handler refuses short/wrong-shape
 *   inputs with its exact pre-slice message, and unknown primops resolve
 *   to {@code null}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, size budgets), not wall-clock ratios. No workload,
 * module, or constant recognition participates.
 */
public final class PerfCodegenClosureB3Check {
  private PerfCodegenClosureB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok closure-b3-" : "FAIL closure-b3-") + name + (ok ? "" : ": " + detail));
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
    System.out.println("perf-codegen-closure-b3-cases " + cases);
  }

  // ---------------------------------------------------------- families

  private static final AllocationCounterFamily ALLOCATION = new AllocationCounterFamily();
  private static final AnnotateStackFamily ANNOTATE = new AnnotateStackFamily();
  private static final ApStackValFamily APSTACK = new ApStackValFamily();
  private static final ArrayFamily ARRAY = new ArrayFamily();
  private static final BcoFamily BCO = new BcoFamily();
  private static final BulkFamily BULK = new BulkFamily();
  private static final CatchStmFamily CATCHSTM = new CatchStmFamily();
  private static final CcsFamily CCS = new CcsFamily();
  private static final CompactRegionFamily COMPACT = new CompactRegionFamily();
  private static final ConcurrencyFamily CONCURRENCY = new ConcurrencyFamily();
  private static final ContinuationFamily CONTINUATION = new ContinuationFamily();
  private static final DelayFamily DELAY = new DelayFamily();

  private record FamilyPin(PrimopFamilySpi family, Set<String> handlers, Set<String> emitters) {}

  private static final Set<String> ARRAY_EMITTERS = Set.of("newArray#", "writeArray#", "readArray#",
      "newSmallArray#", "writeSmallArray#", "readSmallArray#", "unsafeFreezeArray#",
      "unsafeFreezeSmallArray#", "freezeArray#", "freezeSmallArray#", "copyMutableArray#",
      "copySmallMutableArray#", "copyArray#", "copySmallArray#", "cloneMutableArray#",
      "cloneSmallMutableArray#", "cloneArray#", "cloneSmallArray#", "thawArray#", "thawSmallArray#",
      "unsafeThawArray#", "unsafeThawSmallArray#", "casArray#", "casSmallArray#", "indexArray#",
      "indexSmallArray#", "sizeofArray#", "sizeofMutableArray#", "sizeofSmallArray#",
      "sizeofSmallMutableArray#", "getSizeofSmallMutableArray#", "shrinkSmallMutableArray#");

  private static final List<FamilyPin> FAMILIES = List.of(
      new FamilyPin(ALLOCATION,
          Set.of("setThreadAllocationCounter#", "setOtherThreadAllocationCounter#"),
          Set.of("setThreadAllocationCounter#", "setOtherThreadAllocationCounter#")),
      new FamilyPin(ANNOTATE, Set.of("annotateStack#"), Set.of("annotateStack#")),
      new FamilyPin(APSTACK, Set.of("getApStackVal#"), Set.of("getApStackVal#")),
      new FamilyPin(ARRAY, Set.of(), ARRAY_EMITTERS),
      new FamilyPin(BCO, Set.of("newBCO#", "mkApUpd0#"), Set.of("newBCO#", "mkApUpd0#")),
      new FamilyPin(BULK, Set.of(), Set.of("setAddrRange#")),
      new FamilyPin(CATCHSTM, Set.of("catchSTM#"), Set.of("catchSTM#")),
      new FamilyPin(CCS, Set.of("clearCCS#"),
          Set.of("getCurrentCCS#", "getCCSOf#", "clearCCS#")),
      new FamilyPin(COMPACT,
          Set.of("compactContains#", "compactContainsAny#", "compactGetFirstBlock#",
              "compactGetNextBlock#", "compactAllocateBlock#", "compactFixupPointers#",
              "compactAdd#", "compactAddWithSharing#"),
          Set.of("compactNew#", "compactResize#", "compactSize#", "compactContains#",
              "compactContainsAny#", "compactGetFirstBlock#", "compactGetNextBlock#",
              "compactAllocateBlock#", "compactFixupPointers#", "compactAdd#",
              "compactAddWithSharing#")),
      new FamilyPin(CONCURRENCY, Set.of("yield#"), Set.of("yield#")),
      new FamilyPin(CONTINUATION, Set.of("control0#"), Set.of("control0#")),
      new FamilyPin(DELAY, Set.of("delay#"), Set.of("delay#")));

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  /** Emits {@code emitter} as {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, java.util.function.Consumer<CodeBuilder> tail)
      throws Throwable {
    String cls = "ghcjvm.compiler.ClosureB3Probe" + (probeCounter++);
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
        PerfCodegenClosureB3Check.class.getClassLoader().getResourceAsStream(res)) {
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
    check("regression-effects-allocationcounter", ALLOCATION.controlEffects().isEmpty(),
        "allocation effects drift");
    check("regression-effects-annotatestack",
        ANNOTATE.controlEffects().equals(Set.of("annotateStack#")), "annotate effects drift");
    check("regression-effects-apstackval", APSTACK.controlEffects().isEmpty(),
        "apstackval effects drift");
    check("regression-effects-array", ARRAY.controlEffects().isEmpty(), "array effects drift");
    check("regression-effects-bco", BCO.controlEffects().isEmpty(), "bco effects drift");
    check("regression-effects-bulk", BULK.controlEffects().isEmpty(), "bulk effects drift");
    check("regression-effects-catchstm",
        CATCHSTM.controlEffects().equals(Set.of("catchSTM#")), "catchstm effects drift");
    check("regression-effects-ccs", CCS.controlEffects().equals(Set.of("clearCCS#")),
        "ccs effects drift");
    check("regression-effects-compactregion", COMPACT.controlEffects().isEmpty(),
        "compact effects drift");
    check("regression-effects-concurrency", CONCURRENCY.controlEffects().isEmpty(),
        "concurrency effects drift");
    check("regression-effects-continuation",
        CONTINUATION.controlEffects().equals(Set.of("control0#")), "continuation effects drift");
    check("regression-effects-delay", DELAY.controlEffects().isEmpty(), "delay effects drift");
  }

  /** The shared bodies are instance sharing, not re-emission. */
  private static void regressionSharing() {
    check("regression-share-array-index-read",
        ARRAY.emitters().get("indexArray#") == ARRAY.emitters().get("readArray#"),
        "indexArray#/readArray# no longer share one emitter");
    check("regression-share-array-index-small",
        ARRAY.emitters().get("indexSmallArray#") == ARRAY.emitters().get("readSmallArray#"),
        "indexSmallArray#/readSmallArray# no longer share one emitter");
    check("regression-share-array-thaw-clone",
        ARRAY.emitters().get("thawArray#") == ARRAY.emitters().get("cloneSmallMutableArray#"),
        "thawArray#/cloneSmallMutableArray# no longer share one emitter");
    check("regression-share-array-distinct",
        ARRAY.emitters().get("newArray#") != ARRAY.emitters().get("writeArray#"),
        "distinct array rows collapsed");
    check("regression-share-ccs-twins",
        CCS.emitters().get("getCurrentCCS#") == CCS.emitters().get("getCCSOf#"),
        "CCS rows no longer share one emitter");
    check("regression-share-ccs-distinct",
        CCS.emitters().get("getCurrentCCS#") != CCS.emitters().get("clearCCS#"),
        "CCS distinct rows collapsed");
  }

  // ---------------------------------------------------------- descriptor + budget probes

  /** Every plain emitter keeps its exact entry descriptor in the emitted bytes. */
  private static void regressionDescriptors() throws Throwable {
    Probe pNew = emitArrayNewProbe();
    check("regression-desc-array-new",
        countInvoke(pNew.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/HsArray", "newFilled")
            == 1,
        "HsArray.newFilled call drift");
    Probe pWrite = emitArrayWriteProbe();
    check("regression-desc-array-write",
        countInvoke(pWrite.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "write")
            == 1,
        "HsArray.write call drift");
    Probe pRead = emitArrayReadProbe("readArray#");
    check("regression-desc-array-read",
        countInvoke(pRead.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "read")
            == 1,
        "HsArray.read call drift");
    Probe pFreeze = emitArrayUnsafeFreezeProbe();
    check("regression-desc-array-unsafe-freeze",
        countInvoke(pFreeze.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray",
            "unsafeFreeze")
            == 1,
        "HsArray.unsafeFreeze call drift");
    Probe pFreezeSlice = emitArrayFreezeProbe("freezeArray#");
    check("regression-desc-array-freeze-slice",
        countInvoke(pFreezeSlice.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray",
            "freezeSlice")
            == 1,
        "HsArray.freezeSlice call drift");
    Probe pClone = emitArrayFreezeProbe("cloneMutableArray#");
    check("regression-desc-array-clone-slice",
        countInvoke(pClone.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "cloneSlice")
            == 1,
        "HsArray.cloneSlice call drift");
    Probe pCopy = emitArrayCopyProbe("copyMutableArray#");
    check("regression-desc-array-copy",
        countInvoke(pCopy.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "copyTo")
            == 1,
        "HsArray.copyTo call drift");
    Probe pCopyFrozen = emitArrayCopyProbe("copyArray#");
    check("regression-desc-array-copy-frozen",
        countInvoke(pCopyFrozen.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray",
            "copyTo")
            == 1,
        "HsArray.copyTo (frozen) call drift");
    Probe pCas = emitArrayCasProbe();
    check("regression-desc-array-cas",
        countInvoke(pCas.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray",
            "compareAndExchange")
            == 1,
        "HsArray.compareAndExchange call drift");
    Probe pSize = emitArraySizeProbe("sizeofArray#");
    check("regression-desc-array-sizeof",
        countInvoke(pSize.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "length")
            == 1,
        "HsArray.length call drift");
    Probe pGetSize = emitArraySizeProbe("getSizeofSmallMutableArray#");
    check("regression-desc-array-getsizeof",
        countInvoke(pGetSize.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "length")
            == 1,
        "HsArray.length (getSizeof) call drift");
    Probe pShrink = emitArrayShrinkProbe();
    check("regression-desc-array-shrink",
        countInvoke(pShrink.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "shrink")
            == 1,
        "HsArray.shrink call drift");
    Probe pIndex = emitArrayReadProbe("indexArray#");
    check("regression-desc-array-index",
        countInvoke(pIndex.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "read")
            == 1,
        "HsArray.read (index) call drift");
    Probe pBulk = emitBulkSetRangeProbe();
    check("regression-desc-bulk-setrange",
        countInvoke(pBulk.bytes(), "op", Opcode.INVOKEVIRTUAL, "ghcjvm/rts/Addr", "setRange")
            == 1,
        "Addr.setRange call drift");
    Probe pCurrent = emitCcsProbe("getCurrentCCS#");
    check("regression-desc-current-ccs",
        countInvoke(pCurrent.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/Addr", "nullAddr")
            == 1,
        "Addr.nullAddr call drift");
    Probe pOf = emitCcsProbe("getCCSOf#");
    check("regression-desc-of-ccs",
        countInvoke(pOf.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/Addr", "nullAddr") == 1,
        "Addr.nullAddr call drift");
    Probe pNewRegion = emitCompactNewProbe();
    check("regression-desc-compact-new",
        countInvoke(pNewRegion.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/CompactRegionOps",
            "newRegion")
            == 1,
        "CompactRegionOps.newRegion call drift");
    Probe pResize = emitCompactResizeProbe();
    check("regression-desc-compact-resize",
        countInvoke(pResize.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/CompactRegionOps",
            "resize")
            == 1,
        "CompactRegionOps.resize call drift");
    Probe pCompactSize = emitCompactSizeProbe();
    check("regression-desc-compact-size",
        countInvoke(pCompactSize.bytes(), "op", Opcode.INVOKESTATIC, "ghcjvm/rts/CompactRegionOps",
            "size")
            == 1,
        "CompactRegionOps.size call drift");
  }

  /** Every named emit method stays under the C2 inline budget. */
  private static void regressionMethodBudgets() {
    pinMethodBudget("AllocationCounterFamily", "emitSetCurrent");
    pinMethodBudget("AllocationCounterFamily", "emitSetOther");
    pinMethodBudget("AnnotateStackFamily", "emitAnnotate");
    pinMethodBudget("ApStackValFamily", "emitGetApStackVal");
    pinMethodBudget("BcoFamily", "emitNewBco");
    pinMethodBudget("BcoFamily", "emitMkApUpd0");
    pinMethodBudget("CatchStmFamily", "emitCatchStm");
    pinMethodBudget("CcsFamily", "emitClearCCS");
    pinMethodBudget("ContinuationFamily", "emitControl");
    pinMethodBudget("ContinuationFamily", "receiver");
    pinMethodBudget("ConcurrencyFamily", "emitYieldBlocking");
    pinMethodBudget("DelayFamily", "emitDelayBlocking");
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

  private static Probe emitArrayNewProbe() throws Throwable {
    return emitProbe("newArray#", ARRAY.emitters().get("newArray#"), new int[] {0, 2},
        new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, long.class, Object.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
  }

  private static Probe emitArrayWriteProbe() throws Throwable {
    return emitProbe("writeArray#", ARRAY.emitters().get("writeArray#"), new int[] {0, 1, 3},
        new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object),
        MethodType.methodType(void.class, Object.class, long.class, Object.class),
        CodeBuilder::return_);
  }

  private static Probe emitArrayReadProbe(String op) throws Throwable {
    return emitProbe(op, ARRAY.emitters().get(op), new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(Object.class, Object.class, long.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
  }

  private static Probe emitArrayUnsafeFreezeProbe() throws Throwable {
    return emitProbe("unsafeFreezeArray#", ARRAY.emitters().get("unsafeFreezeArray#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
  }

  private static Probe emitArrayFreezeProbe(String op) throws Throwable {
    return emitProbe(op, ARRAY.emitters().get(op), new int[] {0, 1, 3}, new int[] {5},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(Object.class, Object.class, long.class, long.class),
        cb -> {
          cb.aload(5);
          cb.areturn();
        });
  }

  private static Probe emitArrayCopyProbe(String op) throws Throwable {
    return emitProbe(op, ARRAY.emitters().get(op), new int[] {0, 1, 3, 4, 6}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, Object.class, long.class,
            long.class),
        CodeBuilder::return_);
  }

  private static Probe emitArrayCasProbe() throws Throwable {
    return emitProbe("casArray#", ARRAY.emitters().get("casArray#"), new int[] {0, 1, 3, 4},
        new int[] {5, 6},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class, long.class, Object.class, Object.class),
        cb -> {
          cb.aload(6);
          cb.areturn();
        });
  }

  private static Probe emitArraySizeProbe(String op) throws Throwable {
    return emitProbe(op, ARRAY.emitters().get(op), new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
  }

  private static Probe emitArrayShrinkProbe() throws Throwable {
    return emitProbe("shrinkSmallMutableArray#",
        ARRAY.emitters().get("shrinkSmallMutableArray#"), new int[] {0, 1}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class), CodeBuilder::return_);
  }

  private static Probe emitBulkSetRangeProbe() throws Throwable {
    // Descriptor scan only: Addr spans need FFM-mapped memory, so the linked
    // probe is verified but never executed.
    return emitProbe("setAddrRange#", BULK.emitters().get("setAddrRange#"), new int[] {0, 1, 3},
        new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, long.class),
        CodeBuilder::return_);
  }

  private static Probe emitCcsProbe(String name) throws Throwable {
    return emitProbe(name, CCS.emitters().get(name), new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Addr"), ConstantDescs.CD_Object),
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

  /** Every executed plain emitter round-trips exact values through the linked probe. */
  private static void positivePlainEmitters() throws Throwable {
    Probe pNew = emitArrayNewProbe();
    pinProbeBudget("array-new", pNew.bytes());
    Object arr = pNew.handle().invoke(4L, new Object());
    check("positive-array-new", arr != null, "newArray# returned null");
    Probe pWrite = emitArrayWriteProbe();
    pinProbeBudget("array-write", pWrite.bytes());
    String first = new String("first");
    pWrite.handle().invoke(arr, 0L, first);
    Probe pRead = emitArrayReadProbe("readArray#");
    pinProbeBudget("array-read", pRead.bytes());
    check("positive-array-write-read", pRead.handle().invoke(arr, 0L) == first,
        "readArray# did not echo the written reference");
    Probe pSize = emitArraySizeProbe("sizeofArray#");
    pinProbeBudget("array-sizeof", pSize.bytes());
    check("positive-array-sizeof", (long) pSize.handle().invoke(arr) == 4L, "sizeof drift");
    Probe pCopy = emitArrayCopyProbe("copyMutableArray#");
    pinProbeBudget("array-copy", pCopy.bytes());
    Object dst = pNew.handle().invoke(4L, new Object());
    pCopy.handle().invoke(arr, 0L, dst, 0L, 4L);
    check("positive-array-copy", pRead.handle().invoke(dst, 0L) == first,
        "copyMutableArray# did not copy the reference");
    Probe pCas = emitArrayCasProbe();
    pinProbeBudget("array-cas", pCas.bytes());
    String update = new String("update");
    check("positive-array-cas-hit", pCas.handle().invoke(arr, 0L, first, update) == update,
        "casArray# hit did not return the update");
    check("positive-array-cas-hit-stored", pRead.handle().invoke(arr, 0L) == update,
        "casArray# hit did not store the update");
    String other = new String("other");
    String expect = new String("expect");
    pWrite.handle().invoke(arr, 1L, other);
    check("positive-array-cas-miss", pCas.handle().invoke(arr, 1L, expect, update) == other,
        "casArray# miss did not return the stored value");
    Probe pShrink = emitArrayShrinkProbe();
    pinProbeBudget("array-shrink", pShrink.bytes());
    pShrink.handle().invoke(arr, 3L);
    check("positive-array-shrink", (long) pSize.handle().invoke(arr) == 3L, "shrink drift");
    Probe pFrozen = emitArrayFreezeProbe("freezeArray#");
    pinProbeBudget("array-freeze", pFrozen.bytes());
    Object frozen = pFrozen.handle().invoke(arr, 0L, 3L);
    check("positive-array-freeze-read", pRead.handle().invoke(frozen, 0L) == update,
        "freezeArray# slice did not preserve the reference");
    Probe pIndex = emitArrayReadProbe("indexArray#");
    pinProbeBudget("array-index", pIndex.bytes());
    check("positive-array-index", pIndex.handle().invoke(frozen, 0L) == update,
        "indexArray# did not read the frozen reference");
    Probe pBulk = emitBulkSetRangeProbe();
    pinProbeBudget("bulk-setrange", pBulk.bytes());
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
    Probe pNewRegion = emitCompactNewProbe();
    pinProbeBudget("compact-new", pNewRegion.bytes());
    Object region = pNewRegion.handle().invoke(64L, new Object());
    check("positive-compact-new-region", region != null, "compactNew# returned null");
    Probe pCompactSize = emitCompactSizeProbe();
    pinProbeBudget("compact-size", pCompactSize.bytes());
    long before = (long) pCompactSize.handle().invoke(region);
    check("positive-compact-size-initial", before > 0, "compactSize# not positive: " + before);
    Probe pResize = emitCompactResizeProbe();
    pinProbeBudget("compact-resize", pResize.bytes());
    pResize.handle().invoke(region, 64L);
    long after = (long) pCompactSize.handle().invoke(region);
    check("positive-compact-resize-grows", after > before,
        "resize did not grow capacity: " + before + " -> " + after);
    long again = (long) pCompactSize.handle().invoke(region);
    check("positive-compact-size-stable", again == after,
        "size not stable: " + after + " vs " + again);
  }

  // ---------------------------------------------------------- negative (-)

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    Doc doc = new Doc("closure-b3-test", name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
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
    expectOwnedRefusal("negative-refuses-setThreadAllocationCounter",
        ALLOCATION.emitters().get("setThreadAllocationCounter#"),
        "allocationcounter setThreadAllocationCounter# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-setOtherThreadAllocationCounter",
        ALLOCATION.emitters().get("setOtherThreadAllocationCounter#"),
        "allocationcounter setOtherThreadAllocationCounter# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-annotateStack",
        ANNOTATE.emitters().get("annotateStack#"), "annotateStack# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-getApStackVal", APSTACK.emitters().get("getApStackVal#"),
        "apstackval getApStackVal# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-newBCO", BCO.emitters().get("newBCO#"),
        "bco newBCO# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-mkApUpd0", BCO.emitters().get("mkApUpd0#"),
        "bco mkApUpd0# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-catchSTM", CATCHSTM.emitters().get("catchSTM#"),
        "catchSTM# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-clearCCS", CCS.emitters().get("clearCCS#"),
        "clearCCS# must be emitted by Codegen");
    for (String op : List.of("compactContains#", "compactContainsAny#", "compactGetFirstBlock#",
        "compactGetNextBlock#", "compactAllocateBlock#", "compactFixupPointers#", "compactAdd#",
        "compactAddWithSharing#")) {
      expectOwnedRefusal("negative-refuses-" + op.replace("#", ""), COMPACT.emitters().get(op),
          "compactregion " + op + " must be emitted by Codegen");
    }
    expectOwnedRefusal("negative-refuses-yield", CONCURRENCY.emitters().get("yield#"),
        "blocking yield primop must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-control0", CONTINUATION.emitters().get("control0#"),
        "control0# must be emitted by Codegen");
    expectOwnedRefusal("negative-refuses-delay", DELAY.emitters().get("delay#"),
        "blocking delay primop must be emitted by Codegen");
    expectFailure("negative-arity-setThreadAllocationCounter",
        ALLOCATION.handlers().get("setThreadAllocationCounter#"), "setThreadAllocationCounter#",
        "setThreadAllocationCounter# expects one argument and the state token");
    expectFailure("negative-arity-setOtherThreadAllocationCounter",
        ALLOCATION.handlers().get("setOtherThreadAllocationCounter#"),
        "setOtherThreadAllocationCounter#",
        "setOtherThreadAllocationCounter# expects two arguments and the state token");
    expectFailure("negative-arity-annotateStack", ANNOTATE.handlers().get("annotateStack#"),
        "annotateStack#", "annotateStack# expects annotation, action, and State# arguments");
    expectFailure("negative-arity-getApStackVal", APSTACK.handlers().get("getApStackVal#"),
        "getApStackVal#", "getApStackVal# expects two arguments");
    expectFailure("negative-arity-newBCO", BCO.handlers().get("newBCO#"), "newBCO#",
        "newBCO# expects instrs, literals, ptrs, arity, bitmap and State#");
    expectFailure("negative-arity-mkApUpd0", BCO.handlers().get("mkApUpd0#"), "mkApUpd0#",
        "mkApUpd0# expects one argument");
    expectFailure("negative-arity-catchSTM", CATCHSTM.handlers().get("catchSTM#"), "catchSTM#",
        "catchSTM# expects action, handler, and State# arguments");
    expectFailure("negative-arity-clearCCS", CCS.handlers().get("clearCCS#"), "clearCCS#",
        "clearCCS# expects two arguments and one non-void result");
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
    expectFailure("negative-arity-yield", CONCURRENCY.handlers().get("yield#"), "yield#",
        "yield# expects a State# argument");
    expectFailure("negative-arity-control0", CONTINUATION.handlers().get("control0#"), "control0#",
        "control0# expects three logical arguments");
    expectFailure("negative-arity-delay", DELAY.handlers().get("delay#"), "delay#",
        "delay# expects Int# and State# arguments");
    boolean phantom = true;
    for (PrimopFamilySpi fam : List.of(ALLOCATION, ANNOTATE, APSTACK, ARRAY, BCO, BULK, CATCHSTM,
        CCS, COMPACT, CONCURRENCY, CONTINUATION, DELAY)) {
      phantom &= fam.handlers().get("bogus#") == null && fam.emitters().get("bogus#") == null;
    }
    check("negative-phantom-unknown", phantom, "phantom primop resolved");
  }
}
