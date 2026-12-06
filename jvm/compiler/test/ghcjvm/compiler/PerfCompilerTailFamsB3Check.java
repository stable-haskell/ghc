// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_int;
import static java.lang.constant.ConstantDescs.CD_long;
import static java.lang.constant.ConstantDescs.CD_void;

import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArrayOps;
import ghcjvm.rts.HsArray;
import ghcjvm.rts.NativeSegment;
import ghcjvm.rts.StablePtrOps;
import ghcjvm.rts.StableTable;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 (perf/compiler-tail-fams-b3): compiler primop-lowering family
 * optimization slice across the remaining untouched tail families ({@code
 * Codegen} and every other {@code *Family} untouched).
 *
 * <p>Three emission cleanups, all 100% general-purpose (keyed only on lane
 * shapes and slot identity; zero workload, symbol, module, or constant
 * recognition; zero new flags). See Note [B3 Compiler Tail Fams Perf] on
 * {@code ArrayFamily}:
 *
 * <ul>
 *   <li>Hoisted descriptors: every {@code ClassDesc}/{@code
 *   MethodTypeDesc} is a class-load {@code static final}; duplicate shapes
 *   share one instance (the Array freeze/clone {@code
 *   (HsArray,int,int)->HsArray} slice, the StablePtr make/deRef {@code
 *   (Object)->Object} shape).
 *   <li>Table-driven duplicate shapes: the Array freeze/clone/thaw/read
 *   aliasing, the StablePtrCell four-lowering split ({@code emitBaRead} /
 *   {@code emitBaWrite} / {@code emitOffRead} / {@code emitOffWrite}), and
 *   the Bulk single-row spec loop each lower every duplicate row through
 *   exactly one shared emitter body.
 *   <li>Outlined cold refusals: the Tag arity/lane builders, the Ar6Gate
 *   count/name/spec/arity details, the six ClassLimits limit builders, and
 *   the Features FE-3 static-init diagnostics are built with {@code
 *   .concat(...)} (never {@code +}: zero {@code invokedynamic}
 *   string-concat in hot paths and checked helpers).
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the served registries are the shared statics
 *   (identity across instantiations), every family serves its exact
 *   primop key set (phantom primops resolve to {@code null}), the
 *   descriptors keep their exact owner/entry/type shape (emitted
 *   classfiles carry exactly one RTS edge per row; aliased shapes share
 *   the identical type symbol), the codegen-owned refusing emitters keep
 *   their exact texts, and every touched probe passes HotSpot load-time
 *   verification.
 *   <li>Positive ({@code +}): every touched executable emitter runs live:
 *   {@code newArray#}/{@code writeArray#}/{@code readArray#}/{@code
 *   sizeofArray#}/{@code casArray#} over a real {@code HsArray}, {@code
 *   setAddrRange#} over live native memory, {@code makeStableName#}/{@code
 *   stableNameToInt#} determinism/distinctness, {@code makeStablePtr#}/{@code
 *   deRefStablePtr#}/{@code eqStablePtr#} roundtrips, and {@code
 *   writeStablePtrArray#}/{@code readStablePtrArray#} over a real heap
 *   carrier (raw-words profile), all against independent Java oracles.
 *   <li>Negative ({@code -}): the codegen-owned refusing emitters throw,
 *   the Ar6Gate count/name/missing/arity details refuse with the exact
 *   new cold-builder texts, all six ClassLimits caps refuse with the
 *   exact new texts (under-cap passes), the FE-3 tables stay total, and
 *   phantom primops resolve to {@code null}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, refusal texts), not wall-clock ratios. No
 * workload, module, or constant recognition participates.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <compiler>:<rts>:<compiler-test>
 * ghcjvm.compiler.PerfCompilerTailFamsB3Check}.
 */
public final class PerfCompilerTailFamsB3Check {
  private PerfCompilerTailFamsB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;
  private static int probeCounter;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok tailfams-b3-" : "FAIL tailfams-b3-") + name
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
    cases = 0;
    try {
      regressionRegistries();
    } catch (Throwable t) {
      check("regression-registries runs", false, String.valueOf(t));
    }
    try {
      regressionDispatch();
    } catch (Throwable t) {
      check("regression-dispatch runs", false, String.valueOf(t));
    }
    try {
      regressionShapes();
    } catch (Throwable t) {
      check("regression-shapes runs", false, String.valueOf(t));
    }
    try {
      regressionRefusalContracts();
    } catch (Throwable t) {
      check("regression-refusals runs", false, String.valueOf(t));
    }
    try {
      positiveArray();
    } catch (Throwable t) {
      check("positive-array runs", false, String.valueOf(t));
    }
    try {
      positiveBulk();
    } catch (Throwable t) {
      check("positive-bulk runs", false, String.valueOf(t));
    }
    try {
      positiveStable();
    } catch (Throwable t) {
      check("positive-stable runs", false, String.valueOf(t));
    }
    try {
      positiveStableCell();
    } catch (Throwable t) {
      check("positive-stablecell runs", false, String.valueOf(t));
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("negative-refusals runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int bad = run();
    System.out.println("perf-compiler-tail-fams-b3-cases " + cases);
    if (bad != 0) {
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- registries

  private record Fam(String simple, PrimopFamilySpi freshA, PrimopFamilySpi freshB,
      Set<String> emitterKeys, boolean plain) {}

  private static Set<String> arrayKeys() {
    return Set.of("newArray#", "writeArray#", "readArray#",
        "newSmallArray#", "writeSmallArray#", "readSmallArray#",
        "unsafeFreezeArray#", "unsafeFreezeSmallArray#",
        "freezeArray#", "freezeSmallArray#",
        "copyMutableArray#", "copySmallMutableArray#",
        "copyArray#", "copySmallArray#",
        "cloneMutableArray#", "cloneSmallMutableArray#",
        "cloneArray#", "cloneSmallArray#",
        "thawArray#", "thawSmallArray#",
        "unsafeThawArray#", "unsafeThawSmallArray#",
        "casArray#", "casSmallArray#",
        "indexArray#", "indexSmallArray#",
        "sizeofArray#", "sizeofMutableArray#",
        "sizeofSmallArray#", "sizeofSmallMutableArray#",
        "getSizeofSmallMutableArray#", "shrinkSmallMutableArray#");
  }

  private static Set<String> stableCellKeys() {
    return Set.of("indexStablePtrArray#", "readStablePtrArray#",
        "indexWord8ArrayAsStablePtr#", "readWord8ArrayAsStablePtr#",
        "writeStablePtrArray#", "writeWord8ArrayAsStablePtr#",
        "indexStablePtrOffAddr#", "readStablePtrOffAddr#",
        "indexWord8OffAddrAsStablePtr#", "readWord8OffAddrAsStablePtr#",
        "writeStablePtrOffAddr#", "writeWord8OffAddrAsStablePtr#");
  }

  private static List<Fam> fams() {
    return List.of(
        new Fam("ArrayFamily", new ArrayFamily(), new ArrayFamily(),
            arrayKeys(), true),
        new Fam("BulkFamily", new BulkFamily(), new BulkFamily(),
            Set.of("setAddrRange#"), true),
        new Fam("ConcurrencyFamily", new ConcurrencyFamily(), new ConcurrencyFamily(),
            Set.of("yield#"), false),
        new Fam("StableNameFamily", new StableNameFamily(), new StableNameFamily(),
            Set.of("makeStableName#", "stableNameToInt#"), true),
        new Fam("StablePtrCellFamily", new StablePtrCellFamily(), new StablePtrCellFamily(),
            stableCellKeys(), true),
        new Fam("StablePtrFamily", new StablePtrFamily(), new StablePtrFamily(),
            Set.of("makeStablePtr#", "deRefStablePtr#", "eqStablePtr#"), true),
        new Fam("TagFamily", new TagFamily(), new TagFamily(),
            Set.of("dataToTagSmall#", "dataToTagLarge#"), false));
  }

  private static void regressionRegistries() {
    for (Fam fam : fams()) {
      boolean shared = fam.freshA().emitters() == fam.freshB().emitters()
          && fam.freshA().handlers() == fam.freshB().handlers()
          && fam.freshA().codegenOwned() == fam.freshB().codegenOwned()
          && fam.freshA().controlEffects() == fam.freshB().controlEffects();
      check("regression-registry-" + fam.simple(), shared,
          "registries not shared statics");
    }
  }

  private static void regressionDispatch() {
    for (Fam fam : fams()) {
      PrimopFamilySpi f = fam.freshA();
      boolean keys = f.emitters().keySet().equals(fam.emitterKeys());
      boolean owned = fam.plain()
          ? f.handlers().isEmpty() && f.codegenOwned().isEmpty()
              && f.controlEffects().isEmpty()
          : !f.handlers().isEmpty()
              && f.codegenOwned().equals(f.handlers().keySet());
      boolean phantom = f.emitters().get("bogusTailFamsPrimop#") == null
          && f.handlers().get("bogusTailFamsPrimop#") == null;
      check("regression-dispatch-" + fam.simple(), keys && owned && phantom,
          "keys=" + f.emitters().keySet() + " handlers=" + f.handlers().keySet());
    }
    boolean phantomEverywhere = true;
    for (Fam fam : fams()) {
      if (fam.freshA().emitters().get("bogusTailFamsPrimop#") != null) {
        phantomEverywhere = false;
      }
    }
    check("regression-phantom", phantomEverywhere, "phantom primop resolved");
  }
  // ------------------------------------------------------------- shapes

  /**
   * Physical-slot probes: int lanes ride the long word lane (the
   * ReadWord8Family precedent), so every int-lane parameter is {@code
   * long} here while the expected RTS edge keeps its exact {@code int}
   * descriptor.
   */
  private static byte[] probeLong(String tag, Primops.Emitter emitter, int[] args,
      int result, ClassDesc... params) {
    String cls = "ghcjvm.compiler.TailFamsB3Probe" + tag + (probeCounter++);
    return ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", MethodTypeDesc.of(CD_long, params),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              emitter.emit(cb, args, new int[] {result});
              cb.lload(result);
              cb.lreturn();
            }));
  }

  private static byte[] probeRef(String tag, Primops.Emitter emitter, int[] args,
      int result, ClassDesc... params) {
    String cls = "ghcjvm.compiler.TailFamsB3Probe" + tag + (probeCounter++);
    return ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", MethodTypeDesc.of(CD_Object, params),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              emitter.emit(cb, args, new int[] {result});
              cb.aload(result);
              cb.areturn();
            }));
  }

  /** casArray# carries two physical results (long witness + ref value). */
  private static byte[] probeCas(String tag, Primops.Emitter emitter, int[] args,
      int witness, ClassDesc... params) {
    String cls = "ghcjvm.compiler.TailFamsB3Probe" + tag + (probeCounter++);
    return ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", MethodTypeDesc.of(CD_long, params),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              // B3: the long witness occupies two physical slots, so the
              // reference result starts at witness + 2 (sibling cas probes
              // use {5, 7} for the same reason).
              emitter.emit(cb, args, new int[] {witness, witness + 2});
              cb.lload(witness);
              cb.lreturn();
            }));
  }

  private static byte[] probeVoid(String tag, Primops.Emitter emitter, int[] args,
      ClassDesc... params) {
    String cls = "ghcjvm.compiler.TailFamsB3Probe" + tag + (probeCounter++);
    return ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", MethodTypeDesc.of(CD_void, params),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              emitter.emit(cb, args, new int[0]);
              cb.return_();
            }));
  }

  private static List<InvokeInstruction> calls(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream()).flatMap(b -> b.elementStream())
        .filter(e -> e instanceof Instruction).map(e -> (Instruction) e)
        .filter(InvokeInstruction.class::isInstance)
        .map(InvokeInstruction.class::cast).toList();
  }

  private static MethodHandle link(String tag, byte[] bytes, MethodType type)
      throws Throwable {
    List<?> errors = ClassFile.of().verify(bytes);
    check("regression-verify-" + tag, errors.isEmpty(), String.valueOf(errors));
    Class<?> hidden = MethodHandles.lookup().defineHiddenClass(bytes, true).lookupClass();
    return MethodHandles.lookup().findStatic(hidden, "op", type);
  }

  private static Primops.Emitter emitter(String op) {
    for (Fam fam : fams()) {
      Primops.Emitter e = fam.freshA().emitters().get(op);
      if (e != null) {
        return e;
      }
    }
    return null;
  }

  private static void checkSingleEdge(String label, byte[] bytes, Opcode opcode,
      String owner, String name, MethodTypeDesc desc) {
    List<?> errors = ClassFile.of().verify(bytes);
    check("regression-verify-" + label, errors.isEmpty(), String.valueOf(errors));
    List<InvokeInstruction> found = calls(bytes);
    boolean ok = found.size() == 1
        && found.get(0).opcode() == opcode
        && found.get(0).method().owner().asInternalName().equals(owner)
        && found.get(0).method().name().stringValue().equals(name)
        && found.get(0).typeSymbol().equals(desc);
    check("regression-shape-" + label, ok, String.valueOf(found));
  }

  /**
   * B3: int-lane emitters narrow {@code long} to {@code int} through the
   * shared {@code Math.toIntExact} helper (and {@code casArray#} additionally
   * resolves both link holders), so their probes carry several invokes.
   * This pins the one RTS edge exactly (sibling-desc convention) instead of
   * demanding a single total invoke.
   */
  private static void checkRtsEdge(String label, byte[] bytes, Opcode opcode,
      String owner, String name, MethodTypeDesc desc) {
    List<?> errors = ClassFile.of().verify(bytes);
    check("regression-verify-" + label, errors.isEmpty(), String.valueOf(errors));
    long matching = calls(bytes).stream()
        .filter(i -> i.opcode() == opcode
            && i.method().owner().asInternalName().equals(owner)
            && i.method().name().stringValue().equals(name)
            && i.typeSymbol().equals(desc))
        .count();
    check("regression-shape-" + label, matching == 1,
        "matching=" + matching + " owner=" + owner + " name=" + name);
  }

  private static MethodTypeDesc singleEdgeType(byte[] bytes) {
    List<InvokeInstruction> found = calls(bytes);
    if (found.size() == 1) {
      return found.get(0).typeSymbol();
    }
    return MethodTypeDesc.of(CD_void);
  }

  private static void regressionShapes() {
    ClassDesc cdAddr = ClassDesc.of("ghcjvm.rts.Addr");
    ClassDesc cdHsArray = ClassDesc.of("ghcjvm.rts.HsArray");
    // newArray#: Int# -> a -> MutableArray# (int lane rides long).
    checkRtsEdge("newarray",
        probeRef("ShapeNewArray", emitter("newArray#"), new int[] {0, 2}, 3,
            CD_long, CD_Object),
        Opcode.INVOKESTATIC, "ghcjvm/rts/HsArray", "newFilled",
        MethodTypeDesc.of(cdHsArray, CD_int, CD_Object));
    // readArray#: MutableArray# -> Int# -> a.
    checkRtsEdge("readarray",
        probeRef("ShapeReadArray", emitter("readArray#"), new int[] {0, 1}, 3,
            CD_Object, CD_long),
        Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "read",
        MethodTypeDesc.of(CD_Object, CD_int));
    // casArray#: MutableArray# -> Int# -> a -> a -> (# Int#, a #).
    checkRtsEdge("casarray",
        probeCas("ShapeCasArray", emitter("casArray#"), new int[] {0, 1, 3, 4}, 5,
            CD_Object, CD_long, CD_Object, CD_Object),
        Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "compareAndExchange",
        MethodTypeDesc.of(CD_Object, CD_int, CD_Object, CD_Object));
    // sizeofArray#: Array# -> Int# (result rides long).
    checkSingleEdge("sizeofarray",
        probeLong("ShapeSizeofArray", emitter("sizeofArray#"), new int[] {0}, 1,
            CD_Object),
        Opcode.INVOKEVIRTUAL, "ghcjvm/rts/HsArray", "length",
        MethodTypeDesc.of(CD_int));
    // setAddrRange#: Addr# -> Int# -> Int# -> State# (state-only void row).
    checkSingleEdge("setrange",
        probeVoid("ShapeSetRange", emitter("setAddrRange#"), new int[] {0, 1, 3},
            CD_Object, CD_long, CD_long),
        Opcode.INVOKEVIRTUAL, "ghcjvm/rts/Addr", "setRange",
        MethodTypeDesc.of(CD_void, CD_long, CD_long));
    // makeStableName#: a -> StableName#; stableNameToInt#: StableName# -> Int#.
    checkSingleEdge("makestablename",
        probeRef("ShapeMakeStableName", emitter("makeStableName#"), new int[] {0}, 1,
            CD_Object),
        Opcode.INVOKESTATIC, "ghcjvm/rts/StableTable", "makeStableName",
        MethodTypeDesc.of(CD_Object, CD_Object));
    checkSingleEdge("stablenametoint",
        probeLong("ShapeStableNameToInt", emitter("stableNameToInt#"), new int[] {0}, 1,
            CD_Object),
        Opcode.INVOKESTATIC, "ghcjvm/rts/StableTable", "stableNameToInt",
        MethodTypeDesc.of(CD_long, CD_Object));
    // makeStablePtr# / deRefStablePtr#: a -> StablePtr# / StablePtr# -> a.
    checkSingleEdge("makestableptr",
        probeRef("ShapeMakeStablePtr", emitter("makeStablePtr#"), new int[] {0}, 1,
            CD_Object),
        Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrOps", "make",
        MethodTypeDesc.of(CD_Object, CD_Object));
    checkSingleEdge("derefstableptr",
        probeRef("ShapeDeRefStablePtr", emitter("deRefStablePtr#"), new int[] {0}, 1,
            CD_Object),
        Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrOps", "deRef",
        MethodTypeDesc.of(CD_Object, CD_Object));
    // eqStablePtr#: StablePtr# -> StablePtr# -> Int#.
    checkSingleEdge("eqstableptr",
        probeLong("ShapeEqStablePtr", emitter("eqStablePtr#"), new int[] {0, 1}, 2,
            CD_Object, CD_Object),
        Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrOps", "equal",
        MethodTypeDesc.of(CD_long, CD_Object, CD_Object));
    // readStablePtrArray# / indexStablePtrArray#: carrier -> Int# -> StablePtr#.
    checkSingleEdge("readstableptrcell",
        probeRef("ShapeReadCell", emitter("readStablePtrArray#"), new int[] {0, 1}, 3,
            CD_Object, CD_long),
        Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "readStablePtrArray",
        MethodTypeDesc.of(CD_Object, CD_Object, CD_long));
    checkSingleEdge("indexstableptrcell",
        probeRef("ShapeIndexCell", emitter("indexStablePtrArray#"), new int[] {0, 1}, 3,
            CD_Object, CD_long),
        Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "indexStablePtrArray",
        MethodTypeDesc.of(CD_Object, CD_Object, CD_long));
    // readStablePtrOffAddr#: Addr# -> Int# -> StablePtr# (base checkcast).
    checkSingleEdge("readoffcell",
        probeRef("ShapeReadOffCell", emitter("readStablePtrOffAddr#"), new int[] {0, 1}, 3,
            CD_Object, CD_long),
        Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "readStablePtrOffAddr",
        MethodTypeDesc.of(CD_Object, cdAddr, CD_long));
    // writeStablePtrArray#: carrier -> Int# -> StablePtr# -> State# (void row).
    checkSingleEdge("writecell",
        probeVoid("ShapeWriteCell", emitter("writeStablePtrArray#"), new int[] {0, 1, 3},
            CD_Object, CD_long, CD_Object),
        Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "writeStablePtrArray",
        MethodTypeDesc.of(CD_void, CD_Object, CD_long, CD_Object));
    // writeStablePtrOffAddr#: Addr# -> Int# -> StablePtr# -> State# (void row).
    checkSingleEdge("writeoffcell",
        probeVoid("ShapeWriteOffCell", emitter("writeStablePtrOffAddr#"),
            new int[] {0, 1, 3}, CD_Object, CD_long, CD_Object),
        Opcode.INVOKESTATIC, "ghcjvm/rts/StablePtrCells", "writeStablePtrOffAddr",
        MethodTypeDesc.of(CD_void, cdAddr, CD_long, CD_Object));
    // B3 aliased shapes share the identical emitted type symbol:
    // freeze vs clone slice, make vs deRef, Ba reads, Ba writes.
    MethodTypeDesc freezeTy = singleEdgeType(
        probeRef("AliasFreeze", emitter("freezeArray#"), new int[] {0, 1, 3}, 5,
            CD_Object, CD_long, CD_long));
    MethodTypeDesc cloneTy = singleEdgeType(
        probeRef("AliasClone", emitter("cloneMutableArray#"), new int[] {0, 1, 3}, 5,
            CD_Object, CD_long, CD_long));
    check("regression-shape-alias-freeze-clone", freezeTy.equals(cloneTy),
        "freeze=" + freezeTy + " clone=" + cloneTy);
    MethodTypeDesc makeTy = singleEdgeType(
        probeRef("AliasMake", emitter("makeStablePtr#"), new int[] {0}, 1, CD_Object));
    MethodTypeDesc derefTy = singleEdgeType(
        probeRef("AliasDeRef", emitter("deRefStablePtr#"), new int[] {0}, 1, CD_Object));
    check("regression-shape-alias-make-deref", makeTy.equals(derefTy),
        "make=" + makeTy + " deref=" + derefTy);
    MethodTypeDesc indexTy = singleEdgeType(
        probeRef("AliasIndex", emitter("indexStablePtrArray#"), new int[] {0, 1}, 3,
            CD_Object, CD_long));
    MethodTypeDesc word8Ty = singleEdgeType(
        probeRef("AliasWord8", emitter("readWord8ArrayAsStablePtr#"), new int[] {0, 1}, 3,
            CD_Object, CD_long));
    check("regression-shape-alias-bareads", indexTy.equals(word8Ty),
        "index=" + indexTy + " word8=" + word8Ty);
    MethodTypeDesc writeTy = singleEdgeType(
        probeVoid("AliasWrite", emitter("writeStablePtrArray#"), new int[] {0, 1, 3},
            CD_Object, CD_long, CD_Object));
    MethodTypeDesc write8Ty = singleEdgeType(
        probeVoid("AliasWrite8", emitter("writeWord8ArrayAsStablePtr#"),
            new int[] {0, 1, 3}, CD_Object, CD_long, CD_Object));
    check("regression-shape-alias-bawrites", writeTy.equals(write8Ty),
        "write=" + writeTy + " write8=" + write8Ty);
    // The codegen-owned refusing emitters keep their exact texts.
    expectThrow("regression-refusal-yield", "yield#",
        "blocking yield primop must be emitted by Codegen");
    expectThrow("regression-refusal-datatagsmall", "dataToTagSmall#",
        "dataToTag primop must be emitted by Codegen");
    expectThrow("regression-refusal-datataglarge", "dataToTagLarge#",
        "dataToTag primop must be emitted by Codegen");
    // Keep the imported RTS owners referenced so descriptor drift is
    // caught at compile time as well as at the edge assertions above.
    check("regression-rts-owners-linked",
        HsArray.class.getName().equals("ghcjvm.rts.HsArray")
            && Addr.class.getName().equals("ghcjvm.rts.Addr")
            && NativeSegment.class.getName().equals("ghcjvm.rts.NativeSegment")
            && StableTable.class.getName().equals("ghcjvm.rts.StableTable")
            && StablePtrOps.class.getName().equals("ghcjvm.rts.StablePtrOps")
            && ByteArrayOps.class.getName().equals("ghcjvm.rts.ByteArrayOps")
            && cdHsArray.equals(ClassDesc.of("ghcjvm.rts.HsArray"))
            && cdAddr.equals(ClassDesc.of("ghcjvm.rts.Addr")),
        "rts owner drift");
  }

  private static void expectThrow(String label, String op, String wantMessage) {
    Primops.Emitter emitter = null;
    for (Fam fam : fams()) {
      Primops.Emitter e = fam.freshA().emitters().get(op);
      if (e != null) {
        emitter = e;
      }
    }
    String got = null;
    try {
      if (emitter != null) {
        emitter.emit(null, new int[0], new int[0]);
      }
    } catch (IllegalStateException e) {
      got = e.getMessage();
    } catch (Throwable t) {
      got = "wrong: " + t;
    }
    check(label, wantMessage.equals(got), String.valueOf(got));
  }
  // ---------------------------------------------------------- contracts

  private static String failureText(Throwable t) {
    return t == null ? null : String.valueOf(t.getMessage());
  }

  private static void regressionRefusalContracts() {
    // Ar6Gate: exact gate (agreeing sides pass silent).
    List<String> clean = Ar6Gate.failures(
        List.of("a#", "b#"), List.of("a#", "b#"),
        Map.of("a#", new int[] {1, 1}, "b#", new int[] {2, 1}),
        Map.of("a#", new int[] {1, 1}, "b#", new int[] {2, 1}));
    check("regression-ar6gate-clean", clean.isEmpty(), String.valueOf(clean));
    List<String> dirty = Ar6Gate.failures(
        List.of("a#"), List.of("a#", "b#"),
        Map.of("a#", new int[] {1, 1}),
        Map.of("a#", new int[] {1, 2}, "b#", new int[] {1, 1}));
    check("regression-ar6gate-count",
        dirty.size() == 4
            && dirty.get(0).equals("count file=1 primops=2 specs=1")
            && dirty.get(1).equals("names only-file=[] only-primops=[b#]")
            && dirty.get(2).equals("a#: arity/results mismatch")
            && dirty.get(3).equals("b#: missing from implemented-specs.tsv"),
        String.valueOf(dirty));
    List<String> missing = Ar6Gate.failures(
        List.of("a#", "z#"), List.of("a#", "z#"),
        Map.of("a#", new int[] {1, 1}),
        Map.of("a#", new int[] {1, 1}, "z#", new int[] {1, 1}));
    check("regression-ar6gate-missing",
        missing.size() == 3
            && missing.get(0).equals("count file=2 primops=2 specs=1")
            && missing.get(1).equals("specs-keys")
            && missing.get(2).equals("z#: missing from implemented-specs.tsv"),
        String.valueOf(missing));
    // ClassLimits: under-cap passes silent, over-cap refuses with the
    // exact cold-builder text (byte-identical contract).
    try {
      ClassLimits.requireMethodCode("m", ClassLimits.METHOD_CODE_MAX);
      ClassLimits.requirePool("m", ClassLimits.POOL_MAX);
      ClassLimits.requireMethodCount("m", ClassLimits.METHODS_COUNT_MAX);
      ClassLimits.requireShardEstimate("m", "run", 1, 10);
      ClassLimits.requireShardCode("m", "initInfos$0", ClassLimits.SHARD_CODE_MAX);
      ClassLimits.requireStage1Footprint("m", 1, 1);
      check("regression-limits-pass", true, "");
    } catch (Codegen.Failure e) {
      check("regression-limits-pass", false, failureText(e));
    }
    check("regression-limits-shards",
        ClassLimits.shardCount(0, 250) == 1
            && ClassLimits.shardCount(250, 250) == 1
            && ClassLimits.shardCount(251, 250) == 2,
        "shard math drift");
    String methodCode = null;
    try {
      ClassLimits.requireMethodCode("m", 65536);
    } catch (Codegen.Failure e) {
      methodCode = failureText(e);
    }
    check("regression-limits-methodcode",
        "m: method code length 65536 exceeds METHOD_CODE_MAX=65535".equals(methodCode),
        String.valueOf(methodCode));
    String nullOwner = null;
    try {
      ClassLimits.requireMethodCode(null, 70000);
    } catch (Codegen.Failure e) {
      nullOwner = failureText(e);
    }
    check("regression-limits-nullowner",
        "<module>: method code length 70000 exceeds METHOD_CODE_MAX=65535".equals(nullOwner),
        String.valueOf(nullOwner));
    String pool = null;
    try {
      ClassLimits.requirePool("m", 65536);
    } catch (Codegen.Failure e) {
      pool = failureText(e);
    }
    check("regression-limits-pool",
        "m: constant pool size 65536 exceeds POOL_MAX=65535".equals(pool),
        String.valueOf(pool));
    String methodCount = null;
    try {
      ClassLimits.requireMethodCount("m", 65536);
    } catch (Codegen.Failure e) {
      methodCount = failureText(e);
    }
    check("regression-limits-methodcount",
        "m: method count 65536 exceeds METHODS_COUNT_MAX=65535".equals(methodCount),
        String.valueOf(methodCount));
    String shardEst = null;
    try {
      ClassLimits.requireShardEstimate("m", "run", 7000, 10);
    } catch (Codegen.Failure e) {
      shardEst = failureText(e);
    }
    check("regression-limits-shardest",
        "m: run worst-case estimate 70064 bytes (7000 entries at 10 B/entry)"
            .concat(" exceeds METHOD_CODE_MAX=65535").equals(shardEst),
        String.valueOf(shardEst));
    String shardCode = null;
    try {
      ClassLimits.requireShardCode("m", "initInfos$1", 60001);
    } catch (Codegen.Failure e) {
      shardCode = failureText(e);
    }
    check("regression-limits-shardcode",
        "m: shard method initInfos$1 code length 60001 exceeds SHARD_CODE_MAX=60000"
            .equals(shardCode),
        String.valueOf(shardCode));
    String stagePool = null;
    try {
      ClassLimits.requireStage1Footprint("m", 60001, 1);
    } catch (Codegen.Failure e) {
      stagePool = failureText(e);
    }
    check("regression-limits-stagepool",
        "m: constant pool size 60001 exceeds POOL_SAFE=60000"
            .concat(" (Stage 2: shard classes under ADR 0012 section 1)").equals(stagePool),
        String.valueOf(stagePool));
    String stageMethods = null;
    try {
      ClassLimits.requireStage1Footprint("m", 1, 60001);
    } catch (Codegen.Failure e) {
      stageMethods = failureText(e);
    }
    check("regression-limits-stagemethods",
        "m: method count 60001 exceeds METHODS_SAFE=60000"
            .concat(" (Stage 2: shard classes under ADR 0012 section 1)").equals(stageMethods),
        String.valueOf(stageMethods));
    // Features: the FE-3 tables stay total and closed.
    check("regression-features-tables",
        Features.KNOWN.size() == 7
            && Features.SUPPORTED.equals(Set.of("vec"))
            && Features.UNSUPPORTED_CONSTRUCT.size() == 6
            && !Features.UNSUPPORTED_CONSTRUCT.containsKey("vec")
            && "number literal of type bignat".equals(
                Features.UNSUPPORTED_CONSTRUCT.get("bignat"))
            && "foreign operation or label literal".equals(
                Features.UNSUPPORTED_CONSTRUCT.get("ffi"))
            && Features.isKnown("ffi") && !Features.isKnown("bogus-feature")
            && Features.isSupported("vec") && !Features.isSupported("ffi"),
        Features.UNSUPPORTED_CONSTRUCT.toString());
    check("regression-features-unsupported",
        Features.unsupportedDeclared(List.of("ffi", "vec", "ticks"))
            .equals(List.of("ffi", "ticks"))
            && Features.unsupportedDeclared(List.of("vec")).isEmpty(),
        String.valueOf(Features.unsupportedDeclared(List.of("ffi", "vec", "ticks"))));
    check("regression-features-knownlist",
        Features.KNOWN_LIST.equals(
            List.of("bignat", "ffi", "prim-call", "profiling", "rubbish", "ticks", "vec")),
        String.valueOf(Features.KNOWN_LIST));
  }

  // ------------------------------------------------------------ positive

  private static void positiveArray() throws Throwable {
    MethodHandle newArr = link("arraylive-new",
        probeRef("LiveNewArray", emitter("newArray#"), new int[] {0, 2}, 3,
            CD_long, CD_Object),
        MethodType.methodType(Object.class, long.class, Object.class));
    // B3: the probe declares an Object return (the emitter stores the
    // HsArray carrier into it), so link Object and narrow with a
    // checkcast-ing invoke rather than an exact HsArray lookup.
    HsArray arr = (HsArray) newArr.invoke(4L, (Object) "seed");
    check("positive-array-new", arr.length() == 4, "length " + arr.length());
    MethodHandle writeArr = link("arraylive-write",
        probeVoid("LiveWriteArray", emitter("writeArray#"), new int[] {0, 1, 3},
            CD_Object, CD_long, CD_Object),
        MethodType.methodType(void.class, Object.class, long.class, Object.class));
    writeArr.invokeExact((Object) arr, 1L, (Object) "w");
    MethodHandle readArr = link("arraylive-read",
        probeRef("LiveReadArray", emitter("readArray#"), new int[] {0, 1}, 3,
            CD_Object, CD_long),
        MethodType.methodType(Object.class, Object.class, long.class));
    Object got = readArr.invokeExact((Object) arr, 1L);
    check("positive-array-write-read", "w".equals(got), String.valueOf(got));
    MethodHandle sizeOf = link("arraylive-sizeof",
        probeLong("LiveSizeofArray", emitter("sizeofArray#"), new int[] {0}, 1,
            CD_Object),
        MethodType.methodType(long.class, Object.class));
    long n = (long) sizeOf.invokeExact((Object) arr);
    check("positive-array-sizeof", n == 4L, "sizeof " + n);
    MethodHandle cas = link("arraylive-cas",
        probeCas("LiveCasArray", emitter("casArray#"), new int[] {0, 1, 3, 4}, 5,
            CD_Object, CD_long, CD_Object, CD_Object),
        MethodType.methodType(long.class, Object.class, long.class,
            Object.class, Object.class));
    long win = (long) cas.invokeExact((Object) arr, 1L, (Object) "w", (Object) "w2");
    check("positive-array-cas-win", win == 0L, "witness " + win);
    Object after = readArr.invokeExact((Object) arr, 1L);
    check("positive-array-cas-store", "w2".equals(after), String.valueOf(after));
    long loss = (long) cas.invokeExact((Object) arr, 1L, (Object) "w", (Object) "w3");
    Object kept = readArr.invokeExact((Object) arr, 1L);
    check("positive-array-cas-loss",
        loss == 1L && "w2".equals(kept), "loss " + loss + " kept " + kept);
  }

  private static void positiveBulk() throws Throwable {
    MethodHandle setRange = link("bulklive-setrange",
        probeVoid("LiveSetRange", emitter("setAddrRange#"), new int[] {0, 1, 3},
            CD_Object, CD_long, CD_long),
        MethodType.methodType(void.class, Object.class, long.class, long.class));
    try (NativeSegment segment = new NativeSegment(8)) {
      for (int i = 0; i < 8; i++) {
        segment.setByte(i, (byte) 0);
      }
      setRange.invokeExact((Object) segment.addr(0), 8L, 0xABL);
      boolean filled = true;
      for (int i = 0; i < 8; i++) {
        if (segment.getByte(i) != (byte) 0xAB) {
          filled = false;
        }
      }
      check("positive-bulk-fill", filled, "fill mismatch");
      String oob = null;
      try {
        setRange.invokeExact((Object) segment.addr(0), -1L, 0L);
      } catch (IndexOutOfBoundsException e) {
        oob = "oob";
      }
      check("positive-bulk-neglen", "oob".equals(oob), String.valueOf(oob));
    }
  }

  private static void positiveStable() throws Throwable {
    MethodHandle makeName = link("stablelive-make",
        probeRef("LiveMakeStableName", emitter("makeStableName#"), new int[] {0}, 1,
            CD_Object),
        MethodType.methodType(Object.class, Object.class));
    MethodHandle toInt = link("stablelive-toint",
        probeLong("LiveStableNameToInt", emitter("stableNameToInt#"), new int[] {0}, 1,
            CD_Object),
        MethodType.methodType(long.class, Object.class));
    Object payload = "tailfams-b3-stable";
    Object name = makeName.invokeExact(payload);
    long id1 = (long) toInt.invokeExact(name);
    long id2 = (long) toInt.invokeExact(makeName.invokeExact(payload));
    check("positive-stablename-deterministic", id1 == id2, id1 + " vs " + id2);
    Object other = makeName.invokeExact((Object) "tailfams-b3-other");
    long id3 = (long) toInt.invokeExact(other);
    check("positive-stablename-distinct", id1 != id3, id1 + " vs " + id3);
    MethodHandle makePtr = link("stablelive-makeptr",
        probeRef("LiveMakeStablePtr", emitter("makeStablePtr#"), new int[] {0}, 1,
            CD_Object),
        MethodType.methodType(Object.class, Object.class));
    MethodHandle deRef = link("stablelive-deref",
        probeRef("LiveDeRefStablePtr", emitter("deRefStablePtr#"), new int[] {0}, 1,
            CD_Object),
        MethodType.methodType(Object.class, Object.class));
    MethodHandle eqPtr = link("stablelive-eq",
        probeLong("LiveEqStablePtr", emitter("eqStablePtr#"), new int[] {0, 1}, 2,
            CD_Object, CD_Object),
        MethodType.methodType(long.class, Object.class, Object.class));
    Object p = makePtr.invokeExact((Object) "tailfams-b3-ptr");
    check("positive-stableptr-deref", "tailfams-b3-ptr".equals(deRef.invokeExact(p)),
        "deref mismatch");
    check("positive-stableptr-self", (long) eqPtr.invokeExact(p, p) == 1L, "self eq");
    Object q = makePtr.invokeExact((Object) "tailfams-b3-ptr");
    check("positive-stableptr-distinct", (long) eqPtr.invokeExact(p, q) == 0L,
        "distinct ptrs compare equal");
    check("positive-stableptr-java-oracle",
        StablePtrOps.equal(p, p) == 1L && StablePtrOps.deRef(p).equals("tailfams-b3-ptr"),
        "java oracle drift");
  }

  private static void positiveStableCell() throws Throwable {
    String saved = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      Object carrier = ByteArrayOps.newByteArray(32);
      Object a = StablePtrOps.make("cell-a");
      Object b = StablePtrOps.make("cell-b");
      MethodHandle writeCell = link("cellelive-write",
          probeVoid("LiveWriteCell", emitter("writeStablePtrArray#"),
              new int[] {0, 1, 3}, CD_Object, CD_long, CD_Object),
          MethodType.methodType(void.class, Object.class, long.class, Object.class));
      MethodHandle readCell = link("cellelive-read",
          probeRef("LiveReadCell", emitter("readStablePtrArray#"), new int[] {0, 1}, 3,
              CD_Object, CD_long),
          MethodType.methodType(Object.class, Object.class, long.class));
      writeCell.invokeExact(carrier, 0L, a);
      Object back = readCell.invokeExact(carrier, 0L);
      check("positive-stablecell-write-read", back == a, "identity mismatch");
      writeCell.invokeExact(carrier, 1L, b);
      Object backB = readCell.invokeExact(carrier, 1L);
      Object backA = readCell.invokeExact(carrier, 0L);
      check("positive-stablecell-second", backB == b && backA == a, "cell clobber");
      MethodHandle eqPtr = link("cellelive-eq",
          probeLong("LiveCellEq", emitter("eqStablePtr#"), new int[] {0, 1}, 2,
              CD_Object, CD_Object),
          MethodType.methodType(long.class, Object.class, Object.class));
      check("positive-stablecell-eq",
          (long) eqPtr.invokeExact(back, a) == 1L
              && (long) eqPtr.invokeExact(back, b) == 0L,
          "cell eq mismatch");
    } finally {
      if (saved == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", saved);
      }
    }
  }

  // ------------------------------------------------------------ negative

  private static void negativeRefusals() {
    boolean tagSmall = false;
    try {
      emitter("dataToTagSmall#").emit(null, new int[0], new int[0]);
    } catch (IllegalStateException e) {
      tagSmall = "dataToTag primop must be emitted by Codegen".equals(e.getMessage());
    } catch (Throwable t) {
      tagSmall = false;
    }
    check("negative-datatag-small", tagSmall, "refusing emitter drift");
    boolean yield = false;
    try {
      emitter("yield#").emit(null, new int[0], new int[0]);
    } catch (IllegalStateException e) {
      yield = "blocking yield primop must be emitted by Codegen".equals(e.getMessage());
    } catch (Throwable t) {
      yield = false;
    }
    check("negative-yield", yield, "refusing emitter drift");
    boolean phantom = true;
    for (Fam fam : fams()) {
      if (fam.freshA().emitters().get("bogusTailFamsPrimop#") != null
          || fam.freshA().handlers().get("bogusTailFamsPrimop#") != null) {
        phantom = false;
      }
      if (!fam.plain() && !fam.freshA().codegenOwned().equals(
          fam.freshA().handlers().keySet())) {
        phantom = false;
      }
      if (fam.plain() && (!fam.freshA().handlers().isEmpty()
          || !fam.freshA().codegenOwned().isEmpty()
          || !fam.freshA().controlEffects().isEmpty())) {
        phantom = false;
      }
    }
    check("negative-plain-ownership", phantom, "ownership drift");
    boolean oob = false;
    try {
      ClassLimits.requireShardEstimate("m", "run", Integer.MAX_VALUE, 10);
    } catch (Codegen.Failure e) {
      oob = e.getMessage() != null
          && e.getMessage().contains("exceeds METHOD_CODE_MAX=65535");
    } catch (Throwable t) {
      oob = false;
    }
    check("negative-overflow-estimate", oob, "overflow estimate must refuse");
  }
}
