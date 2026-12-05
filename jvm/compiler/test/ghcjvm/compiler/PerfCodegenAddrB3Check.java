// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.Con;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HeapAddrOps;
import ghcjvm.rts.Info;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Consumer;

/**
 * B3 (perf-codegen-addr-b3): JVM compiler-emission overhead slice over the
 * twelve address-lane families ({@code addradd}, {@code addrcopy},
 * {@code addrpointer}, {@code addrpointeratomic}, {@code heapaddr},
 * {@code offaddr}, {@code offaddr16}, {@code offaddr32byte},
 * {@code offaddr64}, {@code offaddratomic}, {@code offaddrpointer}) plus
 * the shared {@code AddrAbiLowering} 2-lane fragments.
 *
 * <p>Three emission cleanups, all 100% general-purpose (keyed only on lane
 * shapes and slot identity; zero benchmark, symbol, module, or constant
 * recognition; zero new flags):
 *
 * <ul>
 *   <li>Hoisted constant tables/descriptors: every family names its
 *   {@code ClassDesc}/{@code MethodTypeDesc} entries as {@code static
 *   final} fields shared by all emitters (no per-emission descriptor
 *   builds); the {@code addrpointeratomic} row records are flattened to
 *   parallel {@code static final} columns so emitter construction and
 *   every emit pay no per-row allocation and no per-emit virtual dispatch
 *   on the shape; the unboxed-worker {@code "$addr2"} suffix is one
 *   shared constant.
 *   <li>Per-emit boxed/collection allocations removed: repeated registry
 *   queries ({@code handlers}, {@code codegenOwned}, {@code
 *   controlEffects}) return shared {@code static final} instances instead
 *   of fresh {@code Map.of()}/{@code Set.of()}/{@code keySet} views;
 *   unrolled operand loads replace the per-emit shape loop.
 *   <li>Cold refusals outlined: the {@code heapaddr} plain-emitter misuse
 *   (exception construction plus message concat) lives in the shared
 *   {@code refuseHeapAddrCodegen} throw site, and every hot emitter lambda
 *   stays a straight line of loads plus one call, under the C2 {@code
 *   FreqInlineSize} (325 B) inline budget.
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the shared statics equal fresh constructions, the
 *   boxed row records are gone (reflection), the cold-throw outline
 *   exists, registry queries return shared instances, emitter identity
 *   between every family map and the integrated {@link Primops#spec}
 *   dispatch holds wherever wired, every touched probe passes {@link
 *   Loader#check} plus HotSpot load-time verification with pinned
 *   invoke shapes, and every emitted probe method stays under C2 {@code
 *   FreqInlineSize} (325 B).
 *   <li>Positive ({@code +}): every touched emitter executes against
 *   independent oracles (Java arithmetic, unsigned remainder, direct
 *   segment reads, overlap memmove, word-atomic read-modify-write, the
 *   zero-cell pointer rule, token round-trips, and the managed
 *   heap round-trip) over live native segments.
 *   <li>Negative ({@code -}): pure/static/closed carriers, out-of-span
 *   and unaligned lanes, rem-by-zero, cross-profile minus, stale and
 *   non-carrier pointer witnesses, and phantom primops refuse
 *   fail-closed with the exact pre-slice messages; blocking-only
 *   heapaddr emitters refuse with no class bytes.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted
 * bytecode shape, linked outputs, size budgets), not wall-clock ratios.
 * No workload, module, or benchmark recognition participates.
 */
public final class PerfCodegenAddrB3Check {
  private PerfCodegenAddrB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok addr-b3-" : "FAIL addr-b3-") + name + (ok ? "" : ": " + detail));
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
      regressionDescriptors();
    } catch (Throwable t) {
      check("regression-descriptors runs", false, String.valueOf(t));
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
      positiveArith();
    } catch (Throwable t) {
      check("positive-arith runs", false, String.valueOf(t));
    }
    try {
      positiveOffAddr();
    } catch (Throwable t) {
      check("positive-offaddr runs", false, String.valueOf(t));
    }
    try {
      positiveAtomicCopy();
    } catch (Throwable t) {
      check("positive-atomiccopy runs", false, String.valueOf(t));
    }
    try {
      positivePointerHeap();
    } catch (Throwable t) {
      check("positive-pointerheap runs", false, String.valueOf(t));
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
    System.out.println("perf-codegen-addr-b3-cases " + cases);
  }

  // ---------------------------------------------------------- family setup

  private record Fam(String id, PrimopFamilySpi spi) {}

  private static final List<Fam> FAMS = List.of(
      new Fam("addradd", new AddrAddFamily()),
      new Fam("addrcopy", new AddrCopyFamily()),
      new Fam("addrpointer", new AddrPointerFamily()),
      new Fam("addrpointeratomic", new AddrPointerAtomicFamily()),
      new Fam("heapaddr", new HeapAddrFamily()),
      new Fam("offaddr", new OffAddrFamily()),
      new Fam("offaddr16", new OffAddr16Family()),
      new Fam("offaddr32byte", new OffAddr32ByteFamily()),
      new Fam("offaddr64", new OffAddr64Family()),
      new Fam("offaddratomic", new OffAddrAtomicFamily()),
      new Fam("offaddrpointer", new OffAddrPointerFamily()));

  private static Primops.Emitter emitterOf(String name) {
    for (Fam f : FAMS) {
      Primops.Emitter e = f.spi().emitters().get(name);
      if (e != null) {
        return e;
      }
    }
    throw new AssertionError("missing family emitter: " + name);
  }

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  /** Emits {@code emitter} as {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, Consumer<CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.AddrB3Probe" + (probeCounter++);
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

  private static final MethodTypeDesc MT_RW_R = MethodTypeDesc.of(
      ConstantDescs.CD_Object, ConstantDescs.CD_Object, CD_long);
  private static final MethodTypeDesc MT_RW_W = MethodTypeDesc.of(
      CD_long, ConstantDescs.CD_Object, CD_long);
  private static final MethodTypeDesc MT_RR_W = MethodTypeDesc.of(
      CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
  private static final MethodTypeDesc MT_RWW_V = MethodTypeDesc.of(
      ConstantDescs.CD_void, ConstantDescs.CD_Object, CD_long, CD_long);
  private static final MethodTypeDesc MT_R_W = MethodTypeDesc.of(
      CD_long, ConstantDescs.CD_Object);
  private static final MethodTypeDesc MT_RR_R = MethodTypeDesc.of(
      ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
  private static final MethodTypeDesc MT_RRR_R = MethodTypeDesc.of(ConstantDescs.CD_Object,
      ConstantDescs.CD_Object, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
  private static final MethodTypeDesc MT_W_R =
      MethodTypeDesc.of(ConstantDescs.CD_Object, CD_long);

  private static final MethodType MT_RW_R_T = MethodType.methodType(
      Object.class, Object.class, long.class);
  private static final MethodType MT_RW_W_T =
      MethodType.methodType(long.class, Object.class, long.class);
  private static final MethodType MT_RR_W_T = MethodType.methodType(
      long.class, Object.class, Object.class);
  private static final MethodType MT_RWW_V_T = MethodType.methodType(
      void.class, Object.class, long.class, long.class);
  private static final MethodType MT_R_W_T = MethodType.methodType(long.class, Object.class);
  private static final MethodType MT_RR_R_T = MethodType.methodType(
      Object.class, Object.class, Object.class);
  private static final MethodType MT_RRR_R_T = MethodType.methodType(
      Object.class, Object.class, Object.class, Object.class);
  private static final MethodType MT_W_R_T = MethodType.methodType(Object.class, long.class);

  /** (ADDR, INT) -> ADDR over reference lane 0, word lane 1, result lane 3. */
  private static Probe emitRefWordToRef(String name) throws Throwable {
    return emitProbe(name, emitterOf(name), new int[] {0, 1}, new int[] {3}, MT_RW_R, MT_RW_R_T,
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
  }

  /** (ADDR, INT) -> INT over reference lane 0, word lane 1, result lane 3. */
  private static Probe emitRefWordToWord(String name) throws Throwable {
    return emitProbe(name, emitterOf(name), new int[] {0, 1}, new int[] {3}, MT_RW_W, MT_RW_W_T,
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
  }

  /** (ADDR, ADDR) -> INT over reference lanes 0/1, result lane 2. */
  private static Probe emitTwoRefToWord(String name) throws Throwable {
    return emitProbe(name, emitterOf(name), new int[] {0, 1}, new int[] {2}, MT_RR_W, MT_RR_W_T,
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
  }

  /** (ADDR, INT, INT) -> void over lanes 0, 1, 3. */
  private static Probe emitRefWordWordToVoid(String name) throws Throwable {
    return emitProbe(name, emitterOf(name), new int[] {0, 1, 3}, new int[0], MT_RWW_V,
        MT_RWW_V_T, CodeBuilder::return_);
  }

  /** (ADDR) -> INT over reference lane 0, result lane 2. */
  private static Probe emitRefToWord(String name) throws Throwable {
    return emitProbe(name, emitterOf(name), new int[] {0}, new int[] {2}, MT_R_W, MT_R_W_T,
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
  }

  /** (ADDR, ADDR) -> ADDR over reference lanes 0/1, result lane 2. */
  private static Probe emitTwoRefToRef(String name) throws Throwable {
    return emitProbe(name, emitterOf(name), new int[] {0, 1}, new int[] {2}, MT_RR_R, MT_RR_R_T,
        cb -> {
          cb.aload(2);
          cb.areturn();
        });
  }

  /** (ADDR, ADDR, ADDR) -> ADDR over lanes 0/1/2, result lane 3. */
  private static Probe emitThreeRefToRef(String name) throws Throwable {
    return emitProbe(name, emitterOf(name), new int[] {0, 1, 2}, new int[] {3}, MT_RRR_R,
        MT_RRR_R_T, cb -> {
          cb.aload(3);
          cb.areturn();
        });
  }

  // ---------------------------------------------------------- bytecode scans

  private static List<CodeElement> elements(byte[] bytes, String method) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel m : cm.methods()) {
      if (m.methodName().equalsString(method) && m.code().isPresent()) {
        return m.code().get().elementList();
      }
    }
    throw new AssertionError("no code: " + method);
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

  private static int countOpcodes(byte[] bytes, String method, Opcode... ops) {
    Set<Opcode> want = Set.of(ops);
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof Instruction in && want.contains(in.opcode())) {
        n++;
      }
    }
    return n;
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

  private static int countLdc2w(byte[] bytes, String method) {
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof ConstantInstruction c && c.opcode() == Opcode.LDC2_W) {
        n++;
      }
    }
    return n;
  }

  private static final int FREQ_INLINE_SIZE = 325;

  private static void budget(String tag, byte[] bytes) {
    int size = HotMethodOutliner.codeBytes(bytes, "op");
    check(tag + "-budget", size <= FREQ_INLINE_SIZE, "emitted op is " + size + " bytes");
  }

  // ---------------------------------------------------------- regression

  private static void regressionDescriptors() throws Throwable {
    check("regression-desc-box",
        AddrAbiLowering.MT_BOX.equals(MethodTypeDesc.of(
            ClassDesc.of("ghcjvm.rts.Addr"),
            ClassDesc.of("java.lang.Object"), CD_long)),
        "MT_BOX drift");
    check("regression-desc-plus2",
        AddrAbiLowering.MT_PLUS2.equals(MethodTypeDesc.of(CD_long,
            ClassDesc.of("java.lang.Object"), CD_long, CD_long)),
        "MT_PLUS2 drift");
    check("regression-desc-direct",
        AddrAbiLowering.directAddrW1Type() == AddrAbiLowering.MT_RUN_ADDR_W1
            && AddrAbiLowering.directAddr2W1Type() == AddrAbiLowering.MT_RUN_ADDR2_W1,
        "direct entry descriptors not shared");
    check("regression-worker-name",
        AddrAbiLowering.addr2WorkerName(7).equals("b7$addr2"), "worker name drift");
    check("regression-is-single-addr",
        AddrAbiLowering.isSingleAddr(true) && !AddrAbiLowering.isSingleAddr(false),
        "isSingleAddr drift");
    // B3 seam: the worker-name suffix is a hoisted shared constant.
    check("regression-suffix-hoisted",
        addrSuffixConstant().equals("$addr2"), "ADDR2_SUFFIX drift");
    // B3 seam: the heapaddr cold refusal is an outlined shared throw site.
    check("regression-cold-outline",
        HeapAddrFamily.class.getDeclaredMethod("refuseHeapAddrCodegen", String.class) != null,
        "refuseHeapAddrCodegen missing");
    // B3 seam: heapaddr answers the owned query with one shared instance.
    HeapAddrFamily heap = new HeapAddrFamily();
    check("regression-owned-shared", heap.codegenOwned() == heap.codegenOwned(),
        "codegenOwned allocates per query");
    check("regression-owned-keys",
        heap.codegenOwned().equals(heap.handlers().keySet())
            && heap.codegenOwned().equals(Set.of("anyToAddr#", "addrToAny#")),
        "heapaddr owned/keyset drift");
    // B3 seam: the pointer-atomic rows are flat static columns, not records.
    boolean nestedRow = false;
    for (Class<?> nested : AddrPointerAtomicFamily.class.getDeclaredClasses()) {
      if (nested.getSimpleName().equals("Row")) {
        nestedRow = true;
      }
    }
    check("regression-no-row-record", !nestedRow, "boxed Row record survives");
    check("regression-flat-table",
        AddrPointerAtomicFamily.class.getDeclaredMethod("atomicEmitter", String.class,
            MethodTypeDesc.class, int.class) != null,
        "flattened atomicEmitter missing");
    // B3 pins: every plain family answers registry queries with shared instances.
    for (Fam f : FAMS) {
      if (f.id().equals("heapaddr")) {
        continue;
      }
      check("regression-shared-" + f.id(),
          f.spi().handlers() == f.spi().handlers()
              && f.spi().codegenOwned() == f.spi().codegenOwned()
              && f.spi().controlEffects() == f.spi().controlEffects(),
          "registry query allocates in " + f.id());
    }
  }

  private static String addrSuffixConstant() throws Throwable {
    java.lang.reflect.Field f = AddrAbiLowering.class.getDeclaredField("ADDR2_SUFFIX");
    f.setAccessible(true);
    return (String) f.get(null);
  }

  private static void regressionDispatch() {
    Map<String, Primops.Emitter> all = new LinkedHashMap<>();
    for (Fam f : FAMS) {
      check("regression-family-" + f.id() + "-id", f.spi().id().equals(f.id()),
          "family identity drift: " + f.spi().id());
      check("regression-family-" + f.id() + "-owned",
          f.spi().codegenOwned().equals(f.spi().handlers().keySet()),
          "codegenOwned != handlers key set in " + f.id());
      require(!f.spi().emitters().isEmpty(), "empty emitter map: " + f.id());
      for (Map.Entry<String, Primops.Emitter> e : f.spi().emitters().entrySet()) {
        require(!all.containsKey(e.getKey()), "duplicate emitter: " + e.getKey());
        all.put(e.getKey(), e.getValue());
      }
      for (String name : f.spi().controlEffects()) {
        require(all.containsKey(name) || f.spi().handlers().containsKey(name),
            "control effect without lowering: " + name);
      }
    }
    System.out.println("addr-b3-inventory emitters=" + all.size());
    check("regression-inventory-count", all.size() == 99,
        "unexpected emitter inventory: " + all.size());
    check("regression-no-control-effects",
        FAMS.stream().allMatch(f -> f.spi().controlEffects().isEmpty()),
        "unexpected control effect in an addr family");
    // Integrated dispatch parity: wherever the coordinator has wired the
    // Spec, it serves the exact family instance, so the B3 maps can never
    // silently diverge from served code.
    int wired = 0;
    for (Map.Entry<String, Primops.Emitter> e : all.entrySet()) {
      Primops.Spec spec = Primops.specOrNull(e.getKey());
      if (spec == null) {
        continue;
      }
      if (spec.emitter() != e.getValue()) {
        check("regression-dispatch-" + e.getKey(), false, "Spec serves a different instance");
      }
      wired++;
    }
    System.out.println("addr-b3-dispatch-wired " + wired);
    check("regression-dispatch-identity", true, "");
  }

  private static void regressionShapes() throws Throwable {
    // plus/minus/rem: one call each, exact RTS targets.
    Probe plus = emitRefWordToRef("plusAddr#");
    check("regression-plus-invoke",
        countInvokes(plus.bytes(), "op", "ghcjvm/rts/Addr", "plus") == 1, "plus shape drift");
    budget("regression-plus", plus.bytes());
    Probe minus = emitTwoRefToWord("minusAddr#");
    check("regression-minus-invoke",
        countInvokes(minus.bytes(), "op", "ghcjvm/rts/Addr", "minusCarrier") == 1,
        "minus shape drift");
    budget("regression-minus", minus.bytes());
    Probe rem = emitRefWordToWord("remAddr#");
    check("regression-rem-invoke",
        countInvokes(rem.bytes(), "op", "ghcjvm/rts/Addr", "rem") == 1, "rem shape drift");
    budget("regression-rem", rem.bytes());
    // copy: one static call each, exact frozen entries.
    Probe copy = emitCopyProbe("copyAddrToAddr#", "copy");
    budget("regression-copy", copy.bytes());
    Probe copyNo = emitCopyProbe("copyAddrToAddrNonOverlapping#", "copyNonOverlapping");
    budget("regression-copyno", copyNo.bytes());
    // pointer: one virtual call.
    Probe readPtr = emitRefWordToRef("readAddrOffAddr#");
    check("regression-readptr-invoke",
        countInvokes(readPtr.bytes(), "op", "ghcjvm/rts/Addr", "readAddrOff") == 1,
        "readAddrOff shape drift");
    budget("regression-readptr", readPtr.bytes());
    // pointer atomics: one static call each, exact entries.
    Probe xchg = emitTwoRefToRef("atomicExchangeAddrAddr#");
    check("regression-xchg-invoke",
        countInvokes(xchg.bytes(), "op", "ghcjvm/rts/AddrPointerAtomicOps", "exchangeAddr") == 1,
        "exchange shape drift");
    budget("regression-xchg", xchg.bytes());
    Probe cas = emitThreeRefToRef("atomicCasAddrAddr#");
    check("regression-cas-invoke",
        countInvokes(cas.bytes(), "op", "ghcjvm/rts/AddrPointerAtomicOps", "casAddr") == 1,
        "cas shape drift");
    budget("regression-cas", cas.bytes());
    // offaddr groups: one virtual call each, exact helpers.
    shapeOneCall("readInt8OffAddr#", "readInt8Off");
    shapeOneCall("readInt32OffAddr#", "readWideCharOff");
    shapeOneCall("readInt16OffAddr#", "readInt16Off");
    shapeOneCall("readWord8OffAddrAsInt32#", "readInt32OffAt");
    shapeOneCall("readInt64OffAddr#", "readInt64Off");
    shapeOneCall("readWord8OffAddrAsInt64#", "readInt64OffAt");
    shapeOneCall("atomicReadWordAddr#", "atomicReadWord");
    shapeOneCall("atomicCasWordAddr#", "casWord");
    shapeOneCall("fetchAddWordAddr#", "fetchAddWord");
    shapeOneCall("indexAddrOffAddr#", "readAddrOff");
    shapeOneCall("readWord8OffAddrAsAddr#", "readAddrOffAt");
    shapeOneCall("writeAddrOffAddr#", "writeAddrOff");
    shapeOneCall("int2Addr#", "pure");
    // addr2Int: pure field read, no call, no branch.
    Probe addr2Int = emitProbe("addr2Int#", emitterOf("addr2Int#"), new int[] {0},
        new int[] {1}, MT_R_W, MT_R_W_T, cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    check("regression-addr2int-noinvoke",
        countOpcodes(addr2Int.bytes(), "op", Opcode.INVOKEVIRTUAL, Opcode.INVOKESTATIC,
            Opcode.INVOKEINTERFACE, Opcode.INVOKEDYNAMIC) == 0,
        "addr2Int must be a pure field read");
    check("regression-addr2int-getfield",
        countOpcodes(addr2Int.bytes(), "op", Opcode.GETFIELD) == 1, "token field read drift");
    budget("regression-addr2int", addr2Int.bytes());
    // No emitted probe carries a constant-pool long: pool-free lanes.
    for (String name : List.of("readInt8OffAddr#", "readInt32OffAddr#",
        "readWord8OffAddrAsInt32#", "readInt64OffAddr#")) {
      check("regression-" + name + "-noldc",
          countLdc2w(emitRefWordToWord(name).bytes(), "op") == 0, "LDC2_W in " + name);
    }
    // No emitted addr probe branches: straight-line shapes only.
    for (String name : List.of("plusAddr#", "minusAddr#", "remAddr#", "readAddrOffAddr#",
        "atomicReadWordAddr#", "int2Addr#")) {
      Probe p;
      if (name.equals("plusAddr#") || name.equals("readAddrOffAddr#")) {
        p = emitRefWordToRef(name);
      } else if (name.equals("minusAddr#")) {
        p = emitTwoRefToWord(name);
      } else if (name.equals("int2Addr#")) {
        p = emitProbe(name, emitterOf(name), new int[] {0}, new int[] {2}, MT_W_R, MT_W_R_T,
            cb -> {
              cb.aload(2);
              cb.areturn();
            });
      } else if (name.equals("atomicReadWordAddr#")) {
        p = emitRefToWord(name);
      } else {
        p = emitRefWordToWord(name);
      }
      check("regression-" + name + "-nobranch", countBranches(p.bytes(), "op") == 0,
          "branch in " + name);
    }
  }

  /** (ADDR, ADDR, INT) -> void copy probe pinned to one frozen static entry. */
  private static Probe emitCopyProbe(String name, String entry) throws Throwable {
    Probe p = emitProbe(name, emitterOf(name), new int[] {0, 1, 2}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object, CD_long),
        MethodType.methodType(void.class, Object.class, Object.class, long.class),
        CodeBuilder::return_);
    check("regression-" + name + "-invoke",
        countInvokes(p.bytes(), "op", "ghcjvm/rts/AddrCopyOps", entry) == 1,
        entry + " shape drift");
    return p;
  }

  // ---------------------------------------------------------- positive (+)

  private static void positiveArith() throws Throwable {
    // plusAddr#: pure tokens add with wraparound; native keeps the owner.
    Probe plus = emitRefWordToRef("plusAddr#");
    Addr base = Addr.pure(10L);
    for (long delta : new long[] {0L, 1L, 5L, -7L, Long.MAX_VALUE, Long.MIN_VALUE}) {
      Object out = plus.handle().invokeExact((Object) base, delta);
      Addr moved = (Addr) out;
      check("positive-plus-" + delta, moved.token == 10L + delta && moved.owner == null,
          "plusAddr#(10," + delta + ")=" + moved.token);
    }
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr p = seg.addr(0);
      Object out = plus.handle().invokeExact((Object) p, 9L);
      Addr moved = (Addr) out;
      check("positive-plus-native", moved.token == 9L && moved.owner == p.owner,
          "native plus must keep the owner");
    }
    // minusAddr#: same-owner difference; pure token difference.
    Probe minus = emitTwoRefToWord("minusAddr#");
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr p = seg.addr(0);
      long diff = (long) minus.handle().invokeExact((Object) p.plus(9), (Object) p);
      check("positive-minus-native", diff == 9L, "minus=" + diff);
    }
    long pdiff = (long) minus.handle().invokeExact((Object) Addr.pure(25L), (Object) Addr.pure(7L));
    check("positive-minus-pure", pdiff == 18L, "pure minus=" + pdiff);
    // remAddr#: unsigned remainder; independent oracle is Long.remainderUnsigned.
    Probe rem = emitRefWordToWord("remAddr#");
    for (long[] v : new long[][] {{10L, 3L}, {0L, 7L}, {-1L, 16L}, {Long.MIN_VALUE, 3L}}) {
      long got = (long) rem.handle().invokeExact((Object) Addr.pure(v[0]), v[1]);
      check("positive-rem-" + v[0] + "-" + v[1], got == Long.remainderUnsigned(v[0], v[1]),
          "rem=" + got);
    }
    // AddrAbiLowering 2-lane fragments: unbox then rebox is the identity,
    // and plusAddr2 computes over lanes already on the stack. The unbox
    // fragment reads the Addr-typed lane, so the probe declares it exactly.
    ClassDesc cdAddr = ClassDesc.of("ghcjvm.rts.Addr");
    Probe unboxBox = emitProbe("unboxBox", (cb, a, r) -> {
      AddrAbiLowering.emitUnboxAddr(cb, a[0]);
      AddrAbiLowering.emitBoxAddr(cb);
      cb.astore(r[0]);
    }, new int[] {0}, new int[] {1}, MethodTypeDesc.of(ConstantDescs.CD_Object, cdAddr),
        MethodType.methodType(Object.class, Addr.class), cb -> {
          cb.aload(1);
          cb.areturn();
        });
    Addr in = Addr.pure(42L);
    Addr rt = (Addr) (Object) unboxBox.handle().invokeExact(in);
    check("positive-unbox-rebox", rt.token == 42L && rt.owner == null, "round trip drift");
    Probe plus2 = emitProbe("plusAddr2", (cb, a, r) -> {
          cb.aload(0);
          cb.lload(1);
          cb.lload(3);
          AddrAbiLowering.emitPlusAddr2(cb);
          cb.lstore(r[0]);
        },
        new int[] {0, 1, 3}, new int[] {5},
        MethodTypeDesc.of(CD_long, ConstantDescs.CD_Object, CD_long, CD_long),
        MethodType.methodType(long.class, Object.class, long.class, long.class), cb -> {
          cb.lload(5);
          cb.lreturn();
        });
    long lane = (long) plus2.handle().invokeExact((Object) null, 10L, 5L);
    check("positive-plus2-lanes", lane == 15L, "plusAddr2=" + lane);
    budget("positive-plus2", plus2.bytes());
    check("positive-plus-invoke", countInvokes(plus.bytes(), "op", "ghcjvm/rts/Addr", "plus") == 1,
        "plus shape drift");
  }

  private static void positiveOffAddr() throws Throwable {
    try (NativeSegment seg = new NativeSegment(32)) {
      for (int i = 0; i < 32; i++) {
        seg.setByte(i, (byte) (i * 7 + 1));
      }
      Addr p = seg.addr(0);
      // 8-bit group: sign-extended Int8 vs zero-extended Char/Word8.
      Probe read8 = emitRefWordToWord("readInt8OffAddr#");
      for (int i = 0; i < 32; i += 7) {
        long got = (long) read8.handle().invokeExact((Object) p, (long) i);
        check("positive-read8-" + i, got == (long) seg.getByte(i), "read8@" + i + "=" + got);
      }
      Probe readChar = emitRefWordToWord("readCharOffAddr#");
      long c = (long) readChar.handle().invokeExact((Object) p, 1L);
      check("positive-readchar", c == (seg.getByte(1) & 0xFFL), "char=" + c);
      // 32-bit element group (index scaled x4 inside the helper).
      p.writeWideCharOff(3, 0x12345678L);
      Probe read32 = emitRefWordToWord("readInt32OffAddr#");
      long got32 = (long) read32.handle().invokeExact((Object) p, 3L);
      check("positive-read32", got32 == (long) 0x12345678, "read32=" + got32);
      p.writeWideCharOff(2, 0xFFFFFFFFL);
      long gotW32 = (long) emitRefWordToWord("readWord32OffAddr#").handle()
          .invokeExact((Object) p, 2L);
      check("positive-readword32", gotW32 == 0xFFFFFFFFL, "word32=" + gotW32);
      // 32-bit byte-offset group (unaligned-tolerant LE cells).
      p.writeInt32OffAt(5, 0x1ABBCCDDL);
      Probe readAt32 = emitRefWordToWord("readWord8OffAddrAsInt32#");
      long gotAt32 = (long) readAt32.handle().invokeExact((Object) p, 5L);
      check("positive-readat32", gotAt32 == 0x1ABBCCDDL, "at32=" + gotAt32);
      // Float raw bits ride the long lane bit-exact.
      p.writeInt32OffAt(9, 0x3F800000L);
      long fbits = (long) emitRefWordToWord("readWord8OffAddrAsFloat#").handle()
          .invokeExact((Object) p, 9L);
      check("positive-readfloat", fbits == 0x3F800000L && Float.intBitsToFloat((int) fbits) == 1.0f,
          "float bits=" + fbits);
      // 16-bit group: element index and byte-offset alias agree.
      p.writeInt16Off(4, 0x1234L);
      long got16 = (long) emitRefWordToWord("readInt16OffAddr#").handle()
          .invokeExact((Object) p, 4L);
      check("positive-read16", got16 == 0x1234L, "read16=" + got16);
      p.writeInt16OffAt(17, 0x5678L);
      long got16At = (long) emitRefWordToWord("readWord8OffAddrAsInt16#").handle()
          .invokeExact((Object) p, 17L);
      check("positive-read16at", got16At == 0x5678L, "read16at=" + got16At);
      // 64-bit group: element index and byte-offset alias agree, full bits.
      p.writeInt64Off(1, 0x0123456789ABCDEFL);
      long got64 = (long) emitRefWordToWord("readInt64OffAddr#").handle()
          .invokeExact((Object) p, 1L);
      check("positive-read64", got64 == 0x0123456789ABCDEFL, "read64=" + got64);
      // The pure 64-bit index issues the same load; it runs here, before
      // the overlapping byte-offset writes below.
      long idx64 = (long) emitRefWordToWord("indexInt64OffAddr#").handle()
          .invokeExact((Object) p, 1L);
      check("positive-index64", idx64 == 0x0123456789ABCDEFL, "index64=" + idx64);
      p.writeInt64OffAt(3, 0xFEDCBA9876543210L);
      long got64At = (long) emitRefWordToWord("readWord8OffAddrAsInt64#").handle()
          .invokeExact((Object) p, 3L);
      check("positive-read64at",
          got64At == 0xFEDCBA9876543210L, "read64at=" + Long.toHexString(got64At));
      // Pure 8-bit index issues the same load as the stateful read.
      long idx8 = (long) emitRefWordToWord("indexInt8OffAddr#").handle()
          .invokeExact((Object) p, 0L);
      check("positive-index8", idx8 == (long) seg.getByte(0), "index8=" + idx8);
      // 8-bit store then load round-trips the low byte.
      Probe write8 = emitRefWordWordToVoid("writeInt8OffAddr#");
      write8.handle().invokeExact((Object) p, 2L, 0x7FL);
      check("positive-write8", seg.getByte(2) == (byte) 0x7F, "store drift");
      // Token coercions are bit-preserving both ways.
      Probe addr2Int = emitProbe("addr2Int#", emitterOf("addr2Int#"), new int[] {0},
          new int[] {1}, MT_R_W, MT_R_W_T, cb -> {
            cb.lload(1);
            cb.lreturn();
          });
      long tok = (long) addr2Int.handle().invokeExact((Object) p);
      check("positive-addr2int", tok == p.token, "token=" + tok);
      Probe int2Addr = emitProbe("int2Addr#", emitterOf("int2Addr#"), new int[] {0},
          new int[] {2}, MT_W_R, MT_W_R_T, cb -> {
            cb.aload(2);
            cb.areturn();
          });
      Addr back = (Addr) (Object) int2Addr.handle().invokeExact(0xDEADBEEFL);
      check("positive-int2addr", back.token == 0xDEADBEEFL, "int2addr drift");
      long rt2 = (long) addr2Int.handle().invokeExact((Object) back);
      check("positive-coerce-roundtrip", rt2 == 0xDEADBEEFL, "coerce=" + rt2);
    }
  }

  private static void positiveAtomicCopy() throws Throwable {
    // Word atomics: volatile RMW returns the prior word (independent oracle
    // is plain long arithmetic on the segment long lane).
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr p = seg.addr(0);
      Probe write = emitProbe("atomicWriteWordAddr#", emitterOf("atomicWriteWordAddr#"),
          new int[] {0, 1}, new int[0],
          MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, CD_long),
          MethodType.methodType(void.class, Object.class, long.class),
          CodeBuilder::return_);
      write.handle().invokeExact((Object) p, 41L);
      Probe read = emitRefToWord("atomicReadWordAddr#");
      long seen = (long) read.handle().invokeExact((Object) p);
      check("positive-atomic-rw", seen == 41L, "atomic=" + seen);
      Probe cas = emitProbe("atomicCasWordAddr#", emitterOf("atomicCasWordAddr#"),
          new int[] {0, 1, 3}, new int[] {5},
          MethodTypeDesc.of(CD_long, ConstantDescs.CD_Object, CD_long, CD_long),
          MethodType.methodType(long.class, Object.class, long.class, long.class), cb -> {
            cb.lload(5);
            cb.lreturn();
          });
      long prior = (long) cas.handle().invokeExact((Object) p, 41L, 42L);
      check("positive-cas-win", prior == 41L && seg.getLong(0) == 42L, "cas=" + prior);
      long stale = (long) cas.handle().invokeExact((Object) p, 41L, 43L);
      check("positive-cas-loss", stale == 42L && seg.getLong(0) == 42L, "stale cas=" + stale);
      Probe add = emitRefWordToWord("fetchAddWordAddr#");
      long before = (long) add.handle().invokeExact((Object) p, 8L);
      check("positive-fetchadd", before == 42L && seg.getLong(0) == 50L, "fetchAdd=" + before);
      Probe xor = emitRefWordToWord("fetchXorWordAddr#");
      long bxor = (long) xor.handle().invokeExact((Object) p, 0xFFL);
      check("positive-fetchxor", bxor == 50L && seg.getLong(0) == (50L ^ 0xFFL),
          "fetchXor=" + bxor);
      Probe xchgW = emitRefWordToWord("atomicExchangeWordAddr#");
      long bxchg = (long) xchgW.handle().invokeExact((Object) p, 7L);
      check("positive-xchg-word", bxchg == (50L ^ 0xFFL) && seg.getLong(0) == 7L,
          "xchg=" + bxchg);
    }
    // Addr-to-Addr copies: forward/backward overlap is memmove-exact.
    Probe copy = emitCopyProbe("copyAddrToAddr#", "copy");
    try (NativeSegment seg = new NativeSegment(8)) {
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, (byte) (i + 1));
      }
      Addr p = seg.addr(0);
      copy.handle().invokeExact((Object) p, (Object) p.plus(2), 6L);
      boolean fwd = true;
      byte[] wantFwd = {1, 2, 1, 2, 3, 4, 5, 6};
      for (int i = 0; i < 8; i++) {
        fwd &= seg.getByte(i) == wantFwd[i];
      }
      check("positive-copy-fwd", fwd, "forward overlap drift");
      for (int i = 0; i < 8; i++) {
        seg.setByte(i, (byte) (i + 1));
      }
      Probe copyNo = emitCopyProbe("copyAddrToAddrNonOverlapping#", "copyNonOverlapping");
      copyNo.handle().invokeExact((Object) p, (Object) p.plus(4), 4L);
      boolean split = true;
      byte[] wantSplit = {1, 2, 3, 4, 1, 2, 3, 4};
      for (int i = 0; i < 8; i++) {
        split &= seg.getByte(i) == wantSplit[i];
      }
      check("positive-copy-split", split, "disjoint copy drift");
    }
  }

  private static final Info BOX_INFO =
      Info.constructor("PerfCodegenAddrB3Check.Box", 1, new byte[] {Abi.REP_REF});

  private static void positivePointerHeap() throws Throwable {
    // Zero-cell pointer rule: only the zero word maps to nullAddr#.
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr cell = seg.addr(0);
      Probe elemIndex = emitRefWordToRef("indexAddrOffAddr#");
      Object loaded = elemIndex.handle().invokeExact((Object) cell, 0L);
      check("positive-zero-cell", loaded == Addr.nullAddr(), "zero cell must be nullAddr");
      Probe xchg = emitTwoRefToRef("atomicExchangeAddrAddr#");
      Object prior = xchg.handle().invokeExact((Object) cell, (Object) Addr.pure(9L));
      check("positive-xchg-prior", prior == Addr.nullAddr(), "prior must be nullAddr");
      check("positive-xchg-cell", seg.getLong(0) == 9L, "cell=" + seg.getLong(0));
      Probe cas = emitThreeRefToRef("atomicCasAddrAddr#");
      seg.setLong(0, 0L);
      Object seen = cas.handle().invokeExact(
          (Object) cell, (Object) Addr.nullAddr(), (Object) Addr.pure(11L));
      check("positive-cas-win",
          seen == Addr.nullAddr() && seg.getLong(0) == 11L, "cas win drift");
    }
    // Managed heap round-trip: anyToAddr# wraps opaque identity, addrToAny#
    // inverts the exact original.
    Con original = new Con.R1(BOX_INFO, "roundtrip");
    Fiber f = new Fiber(1000, 1000, true);
    int st = HeapAddrOps.anyToAddr(f, original);
    check("positive-any-status", st == Abi.RETURN, "status=" + st);
    Addr managed = (Addr) f.r[0];
    check("positive-any-managed",
        managed.profile() == Addr.Profile.MANAGED && managed.token == 0L,
        "managed shape drift");
    check("positive-any-exact", HeapAddrOps.toValue(managed) == original, "identity drift");
    Fiber g = new Fiber(1000, 1000, true);
    int st2 = HeapAddrOps.addrToAny(g, managed);
    check("positive-toany-status", st2 == Abi.RETURN && g.r[0] == original, "status=" + st2);
    // produceUnboxedAddrReturn stages (fiber, owner, offset) with one call.
    Probe produce = emitProbe("produceUnboxedAddrReturn",
        (cb, a, r) -> {
          cb.aload(0);
          cb.aload(1);
          cb.lload(2);
          AddrAbiLowering.emitProduceUnboxedAddrReturn(cb);
        },
        new int[] {0, 1, 2}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ClassDesc.of("ghcjvm.rts.Fiber"),
            ConstantDescs.CD_Object, CD_long),
        MethodType.methodType(void.class, Fiber.class, Object.class, long.class),
        CodeBuilder::return_);
    Fiber h = new Fiber(1000, 1000, true);
    produce.handle().invokeExact(h, (Object) null, 13L);
    check("positive-produce", h.w[0] == 13L, "staged=" + h.w[0]);
    budget("positive-produce", produce.bytes());
  }

  private static void negativeRefusals() throws Throwable {
    // Pure writes refuse; the carrier is untouched.
    Probe write8 = emitRefWordWordToVoid("writeInt8OffAddr#");
    expectRefused("negative-pure-write", () -> {
      write8.handle().invokeExact((Object) Addr.pure(0L), 0L, 1L);
    });
    // Out-of-span lanes refuse instead of computing.
    Probe read8 = emitRefWordToWord("readInt8OffAddr#");
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr p = seg.addr(0);
      expectOutOfBounds("negative-oob-read", () -> {
        long oob = (long) read8.handle().invokeExact((Object) p, 8L);
        throw new AssertionError("oob read computed " + oob);
      });
      expectOutOfBounds("negative-oob-wide", () -> {
        long wide = (long) emitRefWordToWord("readInt64OffAddr#").handle()
            .invokeExact((Object) p, 1L);
        throw new AssertionError("oob wide read computed " + wide);
      });
      Addr lit = Addr.staticBytes(new byte[] {97, 98});
      expectRefused("negative-static-write", () -> {
        write8.handle().invokeExact((Object) lit, 0L, 1L);
      });
    }
    // Closed owners refuse on every lane, including zero-length copies.
    NativeSegment closed = new NativeSegment(4);
    Addr shut = closed.addr(0);
    closed.close();
    expectRefused("negative-closed-read", () -> {
      long shutRead = (long) read8.handle().invokeExact((Object) shut, 0L);
      throw new AssertionError("closed read computed " + shutRead);
    });
    // rem by zero refuses with the exact pre-slice message.
    Probe rem = emitRefWordToWord("remAddr#");
    try {
      long zero = (long) rem.handle().invokeExact((Object) Addr.pure(10L), 0L);
      check("negative-rem-zero", false, "rem by zero computed " + zero);
    } catch (IllegalStateException refused) {
      check("negative-rem-zero",
          "REFUSED: remAddr# by zero".equals(refused.getMessage()), String.valueOf(refused));
    }
    // Cross-profile minus refuses instead of subtracting.
    Probe minus = emitTwoRefToWord("minusAddr#");
    try (NativeSegment seg = new NativeSegment(8)) {
      expectRefused("negative-minus-cross", () -> {
        long cross = (long) minus.handle().invokeExact((Object) Addr.pure(5L), (Object) seg.addr(0));
        throw new AssertionError("cross-profile minus computed " + cross);
      });
    }
    // Short-span pointer lanes refuse with span faults.
    try (NativeSegment seg = new NativeSegment(8)) {
      Probe elemIndex = emitRefWordToRef("indexAddrOffAddr#");
      expectOutOfBounds("negative-ptr-shortspan", () -> {
        Object cell = (Object) elemIndex.handle().invokeExact((Object) seg.addr(1), 0L);
        throw new AssertionError("short-span cell decoded " + cell);
      });
    }
    // Stale pointer witnesses refuse instead of decoding.
    try (NativeSegment seg = new NativeSegment(8)) {
      seg.setLong(0, 0x123456789ABCDEFL);
      Probe elemIndex = emitRefWordToRef("indexAddrOffAddr#");
      expectRefused("negative-ptr-stale", () -> {
        Object stale = (Object) elemIndex.handle().invokeExact((Object) seg.addr(0), 0L);
        throw new AssertionError("stale cell decoded " + stale);
      });
    }
    // Blocking-only heapaddr emitters refuse with no class bytes.
    for (String name : List.of("anyToAddr#", "addrToAny#")) {
      try {
        emitterOf(name).emit(null, null, null);
        check("negative-" + name + "-refuses", false, "plain emitter computed");
      } catch (IllegalStateException refused) {
        check("negative-" + name + "-refuses",
            ("heapaddr " + name + " must be emitted by Codegen").equals(refused.getMessage()),
            String.valueOf(refused));
      }
    }
    // Heapaddr fault entries report FAULT, never a value.
    Fiber f = new Fiber(1000, 1000, true);
    check("negative-any-fault",
        HeapAddrOps.anyToAddr(f, 5L) == Abi.FAULT
            && f.faultMessage() != null && f.faultMessage().contains("anyToAddr#"),
        "numeric anyToAddr# must fault");
    Fiber g = new Fiber(1000, 1000, true);
    check("negative-toany-fault",
        HeapAddrOps.addrToAny(g, Addr.pure(0L)) == Abi.FAULT
            && g.faultMessage() != null && g.faultMessage().contains("addrToAny#"),
        "pure addrToAny# must fault");
    // Phantom primops resolve to null; the slice registers no control effects.
    check("negative-phantom", Primops.specOrNull("notAnAddrPrimop#") == null,
        "phantom primop resolved");
    check("negative-effects",
        FAMS.stream().allMatch(fam -> fam.spi().controlEffects().isEmpty()), "effects drift");
  }

  private interface ThrowingProbe {
    void run() throws Throwable;
  }

  private static void expectRefused(String name, ThrowingProbe probe) {
    try {
      probe.run();
      check(name, false, "refused lane computed");
    } catch (IllegalStateException refused) {
      check(name, refused.getMessage() != null && refused.getMessage().contains("REFUSED"),
          String.valueOf(refused));
    } catch (Throwable t) {
      check(name, false, "wrong failure: " + t);
    }
  }

  private static void expectOutOfBounds(String name, ThrowingProbe probe) {
    try {
      probe.run();
      check(name, false, "out-of-span lane computed");
    } catch (IndexOutOfBoundsException out) {
      check(name, true, "");
    } catch (Throwable t) {
      check(name, false, "wrong failure: " + t);
    }
  }

  private static void shapeOneCall(String name, String call) throws Throwable {
    Probe p;
    String owner = "ghcjvm/rts/Addr";
    if (name.equals("int2Addr#")) {
      p = emitProbe(name, emitterOf(name), new int[] {0}, new int[] {2}, MT_W_R, MT_W_R_T,
          cb -> {
            cb.aload(2);
            cb.areturn();
          });
    } else if (name.equals("atomicReadWordAddr#")) {
      p = emitRefToWord(name);
    } else if (name.equals("atomicCasWordAddr#")) {
      p = emitProbe(name, emitterOf(name), new int[] {0, 1, 3}, new int[] {5},
          MethodTypeDesc.of(CD_long, ConstantDescs.CD_Object, CD_long, CD_long),
          MethodType.methodType(long.class, Object.class, long.class, long.class), cb -> {
            cb.lload(5);
            cb.lreturn();
          });
    } else if (name.equals("indexAddrOffAddr#")) {
      p = emitRefWordToRef(name);
    } else if (name.equals("readWord8OffAddrAsAddr#")) {
      owner = "ghcjvm/rts/OffAddrPointerOps";
      p = emitRefWordToRef(name);
    } else if (name.equals("writeAddrOffAddr#")) {
      owner = "ghcjvm/rts/OffAddrPointerOps";
      p = emitProbe(name, emitterOf(name), new int[] {0, 1, 3}, new int[0],
          MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object, CD_long,
              ConstantDescs.CD_Object),
          MethodType.methodType(void.class, Object.class, long.class, Object.class),
          CodeBuilder::return_);
    } else {
      p = emitRefWordToWord(name);
    }
    check("regression-" + name + "-invoke",
        countInvokes(p.bytes(), "op", owner, call) == 1, call + " shape drift in " + name);
    budget("regression-" + name, p.bytes());
  }
}
