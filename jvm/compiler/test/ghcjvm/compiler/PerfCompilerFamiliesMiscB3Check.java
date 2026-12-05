// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_Object;
import static java.lang.constant.ConstantDescs.CD_long;

import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Instruction;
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
import java.util.Set;

/**
 * B3 (perf/compiler-families-misc-b3): compiler primop-lowering family
 * optimization slice across the remaining misc families ({@code Codegen}
 * and {@code PureWorkerLowering} untouched).
 *
 * <p>Three emission cleanups, all 100% general-purpose (keyed only on lane
 * shapes and slot identity; zero workload, symbol, module, or constant
 * recognition; zero new flags). See Note [B3 Misc Families Perf] in
 * {@code PrimopFamilySpi}:
 *
 * <ul>
 *   <li>Hoisted registries: {@code IndexCharFamily}, {@code
 *   NarrowAddrCasFamily}, and {@code NarrowByteArrayCasFamily} allocated
 *   fresh {@code Map.of}/{@code Set.of} (or {@code keySet} views for
 *   {@code CcsFamily}/{@code HeapClosureFamily}) per query; every
 *   registry is now a shared class-load {@code static final} instance
 *   (identity across instantiations).
 *   <li>Shared cold builders: the three guarded families above had no
 *   physical-slot arity guard (a short slot array surfaced as the JVM's
 *   own bounds refusal); every hot entry now carries only the length
 *   tests plus the throw via the shared {@code PrimopFamilySpi.checked}
 *   guard, with message formatting plus exception construction in the
 *   shared {@code PrimopFamilySpi.refuseArity} cold builder.
 *   <li>Row-loop capture: {@code IndexCharFamily} dereferenced its spec
 *   record per emission; the row facts are now bound to captured finals
 *   like the pre-existing {@code BulkFamily} shape.
 * </ul>
 *
 * <p>The same pass pins the pre-existing general-purpose wins it relies on:
 * hoisted {@code ClassDesc}/{@code MethodTypeDesc} constants, spec-table
 * row loops, shared erasure/compare bodies, codegen-owned refusing
 * emitters, and the constructor-key interning in the list/foreign-ptr
 * intrinsics.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the served registries are the shared statics
 *   (identity across instantiations), every family serves its exact
 *   primop key set (phantom primops resolve to {@code null}), the
 *   descriptors keep their exact owner/entry/type shape (emitted
 *   classfiles carry exactly one RTS edge), and every touched probe
 *   passes HotSpot load-time verification.
 *   <li>Positive ({@code +}): every touched executable emitter runs live:
 *   {@code indexCharOffAddr#} over a real STATIC literal (64-byte corpus
 *   plus the virtual NUL terminator), {@code atomicCasWord8Addr#} win/loss
 *   over live native memory, and {@code casInt8Array#} win/loss over a
 *   real heap {@code ByteArray}, all against independent Java oracles.
 *   <li>Negative ({@code -}): malformed slot arrays refuse fail-closed
 *   with the exact new cold-builder texts, the codegen-owned refusing
 *   emitters throw, plain families own no Codegen dispatch and no control
 *   effects, and phantom primops resolve to {@code null}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, refusal texts), not wall-clock ratios. No
 * workload, module, or constant recognition participates.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp
 * <compiler>:<rts>:<compiler-test>
 * ghcjvm.compiler.PerfCompilerFamiliesMiscB3Check}.
 */
public final class PerfCompilerFamiliesMiscB3Check {
  private PerfCompilerFamiliesMiscB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;
  private static int probeCounter;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok fammisc-b3-" : "FAIL fammisc-b3-") + name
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
      regressionIntrinsics();
    } catch (Throwable t) {
      check("regression-intrinsics runs", false, String.valueOf(t));
    }
    try {
      positiveIndexChar();
    } catch (Throwable t) {
      check("positive-indexchar runs", false, String.valueOf(t));
    }
    try {
      positiveNarrowAddr();
    } catch (Throwable t) {
      check("positive-narrowaddr runs", false, String.valueOf(t));
    }
    try {
      positiveNarrowBa();
    } catch (Throwable t) {
      check("positive-narrowba runs", false, String.valueOf(t));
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
    System.out.println("perf-compiler-families-misc-b3-cases " + cases);
    if (bad != 0) {
      System.exit(1);
    }
  }

  // ---------------------------------------------------------- registries

  private record Fam(String simple, PrimopFamilySpi freshA, PrimopFamilySpi freshB,
      Set<String> emitterKeys, boolean plain) {}

  private static List<Fam> fams() {
    return List.of(
        new Fam("BulkFamily", new BulkFamily(), new BulkFamily(),
            Set.of("setAddrRange#"), true),
        new Fam("CcsFamily", new CcsFamily(), new CcsFamily(),
            Set.of("getCurrentCCS#", "getCCSOf#", "clearCCS#"), false),
        new Fam("EqAddrFamily", new EqAddrFamily(), new EqAddrFamily(),
            Set.of("eqAddr#", "ltAddr#", "leAddr#", "gtAddr#", "geAddr#", "neAddr#"),
            true),
        new Fam("EtcTraceFamily", new EtcTraceFamily(), new EtcTraceFamily(),
            Set.of("traceEvent#", "traceBinaryEvent#", "traceMarker#"), true),
        new Fam("IndexCharFamily", new IndexCharFamily(), new IndexCharFamily(),
            Set.of("indexCharOffAddr#"), true),
        new Fam("NarrowAddrCasFamily",
            new NarrowAddrCasFamily(), new NarrowAddrCasFamily(),
            Set.of("atomicCasWord32Addr#", "atomicCasWord64Addr#",
                "atomicCasWord8Addr#", "atomicCasWord16Addr#"),
            true),
        new Fam("NarrowByteArrayCasFamily",
            new NarrowByteArrayCasFamily(), new NarrowByteArrayCasFamily(),
            Set.of("casInt8Array#", "casInt16Array#"), true),
        new Fam("PrefetchFamily", new PrefetchFamily(), new PrefetchFamily(),
            Set.of("prefetchByteArray0#", "prefetchByteArray1#",
                "prefetchByteArray2#", "prefetchByteArray3#",
                "prefetchMutableByteArray0#", "prefetchMutableByteArray1#",
                "prefetchMutableByteArray2#", "prefetchMutableByteArray3#",
                "prefetchAddr0#", "prefetchAddr1#", "prefetchAddr2#",
                "prefetchAddr3#", "prefetchValue0#", "prefetchValue1#",
                "prefetchValue2#", "prefetchValue3#"),
            true),
        new Fam("ShowBytesFamily", new ShowBytesFamily(), new ShowBytesFamily(),
            Set.of("integerToStringBytes#", "foldByteArrayLinear#"), true),
        new Fam("SizedFamily", new SizedFamily(), new SizedFamily(), Set.of(), true),
        new Fam("WideCharFamily", new WideCharFamily(), new WideCharFamily(),
            Set.of("readWideCharOffAddr#"), true),
        new Fam("HeapAddrFamily", new HeapAddrFamily(), new HeapAddrFamily(),
            Set.of("anyToAddr#", "addrToAny#"), false),
        new Fam("HeapClosureFamily", new HeapClosureFamily(), new HeapClosureFamily(),
            Set.of("closureSize#"), false),
        new Fam("NandFamily", new NandFamily(), new NandFamily(),
            Set.of("fetchNandWordAddr#", "fetchNandIntArray#"), false),
        new Fam("UnpackClosureFamily",
            new UnpackClosureFamily(), new UnpackClosureFamily(),
            Set.of("unpackClosure#"), false),
        new Fam("WhereFromFamily", new WhereFromFamily(), new WhereFromFamily(),
            Set.of("whereFrom#"), false));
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
      boolean keys;
      if (fam.simple().equals("SizedFamily")) {
        keys = f.emitters().keySet().contains("plusInt8#")
            && f.emitters().keySet().contains("quotWord64#")
            && f.emitters().keySet().contains("narrow32Int#")
            && !f.emitters().isEmpty();
      } else {
        keys = f.emitters().keySet().equals(fam.emitterKeys());
      }
      boolean owned = fam.plain()
          ? f.handlers().isEmpty() && f.codegenOwned().isEmpty()
              && f.controlEffects().isEmpty()
          : !f.handlers().isEmpty()
              && f.codegenOwned().equals(f.handlers().keySet());
      boolean phantom = f.emitters().get("bogusMiscPrimop#") == null
          && f.handlers().get("bogusMiscPrimop#") == null;
      check("regression-dispatch-" + fam.simple(), keys && owned && phantom,
          "keys=" + f.emitters().keySet() + " handlers=" + f.handlers().keySet());
    }
    boolean phantomEverywhere = true;
    for (Fam fam : fams()) {
      if (fam.freshA().emitters().get("bogusMiscPrimop#") != null) {
        phantomEverywhere = false;
      }
    }
    check("regression-phantom", phantomEverywhere, "phantom primop resolved");
  }

  // ------------------------------------------------------------- shapes

  private static byte[] buildProbe(String tag, Primops.Emitter emitter, int[] args,
      int result, MethodTypeDesc desc) {
    String cls = "ghcjvm.compiler.MiscB3Probe" + tag + (probeCounter++);
    return ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", desc,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              emitter.emit(cb, args, new int[] {result});
              cb.lload(result);
              cb.lreturn();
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

  private static void regressionShapes() {
    ClassDesc cdAddr = ClassDesc.of("ghcjvm.rts.Addr");
    // indexCharOffAddr#: one virtual readCharOff edge, (Object, long) -> long.
    Primops.Emitter indexChar =
        new IndexCharFamily().emitters().get("indexCharOffAddr#");
    byte[] indexBytes = buildProbe("IndexChar", indexChar, new int[] {0, 1}, 3,
        MethodTypeDesc.of(CD_long, CD_Object, CD_long));
    List<?> indexErrors = ClassFile.of().verify(indexBytes);
    check("regression-verify-IndexChar", indexErrors.isEmpty(),
        String.valueOf(indexErrors));
    List<InvokeInstruction> indexCalls = calls(indexBytes);
    check("regression-shape-indexchar",
        indexCalls.size() == 1
            && indexCalls.get(0).opcode() == Opcode.INVOKEVIRTUAL
            && indexCalls.get(0).method().owner().asInternalName()
                .equals("ghcjvm/rts/Addr")
            && indexCalls.get(0).method().name().stringValue().equals("readCharOff")
            && indexCalls.get(0).typeSymbol().equals(
                MethodTypeDesc.of(ConstantDescs.CD_char, CD_long)),
        String.valueOf(indexCalls));
    // atomicCasWord8Addr#: one static NarrowAddrCasOps.casWord8 edge.
    Primops.Emitter cas8 =
        new NarrowAddrCasFamily().emitters().get("atomicCasWord8Addr#");
    byte[] cas8Bytes = buildProbe("NarrowAddr8", cas8, new int[] {0, 1, 3}, 5,
        MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long));
    List<?> cas8Errors = ClassFile.of().verify(cas8Bytes);
    check("regression-verify-NarrowAddr8", cas8Errors.isEmpty(),
        String.valueOf(cas8Errors));
    List<InvokeInstruction> cas8Calls = calls(cas8Bytes);
    check("regression-shape-narrowaddr8",
        cas8Calls.size() == 1
            && cas8Calls.get(0).opcode() == Opcode.INVOKESTATIC
            && cas8Calls.get(0).method().owner().asInternalName()
                .equals("ghcjvm/rts/NarrowAddrCasOps")
            && cas8Calls.get(0).method().name().stringValue().equals("casWord8")
            && cas8Calls.get(0).typeSymbol().equals(
                MethodTypeDesc.of(CD_long, cdAddr, CD_long, CD_long)),
        String.valueOf(cas8Calls));
    // casInt8Array#: one static NarrowByteArrayCasOps.casInt8 edge.
    Primops.Emitter casInt8 =
        new NarrowByteArrayCasFamily().emitters().get("casInt8Array#");
    byte[] casInt8Bytes = buildProbe("NarrowBa8", casInt8, new int[] {0, 1, 3, 5}, 7,
        MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long));
    List<?> casInt8Errors = ClassFile.of().verify(casInt8Bytes);
    check("regression-verify-NarrowBa8", casInt8Errors.isEmpty(),
        String.valueOf(casInt8Errors));
    List<InvokeInstruction> casInt8Calls = calls(casInt8Bytes);
    check("regression-shape-narrowba8",
        casInt8Calls.size() == 1
            && casInt8Calls.get(0).opcode() == Opcode.INVOKESTATIC
            && casInt8Calls.get(0).method().owner().asInternalName()
                .equals("ghcjvm/rts/NarrowByteArrayCasOps")
            && casInt8Calls.get(0).method().name().stringValue().equals("casInt8")
            && casInt8Calls.get(0).typeSymbol().equals(MethodTypeDesc.of(CD_long,
                CD_Object, CD_long, CD_long, CD_long)),
        String.valueOf(casInt8Calls));
  }

  private static void regressionIntrinsics() {
    // Integer call-site tables: hoisted constants, switch classifiers.
    boolean integer = IntegerCallSiteIntrinsic.binaryOp("integerAdd")
            == IntegerCallSiteIntrinsic.ADD
        && IntegerCallSiteIntrinsic.isBinaryTotal(IntegerCallSiteIntrinsic.ADD)
        && !IntegerCallSiteIntrinsic.isBinaryTotal(IntegerCallSiteIntrinsic.QUOT)
        && IntegerCallSiteIntrinsic.isEagerWorker("integerAdd")
        && !IntegerCallSiteIntrinsic.isEagerWorker("integerQuot")
        && IntegerCallSiteIntrinsic.eagerArity("integerAdd") == 2
        && IntegerCallSiteIntrinsic.eagerArity("integerFromInt#") == 1
        && !IntegerCallSiteIntrinsic.isKnownIntegerFun(null)
        && IntegerCallSiteIntrinsic.MODULE.equals("GHC.Internal.Bignum.Integer");
    check("regression-intrinsic-integer", integer, "integer tables drift");
    // Word-bit call-site tables: same-box plus int-returning opcodes.
    boolean wordbit = WordBitCallSiteIntrinsic.sameBoxOp("byteSwap64")
            == WordBitCallSiteIntrinsic.BSWAP64
        && WordBitCallSiteIntrinsic.intOp("$fBitsWord64_$cpopCount")
            == WordBitCallSiteIntrinsic.POPCOUNT64
        && WordBitCallSiteIntrinsic.isWordBitOp("bitReverse")
        && !WordBitCallSiteIntrinsic.isWordBitOp("bogusWordOp")
        && WordBitCallSiteIntrinsic.INT_BOX_KEY.contains("\"I#\"")
        && WordBitCallSiteIntrinsic.MODULE.equals("GHC.Internal.Word");
    check("regression-intrinsic-wordbit", wordbit, "word-bit tables drift");
    // Memchr descriptors: frozen helper shapes, no per-emit allocation.
    boolean memchr = MemchrIntrinsic.CD_ADDR.equals(ClassDesc.of("ghcjvm.rts.Addr"))
        && MemchrIntrinsic.MT_MEMCHR_OFFSET.equals(
            MethodTypeDesc.of(CD_long, CD_Object, CD_long,
                ConstantDescs.CD_int, CD_long))
        && MemchrIntrinsic.MT_ADDR_PLUS.equals(
            MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Addr"), CD_long))
        && MemchrIntrinsic.MT_NULL_ADDR.equals(
            MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.Addr")));
    check("regression-intrinsic-memchr", memchr, "memchr descriptors drift");
    // ForeignPtr descriptor: frozen (Fiber, Object x3, Info x7, Object x3) shape.
    boolean foreignPtr = ForeignPtrIntrinsic.CD_OPS.equals(
            ClassDesc.of("ghcjvm.rts.ForeignPtrOps"))
        && ForeignPtrIntrinsic.CD_FIBER.equals(ClassDesc.of("ghcjvm.rts.Fiber"));
    check("regression-intrinsic-foreignptr", foreignPtr, "foreignptr descriptors drift");
  }

  // ------------------------------------------------------------ positive

  private static void positiveIndexChar() throws Throwable {
    Primops.Emitter emitter =
        new IndexCharFamily().emitters().get("indexCharOffAddr#");
    byte[] bytes = buildProbe("IndexCharLive", emitter, new int[] {0, 1}, 3,
        MethodTypeDesc.of(CD_long, CD_Object, CD_long));
    MethodHandle handle = link("indexchar-live", bytes,
        MethodType.methodType(long.class, Object.class, long.class));
    byte[] payload = new byte[64];
    for (int i = 0; i < 64; i++) {
      payload[i] = (byte) ((i * 37 + 11) & 0xFF);
    }
    Addr literal = Addr.staticBytes(payload);
    int bad = 0;
    for (int i = 0; i < 64; i++) {
      long got = (long) handle.invokeExact((Object) literal, (long) i);
      if (got != (payload[i] & 0xFFL)) {
        bad++;
      }
    }
    check("positive-indexchar-corpus", bad == 0, bad + " mismatches");
    long nul = (long) handle.invokeExact((Object) literal, 64L);
    check("positive-indexchar-nul", nul == 0L, "terminator read " + nul);
  }

  private static void positiveNarrowAddr() throws Throwable {
    Primops.Emitter emitter =
        new NarrowAddrCasFamily().emitters().get("atomicCasWord8Addr#");
    byte[] bytes = buildProbe("NarrowAddrLive", emitter, new int[] {0, 1, 3}, 5,
        MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long));
    MethodHandle cas8 = link("narrowaddr-live", bytes,
        MethodType.methodType(long.class, Object.class, long.class, long.class));
    try (NativeSegment segment = new NativeSegment(2)) {
      segment.setByte(0, (byte) 0xAA);
      Object at0 = segment.addr(0);
      long win = (long) cas8.invokeExact(at0, 0xAAL, 0x55L);
      check("positive-narrowaddr-cas8-win", win == 0xAAL, "witness " + win);
      check("positive-narrowaddr-cas8-store", segment.getByte(0) == (byte) 0x55,
          "store mismatch");
      long loss = (long) cas8.invokeExact(at0, 0xAAL, 0xFFL);
      check("positive-narrowaddr-cas8-loss",
          loss == 0x55L && segment.getByte(0) == (byte) 0x55, "loss witness " + loss);
    }
  }

  private static void positiveNarrowBa() throws Throwable {
    Primops.Emitter emitter =
        new NarrowByteArrayCasFamily().emitters().get("casInt8Array#");
    byte[] bytes = buildProbe("NarrowBaLive", emitter, new int[] {0, 1, 3, 5}, 7,
        MethodTypeDesc.of(CD_long, CD_Object, CD_long, CD_long, CD_long));
    MethodHandle cas8 = link("narrowba-live", bytes, MethodType.methodType(long.class,
        Object.class, long.class, long.class, long.class));
    ghcjvm.rts.ByteArray array = ghcjvm.rts.ByteArrayOps.newByteArray(8);
    array.writeInt8(1, (byte) 0xAA);
    long win = (long) cas8.invokeExact((Object) array, 1L, 0xAAL, 0x55L);
    check("positive-narrowba-cas8-win", win == (byte) 0xAA, "witness " + win);
    check("positive-narrowba-cas8-store", array.readInt8(1) == (byte) 0x55,
        "store mismatch");
    long loss = (long) cas8.invokeExact((Object) array, 1L, 0xAAL, 0xFFL);
    check("positive-narrowba-cas8-loss",
        loss == (byte) 0x55 && array.readInt8(1) == (byte) 0x55,
        "loss witness " + loss);
  }

  // ------------------------------------------------------------ negative

  private static void negativeRefusals() {
    Primops.Emitter indexChar =
        new IndexCharFamily().emitters().get("indexCharOffAddr#");
    String indexText = null;
    try {
      indexChar.emit(null, new int[] {0}, new int[] {0});
    } catch (IllegalArgumentException e) {
      indexText = e.getMessage();
    } catch (Throwable t) {
      indexText = "wrong: " + t;
    }
    check("negative-arity-indexchar",
        "indexchar indexCharOffAddr# emitter physical slot arity: saw (1,1), want (2,1)"
            .equals(indexText),
        String.valueOf(indexText));
    Primops.Emitter cas8 =
        new NarrowAddrCasFamily().emitters().get("atomicCasWord8Addr#");
    String casText = null;
    try {
      cas8.emit(null, new int[] {0}, new int[] {0});
    } catch (IllegalArgumentException e) {
      casText = e.getMessage();
    } catch (Throwable t) {
      casText = "wrong: " + t;
    }
    check("negative-arity-narrowaddr",
        "narrowaddrcas atomicCasWord8Addr# emitter physical slot arity: saw (1,1), want (3,1)"
            .equals(casText),
        String.valueOf(casText));
    Primops.Emitter casInt8 =
        new NarrowByteArrayCasFamily().emitters().get("casInt8Array#");
    String baText = null;
    try {
      casInt8.emit(null, new int[] {0, 1}, new int[] {0});
    } catch (IllegalArgumentException e) {
      baText = e.getMessage();
    } catch (Throwable t) {
      baText = "wrong: " + t;
    }
    check("negative-arity-narrowba",
        "narrowbacas casInt8Array# emitter physical slot arity: saw (2,1), want (4,1)"
            .equals(baText),
        String.valueOf(baText));
    // Codegen-owned refusing emitters still throw (FAULT dispatch cannot
    // live in a plain emitter).
    String ccsText = null;
    try {
      new CcsFamily().emitters().get("clearCCS#").emit(null, new int[0], new int[0]);
    } catch (IllegalStateException e) {
      ccsText = e.getMessage();
    } catch (Throwable t) {
      ccsText = "wrong: " + t;
    }
    check("negative-clearccs-refusal",
        "clearCCS# must be emitted by Codegen".equals(ccsText),
        String.valueOf(ccsText));
    // Plain families own no Codegen dispatch and no control effects.
    boolean plainClean = true;
    for (String simple : List.of("BulkFamily", "EqAddrFamily", "EtcTraceFamily",
        "IndexCharFamily", "NarrowAddrCasFamily", "NarrowByteArrayCasFamily",
        "PrefetchFamily", "ShowBytesFamily", "SizedFamily", "WideCharFamily")) {
      PrimopFamilySpi f = null;
      for (Fam fam : fams()) {
        if (fam.simple().equals(simple)) {
          f = fam.freshA();
        }
      }
      if (f == null || !f.handlers().isEmpty() || !f.codegenOwned().isEmpty()) {
        plainClean = false;
      }
    }
    check("negative-codegenowned-plain", plainClean, "plain family owns dispatch");
    boolean effectsClean = true;
    for (Fam fam : fams()) {
      if (fam.plain() && !fam.freshA().controlEffects().isEmpty()) {
        effectsClean = false;
      }
    }
    check("negative-effects-plain", effectsClean, "plain family has effects");
  }
}
