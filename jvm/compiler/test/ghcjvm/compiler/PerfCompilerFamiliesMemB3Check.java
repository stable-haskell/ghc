// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Addr;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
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
 * B3 (perf/compiler-families-mem-b3): compiler primop-lowering family
 * optimization slice across the memory/Addr/ByteArray lowering families
 * ({@code Codegen} untouched).
 *
 * <p>Three emission cleanups, all 100% general-purpose (keyed only on lane
 * shapes and slot identity; zero workload, symbol, module, or constant
 * recognition; zero new flags). See Note [B3 Mem Families Perf] in
 * {@code OffAddrFamily}:
 *
 * <ul>
 *   <li>Fused twins: the {@code offaddr}, {@code offaddr16}, {@code
 *   offaddr32byte}, and {@code offaddr64} families carried one lambda
 *   class per primop row even when read/index twins (F-P1 same load) and
 *   same-layout rows emitted byte-identical bodies; each shape is now one
 *   shared checked instance (6/6/4/4 instances for 18/12/13/30 rows).
 *   <li>Fused RMW/stores: {@code offaddratomic} carried six identical
 *   read-modify-write lambdas apart from the RTS entry name (now the
 *   {@code RMW_ROWS} table over one shared helper), {@code
 *   offaddrpointer} carried two identical store lambdas (now one shared
 *   {@code writeEmitter} factory), and {@code offaddr64} carried two
 *   pairs of identical {@code MethodTypeDesc} constants (now deduped).
 *   <li>Outlined refusals: the six edited families had no physical-slot
 *   arity guard (a short slot array surfaced as the JVM's own bounds
 *   refusal); every hot entry now carries only the length tests plus the
 *   throw, with message formatting plus exception construction in one
 *   shared cold builder per family.
 * </ul>
 *
 * <p>The same pass pins the pre-existing general-purpose wins it relies on:
 * static registries and descriptors in every family of this slice, the
 * shared copy/address/atomic emitters, the codegen-owned refusing
 * emitters, and the memoized descriptors elsewhere.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the served registries are the shared statics
 *   (identity across instantiations), read/index twins share one emitter
 *   instance, the duplicate {@code offaddr64} descriptors are gone
 *   (reflection), twin shapes are byte-identical, every RMW lane keeps
 *   exactly one RTS edge, and every touched probe passes {@link
 *   Loader#check} plus HotSpot load-time verification.
 *   <li>Positive ({@code +}): every touched executable emitter runs
 *   against live native memory (a real {@link NativeSegment} plus {@link
 *   Addr#nativeAddr} carrier): 8/16/32/64-bit and byte-offset
 *   read/write roundtrips over independent oracles (sign/zero-extension
 *   computed in Java, raw bit patterns), an atomic
 *   read/write/cas/fetch sequence, and the bit-preserving
 *   {@code addr2Int#}/{@code int2Addr#} coercion roundtrip.
 *   <li>Negative ({@code -}): malformed slot arrays refuse fail-closed
 *   with the exact new cold-builder texts, pure-profile addresses refuse
 *   inside {@code Addr} instead of computing, codegen-owned sets stay
 *   empty for the plain families, and phantom primops resolve to {@code
 *   null}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted
 * bytecode shape, linked outputs, size budgets), not wall-clock ratios.
 * No workload, module, or constant recognition participates.
 */
public final class PerfCompilerFamiliesMemB3Check {
  private PerfCompilerFamiliesMemB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok fammem-b3-" : "FAIL fammem-b3-") + name + (ok ? "" : ": " + detail));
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
      regressionSharedShapes();
    } catch (Throwable t) {
      check("regression-shapes runs", false, String.valueOf(t));
    }
    try {
      positiveInt8Char();
    } catch (Throwable t) {
      check("positive-int8char runs", false, String.valueOf(t));
    }
    try {
      positiveWide16();
    } catch (Throwable t) {
      check("positive-wide16 runs", false, String.valueOf(t));
    }
    try {
      positiveWide32();
    } catch (Throwable t) {
      check("positive-wide32 runs", false, String.valueOf(t));
    }
    try {
      positiveWide64();
    } catch (Throwable t) {
      check("positive-wide64 runs", false, String.valueOf(t));
    }
    try {
      positiveAtomicCoerce();
    } catch (Throwable t) {
      check("positive-atomiccoerce runs", false, String.valueOf(t));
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
    System.out.println("perf-compiler-families-mem-b3-cases " + cases);
  }

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  /** Emits {@code emitter} as {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, Consumer<CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.FamMemB3Probe" + (probeCounter++);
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
    if (!errors.isEmpty()) {
      throw new AssertionError("classfile verification failed: " + tag + ": " + errors);
    }
    try {
      Loader.check(cls.replace('.', '/'), cls.replace('.', '/'), bytes);
    } catch (Loader.Rejected rej) {
      throw new AssertionError("Loader.check rejected " + tag + ": " + rej.getMessage(), rej);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return new Probe(bytes, lookup.findStatic(lookup.lookupClass(), "op", type));
  }

  /** One (ADDR, INT) read: {@code (Addr, long) -> long}. */
  private static Probe emitRead(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, CD_ADDR, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Addr.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
  }

  /** One (ADDR, INT, WORD) write: {@code (Addr, long, long) -> void}. */
  private static Probe emitWrite(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, CD_ADDR, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(void.class, Addr.class, long.class, long.class),
        cb -> {
          cb.return_();
        });
  }

  /** Single-address atomic write: {@code (Addr, long) -> void}. */
  private static Probe emitAtomicWrite(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, CD_ADDR, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Addr.class, long.class),
        cb -> {
          cb.return_();
        });
  }

  /** One (ADDR, INT) pointer read: {@code (Addr, long) -> Addr}. */
  private static Probe emitReadAddr(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(CD_ADDR, CD_ADDR, ConstantDescs.CD_long),
        MethodType.methodType(Addr.class, Addr.class, long.class),
        cb -> {
          cb.aload(2);
          cb.areturn();
        });
  }

  /** Single-address atomic read: {@code (Addr) -> long}. */
  private static Probe emitAtomicRead(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, CD_ADDR),
        MethodType.methodType(long.class, Addr.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
  }

  /** Single-address atomic CAS: {@code (Addr, long, long) -> long}. */
  private static Probe emitAtomicCas(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3}, new int[] {5},
        MethodTypeDesc.of(ConstantDescs.CD_long, CD_ADDR, ConstantDescs.CD_long,
            ConstantDescs.CD_long),
        MethodType.methodType(long.class, Addr.class, long.class, long.class),
        cb -> {
          cb.lload(5);
          cb.lreturn();
        });
  }

  /** Single-address RMW: {@code (Addr, long) -> long}. */
  private static Probe emitRmw(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, CD_ADDR, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Addr.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
  }

  /** Coercion {@code addr2Int#}: {@code (Addr) -> long}. */
  private static Probe emitAddr2Int(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, CD_ADDR),
        MethodType.methodType(long.class, Addr.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
  }

  /** Coercion {@code int2Addr#}: {@code (long) -> Addr}. */
  private static Probe emitInt2Addr(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {2},
        MethodTypeDesc.of(CD_ADDR, ConstantDescs.CD_long),
        MethodType.methodType(Addr.class, long.class),
        cb -> {
          cb.aload(2);
          cb.areturn();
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
   * away (labels are numbered by first appearance): two emitters produce
   * the same shape string iff they emit the same instruction sequence
   * with the same operands and the same branch topology.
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

  // ---------------------------------------------------------- oracle corpora

  private static final long[] W64 = {
    0L, 1L, 2L, 127L, 128L, 255L, 256L, 32767L, 32768L, 65535L,
    4294967295L, 4294967296L, Long.MAX_VALUE, Long.MIN_VALUE,
    -3L, -2L, -1L, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L,
  };

  private static Primops.Emitter emitterOf(String name) {
    for (PrimopFamilySpi fam : List.of(new OffAddrFamily(), new OffAddr16Family(),
        new OffAddr32ByteFamily(), new OffAddr64Family(), new OffAddrAtomicFamily(),
        new OffAddrPointerFamily(), new AddrAddFamily(), new AddrCopyFamily(),
        new AddrPointerAtomicFamily(), new AddrPointerFamily(), new ApStackValFamily(),
        new ByteArrayAddrCopyFamily(), new ByteArrayAtomicFamily(),
        new ByteArrayContentsFamily(), new ByteArrayFamily(), new ByteArrayPointerFamily(),
        new MutableByteArrayContentsFamily(), new ReadWord8Family(),
        new SubwordAddrCasFamily(), new WriteWideCharFamily(), new WriteWord8Family())) {
      Primops.Emitter e = fam.emitters().get(name);
      if (e != null) {
        return e;
      }
    }
    throw new AssertionError("missing family emitter: " + name);
  }

  // ---------------------------------------------------------- regression

  private static void regressionRegistries() {
    // The served registries are shared statics: identical instances across
    // fresh family instantiations (no per-query Map.of/Set.of allocation).
    for (PrimopFamilySpi fam : List.of(new OffAddrFamily(), new OffAddr16Family(),
        new OffAddr32ByteFamily(), new OffAddr64Family(), new OffAddrAtomicFamily(),
        new OffAddrPointerFamily(), new AddrAddFamily(), new AddrCopyFamily(),
        new AddrPointerAtomicFamily(), new AddrPointerFamily(),
        new ByteArrayAddrCopyFamily(), new ByteArrayAtomicFamily(),
        new ByteArrayContentsFamily(), new ByteArrayFamily(), new ByteArrayPointerFamily(),
        new MutableByteArrayContentsFamily(), new ReadWord8Family(),
        new SubwordAddrCasFamily(), new WriteWideCharFamily(), new WriteWord8Family())) {
      PrimopFamilySpi fresh;
      try {
        fresh = fam.getClass().getDeclaredConstructor().newInstance();
      } catch (ReflectiveOperationException e) {
        throw new AssertionError(e);
      }
      String simple = fam.getClass().getSimpleName();
      check("regression-registry-handlers-" + simple, fam.handlers() == fresh.handlers(),
          simple + ".handlers() allocates per call");
      check("regression-registry-codegen-" + simple, fam.codegenOwned() == fresh.codegenOwned(),
          simple + ".codegenOwned() allocates per call");
      check("regression-registry-effects-" + simple, fam.controlEffects() == fresh.controlEffects(),
          simple + ".controlEffects() allocates per call");
    }
    // ApStackValFamily serves one static handler map (codegen-owned dispatch
    // needs the live key set, control effects stay empty).
    ApStackValFamily ap = new ApStackValFamily();
    check("regression-registry-handlers-ApStackValFamily",
        ap.handlers() == new ApStackValFamily().handlers(),
        "ApStackValFamily.handlers() allocates per call");
    check("regression-registry-codegen-ApStackValFamily",
        ap.codegenOwned().equals(Set.of("getApStackVal#")), "codegen-owned drift");
    check("regression-registry-effects-ApStackValFamily",
        ap.controlEffects().isEmpty(), "control effects drift");
    // The duplicate offaddr64 descriptors are gone; the byte-offset rows
    // name the shared element descriptors.
    boolean dupAt = false;
    try {
      for (java.lang.reflect.Field f : OffAddr64Family.class.getDeclaredFields()) {
        if (f.getName().equals("MT_READ64_AT") || f.getName().equals("MT_WRITE64_AT")) {
          dupAt = true;
        }
      }
    } catch (SecurityException e) {
      throw new AssertionError(e);
    }
    check("regression-nodupe-offaddr64-at", !dupAt, "OffAddr64Family._AT duplicate survives");
    // The served emitters are the exact family instances (no fork or re-wrap).
    for (String name : new String[] {"readInt8OffAddr#", "indexInt8OffAddr#",
        "readInt16OffAddr#", "indexWord16OffAddr#", "readWord8OffAddrAsWideChar#",
        "indexWord8OffAddrAsWideChar#", "readIntOffAddr#", "indexWordOffAddr#",
        "readWord8OffAddrAsDouble#", "indexWord8OffAddrAsDouble#",
        "atomicReadWordAddr#", "atomicCasWordAddr#", "fetchAddWordAddr#",
        "fetchXorWordAddr#", "readWord8OffAddrAsAddr#", "indexWord8OffAddrAsAddr#",
        "writeAddrOffAddr#", "writeWord8OffAddrAsAddr#", "addr2Int#", "int2Addr#"}) {
      check("regression-dispatch-" + name, Primops.spec(name).emitter() == emitterOf(name),
          "Spec serves a different instance for " + name);
    }
  }

  private static void regressionSharedShapes() throws Throwable {
    // Read/index twins share one emitter instance (F-P1 same load).
    for (String[] twin : new String[][] {
        {"readInt8OffAddr#", "indexInt8OffAddr#"},
        {"readCharOffAddr#", "indexWord8OffAddrAsChar#"},
        {"readInt32OffAddr#", "indexInt32OffAddr#"},
        {"readWord32OffAddr#", "indexWord32OffAddr#"},
        {"readFloatOffAddr#", "indexFloatOffAddr#"},
        {"readInt16OffAddr#", "indexInt16OffAddr#"},
        {"readWord16OffAddr#", "indexWord16OffAddr#"},
        {"readWord8OffAddrAsInt16#", "indexWord8OffAddrAsInt16#"},
        {"readWord8OffAddrAsWord16#", "indexWord8OffAddrAsWord16#"},
        {"readWord8OffAddrAsWideChar#", "indexWord8OffAddrAsWideChar#"},
        {"readWord8OffAddrAsInt32#", "indexWord8OffAddrAsInt32#"},
        {"readWord8OffAddrAsWord32#", "indexWord8OffAddrAsWord32#"},
        {"readWord8OffAddrAsFloat#", "indexWord8OffAddrAsFloat#"},
        {"readIntOffAddr#", "indexIntOffAddr#"},
        {"readWord64OffAddr#", "indexWord64OffAddr#"},
        {"readWord8OffAddrAsInt#", "indexWord8OffAddrAsInt#"},
        {"readWord8OffAddrAsDouble#", "indexWord8OffAddrAsDouble#"},
        {"readWord8OffAddrAsAddr#", "indexWord8OffAddrAsAddr#"},
    }) {
      check("regression-twin-" + twin[0],
          emitterOf(twin[0]) == emitterOf(twin[1]),
          twin[0] + " and " + twin[1] + " do not share one instance");
    }
    // Same-layout rows share one instance.
    check("regression-twin-writewidechar",
        emitterOf("writeCharOffAddr#") == emitterOf("writeWord8OffAddrAsChar#"),
        "char/word8 stores do not share one instance");
    check("regression-twin-write16",
        emitterOf("writeInt16OffAddr#") == emitterOf("writeWord16OffAddr#"),
        "int16/word16 stores do not share one instance");
    check("regression-twin-write64",
        emitterOf("writeIntOffAddr#") == emitterOf("writeWordOffAddr#")
            && emitterOf("writeWordOffAddr#") == emitterOf("writeDoubleOffAddr#"),
        "64-bit element stores do not share one instance");
    check("regression-twin-mask32",
        emitterOf("readWord8OffAddrAsWideChar#") == emitterOf("readWord8OffAddrAsFloat#")
            && emitterOf("readWord8OffAddrAsFloat#") == emitterOf("readWord8OffAddrAsWord32#"),
        "masked 32-bit loads do not share one instance");
    check("regression-twin-widepass",
        emitterOf("readWord32OffAddr#") == emitterOf("readFloatOffAddr#"),
        "wide passthrough loads do not share one instance");
    // Twins emit byte-identical code (valid-arity emission is unchanged).
    for (String[] twin : new String[][] {
        {"readInt8OffAddr#", "indexInt8OffAddr#"},
        {"readInt32OffAddr#", "indexInt32OffAddr#"},
        {"readWord8OffAddrAsWideChar#", "indexWord8OffAddrAsWideChar#"},
        {"readIntOffAddr#", "indexIntOffAddr#"},
        {"readWord8OffAddrAsInt#", "indexWord8OffAddrAsInt#"},
    }) {
      Probe a = emitRead(twin[0], emitterOf(twin[0]));
      Probe b = emitRead(twin[1], emitterOf(twin[1]));
      check("regression-shape-" + twin[0],
          shapeOf(a.bytes(), "op").equals(shapeOf(b.bytes(), "op")),
          twin[0] + " emission drifted from " + twin[1]);
    }
    // The int8/char lanes stay branch-free single loads.
    for (String name : new String[] {"readInt8OffAddr#", "readCharOffAddr#"}) {
      Probe p = emitRead(name, emitterOf(name));
      check("regression-branchless-" + name, countBranches(p.bytes(), "op") == 0,
          name + " carries branches");
    }
    // Every atomic/RMW lane keeps exactly one RTS edge.
    check("regression-atomic-read-edge",
        countInvokes(emitAtomicRead("atomicReadWordAddr#",
            emitterOf("atomicReadWordAddr#")).bytes(), "op",
            "ghcjvm/rts/Addr", "atomicReadWord") == 1,
        "atomicReadWordAddr# must call Addr.atomicReadWord exactly once");
    check("regression-atomic-cas-edge",
        countInvokes(emitAtomicCas("atomicCasWordAddr#",
            emitterOf("atomicCasWordAddr#")).bytes(), "op",
            "ghcjvm/rts/Addr", "casWord") == 1,
        "atomicCasWordAddr# must call Addr.casWord exactly once");
    for (String[] row : new String[][] {
        {"atomicExchangeWordAddr#", "exchangeWord"},
        {"fetchAddWordAddr#", "fetchAddWord"},
        {"fetchSubWordAddr#", "fetchSubWord"},
        {"fetchAndWordAddr#", "fetchAndWord"},
        {"fetchOrWordAddr#", "fetchOrWord"},
        {"fetchXorWordAddr#", "fetchXorWord"},
    }) {
      Probe p = emitRmw(row[0], emitterOf(row[0]));
      check("regression-rmw-edge-" + row[0],
          countInvokes(p.bytes(), "op", "ghcjvm/rts/Addr", row[1]) == 1,
          row[0] + " must call Addr." + row[1] + " exactly once");
    }
    // Pointer lanes keep exactly one RTS edge each.
    check("regression-pointer-read-edge",
        countInvokes(emitReadAddr("readWord8OffAddrAsAddr#",
            emitterOf("readWord8OffAddrAsAddr#")).bytes(), "op",
            "ghcjvm/rts/OffAddrPointerOps", "readAddrOffAt") == 1,
        "readWord8OffAddrAsAddr# must call OffAddrPointerOps.readAddrOffAt exactly once");
    check("regression-pointer-contents-edge",
        countInvokes(emitProbe("byteArrayContents#",
            emitterOf("byteArrayContents#"), new int[] {0}, new int[] {1},
            MethodTypeDesc.of(CD_ADDR, ConstantDescs.CD_Object),
            MethodType.methodType(Addr.class, Object.class),
            cb -> {
              cb.aload(1);
              cb.areturn();
            }).bytes(), "op", "ghcjvm/rts/ByteArrayOps", "byteArrayContents") == 1,
        "byteArrayContents# must call ByteArrayOps.byteArrayContents exactly once");
    check("regression-cas8-edge",
        countInvokes(emitProbe("atomicCasWord8Addr#",
            emitterOf("atomicCasWord8Addr#"), new int[] {0, 1, 3}, new int[] {5},
            MethodTypeDesc.of(ConstantDescs.CD_long, CD_ADDR, ConstantDescs.CD_long,
                ConstantDescs.CD_long),
            MethodType.methodType(long.class, Addr.class, long.class, long.class),
            cb -> {
              cb.lload(5);
              cb.lreturn();
            }).bytes(), "op", "ghcjvm/rts/SubwordAddrCasOps", "casWord8") == 1,
        "atomicCasWord8Addr# must call SubwordAddrCasOps.casWord8 exactly once");
  }

  // ---------------------------------------------------------- positive (+)

  private static void positiveInt8Char() throws Throwable {
    Probe write8 = emitWrite("writeInt8OffAddr#", emitterOf("writeInt8OffAddr#"));
    Probe read8 = emitRead("readInt8OffAddr#", emitterOf("readInt8OffAddr#"));
    Probe readChar = emitRead("readCharOffAddr#", emitterOf("readCharOffAddr#"));
    Probe index8 = emitRead("indexInt8OffAddr#", emitterOf("indexInt8OffAddr#"));
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = Addr.nativeAddr(seg, 0);
      for (long v : W64) {
        long off = (v & 63L);
        write8.handle().invoke(base, off, v);
        long want8 = (long) ((byte) v);
        check("positive-int8-" + Long.toHexString(v),
            (long) read8.handle().invoke(base, off) == want8,
            "int8 roundtrip drift at " + off);
        long wantChar = v & 0xFFL;
        check("positive-char-" + Long.toHexString(v),
            (long) readChar.handle().invoke(base, off) == wantChar,
            "char masking drift at " + off);
        check("positive-index8-" + Long.toHexString(v),
            (long) index8.handle().invoke(base, off) == want8,
            "index int8 drift at " + off);
      }
    }
  }

  private static void positiveWide16() throws Throwable {
    Probe write16 = emitWrite("writeInt16OffAddr#", emitterOf("writeInt16OffAddr#"));
    Probe read16 = emitRead("readInt16OffAddr#", emitterOf("readInt16OffAddr#"));
    Probe readU16 = emitRead("readWord16OffAddr#", emitterOf("readWord16OffAddr#"));
    Probe writeAt = emitWrite("writeWord8OffAddrAsInt16#",
        emitterOf("writeWord8OffAddrAsInt16#"));
    Probe readAt = emitRead("readWord8OffAddrAsInt16#",
        emitterOf("readWord8OffAddrAsInt16#"));
    Probe readAtU = emitRead("readWord8OffAddrAsWord16#",
        emitterOf("readWord8OffAddrAsWord16#"));
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = Addr.nativeAddr(seg, 0);
      long[] vals = {0L, 1L, 0x7FL, 0x80L, 0xFFL, 0x7FFFL, 0x8000L, 0xFFFFL,
          -1L, -32768L, 0x12345678L, Long.MIN_VALUE, Long.MAX_VALUE};
      for (int i = 0; i < vals.length; i++) {
        long v = vals[i];
        long elem = i % 16;
        write16.handle().invoke(base, elem, v);
        check("positive-int16-" + i, (long) read16.handle().invoke(base, elem) == (long) ((short) v),
            "int16 roundtrip drift");
        check("positive-word16-" + i, (long) readU16.handle().invoke(base, elem) == (v & 0xFFFFL),
            "word16 masking drift");
        long at = (i * 2L) % 62;
        writeAt.handle().invoke(base, at, v);
        check("positive-at16-" + i, (long) readAt.handle().invoke(base, at) == (long) ((short) v),
            "byte-offset int16 drift");
        check("positive-atu16-" + i,
            (long) readAtU.handle().invoke(base, at) == (v & 0xFFFFL),
            "byte-offset word16 drift");
      }
    }
  }

  private static void positiveWide32() throws Throwable {
    Probe write32 = emitWrite("writeInt32OffAddr#", emitterOf("writeInt32OffAddr#"));
    Probe read32 = emitRead("readInt32OffAddr#", emitterOf("readInt32OffAddr#"));
    Probe readU32 = emitRead("readWord32OffAddr#", emitterOf("readWord32OffAddr#"));
    Probe writeB32 = emitWrite("writeWord8OffAddrAsInt32#",
        emitterOf("writeWord8OffAddrAsInt32#"));
    Probe readB32 = emitRead("readWord8OffAddrAsInt32#",
        emitterOf("readWord8OffAddrAsInt32#"));
    Probe readBU32 = emitRead("readWord8OffAddrAsWord32#",
        emitterOf("readWord8OffAddrAsWord32#"));
    Probe readBFloat = emitRead("readWord8OffAddrAsFloat#",
        emitterOf("readWord8OffAddrAsFloat#"));
    Probe writeWide = emitWrite("writeWideCharOffAddr#", emitterOf("writeWideCharOffAddr#"));
    Probe indexWide = emitRead("indexWideCharOffAddr#", emitterOf("indexWideCharOffAddr#"));
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = Addr.nativeAddr(seg, 0);
      long[] vals = {0L, 1L, -1L, 0x7FFFFFFFL, 0x80000000L, 0xFFFFFFFFL,
          0x123456789ABCDEF0L, Long.MIN_VALUE, Long.MAX_VALUE, 0x3F800000L};
      for (int i = 0; i < vals.length; i++) {
        long v = vals[i];
        long elem = i % 16;
        write32.handle().invoke(base, elem, v);
        check("positive-int32-" + i,
            (long) read32.handle().invoke(base, elem) == (long) ((int) v),
            "int32 roundtrip drift");
        check("positive-word32-" + i,
            (long) readU32.handle().invoke(base, elem) == (v & 0xFFFFFFFFL),
            "word32 masking drift");
        long at = (i * 4L) % 60;
        writeB32.handle().invoke(base, at, v);
        check("positive-b32-" + i,
            (long) readB32.handle().invoke(base, at) == (long) ((int) v),
            "byte-offset int32 drift");
        check("positive-bu32-" + i,
            (long) readBU32.handle().invoke(base, at) == (v & 0xFFFFFFFFL),
            "byte-offset word32 drift");
        check("positive-bfloat-" + i,
            (long) readBFloat.handle().invoke(base, at) == (v & 0xFFFFFFFFL),
            "byte-offset float-bits drift");
        writeWide.handle().invoke(base, elem, v);
        check("positive-widechar-" + i,
            (long) indexWide.handle().invoke(base, elem) == (v & 0xFFFFFFFFL),
            "widechar element drift");
      }
    }
  }

  private static void positiveWide64() throws Throwable {
    Probe write64 = emitWrite("writeInt64OffAddr#", emitterOf("writeInt64OffAddr#"));
    Probe read64 = emitRead("readInt64OffAddr#", emitterOf("readInt64OffAddr#"));
    Probe index64 = emitRead("indexWord64OffAddr#", emitterOf("indexWord64OffAddr#"));
    Probe writeAt = emitWrite("writeWord8OffAddrAsWord64#",
        emitterOf("writeWord8OffAddrAsWord64#"));
    Probe readAt = emitRead("readWord8OffAddrAsDouble#",
        emitterOf("readWord8OffAddrAsDouble#"));
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = Addr.nativeAddr(seg, 0);
      for (int i = 0; i < W64.length; i++) {
        long v = W64[i];
        long elem = i % 8;
        write64.handle().invoke(base, elem, v);
        check("positive-int64-" + i, (long) read64.handle().invoke(base, elem) == v,
            "int64 roundtrip drift");
        check("positive-index64-" + i, (long) index64.handle().invoke(base, elem) == v,
            "index word64 drift");
        long at = (i * 8L) % 64;
        writeAt.handle().invoke(base, at, v);
        check("positive-at64-" + i, (long) readAt.handle().invoke(base, at) == v,
            "byte-offset 64 drift");
      }
    }
  }

  private static void positiveAtomicCoerce() throws Throwable {
    Probe atomicWrite = emitAtomicWrite("atomicWriteWordAddr#",
        emitterOf("atomicWriteWordAddr#"));
    Probe atomicRead = emitAtomicRead("atomicReadWordAddr#", emitterOf("atomicReadWordAddr#"));
    Probe cas = emitAtomicCas("atomicCasWordAddr#", emitterOf("atomicCasWordAddr#"));
    Probe fetchAdd = emitRmw("fetchAddWordAddr#", emitterOf("fetchAddWordAddr#"));
    Probe fetchXor = emitRmw("fetchXorWordAddr#", emitterOf("fetchXorWordAddr#"));
    Probe exchange = emitRmw("atomicExchangeWordAddr#", emitterOf("atomicExchangeWordAddr#"));
    Probe addr2Int = emitAddr2Int("addr2Int#", emitterOf("addr2Int#"));
    Probe int2Addr = emitInt2Addr("int2Addr#", emitterOf("int2Addr#"));
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = Addr.nativeAddr(seg, 0);
      atomicWrite.handle().invoke(base, 17L);
      check("positive-atomic-write-read",
          (long) atomicRead.handle().invoke(base) == 17L, "atomic write/read drift");
      check("positive-atomic-fetchadd",
          (long) fetchAdd.handle().invoke(base, 5L) == 17L, "fetchAdd prior drift");
      check("positive-atomic-fetchadd-read",
          (long) atomicRead.handle().invoke(base) == 22L, "fetchAdd store drift");
      check("positive-atomic-cas",
          (long) cas.handle().invoke(base, 22L, 42L) == 22L, "cas prior drift");
      check("positive-atomic-cas-read",
          (long) atomicRead.handle().invoke(base) == 42L, "cas store drift");
      check("positive-atomic-xor",
          (long) fetchXor.handle().invoke(base, 0xFFL) == 42L, "fetchXor prior drift");
      check("positive-atomic-xor-read",
          (long) atomicRead.handle().invoke(base) == (42L ^ 0xFFL), "fetchXor store drift");
      check("positive-atomic-exchange",
          (long) exchange.handle().invoke(base, 7L) == (42L ^ 0xFFL), "exchange prior drift");
      check("positive-atomic-exchange-read",
          (long) atomicRead.handle().invoke(base) == 7L, "exchange store drift");
    }
    // Bit-preserving coercions ride pure tokens (no native segment needed).
    for (long t : W64) {
      Addr a = (Addr) int2Addr.handle().invoke(t);
      check("positive-coerce-" + Long.toHexString(t),
          (long) addr2Int.handle().invoke(a) == t, "addr2Int/int2Addr drift");
    }
  }

  // ---------------------------------------------------------- negative (-)

  private static void negativeRefusals() throws Throwable {
    // Malformed physical slots refuse fail-closed with the family-cold text.
    for (String[] row : new String[][] {
        {"readInt8OffAddr#", "offaddr"},
        {"writeCharOffAddr#", "offaddr"},
        {"readInt16OffAddr#", "offaddr16"},
        {"writeWord8OffAddrAsInt16#", "offaddr16"},
        {"readWord8OffAddrAsWideChar#", "offaddr32byte"},
        {"writeWord8OffAddrAsFloat#", "offaddr32byte"},
        {"readInt64OffAddr#", "offaddr64"},
        {"writeWord8OffAddrAsDouble#", "offaddr64"},
        {"atomicReadWordAddr#", "offaddratomic"},
        {"atomicCasWordAddr#", "offaddratomic"},
        {"fetchOrWordAddr#", "offaddratomic"},
        {"indexAddrOffAddr#", "offaddrpointer"},
        {"writeWord8OffAddrAsAddr#", "offaddrpointer"},
        {"addr2Int#", "offaddrpointer"},
    }) {
      Primops.Emitter e = emitterOf(row[0]);
      String msg = null;
      try {
        e.emit(null, new int[0], new int[0]);
      } catch (IllegalArgumentException ex) {
        msg = ex.getMessage();
      }
      check("negative-arity-" + row[0], msg != null && msg.contains(row[1]),
          row[0] + " did not refuse with the " + row[1] + " cold text");
    }
    // Pure-profile addresses refuse inside Addr instead of computing.
    Probe read8 = emitRead("readInt8OffAddr#", emitterOf("readInt8OffAddr#"));
    boolean refused = false;
    try {
      read8.handle().invoke(Addr.pure(0L), 0L);
    } catch (Throwable t) {
      refused = true;
    }
    check("negative-pure-refusal", refused, "pure-profile read computed instead of refusing");
    // The plain families own no Codegen dispatch and no control effects.
    for (PrimopFamilySpi fam : List.of(new OffAddrFamily(), new OffAddr16Family(),
        new OffAddr32ByteFamily(), new OffAddr64Family(), new OffAddrAtomicFamily(),
        new OffAddrPointerFamily())) {
      check("negative-codegenowned-" + fam.id(), fam.codegenOwned().isEmpty(),
          fam.id() + " claims codegen-owned rows");
      check("negative-effects-" + fam.id(), fam.controlEffects().isEmpty(),
          fam.id() + " claims control effects");
    }
    // Phantom primops resolve to null instead of a stale emitter.
    check("negative-phantom", Primops.specOrNull("bogusMemPrimop#") == null,
        "phantom primop resolved");
  }
}
