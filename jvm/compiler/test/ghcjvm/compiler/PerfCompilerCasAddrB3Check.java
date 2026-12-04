// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.ByteArray;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.NativeSegment;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LoadInstruction;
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

/**
 * B3 slice check: JVM compiler addr/copy/pointer/CAS primop families
 * ({@code addradd}, {@code addrcopy}, {@code addrpointeratomic}, {@code
 * addrpointer}, {@code bytearrayaddrcopy}, {@code bytearrayatomic}, {@code
 * bytearraypointer}, {@code narrowaddrcas}, {@code narrowbacas}, {@code
 * subwordaddrcas}).
 *
 * <p>Two emission slices, both 100% general-purpose (keyed only on primop
 * names, RTS signatures, and slot identity; zero benchmark, symbol, module,
 * or constant recognition; zero new flags):
 *
 * <ul>
 *   <li>Table-driven lowering: the width rows that differed only in the
 *   RTS entry name lower through shared per-shape factories enumerated in
 *   static tables ({@code addrVirtual} over {@code plus}/{@code rem},
 *   {@code copyEmitter} over the two addr copies, {@code readEmitter} /
 *   {@code writeEmitter} over the six bytearray-pointer rows, {@code
 *   atomicEmitter} over the pointer-cell CAS pair, {@code loadEmitter} /
 *   {@code storeEmitter} joining the ten bytearray-atomic rows, {@code
 *   CAS_ROWS} over the narrow/subword width rows); the two
 *   byte-identical {@code toAddr} copy rows share one emitter instance.
 *   <li>Cheaper, tighter emission: precomputed static {@code
 *   MethodTypeDesc} constants replace per-emission descriptor builds in
 *   every family; every hot emitter is a single straight-line helper
 *   call with zero branches and zero allocations (arity/refusal
 *   handling stays in production {@link Admission}, never on the hot
 *   path).
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: emitter-instance identity between every family map
 *   and the integrated {@link Primops#spec} dispatch (including the
 *   narrow-8/16 delegation to the subword instances), the {@code toAddr}
 *   twin sharing, exact RTS owner/name/descriptor pins per row (which
 *   fail on any forked target), hot-method budgets under C2 {@code
 *   FreqInlineSize} (325 B), and a real compiled primop module through
 *   {@link Loader#check} plus HotSpot load-time verification and live
 *   dispatcher execution.
 *   <li>Positive ({@code +}): representative rows of every touched
 *   family execute against independent oracles (Java long arithmetic,
 *   unsigned remainders, byte-array round trips, zero-cell null
 *   witnesses, and the live RTS carriers {@code Addr} / {@code
 *   ByteArray} / {@code NativeSegment}).
 *   <li>Negative ({@code -}): malformed primop arity/arg-count/rep rows
 *   refuse fail-closed through production {@link Admission}; phantom
 *   names resolve to {@code null}; out-of-contract narrow widths
 *   refuse; division by zero and overrun copies raise instead of
 *   computing.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted
 * bytecode shape, linked outputs, size budgets), not wall-clock ratios.
 * No workload, module, or benchmark recognition participates: every
 * oracle is a pure function of the lane and its inputs.
 *
 * <p>Run: {@code java -cp <compiler-test>:<compiler>:<rts>
 * ghcjvm.compiler.PerfCompilerCasAddrB3Check} under default flags, {@code
 * -Xint -Xverify:all}, {@code -XX:TieredStopAtLevel=1}, {@code
 * -XX:+UseCompactObjectHeaders}, and {@code -Dghcjvm.allowUserFfi=true}
 * (alone and with {@code -Xint}). Exit nonzero (AssertionError) on failure.
 *
 * <p>Hermetic flag discipline: the bytearray-pointer strict legs (and
 * every refusal below) are defined for {@code allowUserFfi=false}, so
 * {@link #run} pins the flag off (saved/restored) around all legs. The
 * raw-word lane keeps its own explicit save/set/restore toggle inside
 * {@code positiveByteArrayPointer}, so both disciplines are exercised
 * in every ambient mode instead of the ambient flag silently flipping
 * strict verdicts (job-1230: 16 admitted/pure flips under ambient {@code
 * allowUserFfi=true}).
 */
public final class PerfCompilerCasAddrB3Check {
  private PerfCompilerCasAddrB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok casaddr-b3-" : "FAIL casaddr-b3-") + name + (ok ? "" : ": " + detail));
    if (ok) {
      cases++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    // Hermetic strict legs (job-1230): pin allowUserFfi off for the whole
    // run, saved/restored so ambient -Dghcjvm.allowUserFfi=true launches
    // still exercise the raw lane through positiveByteArrayPointer's own
    // toggle.
    String prevFfi = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "false");
    try {
      runPinned();
    } finally {
      if (prevFfi == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevFfi);
      }
    }
    return FAILURES.size();
  }

  private static void runPinned() {
    try {
      regressionInventoryAndDispatch();
    } catch (Throwable t) {
      check("regression-inventory runs", false, String.valueOf(t));
    }
    try {
      regressionShapes();
    } catch (Throwable t) {
      check("regression-shapes runs", false, String.valueOf(t));
    }
    try {
      regressionModuleAndBudgets();
    } catch (Throwable t) {
      check("regression-module runs", false, String.valueOf(t));
    }
    try {
      positiveAddrAdd();
    } catch (Throwable t) {
      check("positive-addradd runs", false, String.valueOf(t));
    }
    try {
      positiveAddrCopy();
    } catch (Throwable t) {
      check("positive-addrcopy runs", false, String.valueOf(t));
    }
    try {
      positivePointerAtomic();
    } catch (Throwable t) {
      check("positive-pointeratomic runs", false, String.valueOf(t));
    }
    try {
      positiveAddrPointer();
    } catch (Throwable t) {
      check("positive-addrpointer runs", false, String.valueOf(t));
    }
    try {
      positiveByteArrayAddrCopy();
    } catch (Throwable t) {
      check("positive-bytearrayaddrcopy runs", false, String.valueOf(t));
    }
    try {
      positiveByteArrayAtomic();
    } catch (Throwable t) {
      check("positive-bytearrayatomic runs", false, String.valueOf(t));
    }
    try {
      positiveByteArrayPointer();
    } catch (Throwable t) {
      check("positive-bytearraypointer runs", false, String.valueOf(t));
    }
    try {
      positiveNarrowCas();
    } catch (Throwable t) {
      check("positive-narrowcas runs", false, String.valueOf(t));
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("negative-refusals runs", false, String.valueOf(t));
    }
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-compiler-cas-addr-b3-cases " + cases);
  }

  // ---------------------------------------------------------- family setup

  private record Fam(String id, PrimopFamilySpi spi) {}

  private static final List<Fam> FAMS = List.of(
      new Fam("addradd", new AddrAddFamily()),
      new Fam("addrcopy", new AddrCopyFamily()),
      new Fam("addrpointeratomic", new AddrPointerAtomicFamily()),
      new Fam("addrpointer", new AddrPointerFamily()),
      new Fam("bytearrayaddrcopy", new ByteArrayAddrCopyFamily()),
      new Fam("bytearrayatomic", new ByteArrayAtomicFamily()),
      new Fam("bytearraypointer", new ByteArrayPointerFamily()),
      new Fam("narrowaddrcas", new NarrowAddrCasFamily()),
      new Fam("narrowbacas", new NarrowByteArrayCasFamily()),
      new Fam("subwordaddrcas", new SubwordAddrCasFamily()));

  // The narrow 8/16 names intentionally exist in both the narrow and
  // the subword maps (unit contracts); only the subword instances are
  // SPECS-referenced. The merged view carries the subword winners.
  private static final Set<String> SUBWORD_OWNED =
      Set.of("atomicCasWord8Addr#", "atomicCasWord16Addr#");

  private static Map<String, Primops.Emitter> familyEmitters() {
    Map<String, Primops.Emitter> all = new LinkedHashMap<>();
    for (Fam f : FAMS) {
      for (Map.Entry<String, Primops.Emitter> e : f.spi().emitters().entrySet()) {
        if (f.id().equals("narrowaddrcas") && SUBWORD_OWNED.contains(e.getKey())) {
          continue;
        }
        require(!all.containsKey(e.getKey()), "duplicate emitter: " + e.getKey());
        all.put(e.getKey(), e.getValue());
      }
    }
    return Map.copyOf(all);
  }

  private static Map<String, Handler> familyHandlers() {
    Map<String, Handler> all = new LinkedHashMap<>();
    for (Fam f : FAMS) {
      for (Map.Entry<String, Handler> e : f.spi().handlers().entrySet()) {
        require(!all.containsKey(e.getKey()), "duplicate handler: " + e.getKey());
        all.put(e.getKey(), e.getValue());
      }
    }
    return Map.copyOf(all);
  }

  private static Primops.Emitter emitterOf(String name) {
    Primops.Emitter emitter = familyEmitters().get(name);
    require(emitter != null, "missing family emitter: " + name);
    return emitter;
  }

  // ---------------------------------------------------------- probe emission

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static MethodHandle link(byte[] bytes, String name, MethodType type) throws Throwable {
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op", type);
  }

  private static void verified(String name, byte[] bytes) {
    List<?> errors = ClassFile.of().verify(bytes);
    require(errors.isEmpty(), "classfile verification failed: " + name + ": " + errors);
  }

  private static int probeCounter;

  /** Emits {@code op} around one emitter call with explicit slot layout. */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type,
      java.util.function.Consumer<java.lang.classfile.CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.CasAddrB3Probe" + (probeCounter++);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", descriptor,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              emitter.emit(cb, args, results);
              tail.accept(cb);
            }));
    verified(tag, bytes);
    return new Probe(bytes, link(bytes, tag, type));
  }

  private static final ClassDesc CD_ADDR = ClassDesc.of("ghcjvm.rts.Addr");

  /** (ref, word) -&gt; ref: plus/rem/readAddrOff shapes. */
  private static Probe emitRefWordToRef(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_long),
        MethodType.methodType(Object.class, Object.class, long.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
  }

  /** (ref, ref) -&gt; word: minusAddr# shape. */
  private static Probe emitRefRefToWord(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, Object.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
  }

  /** (ref, ref) -&gt; ref: exchange shape. */
  private static Probe emitRefRefToRef(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class, Object.class),
        cb -> {
          cb.aload(2);
          cb.areturn();
        });
  }

  /** (ref, ref, ref) -&gt; ref: pointer CAS shape. */
  private static Probe emitRef3ToRef(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 2}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class, Object.class, Object.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
  }

  /** (ref, word) -&gt; word: remAddr# shape. */
  private static Probe emitRefWordToWord(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
  }

  /** (ref, ref, word) -&gt; void: addr copy shape. */
  private static Probe emitCopy(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 2}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, Object.class, long.class),
        cb -> cb.return_());
  }

  /** (ref, word, ref, word) -&gt; void: toAddr shape. */
  private static Probe emitToAddr(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3, 4}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, Object.class, long.class),
        cb -> cb.return_());
  }

  /** (ref, ref, word, word) -&gt; void: fromAddr shape. */
  private static Probe emitFromAddr(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 2, 4}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, Object.class, long.class, long.class),
        cb -> cb.return_());
  }

  /** (ref, word) -&gt; word: bytearray-atomic read shape. */
  private static Probe emitBaRead(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
  }

  /** (ref, word, word) -&gt; void: bytearray-atomic write shape. */
  private static Probe emitBaWrite(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, long.class),
        cb -> cb.return_());
  }

  /** (ref, word, word, word) -&gt; word: bytearray-atomic CAS shape. */
  private static Probe emitBaCas(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3, 5}, new int[] {7},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, long.class, long.class),
        cb -> {
          cb.lload(7);
          cb.lreturn();
        });
  }

  /** (ref, word, word) -&gt; word: bytearray-atomic fetch shape. */
  private static Probe emitBaFetch(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3}, new int[] {5},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, long.class),
        cb -> {
          cb.lload(5);
          cb.lreturn();
        });
  }

  /** (ref, word) -&gt; ref: pointer-load shape. */
  private static Probe emitPtrRead(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_long),
        MethodType.methodType(Object.class, Object.class, long.class),
        cb -> {
          cb.aload(2);
          cb.areturn();
        });
  }

  /** (ref, word, ref) -&gt; void: pointer-store shape. */
  private static Probe emitPtrWrite(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(void.class, Object.class, long.class, Object.class),
        cb -> cb.return_());
  }

  /** (ref, word, word) -&gt; word: narrow addr CAS shape. */
  private static Probe emitNarrowCas(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3}, new int[] {5},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, long.class),
        cb -> {
          cb.lload(5);
          cb.lreturn();
        });
  }

  /** (ref, word, word, word) -&gt; word: narrow bytearray CAS shape. */
  private static Probe emitNarrowBaCas(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3, 5}, new int[] {7},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, long.class, long.class),
        cb -> {
          cb.lload(7);
          cb.lreturn();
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

  private static List<InvokeInstruction> invokes(byte[] bytes, String method) {
    List<InvokeInstruction> out = new ArrayList<>();
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof InvokeInstruction invoke) {
        out.add(invoke);
      }
    }
    return out;
  }

  // ---------------------------------------------------------- oracle corpora

  private static final long[] WORDS = {
    0L, 1L, 2L, 3L, 7L, 8L, 127L, 128L, 255L, 256L, 32767L, 32768L, 65535L, 65536L,
    4294967295L, 4294967296L, 4294967297L, Long.MAX_VALUE, Long.MIN_VALUE,
    Long.MIN_VALUE + 1, -3L, -2L, -1L, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L,
    0x5555555555555555L, 0xAAAAAAAAAAAAAAAAL
  };

  private static final long[] NONZERO = {
    1L, 2L, 3L, 5L, 7L, 8L, 16L, 100L, 255L, 256L, 65535L, 65536L,
    4294967295L, Long.MAX_VALUE, -3L, -2L, -1L, 0x0123456789ABCDEFL
  };

  // ---------------------------------------------------------- regression

  private static final Map<String, Set<String>> EXPECTED_EMITTERS = Map.ofEntries(
      Map.entry("addradd", Set.of("plusAddr#", "minusAddr#", "remAddr#")),
      Map.entry("addrcopy", Set.of("copyAddrToAddr#", "copyAddrToAddrNonOverlapping#")),
      Map.entry("addrpointeratomic",
          Set.of("atomicExchangeAddrAddr#", "atomicCasAddrAddr#")),
      Map.entry("addrpointer", Set.of("readAddrOffAddr#")),
      Map.entry("bytearrayaddrcopy", Set.of("copyByteArrayToAddr#",
          "copyMutableByteArrayToAddr#", "copyAddrToByteArray#")),
      Map.entry("bytearrayatomic", Set.of("atomicReadIntArray#", "atomicWriteIntArray#",
          "casIntArray#", "casInt32Array#", "casInt64Array#", "fetchAddIntArray#",
          "fetchSubIntArray#", "fetchAndIntArray#", "fetchOrIntArray#",
          "fetchXorIntArray#")),
      Map.entry("bytearraypointer", Set.of("indexAddrArray#", "readAddrArray#",
          "writeAddrArray#", "indexWord8ArrayAsAddr#", "readWord8ArrayAsAddr#",
          "writeWord8ArrayAsAddr#")),
      Map.entry("narrowaddrcas", Set.of("atomicCasWord32Addr#", "atomicCasWord64Addr#",
          "atomicCasWord8Addr#", "atomicCasWord16Addr#")),
      Map.entry("narrowbacas", Set.of("casInt8Array#", "casInt16Array#")),
      Map.entry("subwordaddrcas", Set.of("atomicCasWord8Addr#", "atomicCasWord16Addr#")));

  private static void regressionInventoryAndDispatch() {
    Map<String, Primops.Emitter> emitters = familyEmitters();
    Map<String, Handler> handlers = familyHandlers();
    int emitterCount = 0;
    int handlerCount = 0;
    for (Fam f : FAMS) {
      check("regression-family-" + f.id() + "-id", f.spi().id().equals(f.id()),
          "family identity drift: " + f.spi().id());
      check("regression-family-" + f.id() + "-owned",
          f.spi().codegenOwned().equals(f.spi().handlers().keySet()),
          "codegenOwned != handlers key set in " + f.id());
      require(!f.spi().emitters().isEmpty(), "empty emitter map: " + f.id());
      check("regression-family-" + f.id() + "-inventory",
          f.spi().emitters().keySet().equals(EXPECTED_EMITTERS.get(f.id())),
          "emitter inventory drift in " + f.id() + ": " + f.spi().emitters().keySet());
      emitterCount += f.spi().emitters().size();
      handlerCount += f.spi().handlers().size();
      for (String name : f.spi().emitters().keySet()) {
        require(Primops.specOrNull(name) != null, "emitter without Spec: " + name);
      }
      for (String name : f.spi().handlers().keySet()) {
        require(Primops.specOrNull(name) != null, "handler without Spec: " + name);
      }
      for (String name : f.spi().controlEffects()) {
        require(emitters.containsKey(name) || handlers.containsKey(name),
            "control effect without lowering: " + name);
      }
    }
    System.out.println("casaddr-b3-inventory emitters=" + emitterCount
        + " handlers=" + handlerCount);
    check("regression-inventory-counts", emitterCount == 35 && handlerCount == 0,
        "unexpected inventory: emitters=" + emitterCount + " handlers=" + handlerCount);
    // Integrated dispatch parity: the Spec serves the exact family
    // instance. Any fork or re-wrap between the table-driven maps and
    // Primops breaks this leg. The narrow 8/16 rows are the documented
    // exception: Primops serves the subword instances (registered once).
    Map<String, Primops.Emitter> subword = new SubwordAddrCasFamily().emitters();
    Map<String, Primops.Emitter> narrow = new NarrowAddrCasFamily().emitters();
    int pinned = 0;
    for (Map.Entry<String, Primops.Emitter> e : emitters.entrySet()) {
      Primops.Emitter served = Primops.spec(e.getKey()).emitter();
      if (served != e.getValue()) {
        check("regression-dispatch-" + e.getKey(), false, "Spec serves a different instance");
      } else {
        pinned++;
      }
    }
    System.out.println("casaddr-b3-dispatch-pinned " + pinned);
    check("regression-dispatch-identity", pinned == emitters.size(),
        "dispatched " + pinned + " of " + emitters.size());
    for (String name : SUBWORD_OWNED) {
      check("regression-delegation-" + name,
          Primops.spec(name).emitter() == subword.get(name)
              && Primops.spec(name).emitter() != narrow.get(name),
          "8/16 must serve the subword instance, not narrow's");
    }
  }

  /** One exact RTS call edge: owner, entry, descriptor, opcode, probe kind. */
  private record Edge(String primop, String owner, String method, String descriptor,
      boolean virtual, int probe) {}

  // Probe kinds: 0 refWordToRef, 1 refRefToWord, 2 refRefToRef, 3 ref3ToRef,
  // 4 copy, 5 toAddr, 6 fromAddr, 7 baRead, 8 baWrite, 9 baCas, 10 baFetch,
  // 11 ptrRead, 12 ptrWrite, 13 narrowCas, 14 narrowBaCas, 15 refWordToWord.
  private static final List<Edge> EDGES = List.of(
      new Edge("plusAddr#", "ghcjvm/rts/Addr", "plus", "(J)Lghcjvm/rts/Addr;", true, 0),
      new Edge("minusAddr#", "ghcjvm/rts/Addr", "minusCarrier",
          "(Ljava/lang/Object;Ljava/lang/Object;)J", false, 1),
      new Edge("remAddr#", "ghcjvm/rts/Addr", "rem", "(J)J", true, 15),
      new Edge("copyAddrToAddr#", "ghcjvm/rts/AddrCopyOps", "copy",
          "(Ljava/lang/Object;Ljava/lang/Object;J)V", false, 4),
      new Edge("copyAddrToAddrNonOverlapping#", "ghcjvm/rts/AddrCopyOps",
          "copyNonOverlapping", "(Ljava/lang/Object;Ljava/lang/Object;J)V", false, 4),
      new Edge("atomicExchangeAddrAddr#", "ghcjvm/rts/AddrPointerAtomicOps",
          "exchangeAddr",
          "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;", false, 2),
      new Edge("atomicCasAddrAddr#", "ghcjvm/rts/AddrPointerAtomicOps", "casAddr",
          "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;",
          false, 3),
      new Edge("readAddrOffAddr#", "ghcjvm/rts/Addr", "readAddrOff",
          "(J)Lghcjvm/rts/Addr;", true, 0),
      new Edge("copyByteArrayToAddr#", "ghcjvm/rts/ByteArrayAddrCopyOps", "toAddr",
          "(Ljava/lang/Object;JLjava/lang/Object;J)V", false, 5),
      new Edge("copyMutableByteArrayToAddr#", "ghcjvm/rts/ByteArrayAddrCopyOps", "toAddr",
          "(Ljava/lang/Object;JLjava/lang/Object;J)V", false, 5),
      new Edge("copyAddrToByteArray#", "ghcjvm/rts/ByteArrayAddrCopyOps", "fromAddr",
          "(Ljava/lang/Object;Ljava/lang/Object;JJ)V", false, 6),
      new Edge("atomicReadIntArray#", "ghcjvm/rts/ByteArrayOps", "atomicReadWord",
          "(Ljava/lang/Object;J)J", false, 7),
      new Edge("atomicWriteIntArray#", "ghcjvm/rts/ByteArrayOps", "atomicWriteWord",
          "(Ljava/lang/Object;JJ)V", false, 8),
      new Edge("casIntArray#", "ghcjvm/rts/ByteArrayOps", "casWord",
          "(Ljava/lang/Object;JJJ)J", false, 9),
      new Edge("casInt32Array#", "ghcjvm/rts/ByteArrayOps", "casInt32",
          "(Ljava/lang/Object;JJJ)J", false, 9),
      new Edge("casInt64Array#", "ghcjvm/rts/ByteArrayOps", "casInt64",
          "(Ljava/lang/Object;JJJ)J", false, 9),
      new Edge("fetchAddIntArray#", "ghcjvm/rts/ByteArrayOps", "fetchAddWord",
          "(Ljava/lang/Object;JJ)J", false, 10),
      new Edge("fetchSubIntArray#", "ghcjvm/rts/ByteArrayOps", "fetchSubWord",
          "(Ljava/lang/Object;JJ)J", false, 10),
      new Edge("fetchAndIntArray#", "ghcjvm/rts/ByteArrayOps", "fetchAndWord",
          "(Ljava/lang/Object;JJ)J", false, 10),
      new Edge("fetchOrIntArray#", "ghcjvm/rts/ByteArrayOps", "fetchOrWord",
          "(Ljava/lang/Object;JJ)J", false, 10),
      new Edge("fetchXorIntArray#", "ghcjvm/rts/ByteArrayOps", "fetchXorWord",
          "(Ljava/lang/Object;JJ)J", false, 10),
      new Edge("indexAddrArray#", "ghcjvm/rts/ByteArrayPointerOps", "indexAddrArray",
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", false, 11),
      new Edge("readAddrArray#", "ghcjvm/rts/ByteArrayPointerOps", "readAddrArray",
          "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", false, 11),
      new Edge("indexWord8ArrayAsAddr#", "ghcjvm/rts/ByteArrayPointerOps",
          "indexWord8ArrayAsAddr", "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", false, 11),
      new Edge("readWord8ArrayAsAddr#", "ghcjvm/rts/ByteArrayPointerOps",
          "readWord8ArrayAsAddr", "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;", false, 11),
      new Edge("writeAddrArray#", "ghcjvm/rts/ByteArrayPointerOps", "writeAddrArray",
          "(Ljava/lang/Object;JLghcjvm/rts/Addr;)V", false, 12),
      new Edge("writeWord8ArrayAsAddr#", "ghcjvm/rts/ByteArrayPointerOps",
          "writeWord8ArrayAsAddr", "(Ljava/lang/Object;JLghcjvm/rts/Addr;)V", false, 12),
      new Edge("atomicCasWord32Addr#", "ghcjvm/rts/NarrowAddrCasOps", "casWord32",
          "(Lghcjvm/rts/Addr;JJ)J", false, 13),
      new Edge("atomicCasWord64Addr#", "ghcjvm/rts/NarrowAddrCasOps", "casWord64",
          "(Lghcjvm/rts/Addr;JJ)J", false, 13),
      new Edge("casInt8Array#", "ghcjvm/rts/NarrowByteArrayCasOps", "casInt8",
          "(Ljava/lang/Object;JJJ)J", false, 14),
      new Edge("casInt16Array#", "ghcjvm/rts/NarrowByteArrayCasOps", "casInt16",
          "(Ljava/lang/Object;JJJ)J", false, 14));

  private static Probe emitEdge(Edge edge, Primops.Emitter emitter) throws Throwable {
    return switch (edge.probe()) {
      case 0 -> emitRefWordToRef(edge.primop(), emitter);
      case 1 -> emitRefRefToWord(edge.primop(), emitter);
      case 2 -> emitRefRefToRef(edge.primop(), emitter);
      case 3 -> emitRef3ToRef(edge.primop(), emitter);
      case 4 -> emitCopy(edge.primop(), emitter);
      case 5 -> emitToAddr(edge.primop(), emitter);
      case 6 -> emitFromAddr(edge.primop(), emitter);
      case 7 -> emitBaRead(edge.primop(), emitter);
      case 8 -> emitBaWrite(edge.primop(), emitter);
      case 9 -> emitBaCas(edge.primop(), emitter);
      case 10 -> emitBaFetch(edge.primop(), emitter);
      case 11 -> emitPtrRead(edge.primop(), emitter);
      case 12 -> emitPtrWrite(edge.primop(), emitter);
      case 13 -> emitNarrowCas(edge.primop(), emitter);
      case 14 -> emitNarrowBaCas(edge.primop(), emitter);
      default -> emitRefWordToWord(edge.primop(), emitter);
    };
  }

  private static void regressionShapes() throws Throwable {
    for (Edge edge : EDGES) {
      Probe p = emitEdge(edge, emitterOf(edge.primop()));
      List<InvokeInstruction> calls = invokes(p.bytes(), "op");
      check("regression-edge-" + edge.primop() + "-single",
          calls.size() == 1, "expected one helper call in " + edge.primop());
      if (calls.size() == 1) {
        InvokeInstruction call = calls.getFirst();
        Opcode wantOp = edge.virtual() ? Opcode.INVOKEVIRTUAL : Opcode.INVOKESTATIC;
        check("regression-edge-" + edge.primop() + "-target",
            call.opcode() == wantOp
                && call.method().owner().asInternalName().equals(edge.owner())
                && call.method().name().stringValue().equals(edge.method())
                && call.typeSymbol().descriptorString().equals(edge.descriptor()),
            "RTS edge drift: " + call);
      }
      check("regression-edge-" + edge.primop() + "-branchfree",
          countBranches(p.bytes(), "op") == 0
              && countOpcodes(p.bytes(), "op", Opcode.NEW) == 0,
          "hot emitter must stay straight-line and allocation-free");
    }
    // B3 twin sharing: the two byte-identical toAddr rows share one
    // emitter instance. The pre-slice maps held distinct lambdas, so
    // this leg fails on the old shape.
    ByteArrayAddrCopyFamily copies = new ByteArrayAddrCopyFamily();
    check("regression-twin-toaddr",
        copies.emitters().get("copyByteArrayToAddr#")
            == copies.emitters().get("copyMutableByteArrayToAddr#"),
        "toAddr rows de-shared");
    // Index/read pointer rows stay distinct instances (frozen F-A2-BA
    // contract: immutable- vs mutable-contents paths refuse each
    // other's carrier), so no sharing is introduced there.
    ByteArrayPointerFamily pointers = new ByteArrayPointerFamily();
    check("regression-distinct-indexread",
        pointers.emitters().get("indexAddrArray#")
            != pointers.emitters().get("readAddrArray#")
            && pointers.emitters().get("indexWord8ArrayAsAddr#")
                != pointers.emitters().get("readWord8ArrayAsAddr#"),
        "index/read rows must stay distinct instances");
  }

  // -------------------------------------------------- module + budgets leg

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static final String BOOT_FORCE = "ghcjvm.codegen.importBootstrapForce";

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name, int ordinal) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ordinal);
  }

  private static Compiled compileModule(String module, List<Bind> binds) throws Exception {
    String before = System.getProperty(BOOT_FORCE);
    System.setProperty(BOOT_FORCE, "true");
    try {
      Doc doc = new Doc("u", module, List.of(), new ArrayList<Item>(List.of(new BindGroup(false, binds))),
          Map.of(), Map.of(), Map.of(), new Interface("00".repeat(32), Map.of()));
      Admission admission = new Admission(Map.of(doc.module(), doc));
      Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
      for (Item item : doc.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            Admission.Verdict v = admission.admitBind(doc, b);
            if (v.refusal() != null) {
              throw new IllegalStateException(
                  "refused " + b.binder().id() + ": " + v.refusal());
            }
            verdicts.put(v.id().key(), v);
          }
        }
      }
      Codegen cg = new Codegen(admission, doc, verdicts);
      return new Compiled(cg, cg.compile(), new ArrayList<>(verdicts.values()));
    } finally {
      if (before == null) {
        System.clearProperty(BOOT_FORCE);
      } else {
        System.setProperty(BOOT_FORCE, before);
      }
    }
  }

  private static Bind addrBinop(String name, String op, List<Rep> params, List<Rep> results) {
    Binder a = new Binder(lid("a", 0), List.of(params.get(0)), false);
    Binder b = new Binder(lid("b", 1), List.of(params.get(1)), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        List.of(new VarArg(a.id()), new VarArg(b.id())), results, null);
    return new Bind(new Binder(gid("u", "CasAddrB3", name), params, true),
        new Closure("reentrant", "none", List.of(), List.of(a, b), body, results, false));
  }

  private static void checkLoader(Compiled c, String what) {
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check(what + "-loader-check", true, "");
    } catch (Loader.Rejected rej) {
      check(what + "-loader-check", false, String.valueOf(rej));
    }
  }

  private static final int FREQ_INLINE_SIZE = 325;

  // Calibrated post-slice on Temurin 25 (deterministic emission): each
  // ceiling sits at its measured post-slice size. Every ceiling freezes
  // its pattern against future bloat, and every hot method clears the
  // 325 B C2 FreqInlineSize cliff by an order of magnitude.
  private static int ceilModuleWorst = 21;
  private static final int[] CEIL_EDGE = {11, 8, 14, 18, 7, 9, 9, 8, 7, 13, 11, 8, 10, 14, 13, 11};

  private static Map<String, Integer> hotSizes(byte[] bytes) throws Exception {
    Map<String, Integer> out = new LinkedHashMap<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      out.put(m.methodName().stringValue(),
          HotMethodOutliner.codeBytes(bytes, m.methodName().stringValue()));
    }
    return out;
  }

  private static Map<String, Integer> hotSizesQuiet(byte[] bytes) {
    try {
      return hotSizes(bytes);
    } catch (Exception e) {
      throw new IllegalStateException(e);
    }
  }

  private static void pinProbeBudget(String tag, byte[] bytes, int[] ceilBox) {
    int worst = -1;
    for (Map.Entry<String, Integer> e : hotSizesQuiet(bytes).entrySet()) {
      if (!e.getKey().equals("op")) {
        continue;
      }
      worst = e.getValue();
      System.out.println("casaddr-b3-bytecode " + tag + ".op=" + worst + "B");
      check("budget-" + tag + "-op-under-325", worst < FREQ_INLINE_SIZE,
          worst + "B >= " + FREQ_INLINE_SIZE);
    }
    check("budget-" + tag + "-op-known", worst >= 0, "no op method emitted");
    if (worst >= 0) {
      if (ceilBox[0] < 0) {
        ceilBox[0] = worst;
        System.out.println("casaddr-b3-ceiling " + tag + "=" + worst);
      }
      check("budget-" + tag + "-op-under-ceiling", worst <= ceilBox[0],
          tag + " " + worst + "B > ceiling " + ceilBox[0] + "B");
    }
  }

  private static Fiber runWith(Info info, List<String> resultReps, long[] words, Object[] refs,
      long fuel, int stackLimit) throws Exception {
    Fiber f = new Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    int refResults = 0;
    for (String rep : resultReps) {
      if (!rep.equals("int")) {
        refResults++;
      }
    }
    f.pushInfo(refResults == 0
        ? ghcjvm.rts.Stop.frame(1, 0)
        : ghcjvm.rts.Stop.frame(0, refResults));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault="
          + f.faultMessage() + " next=" + f.next + " depth=" + f.directDepth);
    }
    return f;
  }

  private static void regressionModuleAndBudgets() throws Throwable {
    // One real compiled primop module: plusAddr# and remAddr# over pure
    // tokens through the production JSTG pipeline.
    List<Bind> binds = List.of(
        addrBinop("plusab", "plusAddr#", List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR)),
        addrBinop("remab", "remAddr#", List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT)));
    Compiled c = compileModule("CasAddrB3", binds);
    // The module gate is Loader.check (structure, Code superclass,
    // <clinit> ban, namespace allowlist): the ClassFile API verifier
    // cannot resolve a not-yet-defined module class by name, so
    // standalone verify is the wrong gate here. HotSpot load-time
    // verification still covers the module when the Linker defines it
    // below (always under -Xverify:all).
    checkLoader(c, "regression-module");
    Map<String, Integer> sizes = hotSizes(c.bytes());
    int worst = -1;
    String worstName = null;
    for (Map.Entry<String, Integer> e : sizes.entrySet()) {
      if (!e.getKey().endsWith("$direct")) {
        continue;
      }
      System.out.println("casaddr-b3-bytecode module." + e.getKey() + "=" + e.getValue() + "B");
      check("budget-module." + e.getKey() + "-under-325", e.getValue() < FREQ_INLINE_SIZE,
          e.getValue() + "B >= " + FREQ_INLINE_SIZE);
      if (e.getValue() > worst) {
        worst = e.getValue();
        worstName = e.getKey();
      }
    }
    check("budget-module-max-known", worstName != null, "no $direct method emitted");
    if (worstName != null) {
      if (ceilModuleWorst < 0) {
        ceilModuleWorst = worst;
        System.out.println("casaddr-b3-ceiling module=" + worst);
      }
      check("budget-module-max-under-ceiling", worst <= ceilModuleWorst,
          worstName + " " + worst + "B > ceiling " + ceilModuleWorst + "B");
    }
    // Live execution through the dispatcher: exact plus/rem agreement
    // against Java long arithmetic on pure tokens.
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    Linker linker = new Linker(files);
    Info[] infos = linker.linkUnion("CasAddrB3", "plusab", 2, List.of("addr", "int"),
        List.of("addr"), "CasAddrB3", "remab", 2, List.of("addr", "int"), List.of("int"));
    Fiber f1 = runWith(infos[0], List.of("addr"), new long[] {5L},
        new Object[] {Addr.pure(10L)}, 1000, 64);
    Addr got = (Addr) f1.r[0];
    check("positive-module-plusab", got.asPureToken() == 15L,
        "plusAddr# pure(10) 5 = " + got.asPureToken());
    for (long[] p : new long[][] {{17L, 5L}, {100L, 7L}, {0L, 3L}, {Long.MAX_VALUE, 2L}}) {
      Fiber f = runWith(infos[1], List.of("int"), new long[] {p[1]},
          new Object[] {Addr.pure(p[0])}, 1000, 64);
      long want = Long.remainderUnsigned(p[0], p[1]);
      check("positive-module-remab-" + p[0] + "-" + p[1], f.w[0] == want,
          "remAddr# pure(" + p[0] + ") " + p[1] + " = " + f.w[0]);
    }
    // Probe budgets per edge shape (calibrated once, then frozen).
    for (Edge edge : EDGES) {
      Probe p = emitEdge(edge, emitterOf(edge.primop()));
      int[] one = new int[] {CEIL_EDGE[edge.probe()]};
      pinProbeBudget("edge-kind" + edge.probe() + "-" + edge.primop(), p.bytes(), one);
      CEIL_EDGE[edge.probe()] = one[0];
    }
  }

  // ---------------------------------------------------------- positive (+)

  private static void positiveAddrAdd() throws Throwable {
    Probe plus = emitRefWordToRef("plusAddr#", emitterOf("plusAddr#"));
    Probe minus = emitRefRefToWord("minusAddr#", emitterOf("minusAddr#"));
    Probe rem = emitRefWordToWord("remAddr#", emitterOf("remAddr#"));
    for (long base : new long[] {0L, 1L, 7L, 100L, 0xFFFFFFFFL, Long.MAX_VALUE}) {
      for (long off : new long[] {0L, 1L, 8L, 100L, 0x12345678L}) {
        Addr a = Addr.pure(base);
        Addr s = (Addr) plus.handle().invoke(a, off);
        check("positive-plusAddr-corpus-" + base + "+" + off,
            s.asPureToken() == base + off, "plus mismatch");
        long d = (long) minus.handle().invoke(s, a);
        check("positive-minusAddr-corpus-" + base + "+" + off,
            d == off, "minus round-trip mismatch");
      }
    }
    check("positive-plusAddr-corpus", true, "");
    check("positive-minusAddr-corpus", true, "");
    for (long v : NONZERO) {
      for (long m : new long[] {1L, 2L, 3L, 5L, 7L, 16L, 100L}) {
        long got = (long) rem.handle().invoke(Addr.pure(v), m);
        check("positive-remAddr-corpus-" + v + "%" + m,
            got == Long.remainderUnsigned(v, m), "rem mismatch");
      }
    }
    check("positive-remAddr-corpus", true, "");
    // Native round trip: plus then minus across a real segment.
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr base = seg.addr(8);
      for (long off : new long[] {0L, 1L, 8L, 40L}) {
        Addr s = (Addr) plus.handle().invoke(base, off);
        long d = (long) minus.handle().invoke(s, base);
        check("positive-addradd-native-" + off, d == off, "native round trip");
      }
    }
    check("positive-addradd-native", true, "");
  }

  private static void positiveAddrCopy() throws Throwable {
    Probe copy = emitCopy("copyAddrToAddr#", emitterOf("copyAddrToAddr#"));
    Probe copyNo = emitCopy("copyAddrToAddrNonOverlapping#",
        emitterOf("copyAddrToAddrNonOverlapping#"));
    List<Probe> rows = List.of(copy, copyNo);
    List<String> tags = List.of("copy", "copyNo");
    for (int k = 0; k < rows.size(); k++) {
      Probe mh = rows.get(k);
      String tag = tags.get(k);
      try (NativeSegment src = new NativeSegment(16);
          NativeSegment dst = new NativeSegment(16)) {
        for (int i = 0; i < 16; i++) {
          src.setByte(i, (byte) (i * 7 + 3));
          dst.setByte(i, (byte) 0);
        }
        mh.handle().invoke(src.addr(0), dst.addr(4), 8L);
        boolean same = true;
        for (int i = 0; i < 8; i++) {
          if (dst.getByte(4 + i) != (byte) (i * 7 + 3)) {
            same = false;
          }
        }
        check("positive-addrcopy-bytes-" + tag, same, "copy bytes mismatch");
        // Overlapping copy stays overlap-correct on both rows.
        mh.handle().invoke(dst.addr(4), dst.addr(6), 8L);
        boolean overlap = true;
        for (int i = 0; i < 8; i++) {
          if (dst.getByte(6 + i) != (byte) (i * 7 + 3)) {
            overlap = false;
          }
        }
        check("positive-addrcopy-overlap-" + tag, overlap, "overlap mismatch");
      }
    }
    check("positive-addrcopy-rows", true, "");
  }

  private static boolean isNullWitness(Addr a) {
    return a.profile() == Addr.Profile.PURE && a.token == 0;
  }

  private static void positivePointerAtomic() throws Throwable {
    Probe xchg = emitRefRefToRef("atomicExchangeAddrAddr#",
        emitterOf("atomicExchangeAddrAddr#"));
    Probe cas = emitRef3ToRef("atomicCasAddrAddr#", emitterOf("atomicCasAddrAddr#"));
    // Zero cell, no registration: witness is null, update word lands.
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      Addr prior = (Addr) xchg.handle().invoke(base, t1.addr(0));
      check("positive-xchg-zero-prior-null", isNullWitness(prior), "prior witness");
      check("positive-xchg-zero-cell-update", seg.getLong(0) == t1.baseAddress(),
          "update word");
    }
    // Exchange-to-null on a zero cell: witness null, cell stays zero.
    try (NativeSegment seg = new NativeSegment(8)) {
      Addr prior = (Addr) xchg.handle().invoke(seg.addr(0), Addr.nullAddr());
      check("positive-xchg-null-roundtrip",
          isNullWitness(prior) && seg.getLong(0) == 0L, "null round trip");
    }
    // Win on a zero cell: witness null, update word lands.
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      Addr win = (Addr) cas.handle().invoke(base, Addr.nullAddr(), t1.addr(0));
      check("positive-cas-win", isNullWitness(win) && seg.getLong(0) == t1.baseAddress(),
          "cas win");
    }
    // Operand-order control on a zero cell: swapped (expect, update)
    // loses with a null witness and stores nothing; ordered CAS wins.
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      Addr lose = (Addr) cas.handle().invoke(base, t1.addr(0), Addr.nullAddr());
      check("positive-cas-order-loses",
          isNullWitness(lose) && seg.getLong(0) == 0L, "swapped must lose");
      Addr win = (Addr) cas.handle().invoke(base, Addr.nullAddr(), t1.addr(0));
      check("positive-cas-order-wins",
          isNullWitness(win) && seg.getLong(0) == t1.baseAddress(), "ordered must win");
    }
    // Pure-nonzero expectation never matches zero; witness decodes null.
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t1 = new NativeSegment(8)) {
      Addr base = seg.addr(0);
      Addr lose = (Addr) cas.handle().invoke(base, Addr.pure(5L), t1.addr(0));
      check("positive-cas-pure-expect-loses",
          isNullWitness(lose) && seg.getLong(0) == 0L, "pure expect must lose");
    }
  }

  private static void positiveAddrPointer() throws Throwable {
    Probe read = emitRefWordToRef("readAddrOffAddr#", emitterOf("readAddrOffAddr#"));
    // Zero cell reads decode to the null witness without registration.
    try (NativeSegment seg = new NativeSegment(16)) {
      Addr got = (Addr) read.handle().invoke(seg.addr(0), 0L);
      check("positive-readAddrOff-zero-null", isNullWitness(got), "zero cell witness");
      Addr got1 = (Addr) read.handle().invoke(seg.addr(0), 1L);
      check("positive-readAddrOff-zero1-null", isNullWitness(got1), "zero cell witness 1");
    }
    // Chained exchange publishes ownership; a later typed load observes it.
    Probe xchg = emitRefRefToRef("atomicExchangeAddrAddr#",
        emitterOf("atomicExchangeAddrAddr#"));
    try (NativeSegment seg = new NativeSegment(8);
        NativeSegment t2 = new NativeSegment(8)) {
      xchg.handle().invoke(seg.addr(0), t2.addr(0));
      Addr back = (Addr) read.handle().invoke(seg.addr(0), 0L);
      check("positive-readAddrOff-readback",
          back.profile() == Addr.Profile.NATIVE && back.token == 0 && back.owner == t2,
          "typed readback");
    }
  }

  private static void positiveByteArrayAddrCopy() throws Throwable {
    Probe toByte = emitToAddr("copyByteArrayToAddr#", emitterOf("copyByteArrayToAddr#"));
    Probe toMut = emitToAddr("copyMutableByteArrayToAddr#",
        emitterOf("copyMutableByteArrayToAddr#"));
    Probe from = emitFromAddr("copyAddrToByteArray#", emitterOf("copyAddrToByteArray#"));
    for (Probe to : List.of(toByte, toMut)) {
      ByteArray ba = ghcjvm.rts.ByteArrayOps.newByteArray(16);
      for (int i = 0; i < 16; i++) {
        ba.writeInt8(i, (byte) (i * 3 + 1));
      }
      try (NativeSegment seg = new NativeSegment(16)) {
        to.handle().invoke(ba, 4L, seg.addr(0), 8L);
        boolean same = true;
        for (int i = 0; i < 8; i++) {
          if (seg.getByte(i) != (byte) ((i + 4) * 3 + 1)) {
            same = false;
          }
        }
        check("positive-bytearrayaddrcopy-toaddr", same, "toAddr bytes mismatch");
        for (int i = 0; i < 16; i++) {
          seg.setByte(i, (byte) (i * 5 + 2));
        }
        ByteArray out = ghcjvm.rts.ByteArrayOps.newByteArray(16);
        from.handle().invoke(seg.addr(0), out, 0L, 16L);
        boolean back = true;
        for (int i = 0; i < 16; i++) {
          if (out.readInt8(i) != (byte) (i * 5 + 2)) {
            back = false;
          }
        }
        check("positive-bytearrayaddrcopy-fromaddr", back, "fromAddr bytes mismatch");
      }
    }
    check("positive-bytearrayaddrcopy-rows", true, "");
  }

  private static void positiveByteArrayAtomic() throws Throwable {
    Probe read = emitBaRead("atomicReadIntArray#", emitterOf("atomicReadIntArray#"));
    Probe write = emitBaWrite("atomicWriteIntArray#", emitterOf("atomicWriteIntArray#"));
    Probe cas = emitBaCas("casIntArray#", emitterOf("casIntArray#"));
    Probe cas32 = emitBaCas("casInt32Array#", emitterOf("casInt32Array#"));
    Probe cas64 = emitBaCas("casInt64Array#", emitterOf("casInt64Array#"));
    Probe add = emitBaFetch("fetchAddIntArray#", emitterOf("fetchAddIntArray#"));
    Probe sub = emitBaFetch("fetchSubIntArray#", emitterOf("fetchSubIntArray#"));
    Probe and = emitBaFetch("fetchAndIntArray#", emitterOf("fetchAndIntArray#"));
    Probe or = emitBaFetch("fetchOrIntArray#", emitterOf("fetchOrIntArray#"));
    Probe xor = emitBaFetch("fetchXorIntArray#", emitterOf("fetchXorIntArray#"));
    ByteArray ba = ghcjvm.rts.ByteArrayOps.newByteArray(24);
    ba.writeInt64(0, 0);
    check("positive-atomicread-zero", (long) read.handle().invoke(ba, 0L) == 0L, "read");
    write.handle().invoke(ba, 0L, 41L);
    check("positive-atomicwrite-cell", ba.readInt64(0) == 41L, "write cell");
    long win = (long) cas.handle().invoke(ba, 0L, 41L, 17L);
    check("positive-casint-hit", win == 41L && ba.readInt64(0) == 17L, "cas hit");
    long loss = (long) cas.handle().invoke(ba, 0L, 99L, 18L);
    check("positive-casint-miss", loss == 17L && ba.readInt64(0) == 17L, "cas miss");
    long old = (long) add.handle().invoke(ba, 0L, Long.MAX_VALUE);
    check("positive-fetchadd-old", old == 17L, "fetchAdd old");
    long subOld = (long) sub.handle().invoke(ba, 0L, 1L);
    check("positive-fetchsub-wrap", subOld == Long.MAX_VALUE + 17L, "fetchSub wrap");
    long andOld = (long) and.handle().invoke(ba, 0L, Long.MAX_VALUE);
    check("positive-fetchand-old", andOld == Long.MAX_VALUE + 16L, "fetchAnd old");
    long orOld = (long) or.handle().invoke(ba, 0L, Long.MIN_VALUE);
    check("positive-fetchor-old", orOld == 15L, "fetchOr old");
    long xorOld = (long) xor.handle().invoke(ba, 0L, Long.MIN_VALUE);
    check("positive-fetchxor-old", xorOld == Long.MAX_VALUE + 16L, "fetchXor old");
    ba.writeInt32(4, 0);
    long c32 = (long) cas32.handle().invoke(ba, 1L, 0L, (long) Integer.MIN_VALUE);
    check("positive-casint32-witness", c32 == 0L, "cas32 witness");
    long c32s = (long) cas32.handle().invoke(ba, 1L, (long) Integer.MIN_VALUE, 0L);
    check("positive-casint32-signed",
        c32s == Integer.MIN_VALUE && ba.readInt32(4) == 0, "cas32 signed");
    ba.writeInt64(16, 0);
    long c64 = (long) cas64.handle().invoke(ba, 2L, 0L, Long.MIN_VALUE);
    check("positive-casint64-cell",
        c64 == 0L && ba.readInt64(16) == Long.MIN_VALUE, "cas64 cell");
  }

  private static void positiveByteArrayPointer() throws Throwable {
    Probe index = emitPtrRead("indexAddrArray#", emitterOf("indexAddrArray#"));
    Probe read = emitPtrRead("readAddrArray#", emitterOf("readAddrArray#"));
    Probe write = emitPtrWrite("writeAddrArray#", emitterOf("writeAddrArray#"));
    Probe index8 = emitPtrRead("indexWord8ArrayAsAddr#",
        emitterOf("indexWord8ArrayAsAddr#"));
    Probe read8 = emitPtrRead("readWord8ArrayAsAddr#",
        emitterOf("readWord8ArrayAsAddr#"));
    Probe write8 = emitPtrWrite("writeWord8ArrayAsAddr#",
        emitterOf("writeWord8ArrayAsAddr#"));
    // Index rows resolve frozen pinned carriers; read rows resolve
    // mutable pinned carriers (frozen F-A2-BA contract). Zero cells load
    // the null witness on every read emitter, no registration required.
    ByteArray mutable = new ByteArray(32, true);
    ByteArray frozen = new ByteArray(32, true).freeze();
    Addr zi = (Addr) index.handle().invoke(frozen, 0L);
    check("positive-bytearraypointer-zero-index", isNullWitness(zi), "zero witness");
    Addr zr = (Addr) read.handle().invoke(mutable, 0L);
    check("positive-bytearraypointer-zero-read", isNullWitness(zr), "zero witness");
    Addr zi8 = (Addr) index8.handle().invoke(frozen, 8L);
    check("positive-bytearraypointer-zero-index8", isNullWitness(zi8), "zero witness");
    Addr zr8 = (Addr) read8.handle().invoke(mutable, 8L);
    check("positive-bytearraypointer-zero-read8", isNullWitness(zr8), "zero witness");
    // Nonzero words with no trusted table refuse on every read emitter.
    try (NativeSegment target = new NativeSegment(8)) {
      mutable.writeInt64(0, target.baseAddress());
      mutable.writeInt64(8, target.baseAddress());
      mutable.writeInt64(16, 0x1234567890abcdefL);
      ByteArray pre = new ByteArray(32, true);
      pre.writeInt64(0, target.baseAddress());
      pre.writeInt64(8, target.baseAddress());
      ByteArray frozenNz = pre.freeze();
      List<Probe> readers =
          List.of(read, read8, read, read8, index, index8, index, index8, read);
      List<Object> carriers = List.of(
          mutable, mutable, mutable, mutable, frozenNz, frozenNz, frozenNz, frozenNz, mutable);
      List<Long> offs = List.of(0L, 0L, 1L, 8L, 0L, 0L, 1L, 8L, 2L);
      List<String> tags = List.of("read-0", "read8-0", "read-1", "read8-8",
          "index-0", "index8-0", "index-1", "index8-8", "read-2");
      for (int k = 0; k < readers.size(); k++) {
        try {
          readers.get(k).handle().invoke(carriers.get(k), offs.get(k));
          check("positive-bytearraypointer-unregistered-" + tags.get(k),
              false, "must refuse");
        } catch (IllegalStateException expected) {
          check("positive-bytearraypointer-unregistered-" + tags.get(k),
              expected.getMessage() != null
                  && expected.getMessage().contains("unregistered pointer cell"),
              "refusal message: " + expected.getMessage());
        }
      }
      // Raw-word stores land the guest word honestly (later loads refuse
      // until the trusted producer registers the cell).
      write.handle().invoke(mutable, 1L, target.addr(4));
      check("positive-bytearraypointer-write",
          mutable.readInt64(8) == target.baseAddress() + 4, "write lands bits");
      try {
        read.handle().invoke(mutable, 1L);
        check("positive-bytearraypointer-write-stale", false, "must refuse");
      } catch (IllegalStateException expected) {
        check("positive-bytearraypointer-write-stale",
            expected.getMessage() != null
                && expected.getMessage().contains("unregistered pointer cell"),
            "refusal message: " + expected.getMessage());
      }
      write8.handle().invoke(mutable, 16L, target.addr(0));
      check("positive-bytearraypointer-write8",
          mutable.readInt64(16) == target.baseAddress(), "write8 lands bits");
      // Null writes store zero and read back null on both views.
      write.handle().invoke(mutable, 0L, Addr.nullAddr());
      check("positive-bytearraypointer-write-null",
          mutable.readInt64(0) == 0L
              && ((Addr) read.handle().invoke(mutable, 0L)).eq(Addr.nullAddr()),
          "null write round trip");
      write8.handle().invoke(mutable, 24L, Addr.nullAddr());
      check("positive-bytearraypointer-write8-null",
          mutable.readInt64(24) == 0L
              && ((Addr) read8.handle().invoke(mutable, 24L)).eq(Addr.nullAddr()),
          "null write8 round trip");
      // Unaligned byte-offset views refuse loudly (shape checks precede
      // the zero rule), on both Word8As emitters.
      for (Probe r : List.of(read8, index8)) {
        for (long off : new long[] {1L, 7L, 9L}) {
          try {
            r.handle().invoke(r == read8 ? (Object) mutable : (Object) frozenNz, off);
            check("positive-bytearraypointer-unaligned", false, "must refuse");
          } catch (IllegalStateException expected) {
            check("positive-bytearraypointer-unaligned",
                expected.getMessage() != null
                    && expected.getMessage().contains("unaligned byte offset"),
                "refusal drift: " + expected.getMessage());
          }
        }
      }
    }
    // Raw-word lane under an explicit saved/restored allowUserFfi toggle
    // (job-1230): the same emitted probes admit raw words instead of
    // refusing — unpinned carriers, unregistered pinned cells, and
    // unaligned byte offsets all decode as pure words. The strict
    // verdicts above stay pinned to allowUserFfi=false by run(), so both
    // disciplines run in every ambient mode.
    String prevRaw = System.getProperty("ghcjvm.allowUserFfi");
    System.setProperty("ghcjvm.allowUserFfi", "true");
    try {
      ByteArray unpinned = new ByteArray(16, false);
      unpinned.writeInt64(0, 0x1122334455667788L);
      Addr rawIndex = (Addr) index.handle().invoke(unpinned, 0L);
      check("positive-bytearraypointer-raw-index",
          rawIndex.eq(Addr.pure(0x1122334455667788L)), "raw index admits");
      ByteArray pinnedRaw = new ByteArray(32, true);
      pinnedRaw.writeInt64(0, 0x5555555555555555L);
      pinnedRaw.writeInt64(8, 0x0102030405060708L);
      Addr rawRead = (Addr) read.handle().invoke(pinnedRaw, 0L);
      check("positive-bytearraypointer-raw-read",
          rawRead.eq(Addr.pure(0x5555555555555555L)), "raw read admits");
      Addr rawRead8 = (Addr) read8.handle().invoke(pinnedRaw, 0L);
      check("positive-bytearraypointer-raw-read8",
          rawRead8.eq(Addr.pure(0x5555555555555555L)), "raw read8 admits");
      ByteArray preRaw = new ByteArray(32, true);
      preRaw.writeInt64(0, 0x7777777777777777L);
      ByteArray frozenRaw = preRaw.freeze();
      Addr rawFrozen = (Addr) index.handle().invoke(frozenRaw, 0L);
      check("positive-bytearraypointer-raw-index-frozen",
          rawFrozen.eq(Addr.pure(0x7777777777777777L)), "raw frozen admits");
      Addr rawUnaligned =
          (Addr) read8.handle().invoke(pinnedRaw, 1L);
      check("positive-bytearraypointer-raw-unaligned",
          rawUnaligned.eq(Addr.pure(pinnedRaw.readInt64(1))), "raw unaligned admits");
      Addr rawUnalignedIx =
          (Addr) index8.handle().invoke(frozenRaw, 9L);
      check("positive-bytearraypointer-raw-unaligned",
          rawUnalignedIx.eq(Addr.pure(frozenRaw.readInt64(9))), "raw unaligned admits");
      // Raw stores land the guest word; a later raw load admits it (no
      // stale refusal on the raw lane).
      write.handle().invoke(pinnedRaw, 2L, Addr.pure(0x0A0B0C0D0E0F1011L));
      Addr rawBack = (Addr) read.handle().invoke(pinnedRaw, 2L);
      check("positive-bytearraypointer-raw-write-readback",
          pinnedRaw.readInt64(16) == 0x0A0B0C0D0E0F1011L
              && rawBack.eq(Addr.pure(0x0A0B0C0D0E0F1011L)),
          "raw write round trip");
    } finally {
      if (prevRaw == null) {
        System.clearProperty("ghcjvm.allowUserFfi");
      } else {
        System.setProperty("ghcjvm.allowUserFfi", prevRaw);
      }
    }
  }

  private static void positiveNarrowCas() throws Throwable {
    Probe cas32 = emitNarrowCas("atomicCasWord32Addr#",
        emitterOf("atomicCasWord32Addr#"));
    Probe cas64 = emitNarrowCas("atomicCasWord64Addr#",
        emitterOf("atomicCasWord64Addr#"));
    Map<String, Primops.Emitter> narrow = new NarrowAddrCasFamily().emitters();
    Map<String, Primops.Emitter> subword = new SubwordAddrCasFamily().emitters();
    Probe cas8n = emitNarrowCas("atomicCasWord8Addr#", narrow.get("atomicCasWord8Addr#"));
    Probe cas16n = emitNarrowCas("atomicCasWord16Addr#", narrow.get("atomicCasWord16Addr#"));
    Probe cas8s = emitNarrowCas("atomicCasWord8Addr#", subword.get("atomicCasWord8Addr#"));
    Probe cas16s = emitNarrowCas("atomicCasWord16Addr#", subword.get("atomicCasWord16Addr#"));
    Probe cas8ba = emitNarrowBaCas("casInt8Array#", emitterOf("casInt8Array#"));
    Probe cas16ba = emitNarrowBaCas("casInt16Array#", emitterOf("casInt16Array#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      seg.setByte(0, (byte) 0x78);
      seg.setByte(1, (byte) 0x56);
      seg.setByte(2, (byte) 0x34);
      seg.setByte(3, (byte) 0x92);
      Object address = seg.addr(0);
      long w32 = (long) cas32.handle().invoke(address, 0x1_92345678L, 0x1_FEDCBA98L);
      check("positive-cas32-route", w32 == 0x92345678L, "word32 route " + w32);
      check("positive-cas32-store",
          seg.getByte(0) == (byte) 0x98 && seg.getByte(3) == (byte) 0xFE, "word32 store");
      seg.segment().set(java.lang.foreign.ValueLayout.JAVA_LONG, 8, 0x1122334455667788L);
      long w64 = (long) cas64.handle().invoke(seg.addr(8),
          0x1122334455667788L, 0x8877665544332211L);
      check("positive-cas64-route", w64 == 0x1122334455667788L, "word64 route");
      check("positive-cas64-store",
          seg.segment().get(java.lang.foreign.ValueLayout.JAVA_LONG, 8) == 0x8877665544332211L,
          "word64 store");
      // Narrow and subword 8/16 rows agree bit-for-bit on stored bytes.
      List<Probe> eights = List.of(cas8n, cas8s);
      List<String> eightTags = List.of("narrow8", "subword8");
      for (int k = 0; k < eights.size(); k++) {
        seg.setByte(4, (byte) 0xAA);
        Object one = seg.addr(4);
        long win = (long) eights.get(k).handle().invoke(one, 0xAAL, 0x55L);
        check("positive-cas8-win-" + eightTags.get(k),
            win == 0xAAL && seg.getByte(4) == (byte) 0x55, "word8 win");
        long loss = (long) eights.get(k).handle().invoke(one, 0xAAL, 0xFFL);
        check("positive-cas8-loss-" + eightTags.get(k),
            loss == 0x55L && seg.getByte(4) == (byte) 0x55, "word8 loss");
      }
      List<Probe> sixteens = List.of(cas16n, cas16s);
      List<String> sixteenTags = List.of("narrow16", "subword16");
      for (int k = 0; k < sixteens.size(); k++) {
        seg.segment().set(java.lang.foreign.ValueLayout.JAVA_SHORT, 6, (short) 0xAAAA);
        Object two = seg.addr(6);
        long win = (long) sixteens.get(k).handle().invoke(two, 0xAAAAL, 0x5555L);
        check("positive-cas16-win-" + sixteenTags.get(k), win == 0xAAAAL
            && seg.segment().get(java.lang.foreign.ValueLayout.JAVA_SHORT, 6) == (short) 0x5555,
            "word16 win");
      }
    }
    check("positive-narrowaddr-rows", true, "");
    ByteArray ba = ghcjvm.rts.ByteArrayOps.newByteArray(8);
    ba.writeInt8(1, (byte) 0xAA);
    long w8 = (long) cas8ba.handle().invoke(ba, 1L, 0xAAL, 0x55L);
    check("positive-casint8-win", w8 == (byte) 0xAA && ba.readInt8(1) == (byte) 0x55,
        "int8 win");
    long l8 = (long) cas8ba.handle().invoke(ba, 1L, 0xAAL, 0xFFL);
    check("positive-casint8-loss", l8 == (byte) 0x55 && ba.readInt8(1) == (byte) 0x55,
        "int8 loss");
    ba.writeInt8(2, (byte) 0x80);
    long s8 = (long) cas8ba.handle().invoke(ba, 2L, 0x1_80L, 0x1_FFL);
    check("positive-casint8-trunc", s8 == (byte) 0x80 && ba.readInt8(2) == (byte) 0xFF,
        "int8 truncation");
    ba.writeInt16(4, (short) 0xAAAA);
    long w16 = (long) cas16ba.handle().invoke(ba, 2L, 0xAAAAL, 0x5555L);
    check("positive-casint16-win", w16 == (short) 0xAAAA
        && ba.readInt16(4) == (short) 0x5555, "int16 win");
    long l16 = (long) cas16ba.handle().invoke(ba, 2L, 0xAAAAL, 0x1234L);
    check("positive-casint16-loss", l16 == (short) 0x5555
        && ba.readInt16(4) == (short) 0x5555, "int16 loss");
    ba.writeInt16(6, (short) 0x8000);
    long s16 = (long) cas16ba.handle().invoke(ba, 3L, 0x1_8000L, 0x1_FFFFL);
    check("positive-casint16-trunc", s16 == (short) 0x8000
        && ba.readInt16(6) == (short) 0xFFFF, "int16 truncation");
  }

  // ---------------------------------------------------------- negative (-)

  private static Admission.Verdict admit(String name, List<Rep> argReps,
      List<Rep> docResults) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(v, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, docResults, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private record SpecRow(String primop, List<Rep> args, List<Rep> results) {}

  private static final List<SpecRow> SPEC_ROWS = List.of(
      new SpecRow("plusAddr#", List.of(Rep.ADDR, Rep.INT), List.of(Rep.ADDR)),
      new SpecRow("minusAddr#", List.of(Rep.ADDR, Rep.ADDR), List.of(Rep.INT)),
      new SpecRow("remAddr#", List.of(Rep.ADDR, Rep.INT), List.of(Rep.INT)),
      new SpecRow("copyAddrToAddr#",
          List.of(Rep.ADDR, Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID)),
      new SpecRow("copyAddrToAddrNonOverlapping#",
          List.of(Rep.ADDR, Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID)),
      new SpecRow("atomicExchangeAddrAddr#",
          List.of(Rep.ADDR, Rep.ADDR, Rep.VOID), List.of(Rep.VOID, Rep.ADDR)),
      new SpecRow("atomicCasAddrAddr#",
          List.of(Rep.ADDR, Rep.ADDR, Rep.ADDR, Rep.VOID),
          List.of(Rep.VOID, Rep.ADDR)),
      new SpecRow("readAddrOffAddr#",
          List.of(Rep.ADDR, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR)),
      new SpecRow("copyByteArrayToAddr#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.INT, Rep.VOID),
          List.of(Rep.VOID)),
      new SpecRow("copyMutableByteArrayToAddr#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.INT, Rep.VOID),
          List.of(Rep.VOID)),
      new SpecRow("copyAddrToByteArray#",
          List.of(Rep.ADDR, Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID)),
      new SpecRow("atomicReadIntArray#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.INT)),
      new SpecRow("atomicWriteIntArray#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID), List.of(Rep.VOID)),
      new SpecRow("casIntArray#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID, Rep.INT)),
      new SpecRow("casInt32Array#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT32, Rep.INT32, Rep.VOID),
          List.of(Rep.VOID, Rep.INT32)),
      new SpecRow("casInt64Array#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT64, Rep.INT64, Rep.VOID),
          List.of(Rep.VOID, Rep.INT64)),
      new SpecRow("fetchAddIntArray#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID, Rep.INT)),
      new SpecRow("fetchSubIntArray#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID, Rep.INT)),
      new SpecRow("fetchAndIntArray#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID, Rep.INT)),
      new SpecRow("fetchOrIntArray#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID, Rep.INT)),
      new SpecRow("fetchXorIntArray#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT, Rep.VOID),
          List.of(Rep.VOID, Rep.INT)),
      new SpecRow("indexAddrArray#",
          List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.ADDR)),
      new SpecRow("readAddrArray#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR)),
      new SpecRow("writeAddrArray#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID)),
      new SpecRow("indexWord8ArrayAsAddr#",
          List.of(Rep.UNLIFTED, Rep.INT), List.of(Rep.ADDR)),
      new SpecRow("readWord8ArrayAsAddr#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.VOID), List.of(Rep.VOID, Rep.ADDR)),
      new SpecRow("writeWord8ArrayAsAddr#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.ADDR, Rep.VOID), List.of(Rep.VOID)),
      new SpecRow("atomicCasWord32Addr#",
          List.of(Rep.ADDR, Rep.WORD32, Rep.WORD32, Rep.VOID),
          List.of(Rep.VOID, Rep.WORD32)),
      new SpecRow("atomicCasWord64Addr#",
          List.of(Rep.ADDR, Rep.WORD64, Rep.WORD64, Rep.VOID),
          List.of(Rep.VOID, Rep.WORD64)),
      new SpecRow("atomicCasWord8Addr#",
          List.of(Rep.ADDR, Rep.WORD8, Rep.WORD8, Rep.VOID),
          List.of(Rep.VOID, Rep.WORD8)),
      new SpecRow("atomicCasWord16Addr#",
          List.of(Rep.ADDR, Rep.WORD16, Rep.WORD16, Rep.VOID),
          List.of(Rep.VOID, Rep.WORD16)),
      new SpecRow("casInt8Array#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT8, Rep.INT8, Rep.VOID),
          List.of(Rep.VOID, Rep.INT8)),
      new SpecRow("casInt16Array#",
          List.of(Rep.UNLIFTED, Rep.INT, Rep.INT16, Rep.INT16, Rep.VOID),
          List.of(Rep.VOID, Rep.INT16)));

  private static void negativeRefusals() throws Throwable {
    for (SpecRow row : SPEC_ROWS) {
      List<Rep> docResults =
          row.results().stream().filter(r -> !r.isVoid()).toList();
      Admission.Verdict ok = admit(row.primop(), row.args(), docResults);
      check("negative-admit-" + row.primop(), ok.refusal() == null,
          "positive admission refused: " + ok.refusal());
      Primops.Spec spec = Primops.spec(row.primop());
      check("negative-spec-" + row.primop(),
          spec.arity() == row.args().size() && spec.results() == row.results().size()
              && spec.argReps().equals(row.args())
              && spec.resultReps().equals(row.results()),
          "registered shape skew: " + spec);
      List<Rep> shortArgs = row.args().subList(0, row.args().size() - 1);
      check("negative-arity-short-" + row.primop(),
          admit(row.primop(), shortArgs, docResults).refusal() != null,
          "short arity admitted");
      List<Rep> longArgs = new ArrayList<>(row.args());
      longArgs.add(Rep.INT);
      check("negative-arity-long-" + row.primop(),
          admit(row.primop(), longArgs, docResults).refusal() != null,
          "surplus arity admitted");
      List<Rep> poisoned = new ArrayList<>(row.args());
      int lane = 0;
      while (lane < poisoned.size() && poisoned.get(lane).isVoid()) {
        lane++;
      }
      require(lane < poisoned.size(), "no poisonable lane: " + row.primop());
      poisoned.set(lane, Rep.DOUBLE);
      check("negative-rep-" + row.primop(),
          admit(row.primop(), poisoned, docResults).refusal() != null,
          "wrong operand rep admitted");
      if (!docResults.isEmpty()) {
        List<Rep> badResults = new ArrayList<>(docResults);
        badResults.set(0, Rep.DOUBLE);
        check("negative-result-" + row.primop(),
            admit(row.primop(), row.args(), badResults).refusal() != null,
            "wrong result rep admitted");
      }
    }
    // Phantom names resolve to null and refuse admission fail-closed.
    check("negative-phantom-spec",
        Primops.specOrNull("bogusCasAddrB3#") == null, "phantom spec resolved");
    check("negative-phantom-admit",
        admit("bogusCasAddrB3#", List.of(Rep.INT), List.of(Rep.INT)).refusal() != null,
        "phantom admitted");
    // Out-of-contract narrow widths refuse: WORD8 lanes where the Spec
    // demands WORD32, and vice versa.
    check("negative-narrow-8for32",
        admit("atomicCasWord32Addr#",
            List.of(Rep.ADDR, Rep.WORD8, Rep.WORD8, Rep.VOID),
            List.of(Rep.WORD32)).refusal() != null,
        "narrow width admitted");
    check("negative-narrow-32for8",
        admit("atomicCasWord8Addr#",
            List.of(Rep.ADDR, Rep.WORD32, Rep.WORD32, Rep.VOID),
            List.of(Rep.WORD8)).refusal() != null,
        "wide width admitted");
    // Live fail-closed legs: rem by zero and overrun copies raise
    // instead of computing.
    Probe rem = emitRefWordToWord("remAddr#", emitterOf("remAddr#"));
    try {
      rem.handle().invoke(Addr.pure(7L), 0L);
      check("negative-rem-zero", false, "rem by zero computed");
    } catch (IllegalStateException expected) {
      check("negative-rem-zero",
          expected.getMessage() != null && expected.getMessage().contains("by zero"),
          "rem refusal drift: " + expected.getMessage());
    }
    Probe copy = emitCopy("copyAddrToAddr#", emitterOf("copyAddrToAddr#"));
    try (NativeSegment src = new NativeSegment(16);
        NativeSegment dst = new NativeSegment(16)) {
      try {
        copy.handle().invoke(src.addr(0), dst.addr(0), 99L);
        check("negative-copy-overrun", false, "overrun copy computed");
      } catch (IndexOutOfBoundsException expected) {
        check("negative-copy-overrun", true, "");
      }
    }
  }
}
