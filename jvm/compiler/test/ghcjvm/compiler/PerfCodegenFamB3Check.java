// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassHierarchyResolver;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeElement;
import java.lang.classfile.CodeModel;
import java.lang.classfile.Instruction;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.LoadInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 slice check: JVM compiler primop families ({@code bytearray},
 * {@code array}, {@code mutvar}, {@code mvar}, {@code stm},
 * {@code exception}, {@code concurrency}, {@code int}, {@code word}).
 *
 * <p>Two emission slices, both 100% general-purpose (keyed only on
 * primop names, RTS signatures, and slot identity; zero benchmark,
 * symbol, module, or constant recognition; zero new flags):
 *
 * <ul>
 *   <li>Table-driven lowering: the {@code ByteArrayFamily} corpus
 *   (~95 index/read/write/flag rows that differed only in the
 *   {@code ByteArrayOps} entry name) now lowers through four shared
 *   shapes ({@code baIndex}/{@code baWrite}/{@code baFlag}/{@code
 *   baSelf}) enumerated in static tables, with byte-identical twins
 *   (the 26 {@code readXArray#} rows, the three copy rows, the pinned
 *   / weakly-pinned / sizeof groups) sharing one emitter instance;
 *   the {@code ExceptionFamily} raise trio shares one factory; the
 *   64-bit {@code pdep#}/{@code pext#} loops are the width-64
 *   instances of the narrow loops.
 *   <li>Cheaper, tighter emission: precomputed static
 *   {@code MethodTypeDesc} constants replace per-emission descriptor
 *   builds in every blocking handler ({@code mvar}, {@code stm},
 *   {@code exception}); the {@code yield#} refusal is one outlined
 *   throw site; {@code isEmptyMVar#} collapses the branchy select to
 *   a widening store ({@code MVar.isEmpty} already returns
 *   1-for-empty); single-division {@code quotRemInt#} halves the
 *   division work exactly like {@code WordFamily.quotRemWord#}.
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: emitter-instance identity between every family map
 *   and the integrated {@link Primops#spec} dispatch, alias sharing
 *   for every byte-identical twin group, the single-division and
 *   branch-free shape pins (which fail on the pre-slice emitters),
 *   hot-method budgets under C2 {@code FreqInlineSize} (325 B), and a
 *   real compiled primop module through {@link Loader#check} plus
 *   HotSpot load-time verification and live execution. Every blocking
 *   handler that touches {@code Fiber} ({@code catch#}, all three
 *   {@code mask*} rows, {@code atomically#}, {@code retry#},
 *   {@code catchRetry#}, {@code catchSTM#}, and the three MVar blocking
 *   rows) lowers into a probe class that must pass {@code ClassFile.verify}
 *   plus HotSpot load verification, with every {@code Fiber} virtual-call
 *   descriptor pinned to its zero-arg shape: the pre-fix
 *   {@code (Fiber)I} descriptors on {@code reserveFailed} /
 *   {@code stackDepthRefs} fail these legs with operand stack
 *   underflow.
 *   <li>Positive ({@code +}): representative rows of every touched
 *   family execute against independent oracles (Java arithmetic,
 *   unsigned {@link BigInteger}, bit-loop references, and the live
 *   RTS carriers {@code ByteArray}/{@code HsArray}/{@code MutVar}/
 *   {@code MVar}/{@code TVar}/{@code Fiber}).
 *   <li>Negative ({@code -}): malformed primop arity/arg-count rows
 *   refuse fail-closed through production {@link Admission} and at
 *   the handler level ({@link Codegen.Failure} with no class bytes);
 *   blocking-only ordinary emitters refuse; phantom names resolve to
 *   {@code null}; out-of-contract narrow widths refuse; division by
 *   zero raises instead of computing.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted
 * bytecode shape, linked outputs, size budgets), not wall-clock ratios.
 * No workload, module, or benchmark recognition participates: every
 * oracle is a pure function of the lane and its inputs.
 */
public final class PerfCodegenFamB3Check {
  private PerfCodegenFamB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok fam-b3-" : "FAIL fam-b3-") + name + (ok ? "" : ": " + detail));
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
      regressionInventoryAndDispatch();
    } catch (Throwable t) {
      check("regression-inventory runs", false, String.valueOf(t));
    }
    try {
      regressionNewShapes();
    } catch (Throwable t) {
      check("regression-shapes runs", false, String.valueOf(t));
    }
    try {
      regressionModuleAndBudgets();
    } catch (Throwable t) {
      check("regression-module runs", false, String.valueOf(t));
    }
    try {
      positiveIntWord();
    } catch (Throwable t) {
      check("positive-intword runs", false, String.valueOf(t));
    }
    try {
      positiveByteArray();
    } catch (Throwable t) {
      check("positive-bytearray runs", false, String.valueOf(t));
    }
    try {
      positiveArrayMutVar();
    } catch (Throwable t) {
      check("positive-arraymutvar runs", false, String.valueOf(t));
    }
    try {
      positiveMVarStm();
    } catch (Throwable t) {
      check("positive-mvarstm runs", false, String.valueOf(t));
    }
    try {
      positiveExceptionConcurrency();
    } catch (Throwable t) {
      check("positive-excconc runs", false, String.valueOf(t));
    }
    try {
      positiveBlockingHandlers();
    } catch (Throwable t) {
      check("positive-blockinghandlers runs", false, String.valueOf(t));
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
    System.out.println("perf-codegen-fam-b3-cases " + cases);
  }

  // ---------------------------------------------------------- family setup

  private record Fam(String id, PrimopFamilySpi spi) {}

  private static final List<Fam> FAMS = List.of(
      new Fam("bytearray", new ByteArrayFamily()),
      new Fam("array", new ArrayFamily()),
      new Fam("mutvar", new MutVarFamily()),
      new Fam("mvar", new MVarFamily()),
      new Fam("stm", new StmFamily()),
      new Fam("exception", new ExceptionFamily()),
      new Fam("concurrency", new ConcurrencyFamily()),
      new Fam("int", new IntFamily()),
      new Fam("word", new WordFamily()));

  private static Map<String, Primops.Emitter> familyEmitters() {
    Map<String, Primops.Emitter> all = new LinkedHashMap<>();
    for (Fam f : FAMS) {
      for (Map.Entry<String, Primops.Emitter> e : f.spi().emitters().entrySet()) {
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
    String cls = "ghcjvm.compiler.FamB3Probe" + (probeCounter++);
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

  /** Two word-lane operands, one word-lane result. */
  private static Probe emitWord2(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 2}, new int[] {4},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class, long.class),
        cb -> {
          cb.lload(4);
          cb.lreturn();
        });
  }

  /** Two word-lane operands, two word-lane results packed as {@code long[2]}. */
  private static Probe emitWordPair(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 2}, new int[] {4, 6},
        MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long[].class, long.class, long.class),
        cb -> {
          cb.bipush(2);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup();
          cb.iconst_0();
          cb.lload(4);
          cb.lastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(6);
          cb.lastore();
          cb.areturn();
        });
  }

  /** One reference operand, one reference result. */
  private static Probe emitRef1(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class),
        cb -> {
          cb.aload(1);
          cb.areturn();
        });
  }

  /** No operands, one reference result (fresh-cell allocation rows). */
  private static Probe emitFresh(String name, Primops.Emitter emitter, Class<?> arg)
      throws Throwable {
    if (arg == Object.class) {
      return emitProbe(name, emitter, new int[] {0}, new int[] {1},
          MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object),
          MethodType.methodType(Object.class, Object.class),
          cb -> {
            cb.aload(1);
            cb.areturn();
          });
    }
    return emitProbe(name, emitter, new int[0], new int[] {0},
        MethodTypeDesc.of(ConstantDescs.CD_Object),
        MethodType.methodType(Object.class),
        cb -> {
          cb.aload(0);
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

  // ---------------------------------------------------------- oracle corpora

  private static final BigInteger TWO64 = BigInteger.ONE.shiftLeft(64);

  private static final long[] W = {
    0L, 1L, 2L, 3L, 7L, 127L, 128L, 255L, 256L, 32767L, 32768L, 65535L, 65536L,
    4294967295L, 4294967296L, 4294967297L, Long.MAX_VALUE, Long.MIN_VALUE,
    Long.MIN_VALUE + 1, -3L, -2L, -1L, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L,
    0x8000000000000000L, 0x5555555555555555L, 0xAAAAAAAAAAAAAAAAL
  };

  private static final long[] NONZERO = {
    1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 15L, 16L, 17L, 255L, 256L, 65535L, 65536L,
    4294967295L, 4294967296L, 4294967297L, Long.MAX_VALUE, Long.MIN_VALUE,
    Long.MIN_VALUE + 1, -3L, -2L, -1L, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L
  };

  private static long nextSeed(long seed) {
    seed ^= seed << 13;
    seed ^= seed >>> 7;
    seed ^= seed << 17;
    return seed;
  }

  private static BigInteger unsigned(long value) {
    return new BigInteger(Long.toUnsignedString(value));
  }

  /** Deliberately independent of the Long helpers used by production emitters. */
  private static long wantPdep(long src, long mask) {
    long out = 0;
    int bit = 0;
    while (mask != 0) {
      if ((mask & 1L) != 0) {
        if ((src & 1L) != 0) {
          out |= 1L << bit;
        }
        src >>>= 1;
      }
      mask >>>= 1;
      bit++;
    }
    return out;
  }

  /** Deliberately independent of the Long helpers used by production emitters. */
  private static long wantPext(long src, long mask) {
    long out = 0;
    for (int i = 63; i >= 0; i--) {
      if (((mask >>> i) & 1L) != 0) {
        out = (out << 1) | ((src >>> i) & 1L);
      }
    }
    return out;
  }

  // ---------------------------------------------------------- regression

  private static void regressionInventoryAndDispatch() {
    Map<String, Primops.Emitter> emitters = familyEmitters();
    Map<String, Handler> handlers = familyHandlers();
    int emitterCount = 0;
    int handlerCount = 0;
    for (Fam f : FAMS) {
      check("regression-family-" + f.id() + "-id", f.spi().id().equals(f.id()),
          "family identity drift: " + f.spi().id());
      // S3 gate property: codegenOwned == handlers key set.
      check("regression-family-" + f.id() + "-owned",
          f.spi().codegenOwned().equals(f.spi().handlers().keySet()),
          "codegenOwned != handlers key set in " + f.id());
      require(!f.spi().emitters().isEmpty(), "empty emitter map: " + f.id());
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
    System.out.println("fam-b3-inventory emitters=" + emitterCount + " handlers=" + handlerCount);
    check("regression-inventory-counts", emitterCount >= 200 && handlerCount >= 9,
        "unexpected inventory: emitters=" + emitterCount + " handlers=" + handlerCount);
    // Integrated dispatch parity: the Spec serves the exact family instance.
    // Any fork or re-wrap between the table-driven maps and Primops breaks
    // this leg, so the B3 sharing can never silently diverge from served code.
    int pinned = 0;
    for (Map.Entry<String, Primops.Emitter> e : emitters.entrySet()) {
      Primops.Emitter served = Primops.spec(e.getKey()).emitter();
      if (served != e.getValue()) {
        check("regression-dispatch-" + e.getKey(), false, "Spec serves a different instance");
      } else {
        pinned++;
      }
    }
    System.out.println("fam-b3-dispatch-pinned " + pinned);
    check("regression-dispatch-identity", pinned == emitterCount,
        "dispatched " + pinned + " of " + emitterCount);
  }

  private static void regressionNewShapes() throws Throwable {
    // B3 single-division quotRemInt#: exactly one LDIV, zero LREM and zero
    // branches. The pre-slice two-division emitter carries an LREM, so this
    // leg fails on the old shape.
    Probe qr = emitWordPair("quotRemInt#", emitterOf("quotRemInt#"));
    check("regression-quotrem-single-ldiv",
        countOpcodes(qr.bytes(), "op", Opcode.LDIV) == 1
            && countOpcodes(qr.bytes(), "op", Opcode.LREM) == 0,
        "expected 1 LDIV + 0 LREM in quotRemInt#");
    check("regression-quotrem-branchfree", countBranches(qr.bytes(), "op") == 0,
        "quotRemInt# carries branches");
    // B3 branch-free isEmptyMVar#: the pre-slice select carries two
    // branches; the new shape is a widening store with zero branches and
    // a single isEmpty call.
    Probe empty = emitProbe("isEmptyMVar#", emitterOf("isEmptyMVar#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    check("regression-isempty-branchfree",
        countBranches(empty.bytes(), "op") == 0
            && countInvokes(empty.bytes(), "op", "ghcjvm/rts/MVar", "isEmpty") == 1
            && countOpcodes(empty.bytes(), "op", Opcode.I2L) == 1,
        "isEmptyMVar# not branch-free");
    // B3 alias sharing: every byte-identical read twin shares the index
    // instance (26 pairs), plus the copy triple, the sizeof triple, and the
    // pinned / weakly-pinned pairs. The pre-slice maps held distinct
    // lambdas per row, so any de-sharing breaks these legs.
    Map<String, Primops.Emitter> ba = new ByteArrayFamily().emitters();
    int twins = 0;
    for (String read : new ArrayList<>(ba.keySet())) {
      if (read.startsWith("read")) {
        String index = "index" + read.substring("read".length());
        require(ba.containsKey(index), "index twin missing: " + index);
        check("regression-twin-" + read, ba.get(read) == ba.get(index),
            "twin instances diverged: " + read);
        twins++;
      }
    }
    check("regression-twin-count", twins == 26, "twin pairs: " + twins);
    check("regression-twin-copy",
        ba.get("copyByteArray#") == ba.get("copyMutableByteArray#")
            && ba.get("copyByteArray#") == ba.get("copyMutableByteArrayNonOverlapping#"),
        "copy rows de-shared");
    check("regression-twin-sizeof",
        ba.get("sizeofByteArray#") == ba.get("sizeofMutableByteArray#")
            && ba.get("sizeofByteArray#") == ba.get("getSizeofMutableByteArray#"),
        "sizeof rows de-shared");
    check("regression-twin-pinned",
        ba.get("isMutableByteArrayPinned#") == ba.get("isByteArrayPinned#")
            && ba.get("isByteArrayWeaklyPinned#")
                == ba.get("isMutableByteArrayWeaklyPinned#"),
        "pinned rows de-shared");
    // B3 raise-trio factory: all three rows keep the placeholder +
    // reuse-cell shape with zero allocations.
    for (String name : new String[] {"raiseUnderflow#", "raiseOverflow#", "raiseDivZero#"}) {
      Probe p = emitProbe(name, emitterOf(name), new int[0], new int[0],
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
              ClassDesc.of("ghcjvm.rts.Fiber")),
          MethodType.methodType(int.class, Object.class, ghcjvm.rts.Fiber.class),
          cb -> {});
      check("regression-" + name + "-allocfree",
          countOpcodes(p.bytes(), "op", Opcode.NEW) == 0
              && countInvokes(p.bytes(), "op", "ghcjvm/rts/RtsExceptions", "underflow")
                  + countInvokes(p.bytes(), "op", "ghcjvm/rts/RtsExceptions", "overflow")
                  + countInvokes(p.bytes(), "op", "ghcjvm/rts/RtsExceptions", "divZero")
                  == 1,
          "raise trio shape drift: " + name);
    }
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

  private static Bind intBinop(String name, String op) {
    Binder a = new Binder(lid("a", 0), List.of(Rep.INT), false);
    Binder b = new Binder(lid("b", 1), List.of(Rep.INT), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        List.of(new VarArg(a.id()), new VarArg(b.id())), Primops.spec(op).resultReps(), null);
    return new Bind(new Binder(gid("u", "FamB3", name), List.of(Rep.INT, Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.of(a, b), body,
            Primops.spec(op).resultReps(), false));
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

  // Calibrated 2026-12-05 on the post-slice emitter (Temurin 25,
  // deterministic emission): module 33, quotrem 28, isempty 11, index64
  // 11. Each ceiling sits at its measured post-slice size, below the
  // corresponding pre-slice shape (two-division quotRem, branchy
  // isEmpty), so the legs fail on the old emitters; every ceiling
  // freezes its pattern against future bloat, and every hot method
  // clears the 325 B C2 FreqInlineSize cliff by two orders of magnitude.
  private static int ceilQuotRem = 28;
  private static int ceilIsEmpty = 11;
  private static int ceilIndex64 = 11;
  private static int ceilModuleWorst = 33;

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

  private static void pinProbeBudget(String tag, byte[] bytes, int[] ceilBox, int hardMax) {
    int worst = -1;
    for (Map.Entry<String, Integer> e : hotSizesQuiet(bytes).entrySet()) {
      if (!e.getKey().equals("op")) {
        continue;
      }
      worst = e.getValue();
      System.out.println("fam-b3-bytecode " + tag + ".op=" + worst + "B");
      check("budget-" + tag + "-op-under-325", worst < FREQ_INLINE_SIZE,
          worst + "B >= " + FREQ_INLINE_SIZE);
    }
    check("budget-" + tag + "-op-known", worst >= 0, "no op method emitted");
    if (worst >= 0) {
      if (ceilBox[0] < 0) {
        ceilBox[0] = worst;
        System.out.println("fam-b3-ceiling " + tag + "=" + worst);
      }
      check("budget-" + tag + "-op-under-ceiling", worst <= ceilBox[0] + hardMax,
          tag + " " + worst + "B > ceiling " + (ceilBox[0] + hardMax) + "B");
    }
  }

  private static Map<String, Integer> hotSizesQuiet(byte[] bytes) {
    try {
      return hotSizes(bytes);
    } catch (Exception e) {
      throw new IllegalStateException(e);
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
    // One real compiled primop module: integer add plus the B3
    // single-division quotRem through the production JSTG pipeline.
    List<Bind> binds = List.of(intBinop("plus2", "+#"), intBinop("qr", "quotRemInt#"));
    Compiled c = compileModule("FamB3", binds);
    // The module gate is Loader.check (structure, Code superclass, <clinit>
    // ban, namespace allowlist): the ClassFile API verifier cannot resolve
    // a not-yet-defined module class by name, so standalone verify is the
    // wrong gate here. HotSpot load-time verification still covers the
    // module when the Linker defines it below (always under -Xverify:all),
    // exactly like every retained family check.
    checkLoader(c, "regression-module");
    Map<String, Integer> sizes = hotSizes(c.bytes());
    int worst = -1;
    String worstName = null;
    for (Map.Entry<String, Integer> e : sizes.entrySet()) {
      if (!e.getKey().endsWith("$direct")) {
        continue;
      }
      System.out.println("fam-b3-bytecode module." + e.getKey() + "=" + e.getValue() + "B");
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
        System.out.println("fam-b3-ceiling module=" + worst);
      }
      check("budget-module-max-under-ceiling", worst <= ceilModuleWorst,
          worstName + " " + worst + "B > ceiling " + ceilModuleWorst + "B");
    }
    // Live execution through the dispatcher: exact quot/rem agreement.
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    Linker linker = new Linker(files);
    Info[] infos = linker.linkUnion("FamB3", "plus2", 2, List.of("int", "int"), List.of("int"),
        "FamB3", "qr", 2, List.of("int", "int"), List.of("int", "int"));
    Fiber f1 = runWith(infos[0], List.of("int"), new long[] {40L, 2L}, new Object[] {}, 1000, 64);
    check("positive-module-plus2", f1.w[0] == 42L, "40 +# 2 = " + f1.w[0]);
    long[][] pairs = {{41L, 2L}, {-41L, 2L}, {41L, -2L}, {Long.MIN_VALUE, -1L}, {7L, 3L}};
    for (long[] p : pairs) {
      Fiber f = runWith(infos[1], List.of("int", "int"), new long[] {p[0], p[1]},
          new Object[] {}, 1000, 64);
      long wantQ = p[0] / p[1];
      long wantR = p[0] % p[1];
      check("positive-module-qr-" + p[0] + "-" + p[1], f.w[0] == wantQ && f.w[1] == wantR,
          "quotRemInt# " + p[0] + " " + p[1] + " = " + f.w[0] + " " + f.w[1]);
    }
    // Probe budgets for the reshaped emitters (calibrated once, then frozen).
    int[] box = new int[1];
    box[0] = ceilQuotRem;
    Probe qr2 = emitWordPair("quotRemInt#-budget", emitterOf("quotRemInt#"));
    pinProbeBudget("quotrem", qr2.bytes(), box, 0);
    ceilQuotRem = box[0];
    int[] box2 = new int[] {ceilIsEmpty};
    Probe empty = emitProbe("isEmptyMVar#-budget", emitterOf("isEmptyMVar#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    pinProbeBudget("isempty", empty.bytes(), box2, 0);
    ceilIsEmpty = box2[0];
    int[] box3 = new int[] {ceilIndex64};
    Probe idx = emitProbe("indexInt64Array#", emitterOf("indexInt64Array#"),
        new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
    pinProbeBudget("index64", idx.bytes(), box3, 0);
    ceilIndex64 = box3[0];
  }

  // ---------------------------------------------------------- positive (+)

  private static long runWord2(Probe p, long a, long b) throws Throwable {
    return (long) p.handle().invoke(a, b);
  }

  private static void positiveByteArray() throws Throwable {
    // Charged allocation plus a real ByteArray write/index round trip.
    Fiber fiber = new Fiber(10000, 64, false);
    Probe newBa = emitProbe("newByteArray#", emitterOf("newByteArray#"),
        new int[] {2}, new int[] {4},
        MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.ByteArray"), ConstantDescs.CD_Object,
            ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_long),
        MethodType.methodType(ghcjvm.rts.ByteArray.class, Object.class, Fiber.class, long.class),
        cb -> {
          cb.aload(4);
          cb.areturn();
        });
    ghcjvm.rts.ByteArray ba =
        (ghcjvm.rts.ByteArray) newBa.handle().invoke(null, fiber, 64L);
    require(ba != null, "newByteArray# returned null");
    check("positive-newbytearray", true, "");
    Probe write64 = emitProbe("writeInt64Array#", emitterOf("writeInt64Array#"),
        new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(int.class, Object.class, long.class, long.class),
        cb -> {
          cb.iconst_0();
          cb.ireturn();
        });
    Probe index64 = emitProbe("indexInt64Array#", emitterOf("indexInt64Array#"),
        new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
    // The read twin shares the index instance, so executing one covers both.
    require(emitterOf("readInt64Array#") == emitterOf("indexInt64Array#"), "twin drift");
    for (int i = 0; i < 8; i++) {
      long v = nextSeed(0x9E3779B97F4A7C15L + i) ^ ((long) i << 32);
      write64.handle().invoke(ba, (long) i, v);
      long got = (long) index64.handle().invoke(ba, (long) i);
      if (got != v) {
        check("positive-bytearray-roundtrip-" + i, false, "slot " + i + ": " + got);
      }
    }
    check("positive-bytearray-roundtrip", true, "");
    Probe sizeof = emitProbe("sizeofByteArray#", emitterOf("sizeofByteArray#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    check("positive-bytearray-sizeof",
        (long) sizeof.handle().invoke(ba) == 64L, "sizeof after 64B alloc");
    require(emitterOf("getSizeofMutableByteArray#") == emitterOf("sizeofByteArray#"), "size twin");
    Probe cmp = emitProbe("compareByteArrays#", emitterOf("compareByteArrays#"),
        new int[] {0, 1, 3, 4, 6}, new int[] {8},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class, Object.class, long.class,
            long.class),
        cb -> {
          cb.lload(8);
          cb.lreturn();
        });
    check("positive-bytearray-cmpeq",
        (long) cmp.handle().invoke(ba, 0L, ba, 0L, 64L) == 0L, "self compare");
    ghcjvm.rts.ByteArray other =
        (ghcjvm.rts.ByteArray) newBa.handle().invoke(null, fiber, 64L);
    write64.handle().invoke(other, 0L, 1L);
    check("positive-bytearray-cmpne",
        (long) cmp.handle().invoke(ba, 0L, other, 0L, 64L) != 0L, "different compare");
    Probe isPinned = emitProbe("isByteArrayPinned#", emitterOf("isByteArrayPinned#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    check("positive-bytearray-unpinned", (long) isPinned.handle().invoke(ba) == 0L, "heap pinned?");
    Probe newPinned = emitProbe("newPinnedByteArray#", emitterOf("newPinnedByteArray#"),
        new int[] {2}, new int[] {4},
        MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.ByteArray"), ConstantDescs.CD_Object,
            ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_long),
        MethodType.methodType(ghcjvm.rts.ByteArray.class, Object.class, Fiber.class, long.class),
        cb -> {
          cb.aload(4);
          cb.areturn();
        });
    ghcjvm.rts.ByteArray pinned =
        (ghcjvm.rts.ByteArray) newPinned.handle().invoke(null, fiber, 16L);
    check("positive-bytearray-pinned", (long) isPinned.handle().invoke(pinned) == 1L, "pinned?");
    Probe set = emitProbe("setByteArray#", emitterOf("setByteArray#"),
        new int[] {0, 1, 3, 5}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(int.class, Object.class, long.class, long.class, long.class),
        cb -> {
          cb.iconst_0();
          cb.ireturn();
        });
    set.handle().invoke(ba, 0L, 8L, 0xABL);
    check("positive-bytearray-set",
        (long) index64.handle().invoke(ba, 0L) == 0xABABABABABABABABL, "setByteArray# fill");
  }

  private static void positiveArrayMutVar() throws Throwable {
    // Array# round trip against the live HsArray carrier.
    Probe newArr = emitProbe("newArray#", emitterOf("newArray#"),
        new int[] {0, 2}, new int[] {3},
        MethodTypeDesc.of(ClassDesc.of("ghcjvm.rts.HsArray"), ConstantDescs.CD_long,
            ConstantDescs.CD_Object),
        MethodType.methodType(ghcjvm.rts.HsArray.class, long.class, Object.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
    ghcjvm.rts.HsArray arr = (ghcjvm.rts.HsArray) newArr.handle().invoke(4L, "init");
    require(arr != null, "newArray# returned null");
    check("positive-newarray", true, "");
    Probe writeArr = emitProbe("writeArray#", emitterOf("writeArray#"),
        new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(int.class, Object.class, long.class, Object.class),
        cb -> {
          cb.iconst_0();
          cb.ireturn();
        });
    Probe readArr = emitProbe("readArray#", emitterOf("readArray#"),
        new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_long),
        MethodType.methodType(Object.class, Object.class, long.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
    require(emitterOf("indexArray#") == emitterOf("readArray#"), "array twin drift");
    for (int i = 0; i < 4; i++) {
      writeArr.handle().invoke(arr, (long) i, "v" + i);
    }
    boolean roundtrip = true;
    for (int i = 0; i < 4; i++) {
      if (!("v" + i).equals(readArr.handle().invoke(arr, (long) i))) {
        roundtrip = false;
      }
    }
    check("positive-array-roundtrip", roundtrip, "read/write mismatch");
    Probe sizeofArr = emitProbe("sizeofArray#", emitterOf("sizeofArray#"),
        new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    check("positive-array-sizeof", (long) sizeofArr.handle().invoke(arr) == 4L, "sizeof");
    // casArray#: raw-identity hit swaps, a miss keeps the cell.
    Probe casArr = emitProbe("casArray#", emitterOf("casArray#"),
        new int[] {0, 1, 3, 4}, new int[] {6, 8},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_Object, ClassDesc.ofDescriptor("[Ljava/lang/Object;")),
        MethodType.methodType(long.class, Object.class, long.class, Object.class, Object.class,
            Object[].class),
        cb -> {
          cb.aload(5);
          cb.iconst_0();
          cb.aload(8);
          cb.aastore();
          cb.lload(6);
          cb.lreturn();
        });
    Object[] box = new Object[1];
    Object cur = readArr.handle().invoke(arr, 0L);
    long flag = (long) casArr.handle().invoke(arr, 0L, cur, "swapped", box);
    check("positive-casarray-hit",
        flag == 0L && "swapped".equals(box[0])
            && "swapped".equals(readArr.handle().invoke(arr, 0L)),
        "hit flag=" + flag + " box=" + box[0]);
    long flag2 = (long) casArr.handle().invoke(arr, 1L, new Object(), "nope", box);
    check("positive-casarray-miss",
        flag2 == 1L && "v1".equals(box[0])
            && "v1".equals(readArr.handle().invoke(arr, 1L)),
        "miss flag=" + flag2 + " box=" + box[0]);
    // MutVar round trip against the live MutVar carrier.
    Probe newMv = emitRef1("newMutVar#", emitterOf("newMutVar#"));
    ghcjvm.rts.MutVar mv = (ghcjvm.rts.MutVar) newMv.handle().invoke("v0");
    require(mv != null, "newMutVar# returned null");
    check("positive-newmutvar", true, "");
    Probe readMv = emitRef1("readMutVar#", emitterOf("readMutVar#"));
    Probe writeMv = emitProbe("writeMutVar#", emitterOf("writeMutVar#"),
        new int[] {0, 1}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object),
        MethodType.methodType(int.class, Object.class, Object.class),
        cb -> {
          cb.iconst_0();
          cb.ireturn();
        });
    check("positive-mutvar-read0", "v0".equals(readMv.handle().invoke(mv)), "initial");
    writeMv.handle().invoke(mv, "v1");
    check("positive-mutvar-read1", "v1".equals(readMv.handle().invoke(mv)), "after write");
    // casMutVar#: GHC flags (0# swapped, 1# no swap) with the final value.
    Probe casMv = emitProbe("casMutVar#", emitterOf("casMutVar#"),
        new int[] {0, 1, 2}, new int[] {4, 6},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object, ClassDesc.ofDescriptor("[Ljava/lang/Object;")),
        MethodType.methodType(long.class, Object.class, Object.class, Object.class,
            Object[].class),
        cb -> {
          cb.aload(3);
          cb.iconst_0();
          cb.aload(6);
          cb.aastore();
          cb.lload(4);
          cb.lreturn();
        });
    Object[] mbox = new Object[1];
    Object mcur = readMv.handle().invoke(mv);
    long mflag = (long) casMv.handle().invoke(mv, mcur, "v2", mbox);
    check("positive-casmutvar-hit",
        mflag == 0L && "v2".equals(mbox[0]) && "v2".equals(readMv.handle().invoke(mv)),
        "hit flag=" + mflag);
    long mflag2 = (long) casMv.handle().invoke(mv, new Object(), "nope", mbox);
    check("positive-casmutvar-miss",
        mflag2 == 1L && "v2".equals(mbox[0]) && "v2".equals(readMv.handle().invoke(mv)),
        "miss flag=" + mflag2);
    // reallyUnsafePtrEquality#: raw identity through the link-holder deref.
    Probe eq = emitProbe("reallyUnsafePtrEquality#", emitterOf("reallyUnsafePtrEquality#"),
        new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, Object.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    Object same = new Object();
    check("positive-ptreq-same", (long) eq.handle().invoke(same, same) == 1L, "same ref");
    check("positive-ptreq-diff",
        (long) eq.handle().invoke(new Object(), new Object()) == 0L, "diff refs");
    // atomicSwapMutVar#: volatile exchange returns the old value.
    Probe swap = emitProbe("atomicSwapMutVar#", emitterOf("atomicSwapMutVar#"),
        new int[] {0, 1}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class, Object.class),
        cb -> {
          cb.aload(2);
          cb.areturn();
        });
    check("positive-mutvar-swap",
        "v2".equals(swap.handle().invoke(mv, "v3"))
            && "v3".equals(readMv.handle().invoke(mv)),
        "swap");
    // atomicModifyMutVar2#/_#: allocate/install only, no evaluation.
    Probe mod2 = emitProbe("atomicModifyMutVar2#", emitterOf("atomicModifyMutVar2#"),
        new int[] {0, 1}, new int[] {2, 3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class, Object.class),
        cb -> {
          cb.aload(2);
          cb.areturn();
        });
    Object old = mod2.handle().invoke(mv, "fn");
    check("positive-modify2-old", "v3".equals(old), "old=" + old);
    check("positive-modify2-installed", readMv.handle().invoke(mv) != null, "installed null?");
  }

  private static void positiveMVarStm() throws Throwable {
    // Full MVar lifecycle through the non-blocking rows.
    Probe newMv = emitFresh("newMVar#", emitterOf("newMVar#"), Void.class);
    ghcjvm.rts.MVar mv = (ghcjvm.rts.MVar) newMv.handle().invoke();
    require(mv != null, "newMVar# returned null");
    check("positive-newmvar", true, "");
    Fiber fiber = new Fiber(10000, 64, false);
    require(fiber.reserve(4, 8), "fiber reserve: " + fiber.faultMessage());
    Probe tryPut = emitProbe("tryPutMVar#", emitterOf("tryPutMVar#"),
        new int[] {0, 2}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object),
        MethodType.methodType(long.class, Object.class, Fiber.class, Object.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
    // tryTake/tryRead stage through the fiber banks, so the probe boxes
    // the value out and returns the flag. The MVar rides slot 0: the
    // emitter hardcodes the fiber at slot 1.
    Probe tryTake = emitProbe("tryTakeMVar#", emitterOf("tryTakeMVar#"),
        new int[] {0}, new int[] {3, 5},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ClassDesc.of("ghcjvm.rts.Fiber"), ClassDesc.ofDescriptor("[Ljava/lang/Object;")),
        MethodType.methodType(long.class, Object.class, Fiber.class, Object[].class),
        cb -> {
          cb.aload(2);
          cb.iconst_0();
          cb.aload(5);
          cb.aastore();
          cb.lload(3);
          cb.lreturn();
        });
    Probe tryRead = emitProbe("tryReadMVar#", emitterOf("tryReadMVar#"),
        new int[] {0}, new int[] {3, 5},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ClassDesc.of("ghcjvm.rts.Fiber"), ClassDesc.ofDescriptor("[Ljava/lang/Object;")),
        MethodType.methodType(long.class, Object.class, Fiber.class, Object[].class),
        cb -> {
          cb.aload(2);
          cb.iconst_0();
          cb.aload(5);
          cb.aastore();
          cb.lload(3);
          cb.lreturn();
        });
    Object[] box = new Object[1];
    check("positive-mvar-empty0", (long) tryTake.handle().invoke(mv, fiber, box) == 0L, "take0?");
    check("positive-mvar-put", (long) tryPut.handle().invoke(mv, fiber, "v") == 1L, "put?");
    check("positive-mvar-read",
        (long) tryRead.handle().invoke(mv, fiber, box) == 1L && "v".equals(box[0]), "read");
    check("positive-mvar-take",
        (long) tryTake.handle().invoke(mv, fiber, box) == 1L && "v".equals(box[0]), "take");
    check("positive-mvar-empty1", (long) tryTake.handle().invoke(mv, fiber, box) == 0L, "take1?");
    // TVar round trip outside any transaction via the IO row.
    Probe newTv = emitRef1("newTVar#", emitterOf("newTVar#"));
    ghcjvm.rts.TVar tv = (ghcjvm.rts.TVar) newTv.handle().invoke("tx");
    require(tv != null, "newTVar# returned null");
    check("positive-newtvar", true, "");
    Probe readIo = emitRef1("readTVarIO#", emitterOf("readTVarIO#"));
    check("positive-tvar-io", "tx".equals(readIo.handle().invoke(tv)), "readTVarIO#");
  }

  private static void positiveExceptionConcurrency() throws Throwable {
    // getMaskingState# reads the fiber mask word into the long lane.
    Probe mask = emitProbe("getMaskingState#", emitterOf("getMaskingState#"),
        new int[0], new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ClassDesc.of("ghcjvm.rts.Fiber")),
        MethodType.methodType(long.class, Object.class, Fiber.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    Fiber fiber = new Fiber(10000, 64, false);
    check("positive-masking-unmasked",
        (long) mask.handle().invoke(null, fiber) == (long) Abi.UNMASKED, "fresh mask");
    // raise#/raiseIO# keep the fiber-reuse shape: no allocation, exact call.
    for (String name : new String[] {"raise#", "raiseIO#"}) {
      Probe p = emitProbe(name, emitterOf(name), new int[] {2}, new int[0],
          MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
              ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object),
          MethodType.methodType(int.class, Object.class, Fiber.class, Object.class),
          cb -> {});
      check("positive-" + name + "-shape",
          countOpcodes(p.bytes(), "op", Opcode.NEW) == 0
              && countBranches(p.bytes(), "op") == 0
              && countInvokes(p.bytes(), "op", "ghcjvm/rts/Fiber", "raiseUser") == 1,
          name + " shape drift");
    }
    // yield# handler emission: return frame discipline with zero RTS calls.
    Probe yield = emitYieldProbe();
    check("positive-yield-shape",
        countInvokes(yield.bytes(), "op", "ghcjvm/rts/ContinueResume", "frame") == 1
            && countOpcodes(yield.bytes(), "op", Opcode.PUTFIELD) == 1
            && countBranches(yield.bytes(), "op") == 0,
        "yield# shape drift");
    // takeMVar#/putMVar# handler emission: the Tail probe enters through
    // the verified-window miss entries (a Tail probe always sets the sync
    // fast path up, so the slow entry is takeMiss/putMiss exactly once
    // plus the sync probe call).
    Probe take = emitTakePutProbe("takeMVar#", true);
    check("positive-take-shape",
        countInvokes(take.bytes(), "op", "ghcjvm/rts/MVar", "tryTakeSyncFast") == 1
            && countInvokes(take.bytes(), "op", "ghcjvm/rts/MVar", "takeMiss") == 1,
        "takeMVar# slow entry drift");
    Probe put = emitTakePutProbe("putMVar#", false);
    check("positive-put-shape",
        countInvokes(put.bytes(), "op", "ghcjvm/rts/MVar", "tryPutSyncFast") == 1
            && countInvokes(put.bytes(), "op", "ghcjvm/rts/MVar", "putMiss") == 1,
        "putMVar# slow entry drift");
  }

  // -------------------------------------------------- handler-level harness

  private static Ident localIdent(String name, int ordinal) {
    return new Ident(name, "value", null, null, "var", name, null, ordinal);
  }

  private static Codegen codegen(String name) throws Admission.Inconsistent {
    return codegen("famb3-test", name);
  }

  private static Codegen codegen(String unit, String name) throws Admission.Inconsistent {
    Doc doc = new Doc(unit, name, List.of(), List.of(), Map.of(), Map.of(), Map.of(),
        new Interface("0", Map.of()));
    return new Codegen(new Admission(Map.of(doc.module(), doc)), doc, Map.of());
  }

  private static CodegenCtx context(Codegen cg) throws ReflectiveOperationException {
    java.lang.reflect.Field field = Codegen.class.getDeclaredField("ctx");
    field.setAccessible(true);
    return (CodegenCtx) field.get(cg);
  }

  private static Codegen.Method bareMethod(Codegen cg, java.lang.classfile.CodeBuilder cb) {
    Codegen.Method m = cg.new Method(cb, Map.of(), Map.of(), LocalFunctions.NONE);
    m.next = 4;
    return m;
  }

  private static OpE opOf(String name, List<Arg> args) {
    return new OpE(new Op("primop", name, null, null, null, null, null), args,
        Primops.spec(name).resultReps(), null);
  }

  /** Emits the yield# handler into a probe class (Tail: no return frame). */
  private static Probe emitYieldProbe() throws Throwable {
    Ident state = localIdent("s", 0);
    Codegen cg = codegen("FamB3Yield");
    CodegenCtx ctx = context(cg);
    OpE op = opOf("yield#", List.of(new VarArg(state)));
    String cls = "ghcjvm.compiler.FamB3YieldProbe";
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op",
            MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
                ClassDesc.of("ghcjvm.rts.Fiber")),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              Codegen.Method m = bareMethod(cg, cb);
              m.zeroWidth.add(state.key());
              try {
                familyHandlers().get("yield#").lower(op, new Codegen.Tail(), m, ctx);
              } catch (Codegen.Failure failure) {
                throw new IllegalStateException(failure);
              }
            }));
    verified("yield#", bytes);
    return new Probe(bytes, link(bytes, "yield#",
        MethodType.methodType(int.class, Object.class, Fiber.class)));
  }

  /** Emits the takeMVar#/putMVar# handler into a probe class (Tail). */
  private static Probe emitTakePutProbe(String name, boolean take) throws Throwable {
    Ident mvar = localIdent("mv", 0);
    Ident val = localIdent("v", 1);
    Ident state = localIdent("s", 2);
    Codegen cg = codegen("FamB3TakePut");
    CodegenCtx ctx = context(cg);
    List<Arg> args = take
        ? List.of(new VarArg(mvar), new VarArg(state))
        : List.of(new VarArg(mvar), new VarArg(val), new VarArg(state));
    OpE op = opOf(name, args);
    String cls = "ghcjvm.compiler.FamB3TakePutProbe" + (take ? "Take" : "Put");
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op",
            MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
                ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object,
                ConstantDescs.CD_Object),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              Codegen.Method m = bareMethod(cg, cb);
              m.locals.put(mvar.key(), new Codegen.Local(2, true));
              if (!take) {
                m.locals.put(val.key(), new Codegen.Local(3, true));
              }
              m.zeroWidth.add(state.key());
              try {
                familyHandlers().get(name).lower(op, new Codegen.Tail(), m, ctx);
              } catch (Codegen.Failure failure) {
                throw new IllegalStateException(failure);
              }
            }));
    verified(name, bytes);
    return new Probe(bytes, link(bytes, name,
        MethodType.methodType(int.class, Object.class, Fiber.class, Object.class, Object.class)));
  }

  // --------------------------------- blocking-handler verify triad (P0 fix)

  /**
   * P0 fix coverage: every blocking handler that touches {@code Fiber}
   * must verify. Before the fix, the {@code catch#}/{@code mask*}
   * (ExceptionFamily) and {@code atomically#}/{@code catchRetry#}
   * (StmFamily) handlers passed {@code (Fiber)I} for {@code reserveFailed}
   * / {@code stackDepthRefs} on {@code invokevirtual}, which fails
   * HotSpot verification with operand stack underflow. This section
   * lowers each handler body (plus {@code retry#}, {@code catchSTM#},
   * and the three MVar blocking rows) into a probe class, runs
   * {@code ClassFile.verify}, links it (HotSpot load verification,
   * always under {@code -Xverify:all} in this campaign), and pins every
   * {@code Fiber} virtual-call descriptor to its zero-arg shape. The
   * full-module {@link Loader#check} plus dispatcher execution gate
   * stays in {@link #regressionModuleAndBudgets}.
   */
  private static Map<String, Handler> blockingHandlers() {
    Map<String, Handler> all = new LinkedHashMap<>(familyHandlers());
    all.putAll(new CatchStmFamily().handlers());
    return Map.copyOf(all);
  }

  /**
   * Emits one blocking-handler body (Tail) into a probe class and defines it.
   *
   * <p>Blocking-handler probe shape: handler bodies address the owner
   * module class ({@code Codegen} infoLoad: {@code aload(0); getfield
   * thisClass.infos}; slot 0 carries the module instance), so a foreign-named
   * probe can never resolve: the probe must BE the owner class. The probe is
   * therefore built under {@code Codegen}'s own internal name for a fresh
   * test module, declares the production owner fields the bodies address,
   * and is defined by a child loader (never executed: live execution stays
   * in the full-module {@link Loader#check} plus dispatcher gate). Both the
   * JDK {@code ClassFile.verify} leg (with the {@code Loader}-style
   * hierarchy resolver, since the class under check is not yet loadable)
   * and the HotSpot define-time leg (always under {@code -Xverify:all} in
   * this campaign) genuinely resolve the owner references.
   */
  private static Probe emitHandlerProbe(String name, int refs) throws Throwable {
    String mod = "FamB3Handler" + (probeCounter++);
    Codegen cg = codegen("famb3", mod);
    CodegenCtx ctx = context(cg);
    List<Ident> ids = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < refs; i++) {
      Ident id = localIdent("h" + i, i);
      ids.add(id);
      args.add(new VarArg(id));
    }
    Ident state = localIdent("s", refs);
    args.add(new VarArg(state));
    OpE op = opOf(name, args);
    Handler h = blockingHandlers().get(name);
    require(h != null, "missing blocking handler: " + name);
    // The probe class IS the Codegen owner class, so owner references resolve.
    // Slot 0 carries the module instance (production shape), hence the owner
    // type in the descriptor; slot 1 is the fiber, then the ref arguments.
    String cls = Codegen.classNameOf("famb3", mod).replace('/', '.');
    ClassDesc[] ptypes = new ClassDesc[2 + refs];
    ptypes[0] = ClassDesc.of(cls);
    ptypes[1] = ClassDesc.of("ghcjvm.rts.Fiber");
    for (int i = 0; i < refs; i++) {
      ptypes[2 + i] = ConstantDescs.CD_Object;
    }
    MethodTypeDesc desc = MethodTypeDesc.of(ConstantDescs.CD_int, ptypes);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> {
          // Production module fields the handler bodies address through the
          // owner class (Codegen infoLoad: aload(0); getfield thisClass.infos;
          // slot 0 carries the module instance). The probe declares the same
          // owner shape so both verifiers resolve; the fields stay null and
          // the method is never invoked (link only defines it).
          clb.withField("infos", Codegen.CD_INFO_ARR,
              ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
          clb.withField("imports", Codegen.CD_INFO_ARR,
              ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
          clb.withField("statics", Codegen.CD_OBJECT_ARR,
              ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
          clb.withField("cons", Codegen.CD_INFO_ARR,
              ClassFile.ACC_PRIVATE | ClassFile.ACC_FINAL);
          clb.withMethodBody("op", desc,
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
              cb -> {
                Codegen.Method m = bareMethod(cg, cb);
                int slot = 2;
                for (Ident id : ids) {
                  m.locals.put(id.key(), new Codegen.Local(slot++, true));
                }
                m.zeroWidth.add(state.key());
                try {
                  h.lower(op, new Codegen.Tail(), m, ctx);
                } catch (Codegen.Failure failure) {
                  throw new IllegalStateException(failure);
                }
              });
        });
    verifiedSelf(name, bytes);
    // HotSpot load-time verification: defining the class verifies it (this
    // campaign always runs under -Xverify:all); the method is never invoked.
    probeLoader.define(bytes);
    return new Probe(bytes, null);
  }

  /** Defines blocking-handler probes under their owner names. */
  private static final class ProbeLoader extends ClassLoader {
    ProbeLoader() {
      super(PerfCodegenFamB3Check.class.getClassLoader());
    }

    Class<?> define(byte[] bytes) {
      return defineClass(null, bytes, 0, bytes.length);
    }
  }

  private static final ProbeLoader probeLoader = new ProbeLoader();

  /**
   * Verifies a probe that addresses its owner class, mirroring the
   * {@link Loader#check} idiom: the class under check is not yet loadable,
   * so the hierarchy resolver maps it to its superclass while declared
   * members resolve from the model itself.
   */
  private static void verifiedSelf(String name, byte[] bytes) {
    ClassModel model = ClassFile.of().parse(bytes);
    ClassDesc self = model.thisClass().asSymbol();
    ClassHierarchyResolver resolver = ClassHierarchyResolver.of(List.of(),
        Map.of(self, ConstantDescs.CD_Object)).orElse(ClassHierarchyResolver.defaultResolver());
    List<?> errors =
        ClassFile.of(ClassFile.ClassHierarchyResolverOption.of(resolver)).verify(model);
    require(errors.isEmpty(), "classfile verification failed: " + name + ": " + errors);
  }

  /** Every {@code Fiber} virtual call in the probe, as {@code name descriptor}. */
  private static List<String> fiberVirtualDescriptors(byte[] bytes, String method) {
    List<String> out = new ArrayList<>();
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof InvokeInstruction invoke
          && invoke.opcode() == Opcode.INVOKEVIRTUAL
          && invoke.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")) {
        out.add(invoke.method().name().stringValue() + " "
            + invoke.method().type().stringValue());
      }
    }
    return out;
  }

  private static int countStaticInvokes(byte[] bytes, String method, String owner, String call,
      String descriptor) {
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof InvokeInstruction invoke
          && invoke.opcode() == Opcode.INVOKESTATIC
          && invoke.method().owner().asInternalName().equals(owner)
          && invoke.method().name().stringValue().equals(call)
          && invoke.method().type().stringValue().equals(descriptor)) {
        n++;
      }
    }
    return n;
  }

  /**
   * Every blocking-handler mark this section must emit, as literals (pinned
   * by the triad harness source scan; the section fails closed below if any
   * mark is ever not emitted).
   */
  private static final Set<String> BLOCKING_HANDLER_MARKS = Set.of(
      "positive-handler-catch#-verify",
      "positive-handler-maskAsyncExceptions#-verify",
      "positive-handler-maskUninterruptible#-verify",
      "positive-handler-unmaskAsyncExceptions#-verify",
      "positive-handler-atomically#-verify",
      "positive-handler-retry#-verify",
      "positive-handler-catchRetry#-verify",
      "positive-handler-catchSTM#-verify",
      "positive-handler-takeMVar#-verify",
      "positive-handler-readMVar#-verify",
      "positive-handler-putMVar#-verify",
      "positive-handler-retry-static",
      "regression-fiber-desc-catch#",
      "regression-fiber-desc-maskAsyncExceptions#",
      "regression-fiber-desc-maskUninterruptible#",
      "regression-fiber-desc-unmaskAsyncExceptions#",
      "regression-fiber-desc-atomically#",
      "regression-fiber-desc-retry#",
      "regression-fiber-desc-catchRetry#",
      "regression-fiber-desc-catchSTM#",
      "regression-fiber-desc-takeMVar#",
      "regression-fiber-desc-readMVar#",
      "regression-fiber-desc-putMVar#");

  private static void positiveBlockingHandlers() throws Throwable {
    record Row(String name, int refs, boolean expectFiber) {}
    Set<String> emitted = new HashSet<>();
    for (Row row : new Row[] {
        new Row("catch#", 2, true), new Row("maskAsyncExceptions#", 1, true),
        new Row("maskUninterruptible#", 1, true), new Row("unmaskAsyncExceptions#", 1, true),
        new Row("atomically#", 1, true), new Row("retry#", 0, false),
        new Row("catchRetry#", 2, true), new Row("catchSTM#", 2, true),
        new Row("takeMVar#", 1, false), new Row("readMVar#", 1, false),
        new Row("putMVar#", 2, false)}) {
      Probe p = emitHandlerProbe(row.name(), row.refs());
      check("positive-handler-" + row.name() + "-verify", true, "");
      emitted.add("positive-handler-" + row.name() + "-verify");
      List<String> fiberCalls = fiberVirtualDescriptors(p.bytes(), "op");
      boolean shapesOk = true;
      for (String call : fiberCalls) {
        // Every virtual call on Fiber in these handlers is a zero-arg
        // probe (reserveFailed/stackDepthRefs/clearResultBank): the
        // receiver is already consumed, so no descriptor may name an
        // explicit Fiber (or any other) argument.
        String desc = call.substring(call.indexOf(' ') + 1);
        if (!desc.startsWith("()")) {
          shapesOk = false;
        }
      }
      if (row.expectFiber() && fiberCalls.isEmpty()) {
        shapesOk = false;
      }
      check("regression-fiber-desc-" + row.name(), shapesOk,
          row.name() + " fiber calls: " + fiberCalls);
      emitted.add("regression-fiber-desc-" + row.name());
      if (row.name().equals("retry#")) {
        // retry# is the one legitimate (Fiber)I site: a static call, so
        // the fiber stays an explicit argument.
        check("positive-handler-retry-static",
            fiberCalls.isEmpty()
                && countStaticInvokes(p.bytes(), "op", "ghcjvm/rts/Stm", "retry",
                    "(Lghcjvm/rts/Fiber;)I") == 1,
            "Stm.retry static shape drift");
        emitted.add("positive-handler-retry-static");
      }
    }
    require(emitted.containsAll(BLOCKING_HANDLER_MARKS),
        "blocking marks missing: " + BLOCKING_HANDLER_MARKS.stream()
            .filter(mark -> !emitted.contains(mark)).toList());
  }

  // ---------------------------------------------------------- negative (-)

  private static Admission.Verdict admit(String name, List<Rep> argReps, List<Rep> docResults) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(v, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null), args, docResults, null);
    Bind bind = new Bind(new Binder(f, docResults, true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static final String[] ADMIT_ROWS = {
    "+#", "quotRemInt#", "addIntC#",
    "plusWord#", "pdep#", "clz8#", "quotRemWord#",
    "indexInt64Array#", "writeInt64Array#", "newByteArray#", "copyMutableByteArray#",
    "sizeofByteArray#", "setByteArray#", "compareByteArrays#", "isByteArrayPinned#",
    "unsafeFreezeByteArray#",
    "newArray#", "readArray#", "casArray#", "copyArray#", "sizeofArray#", "cloneArray#",
    "newMutVar#", "readMutVar#", "casMutVar#", "atomicModifyMutVar2#",
    "reallyUnsafePtrEquality#",
    "newMVar#", "tryPutMVar#", "tryTakeMVar#", "isEmptyMVar#", "takeMVar#", "putMVar#",
    "newTVar#", "readTVar#", "writeTVar#", "readTVarIO#", "atomically#", "retry#", "catchRetry#",
    "getMaskingState#", "raise#", "raiseUnderflow#", "catch#", "maskAsyncExceptions#",
    "unmaskAsyncExceptions#", "yield#",
  };

  private static void negativeAdmission() {
    for (String name : ADMIT_ROWS) {
      Primops.Spec spec = Primops.spec(name);
      List<Rep> docResults = new ArrayList<>();
      for (Rep r : spec.resultReps()) {
        if (!r.isVoid()) {
          docResults.add(r);
        }
      }
      check("negative-admit-" + name,
          admit(name, spec.argReps(), docResults).refusal() == null, "positive refused");
      if (!spec.argReps().isEmpty()) {
        List<Rep> shortArgs = new ArrayList<>(spec.argReps().subList(0, spec.argReps().size() - 1));
        check("negative-arity-short-" + name,
            admit(name, shortArgs, docResults).refusal() != null, "short arity admitted");
        // Wrong carrier rep on the first non-void argument refuses, but only
        // on fixed numeric lanes: reference lanes are rep-polymorphic by
        // production design (a levpoly value such as newMutVar#'s payload
        // admits any scalar rep), so the rep leg cannot name a universally
        // wrong reference rep. Arity legs above still cover every row.
        List<Rep> wrongArg = new ArrayList<>(spec.argReps());
        int flip = -1;
        for (int i = 0; i < wrongArg.size(); i++) {
          if (!wrongArg.get(i).isVoid()) {
            flip = i;
            break;
          }
        }
        if (flip >= 0) {
          Rep.Kind kind = wrongArg.get(flip).kind();
          if (kind == Rep.Kind.INT || kind == Rep.Kind.WORD) {
            wrongArg.set(flip, kind == Rep.Kind.INT ? Rep.LIFTED : Rep.INT);
            check("negative-rep-" + name,
                admit(name, wrongArg, docResults).refusal() != null, "wrong rep admitted");
          }
        }
      }
      List<Rep> longArgs = new ArrayList<>(spec.argReps());
      longArgs.add(Rep.INT);
      check("negative-arity-long-" + name,
          admit(name, longArgs, docResults).refusal() != null, "surplus arity admitted");
      List<Rep> longResults = new ArrayList<>(docResults);
      longResults.add(Rep.INT);
      check("negative-results-long-" + name,
          admit(name, spec.argReps(), longResults).refusal() != null, "surplus result admitted");
    }
  }

  private static void negativeHandlerArity() throws Throwable {
    Codegen cg = codegen("FamB3Neg");
    CodegenCtx ctx = context(cg);
    Ident a = localIdent("a", 0);
    Ident b = localIdent("b", 1);
    Ident s = localIdent("s", 2);
    // yield#: 0 and 2 args refuse; a slotted State# refuses.
    Handler yield = familyHandlers().get("yield#");
    expectFailure("negative-yield-arity-0",
        () -> yield.lower(opOf("yield#", List.of()), new Codegen.Tail(), bareMethod(cg, null), ctx));
    expectFailure("negative-yield-arity-2", () -> yield.lower(
        opOf("yield#", List.of(new VarArg(a), new VarArg(b))), new Codegen.Tail(),
        bareMethod(cg, null), ctx));
    Codegen.Method slotted = bareMethod(cg, null);
    slotted.locals.put(s.key(), new Codegen.Local(2, false));
    expectFailure("negative-yield-lane", () -> yield.lower(opOf("yield#", List.of(new VarArg(s))),
        new Codegen.Tail(), slotted, ctx));
    // takeMVar#/putMVar#: wrong counts and wrong lanes refuse.
    Handler take = familyHandlers().get("takeMVar#");
    expectFailure("negative-take-arity-1", () -> take.lower(opOf("takeMVar#", List.of(new VarArg(a))),
        new Codegen.Tail(), bareMethod(cg, null), ctx));
    Codegen.Method wordMvar = bareMethod(cg, null);
    wordMvar.locals.put(a.key(), new Codegen.Local(2, false));
    expectFailure("negative-take-lane", () -> take.lower(
        opOf("takeMVar#", List.of(new VarArg(a), new VarArg(s))), new Codegen.Tail(), wordMvar,
        ctx));
    Handler put = familyHandlers().get("putMVar#");
    expectFailure("negative-put-arity-2", () -> put.lower(
        opOf("putMVar#", List.of(new VarArg(a), new VarArg(b))), new Codegen.Tail(),
        bareMethod(cg, null), ctx));
    Codegen.Method wordVal = bareMethod(cg, null);
    wordVal.locals.put(a.key(), new Codegen.Local(2, true));
    wordVal.locals.put(b.key(), new Codegen.Local(3, false));
    expectFailure("negative-put-lane", () -> put.lower(
        opOf("putMVar#", List.of(new VarArg(a), new VarArg(b), new VarArg(s))), new Codegen.Tail(),
        wordVal, ctx));
    // atomically#/catchRetry#/catch#/mask: wrong counts refuse.
    Handler atomically = familyHandlers().get("atomically#");
    expectFailure("negative-atomically-arity-1", () -> atomically.lower(
        opOf("atomically#", List.of(new VarArg(a))), new Codegen.Tail(), bareMethod(cg, null),
        ctx));
    Codegen.Method wordAction = bareMethod(cg, null);
    wordAction.locals.put(a.key(), new Codegen.Local(2, false));
    expectFailure("negative-atomically-lane", () -> atomically.lower(
        opOf("atomically#", List.of(new VarArg(a), new VarArg(s))), new Codegen.Tail(), wordAction,
        ctx));
    Handler catchRetry = familyHandlers().get("catchRetry#");
    expectFailure("negative-catchretry-arity-2", () -> catchRetry.lower(
        opOf("catchRetry#", List.of(new VarArg(a), new VarArg(b))), new Codegen.Tail(),
        bareMethod(cg, null), ctx));
    Handler catchH = familyHandlers().get("catch#");
    expectFailure("negative-catch-arity-2", () -> catchH.lower(
        opOf("catch#", List.of(new VarArg(a), new VarArg(b))), new Codegen.Tail(),
        bareMethod(cg, null), ctx));
    Handler mask = familyHandlers().get("maskAsyncExceptions#");
    expectFailure("negative-mask-arity-1", () -> mask.lower(
        opOf("maskAsyncExceptions#", List.of(new VarArg(a))), new Codegen.Tail(),
        bareMethod(cg, null), ctx));
    Handler maskUnint = familyHandlers().get("maskUninterruptible#");
    expectFailure("negative-maskunint-arity-1", () -> maskUnint.lower(
        opOf("maskUninterruptible#", List.of(new VarArg(a))), new Codegen.Tail(),
        bareMethod(cg, null), ctx));
    Handler unmask = familyHandlers().get("unmaskAsyncExceptions#");
    expectFailure("negative-unmask-arity-1", () -> unmask.lower(
        opOf("unmaskAsyncExceptions#", List.of(new VarArg(a))), new Codegen.Tail(),
        bareMethod(cg, null), ctx));
    Handler catchStm = blockingHandlers().get("catchSTM#");
    expectFailure("negative-catchstm-arity-2", () -> catchStm.lower(
        opOf("catchSTM#", List.of(new VarArg(a), new VarArg(b))), new Codegen.Tail(),
        bareMethod(cg, null), ctx));
    Codegen.Method wordCatch = bareMethod(cg, null);
    wordCatch.locals.put(a.key(), new Codegen.Local(2, false));
    expectFailure("negative-catchstm-lane", () -> catchStm.lower(
        opOf("catchSTM#", List.of(new VarArg(a), new VarArg(b), new VarArg(s))), new Codegen.Tail(),
        wordCatch, ctx));
  }

  private interface ThrowingLower {
    void run() throws Codegen.Failure;
  }

  private static void expectFailure(String name, ThrowingLower lower) {
    try {
      lower.run();
      check(name, false, "malformed call site accepted");
    } catch (Codegen.Failure expected) {
      check(name, true, "");
    }
  }

  private static void negativeRefusals() throws Throwable {
    negativeAdmission();
    negativeHandlerArity();
    // Blocking-only ordinary emitters refuse instead of emitting.
    for (String name : new String[] {"takeMVar#", "putMVar#", "readMVar#", "atomically#", "retry#",
        "catchRetry#", "catch#", "maskAsyncExceptions#", "maskUninterruptible#",
        "unmaskAsyncExceptions#", "yield#"}) {
      Primops.Emitter emitter = familyEmitters().get(name);
      require(emitter != null, "missing emitter: " + name);
      try {
        emitter.emit(null, new int[0], new int[0]);
        check("negative-owned-" + name, false, "blocking row emitted ordinarily");
      } catch (IllegalStateException expected) {
        check("negative-owned-" + name, expected.getMessage().contains("Codegen"), "reason");
      }
    }
    // catchSTM# lives in CatchStmFamily (outside familyEmitters): its
    // ordinary emitter refuses just the same.
    Primops.Emitter catchStmOrdinary = new CatchStmFamily().emitters().get("catchSTM#");
    require(catchStmOrdinary != null, "missing catchSTM# emitter");
    try {
      catchStmOrdinary.emit(null, new int[0], new int[0]);
      check("negative-owned-catchSTM#", false, "blocking row emitted ordinarily");
    } catch (IllegalStateException expected) {
      check("negative-owned-catchSTM#", expected.getMessage().contains("Codegen"), "reason");
    }
    // Phantom names resolve to null in every owned map and in Primops.
    for (Fam f : FAMS) {
      check("negative-phantom-" + f.id(),
          f.spi().emitters().get("famb3-phantom#") == null
              && f.spi().handlers().get("famb3-phantom#") == null,
          "phantom resolved in " + f.id());
    }
    check("negative-phantom-spec", Primops.specOrNull("famb3-phantom#") == null, "phantom spec?");
    // Out-of-contract narrow widths refuse before touching the builder.
    for (int bad : new int[] {0, 65}) {
      final int width = bad;
      try {
        ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.FamB3Narrow" + width),
            clb -> clb.withMethodBody("op", MethodTypeDesc.of(ConstantDescs.CD_void),
                ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
                cb -> EmitterSupport.narrow(cb, width, false)));
        check("negative-narrow-" + width, false, "width " + width + " accepted");
      } catch (IllegalArgumentException expected) {
        check("negative-narrow-" + width, true, "");
      }
    }
    // Division by zero raises through the single-division leg too.
    Probe qr = emitWordPair("quotRemInt#-div0", emitterOf("quotRemInt#"));
    try {
      qr.handle().invoke(7L, 0L);
      check("negative-quotrem-div0", false, "division by zero computed");
    } catch (ArithmeticException expected) {
      check("negative-quotrem-div0", true, "");
    }
    // Transactional rows outside atomically# fail closed with the RTS verdict.
    Probe writeTv = emitProbe("writeTVar#", emitterOf("writeTVar#"),
        new int[] {2, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_Object,
            ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object, ConstantDescs.CD_Object),
        MethodType.methodType(int.class, Object.class, Fiber.class, Object.class, Object.class),
        cb -> {
          cb.iconst_0();
          cb.ireturn();
        });
    Probe newTv = emitRef1("newTVar#", emitterOf("newTVar#"));
    ghcjvm.rts.TVar tv = (ghcjvm.rts.TVar) newTv.handle().invoke("tx");
    Fiber fiber = new Fiber(10000, 64, false);
    try {
      writeTv.handle().invoke(null, fiber, tv, "v2");
      check("negative-writetvar-txn", false, "write outside txn computed");
    } catch (IllegalStateException expected) {
      check("negative-writetvar-txn",
          String.valueOf(expected.getMessage()).contains("outside atomically#"), "reason");
    }
    Probe readTv = emitProbe("readTVar#", emitterOf("readTVar#"),
        new int[] {2}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_Object,
            ClassDesc.of("ghcjvm.rts.Fiber"), ConstantDescs.CD_Object),
        MethodType.methodType(Object.class, Object.class, Fiber.class, Object.class),
        cb -> {
          cb.aload(3);
          cb.areturn();
        });
    try {
      readTv.handle().invoke(null, fiber, tv);
      check("negative-readtvar-txn", false, "read outside txn computed");
    } catch (IllegalStateException expected) {
      check("negative-readtvar-txn",
          String.valueOf(expected.getMessage()).contains("outside atomically#"), "reason");
    }
  }

  private static void positiveIntWord() throws Throwable {
    // Int arithmetic against Java oracles over an edge corpus.
    Probe add = emitWord2("+#", emitterOf("+#"));
    Probe sub = emitWord2("-#", emitterOf("-#"));
    Probe mul = emitWord2("*#", emitterOf("*#"));
    Probe quot = emitWord2("quotInt#", emitterOf("quotInt#"));
    Probe rem = emitWord2("remInt#", emitterOf("remInt#"));
    for (long a : W) {
      for (long b : W) {
        if (runWord2(add, a, b) != a + b) {
          check("positive-int-add-" + a + "-" + b, false, "+#");
        }
        if (runWord2(sub, a, b) != a - b) {
          check("positive-int-sub-" + a + "-" + b, false, "-#");
        }
        if (runWord2(mul, a, b) != a * b) {
          check("positive-int-mul-" + a + "-" + b, false, "*#");
        }
      }
    }
    check("positive-int-addsubmul-corpus", true, "");
    for (long a : W) {
      for (long b : NONZERO) {
        if (runWord2(quot, a, b) != a / b) {
          check("positive-int-quot-" + a + "-" + b, false, "quot");
        }
        if (runWord2(rem, a, b) != a % b) {
          check("positive-int-rem-" + a + "-" + b, false, "rem");
        }
      }
    }
    check("positive-int-quotrem-corpus", true, "");
    // Single-division quotRemInt# against the truncation identity.
    Probe qr = emitWordPair("quotRemInt#-exec", emitterOf("quotRemInt#"));
    for (long a : W) {
      for (long b : NONZERO) {
        long[] got = (long[]) qr.handle().invoke(a, b);
        if (got[0] != a / b || got[1] != a % b) {
          check("positive-quotrem-" + a + "-" + b, false, "quotRemInt#");
        }
      }
    }
    check("positive-quotrem-corpus", true, "");
    // Overflow-carrying rows against BigInteger oracles.
    Probe addC = emitWordPair("addIntC#", emitterOf("addIntC#"));
    Probe subC = emitWordPair("subIntC#", emitterOf("subIntC#"));
    for (long a : W) {
      for (long b : W) {
        long[] r = (long[]) addC.handle().invoke(a, b);
        BigInteger exact = BigInteger.valueOf(a).add(BigInteger.valueOf(b));
        long wantCarry = exact.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) > 0
            || exact.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) < 0 ? 1L : 0L;
        if (!(r[0] == a + b && r[1] == wantCarry)) {
          check("positive-addc-" + a + "-" + b, false, "addIntC# " + a + " " + b);
        }
      }
    }
    check("positive-addc-corpus", true, "");
    for (long a : W) {
      for (long b : W) {
        long[] r = (long[]) subC.handle().invoke(a, b);
        BigInteger exact = BigInteger.valueOf(a).subtract(BigInteger.valueOf(b));
        long wantCarry = exact.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) > 0
            || exact.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) < 0 ? 1L : 0L;
        if (!(r[0] == a - b && r[1] == wantCarry)) {
          check("positive-subc-" + a + "-" + b, false, "subIntC# " + a + " " + b);
        }
      }
    }
    check("positive-subc-corpus", true, "");
    // Word arithmetic against unsigned oracles.
    Probe plusW = emitWord2("plusWord#", emitterOf("plusWord#"));
    Probe quotW = emitWord2("quotWord#", emitterOf("quotWord#"));
    Probe remW = emitWord2("remWord#", emitterOf("remWord#"));
    Probe qrW = emitWordPair("quotRemWord#", emitterOf("quotRemWord#"));
    Probe notW = emitWord2("not#", emitterOf("not#"));
    for (long a : W) {
      check("positive-word-not-" + a, runWord2(notW, a, 0L) == ~a, "not#");
      for (long b : W) {
        if (runWord2(plusW, a, b) != a + b) {
          check("positive-word-plus-" + a + "-" + b, false, "plusWord#");
        }
      }
    }
    check("positive-word-plus-corpus", true, "");
    for (long a : W) {
      for (long b : NONZERO) {
        BigInteger ua = unsigned(a);
        BigInteger ub = unsigned(b);
        long wantQ = ua.divide(ub).longValue();
        long wantR = ua.remainder(ub).longValue();
        if (runWord2(quotW, a, b) != wantQ) {
          check("positive-word-quot-" + a + "-" + b, false, "quotWord#");
        }
        if (runWord2(remW, a, b) != wantR) {
          check("positive-word-rem-" + a + "-" + b, false, "remWord#");
        }
        long[] got = (long[]) qrW.handle().invoke(a, b);
        if (got[0] != wantQ || got[1] != wantR) {
          check("positive-word-quotrem-" + a + "-" + b, false, "quotRemWord#");
        }
      }
    }
    check("positive-word-div-corpus", true, "");
    // Deposit/extract against independent bit-loop oracles (covers the
    // unified 64-bit instances as well as the narrow rows).
    Probe pdep = emitWord2("pdep#", emitterOf("pdep#"));
    Probe pext = emitWord2("pext#", emitterOf("pext#"));
    Probe pdep32 = emitWord2("pdep32#", emitterOf("pdep32#"));
    Probe pext32 = emitWord2("pext32#", emitterOf("pext32#"));
    long s = 0x123456789ABCDEF0L;
    for (int i = 0; i < 40; i++) {
      long mask = nextSeed(s + i * 0x9E3779B97F4A7C15L);
      long src = nextSeed(mask + 0xBF58476D1CE4E5B9L);
      if (runWord2(pdep, src, mask) != wantPdep(src, mask)) {
        check("positive-pdep-" + i, false, "pdep#");
      }
      if (runWord2(pext, src, mask) != wantPext(src, mask)) {
        check("positive-pext-" + i, false, "pext#");
      }
      // Narrow rows never visit bits at or above the width, so the oracle
      // masks the lane first: high mask bits consume nothing and high
      // result bits stay zero by construction.
      long lane = mask & 0xFFFFFFFFL;
      if (runWord2(pdep32, src, mask) != wantPdep(src, lane)) {
        check("positive-pdep32-" + i, false, "pdep32#");
      }
      if (runWord2(pext32, src, mask) != wantPext(src, lane)) {
        check("positive-pext32-" + i, false, "pext32#");
      }
    }
    check("positive-pdep-pext-corpus", true, "");
  }
}
