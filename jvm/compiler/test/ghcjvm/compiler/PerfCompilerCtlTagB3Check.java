// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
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
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 slice check: JVM compiler primop families for control, tags, heap,
 * char, and bulk memory ({@code bulk}, {@code catchstm}, {@code
 * compactregion}, {@code compare}, {@code delay}, {@code heapaddr}, {@code
 * heapclosure}, {@code indexchar}, {@code minmax}, {@code tag}, {@code
 * tagtoenum}, {@code weak}, {@code widechar}, {@code writewidechar}, {@code
 * writeword8}).
 *
 * <p>Two emission slices, both 100% general-purpose (keyed only on primop
 * names, RTS signatures, and slot identity; zero benchmark, symbol,
 * module, or constant recognition; zero new flags):
 *
 * <ul>
 *   <li>Table-driven lowering: the six signed {@code Int#} relations lower
 *   through one {@code CMP_ROWS} table and the shared {@code signed} shape;
 *   the four min/max rows lower through one {@code MINMAX_ROWS} table and
 *   the lane factories; the five single-row Addr read/write families
 *   ({@code bulk}, {@code indexchar}, {@code widechar}, {@code
 *   writewidechar}, {@code writeword8}) lower through one spec table plus
 *   one shared shape each; {@code tagToEnum#} registers through one {@code
 *   TAGTOENUM_ROWS} table.
 *   <li>Cheaper, tighter emission: precomputed static {@code MethodTypeDesc}
 *   constants replace per-emission descriptor builds in the {@code catch},
 *   {@code tag}, and round-trip handlers (one unified {@code
 *   MT_HEAPADDR_CALL} serves both heap-addr entries); the hoisted {@code
 *   CD_LONG_ARR} carrier replaces a per-emission descriptor allocation in
 *   three word readers; every arity/lane refusal construction is outlined
 *   into cold arms; the heap-addr twins, the weak readers, the compact
 *   membership pair, and the compact block-walk pair share one lowering
 *   each (the {@code emitAddLike} precedent), with guards still resolving
 *   before any frame push so refusals emit no bytes.
 * </ul>
 *
 * <p>Emitted bytecode is unchanged by construction (every shared lowering
 * emits the pre-slice instruction sequence for its rows); the shape legs
 * below freeze that identity, and {@link Loader#check} plus HotSpot
 * load-time verification covers every probe.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: emitter-instance identity between every family map and
 *   the integrated {@link Primops#spec} dispatch, exact inventory counts,
 *   the tag alias pins, B3 seam reflection pins (which fail on the
 *   pre-slice sources), frozen emitted-shape pins, and a real compiled
 *   primop module through {@link Loader#check} plus HotSpot load
 *   verification and live execution.
 *   <li>Positive ({@code +}): every plain emitter executes against an
 *   independent oracle (Java comparison order, {@link Math} min/max over a
 *   NaN/edge corpus with raw-bits agreement, live {@link NativeSegment}
 *   fills and char round-trips) plus live dispatcher execution of the
 *   compiled module.
 *   <li>Negative ({@code -}): malformed primop arity rows refuse fail-closed
 *   through production {@link Admission}; codegen-owned ordinary emitters
 *   refuse; phantom names resolve to {@code null}; negative/overrun/pure
 *   bulk indices refuse; out-of-contract shapes never produce class bytes.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, size budgets), not wall-clock ratios. No workload,
 * module, or benchmark recognition participates: every oracle is a pure
 * function of the lane and its inputs.
 */
public final class PerfCompilerCtlTagB3Check {
  private PerfCompilerCtlTagB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok fam-ctl-tag-b3-" : "FAIL fam-ctl-tag-b3-") + name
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
      regressionInventoryAndDispatch();
    } catch (Throwable t) {
      check("regression-inventory runs", false, String.valueOf(t));
    }
    try {
      regressionSeams();
    } catch (Throwable t) {
      check("regression-seams runs", false, String.valueOf(t));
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
      positiveCompare();
    } catch (Throwable t) {
      check("positive-compare runs", false, String.valueOf(t));
    }
    try {
      positiveMinMax();
    } catch (Throwable t) {
      check("positive-minmax runs", false, String.valueOf(t));
    }
    try {
      positiveBulk();
    } catch (Throwable t) {
      check("positive-bulk runs", false, String.valueOf(t));
    }
    try {
      positiveCharMemory();
    } catch (Throwable t) {
      check("positive-charmem runs", false, String.valueOf(t));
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
    System.out.println("perf-compiler-ctl-tag-b3-cases " + cases);
  }

  // ---------------------------------------------------------- family setup

  private record Fam(String id, PrimopFamilySpi spi) {}

  private static final List<Fam> FAMS = List.of(
      new Fam("bulk", new BulkFamily()),
      new Fam("catchstm", new CatchStmFamily()),
      new Fam("compactregion", new CompactRegionFamily()),
      new Fam("compare", new CompareFamily()),
      new Fam("delay", new DelayFamily()),
      new Fam("heapaddr", new HeapAddrFamily()),
      new Fam("heapclosure", new HeapClosureFamily()),
      new Fam("indexchar", new IndexCharFamily()),
      new Fam("minmax", new MinMaxFamily()),
      new Fam("tag", new TagFamily()),
      new Fam("tagtoenum", new TagToEnumFamily()),
      new Fam("weak", new WeakFamily()),
      new Fam("widechar", new WideCharFamily()),
      new Fam("writewidechar", new WriteWideCharFamily()),
      new Fam("writeword8", new WriteWord8Family()));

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

  private static MethodHandle link(String name, byte[] bytes, MethodType type) throws Throwable {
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
    String cls = "ghcjvm.compiler.CtlTagB3Probe" + (probeCounter++);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", descriptor,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              emitter.emit(cb, args, results);
              tail.accept(cb);
            }));
    verified(tag, bytes);
    return new Probe(bytes, link(tag, bytes, type));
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

  /** One reference plus one word operand, one word-lane result. */
  private static Probe emitRefWord(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1}, new int[] {3},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(long.class, Object.class, long.class),
        cb -> {
          cb.lload(3);
          cb.lreturn();
        });
  }

  /** One reference plus two word operands, no result (stores). */
  private static Probe emitVoid3(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 1, 3}, new int[0],
        MethodTypeDesc.of(ConstantDescs.CD_void, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(void.class, Object.class, long.class, long.class),
        cb -> {
          cb.return_();
        });
  }

  /** Branchless zero/nonzero select over an {@code lcmp} result, standalone. */
  private static Probe emitSelectNonzero() throws Throwable {
    String cls = "ghcjvm.compiler.CtlTagB3SelectProbe" + (probeCounter++);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op",
            MethodTypeDesc.of(ConstantDescs.CD_long,
                ConstantDescs.CD_long, ConstantDescs.CD_long),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
            cb -> {
              cb.lload(0);
              cb.lload(2);
              cb.lcmp();
              CompareFamily.selectNonzero(cb);
              cb.lstore(4);
              cb.lload(4);
              cb.lreturn();
            }));
    verified("selectNonzero", bytes);
    return new Probe(bytes,
        link("selectNonzero", bytes,
            MethodType.methodType(long.class, long.class, long.class)));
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

  private static final long[] W = {
    0L, 1L, 2L, 3L, 7L, 127L, 128L, 255L, 256L, 32767L, 32768L, 65535L, 65536L,
    4294967295L, 4294967296L, 4294967297L, Long.MAX_VALUE, Long.MIN_VALUE,
    Long.MIN_VALUE + 1, -3L, -2L, -1L, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L,
    0x8000000000000000L, 0x5555555555555555L, 0xAAAAAAAAAAAAAAAAL
  };

  private static final double[] DOUBLES = {
    0.0, -0.0, 1.0, -1.0, 0.5, -0.5, 1e300, -1e300, Double.MIN_VALUE,
    Double.MIN_NORMAL, Double.MAX_VALUE, Double.POSITIVE_INFINITY,
    Double.NEGATIVE_INFINITY, Double.NaN,
    Double.longBitsToDouble(0x7FF8000000000001L),
    Double.longBitsToDouble(0xFFF8000000000001L),
    2.5, -2.5, 100.0, -100.0
  };

  private static final float[] FLOATS = {
    0.0f, -0.0f, 1.0f, -1.0f, 0.5f, -0.5f, 1e30f, -1e30f, Float.MIN_VALUE,
    Float.MIN_NORMAL, Float.MAX_VALUE, Float.POSITIVE_INFINITY,
    Float.NEGATIVE_INFINITY, Float.NaN,
    Float.intBitsToFloat(0x7FC00001), Float.intBitsToFloat(0xFFC00001),
    2.5f, -2.5f, 100.0f, -100.0f
  };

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
    System.out.println("fam-ctl-tag-b3-inventory emitters=" + emitterCount
        + " handlers=" + handlerCount);
    check("regression-inventory-counts", emitterCount == 39 && handlerCount == 21,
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
    System.out.println("fam-ctl-tag-b3-dispatch-pinned " + pinned);
    check("regression-dispatch-identity", pinned == emitterCount,
        "dispatched " + pinned + " of " + emitterCount);
    // Tag alias parity: both names share one handler and one emitter.
    Handler small = familyHandlers().get("dataToTagSmall#");
    Handler large = familyHandlers().get("dataToTagLarge#");
    check("regression-tag-handler-alias", small != null && small == large,
        "dataToTag handlers diverged");
    Map<String, Primops.Emitter> tagEmitters = new TagFamily().emitters();
    check("regression-tag-emitter-alias",
        tagEmitters.get("dataToTagSmall#") == tagEmitters.get("dataToTagLarge#"),
        "dataToTag emitters diverged");
  }

  private static void hasStaticField(Class<?> owner, String field) {
    try {
      Field f = owner.getDeclaredField(field);
      require(java.lang.reflect.Modifier.isStatic(f.getModifiers()),
          "not static: " + owner.getSimpleName() + "." + field);
    } catch (NoSuchFieldException e) {
      throw new AssertionError(
          "missing B3 seam " + owner.getSimpleName() + "." + field + ": " + e);
    }
    check("regression-seam-" + owner.getSimpleName() + "-" + field, true, "");
  }

  private static void hasDeclaredMethod(Class<?> owner, String method) {
    boolean found = false;
    for (java.lang.reflect.Method m : owner.getDeclaredMethods()) {
      if (m.getName().equals(method)) {
        found = true;
        break;
      }
    }
    require(found, "missing B3 seam method " + owner.getSimpleName() + "." + method);
    check("regression-seam-" + owner.getSimpleName() + "-" + method, true, "");
  }

  /**
   * B3 seam pins: every hoisted descriptor, spec table, shared lowering, and
   * cold arm below exists only with this slice, so each leg fails against
   * the pre-slice sources (the triad pins the same absence via history).
   */
  private static void regressionSeams() {
    hasStaticField(BulkFamily.class, "BULK_SPECS");
    hasStaticField(CatchStmFamily.class, "MT_CATCH_PUSH");
    hasStaticField(CatchStmFamily.class, "MT_RESERVE_FAILED");
    hasDeclaredMethod(CatchStmFamily.class, "failCatchArity");
    hasDeclaredMethod(CompactRegionFamily.class, "emitMembershipLike");
    hasDeclaredMethod(CompactRegionFamily.class, "emitBlockWalkLike");
    hasStaticField(CompactRegionFamily.class, "CD_LONG_ARR");
    hasStaticField(CompareFamily.class, "CMP_ROWS");
    hasDeclaredMethod(DelayFamily.class, "failDelayArity");
    hasStaticField(HeapAddrFamily.class, "MT_HEAPADDR_CALL");
    hasDeclaredMethod(HeapAddrFamily.class, "emitRoundTrip");
    hasStaticField(HeapClosureFamily.class, "CD_LONG_ARR");
    hasDeclaredMethod(HeapClosureFamily.class, "failClosureArity");
    hasStaticField(IndexCharFamily.class, "CHAR_READ_SPECS");
    hasStaticField(MinMaxFamily.class, "MINMAX_ROWS");
    hasStaticField(TagFamily.class, "MT_TAG_RESERVE");
    hasStaticField(TagFamily.class, "MT_TAG_PUSH_W");
    hasDeclaredMethod(TagFamily.class, "failDataToTagArity");
    hasStaticField(TagToEnumFamily.class, "TAGTOENUM_ROWS");
    hasDeclaredMethod(TagToEnumFamily.class, "failTagToEnumArity");
    hasDeclaredMethod(WeakFamily.class, "emitWeakRead");
    hasStaticField(WeakFamily.class, "CD_LONG_ARR");
    hasStaticField(WideCharFamily.class, "WIDECHAR_SPECS");
    hasStaticField(WriteWideCharFamily.class, "WRITEWIDECHAR_SPECS");
    hasStaticField(WriteWord8Family.class, "WRITEWORD8_SPECS");
  }

  /**
   * Frozen emitted-shape pins: every plain emitter keeps the exact
   * pre-slice instruction sequence (the slice only reshares compiler-side
   * construction), so any emission drift breaks these legs.
   */
  private static void regressionNewShapes() throws Throwable {
    Probe bulk = emitVoid3("setAddrRange#", emitterOf("setAddrRange#"));
    check("regression-bulk-setrange",
        countInvokes(bulk.bytes(), "op", "ghcjvm/rts/Addr", "setRange") == 1
            && countBranches(bulk.bytes(), "op") == 0,
        "setAddrRange# shape drift");
    String[] rels = {"==#", "/=#", "<#", "<=#", ">#", ">=#"};
    for (String rel : rels) {
      Probe p = emitWord2(rel, emitterOf(rel));
      check("regression-compare-" + rel,
          countOpcodes(p.bytes(), "op", Opcode.LCMP) == 1
              && countBranches(p.bytes(), "op") == 2,
          rel + " compare shape drift");
    }
    Probe sel = emitSelectNonzero();
    check("regression-select-nonzero-branchfree", countBranches(sel.bytes(), "op") == 0,
        "selectNonzero carries branches");
    check("regression-select-nonzero-shape",
        countOpcodes(sel.bytes(), "op", Opcode.LCMP) == 1
            && countOpcodes(sel.bytes(), "op", Opcode.INEG) == 1
            && countOpcodes(sel.bytes(), "op", Opcode.IOR) == 1
            && countOpcodes(sel.bytes(), "op", Opcode.IUSHR) == 1
            && countOpcodes(sel.bytes(), "op", Opcode.I2L) == 1,
        "selectNonzero ALU shape drift");
    Probe ich = emitRefWord("indexCharOffAddr#", emitterOf("indexCharOffAddr#"));
    check("regression-indexchar-shape",
        countInvokes(ich.bytes(), "op", "ghcjvm/rts/Addr", "readCharOff") == 1
            && countOpcodes(ich.bytes(), "op", Opcode.I2L) == 1
            && countBranches(ich.bytes(), "op") == 0,
        "indexCharOffAddr# shape drift");
    Probe mind = emitWord2("minDouble#", emitterOf("minDouble#"));
    check("regression-mindouble-shape",
        countInvokes(mind.bytes(), "op", "java/lang/Double", "longBitsToDouble") == 2
            && countInvokes(mind.bytes(), "op", "java/lang/Math", "min") == 1
            && countInvokes(mind.bytes(), "op", "java/lang/Double", "doubleToRawLongBits") == 1,
        "minDouble# shape drift");
    Probe maxd = emitWord2("maxDouble#", emitterOf("maxDouble#"));
    check("regression-maxdouble-shape",
        countInvokes(maxd.bytes(), "op", "java/lang/Double", "longBitsToDouble") == 2
            && countInvokes(maxd.bytes(), "op", "java/lang/Math", "max") == 1
            && countInvokes(maxd.bytes(), "op", "java/lang/Double", "doubleToRawLongBits") == 1,
        "maxDouble# shape drift");
    Probe minf = emitWord2("minFloat#", emitterOf("minFloat#"));
    check("regression-minfloat-shape",
        countInvokes(minf.bytes(), "op", "java/lang/Float", "intBitsToFloat") == 2
            && countInvokes(minf.bytes(), "op", "java/lang/Math", "min") == 1
            && countInvokes(minf.bytes(), "op", "java/lang/Float", "floatToRawIntBits") == 1,
        "minFloat# shape drift");
    Probe maxf = emitWord2("maxFloat#", emitterOf("maxFloat#"));
    check("regression-maxfloat-shape",
        countInvokes(maxf.bytes(), "op", "java/lang/Float", "intBitsToFloat") == 2
            && countInvokes(maxf.bytes(), "op", "java/lang/Math", "max") == 1
            && countInvokes(maxf.bytes(), "op", "java/lang/Float", "floatToRawIntBits") == 1,
        "maxFloat# shape drift");
    Probe rwc = emitRefWord("readWideCharOffAddr#", emitterOf("readWideCharOffAddr#"));
    check("regression-widechar-shape",
        countInvokes(rwc.bytes(), "op", "ghcjvm/rts/Addr", "readWideCharOff") == 1
            && countBranches(rwc.bytes(), "op") == 0,
        "readWideCharOffAddr# shape drift");
    Probe wwc = emitVoid3("writeWideCharOffAddr#", emitterOf("writeWideCharOffAddr#"));
    check("regression-writewidechar-shape",
        countInvokes(wwc.bytes(), "op", "ghcjvm/rts/Addr", "writeWideCharOff") == 1
            && countBranches(wwc.bytes(), "op") == 0,
        "writeWideCharOffAddr# shape drift");
    Probe ww8 = emitVoid3("writeWord8OffAddr#", emitterOf("writeWord8OffAddr#"));
    check("regression-writeword8-shape",
        countInvokes(ww8.bytes(), "op", "ghcjvm/rts/Addr", "writeInt8Off") == 1
            && countOpcodes(ww8.bytes(), "op", Opcode.L2I) == 1
            && countOpcodes(ww8.bytes(), "op", Opcode.I2B) == 1
            && countBranches(ww8.bytes(), "op") == 0,
        "writeWord8OffAddr# shape drift");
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
    return new Bind(new Binder(gid("u", "CtlTagB3", name), List.of(Rep.INT, Rep.INT), true),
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

  // Calibrated on the post-slice emitters (Temurin 25, deterministic
  // emission); each ceiling sits at its measured post-slice size. Every
  // ceiling freezes its pattern against future bloat, and every hot method
  // clears the 325 B C2 FreqInlineSize cliff by two orders of magnitude.
  private static int ceilBulk = 10;
  private static int ceilEq = 16;
  private static int ceilNe = 16;
  private static int ceilLt = 16;
  private static int ceilLe = 16;
  private static int ceilGt = 16;
  private static int ceilGe = 16;
  private static int ceilSelect = 15;
  private static int ceilIndexChar = 12;
  private static int ceilMinDouble = 19;
  private static int ceilMaxDouble = 19;
  private static int ceilMinFloat = 26;
  private static int ceilMaxFloat = 26;
  private static int ceilReadWide = 11;
  private static int ceilWriteWide = 10;
  private static int ceilWriteWord8 = 12;
  private static int ceilModuleWorst = 24;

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
      System.out.println("fam-ctl-tag-b3-bytecode " + tag + ".op=" + worst + "B");
      check("budget-" + tag + "-op-under-325", worst < FREQ_INLINE_SIZE,
          worst + "B >= " + FREQ_INLINE_SIZE);
    }
    check("budget-" + tag + "-op-known", worst >= 0, "no op method emitted");
    if (worst >= 0) {
      if (ceilBox[0] < 0) {
        ceilBox[0] = worst;
        System.out.println("fam-ctl-tag-b3-ceiling " + tag + "=" + worst);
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
    // One real compiled primop module: integer equality plus the MIN_VALUE
    // edge of signed less-than through the production JSTG pipeline.
    List<Bind> binds = List.of(intBinop("eq", "==#"), intBinop("lt", "<#"));
    Compiled c = compileModule("CtlTagB3", binds);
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
      System.out.println("fam-ctl-tag-b3-bytecode module." + e.getKey() + "=" + e.getValue() + "B");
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
        System.out.println("fam-ctl-tag-b3-ceiling module=" + worst);
      }
      check("budget-module-max-under-ceiling", worst <= ceilModuleWorst,
          worstName + " " + worst + "B > ceiling " + ceilModuleWorst + "B");
    }
    // Live execution through the dispatcher: exact equality/less-than agreement.
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    Linker linker = new Linker(files);
    Info[] infos = linker.linkUnion("CtlTagB3", "eq", 2, List.of("int", "int"), List.of("int"),
        "CtlTagB3", "lt", 2, List.of("int", "int"), List.of("int"));
    long[][] eqPairs = {{41L, 41L}, {41L, 42L}, {Long.MIN_VALUE, Long.MIN_VALUE},
        {Long.MIN_VALUE, Long.MAX_VALUE}, {-1L, -1L}};
    for (long[] p : eqPairs) {
      Fiber f = runWith(infos[0], List.of("int"), new long[] {p[0], p[1]},
          new Object[] {}, 1000, 64);
      long want = p[0] == p[1] ? 1L : 0L;
      check("positive-module-eq-" + p[0] + "-" + p[1], f.w[0] == want,
          "==# " + p[0] + " " + p[1] + " = " + f.w[0]);
    }
    long[][] ltPairs = {{Long.MIN_VALUE, Long.MAX_VALUE}, {Long.MAX_VALUE, Long.MIN_VALUE},
        {5L, 5L}, {-3L, -2L}, {0L, -1L}};
    for (long[] p : ltPairs) {
      Fiber f = runWith(infos[1], List.of("int"), new long[] {p[0], p[1]},
          new Object[] {}, 1000, 64);
      long want = p[0] < p[1] ? 1L : 0L;
      check("positive-module-lt-" + p[0] + "-" + p[1], f.w[0] == want,
          "<# " + p[0] + " " + p[1] + " = " + f.w[0]);
    }
    // Probe budgets for the reshaped emitters (calibrated once, then frozen).
    Object[][] probes = {
      {"bulk", "setAddrRange#"}, {"eq", "==#"}, {"ne", "/=#"}, {"lt", "<#"},
      {"le", "<=#"}, {"gt", ">#"}, {"ge", ">=#"}, {"indexchar", "indexCharOffAddr#"},
      {"mindouble", "minDouble#"}, {"maxdouble", "maxDouble#"},
      {"minfloat", "minFloat#"}, {"maxfloat", "maxFloat#"},
      {"readwide", "readWideCharOffAddr#"}, {"writewide", "writeWideCharOffAddr#"},
      {"writeword8", "writeWord8OffAddr#"},
    };
    int[][] boxes = {
      {ceilBulk}, {ceilEq}, {ceilNe}, {ceilLt}, {ceilLe}, {ceilGt}, {ceilGe},
      {ceilIndexChar}, {ceilMinDouble}, {ceilMaxDouble}, {ceilMinFloat}, {ceilMaxFloat},
      {ceilReadWide}, {ceilWriteWide}, {ceilWriteWord8},
    };
    for (int i = 0; i < probes.length; i++) {
      String tag = (String) probes[i][0];
      String op = (String) probes[i][1];
      Probe p;
      if (op.endsWith("OffAddr#") && op.startsWith("write") || op.equals("setAddrRange#")) {
        p = emitVoid3(op, emitterOf(op));
      } else if (op.equals("indexCharOffAddr#") || op.equals("readWideCharOffAddr#")) {
        p = emitRefWord(op, emitterOf(op));
      } else {
        p = emitWord2(op, emitterOf(op));
      }
      pinProbeBudget(tag, p.bytes(), boxes[i], 0);
    }
    ceilBulk = boxes[0][0];
    ceilEq = boxes[1][0];
    ceilNe = boxes[2][0];
    ceilLt = boxes[3][0];
    ceilLe = boxes[4][0];
    ceilGt = boxes[5][0];
    ceilGe = boxes[6][0];
    ceilIndexChar = boxes[7][0];
    ceilMinDouble = boxes[8][0];
    ceilMaxDouble = boxes[9][0];
    ceilMinFloat = boxes[10][0];
    ceilMaxFloat = boxes[11][0];
    ceilReadWide = boxes[12][0];
    ceilWriteWide = boxes[13][0];
    ceilWriteWord8 = boxes[14][0];
    int[] selectBox = {ceilSelect};
    pinProbeBudget("select", emitSelectNonzero().bytes(), selectBox, 0);
    ceilSelect = selectBox[0];
  }

  // ---------------------------------------------------------- positives

  private static long wantCompare(String op, long a, long b) {
    int c = Long.compare(a, b);
    return switch (op) {
      case "==#" -> c == 0 ? 1L : 0L;
      case "/=#" -> c != 0 ? 1L : 0L;
      case "<#" -> c < 0 ? 1L : 0L;
      case "<=#" -> c <= 0 ? 1L : 0L;
      case ">#" -> c > 0 ? 1L : 0L;
      case ">=#" -> c >= 0 ? 1L : 0L;
      default -> throw new AssertionError("unknown relation " + op);
    };
  }

  private static void positiveCompare() throws Throwable {
    String[] rels = {"==#", "/=#", "<#", "<=#", ">#", ">=#"};
    for (String rel : rels) {
      Probe p = emitWord2("compare-" + rel, emitterOf(rel));
      int bad = 0;
      for (long a : W) {
        for (long b : W) {
          long got = (long) p.handle().invokeExact(a, b);
          if (got != wantCompare(rel, a, b)) {
            bad++;
          }
        }
      }
      check("positive-compare-" + rel + "-corpus", bad == 0, bad + " mismatches");
    }
    Probe sel = emitSelectNonzero();
    int bad = 0;
    for (long a : W) {
      for (long b : W) {
        long got = (long) sel.handle().invokeExact(a, b);
        if (got != (a != b ? 1L : 0L)) {
          bad++;
        }
      }
    }
    check("positive-select-nonzero-corpus", bad == 0, bad + " mismatches");
  }

  private static void positiveMinMax() throws Throwable {
    String[] doubleOps = {"minDouble#", "maxDouble#"};
    for (String op : doubleOps) {
      Probe p = emitWord2(op, emitterOf(op));
      boolean isMin = op.startsWith("min");
      int bad = 0;
      for (double x : DOUBLES) {
        for (double y : DOUBLES) {
          long got = (long) p.handle().invokeExact(
              Double.doubleToRawLongBits(x), Double.doubleToRawLongBits(y));
          double want = isMin ? Math.min(x, y) : Math.max(x, y);
          boolean ok;
          if (Double.isNaN(x) || Double.isNaN(y)) {
            ok = Double.isNaN(Double.longBitsToDouble(got));
          } else {
            ok = got == Double.doubleToRawLongBits(want);
          }
          if (!ok) {
            bad++;
          }
        }
      }
      check("positive-" + op + "-corpus", bad == 0, bad + " mismatches");
    }
    String[] floatOps = {"minFloat#", "maxFloat#"};
    for (String op : floatOps) {
      Probe p = emitWord2(op, emitterOf(op));
      boolean isMin = op.startsWith("min");
      int bad = 0;
      for (float x : FLOATS) {
        for (float y : FLOATS) {
          long got = (long) p.handle().invokeExact(
              Float.floatToRawIntBits(x) & 0xFFFFFFFFL,
              Float.floatToRawIntBits(y) & 0xFFFFFFFFL);
          // The word lane zero-extends binary32 (MinMaxCheck precedent).
          if ((got & 0xFFFFFFFF00000000L) != 0) {
            bad++;
            continue;
          }
          float want = isMin ? Math.min(x, y) : Math.max(x, y);
          boolean ok;
          if (Float.isNaN(x) || Float.isNaN(y)) {
            ok = Float.isNaN(Float.intBitsToFloat((int) got));
          } else {
            ok = (int) got == Float.floatToRawIntBits(want);
          }
          if (!ok) {
            bad++;
          }
        }
      }
      check("positive-" + op + "-corpus", bad == 0, bad + " mismatches");
    }
  }

  private static void positiveBulk() throws Throwable {
    Probe p = emitVoid3("setAddrRange#", emitterOf("setAddrRange#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      p.handle().invokeExact((Object) seg.addr(0), 16L, 0x41L);
      boolean all = true;
      for (int i = 0; i < 16; i++) {
        all &= seg.getByte(i) == (byte) 0x41;
      }
      check("positive-bulk-fill", all, "fill mismatch");
      p.handle().invokeExact((Object) seg.addr(4), 4L, 0x1ABL);
      check("positive-bulk-low8",
          seg.getByte(4) == (byte) 0xAB && seg.getByte(3) == (byte) 0x41, "low-8 mismatch");
      p.handle().invokeExact((Object) seg.addr(16), 0L, 0xFFL);
      check("positive-bulk-zero-len", seg.getByte(15) == (byte) 0x41, "zero-len wrote");
    }
  }

  private static void positiveCharMemory() throws Throwable {
    Probe indexChar = emitRefWord("indexCharOffAddr#", emitterOf("indexCharOffAddr#"));
    Probe readWide = emitRefWord("readWideCharOffAddr#", emitterOf("readWideCharOffAddr#"));
    Probe writeWide = emitVoid3("writeWideCharOffAddr#", emitterOf("writeWideCharOffAddr#"));
    Probe writeWord8 = emitVoid3("writeWord8OffAddr#", emitterOf("writeWord8OffAddr#"));
    // indexCharOffAddr# reads STATIC literals (and read-only NATIVE); the
    // static literal carries the virtual NUL terminator at len.
    byte[] payload = new byte[64];
    for (int i = 0; i < 64; i++) {
      payload[i] = (byte) ((i * 37 + 11) & 0xFF);
    }
    Addr literal = Addr.staticBytes(payload);
    int badChar = 0;
    for (int i = 0; i < 64; i++) {
      long got = (long) indexChar.handle().invokeExact((Object) literal, (long) i);
      if (got != (payload[i] & 0xFFL)) {
        badChar++;
      }
    }
    check("positive-indexchar-corpus", badChar == 0, badChar + " mismatches");
    long nul = (long) indexChar.handle().invokeExact((Object) literal, 64L);
    check("positive-indexchar-nul", nul == 0L, "terminator read " + nul);
    try (NativeSegment seg = new NativeSegment(64)) {
      for (int i = 0; i < 64; i++) {
        seg.setByte(i, (byte) ((i * 37 + 11) & 0xFF));
      }
      int badWide = 0;
      for (int i = 0; i < 16; i++) {
        long got = (long) readWide.handle().invokeExact((Object) seg.addr(0), (long) i);
        long want = (seg.getByte(4 * i) & 0xFFL)
            | ((seg.getByte(4 * i + 1) & 0xFFL) << 8)
            | ((seg.getByte(4 * i + 2) & 0xFFL) << 16)
            | ((seg.getByte(4 * i + 3) & 0xFFL) << 24);
        if (got != want) {
          badWide++;
        }
      }
      check("positive-readwide-corpus", badWide == 0, badWide + " mismatches");
      long[] wideValues = {0L, 1L, 0x41L, 0x1234L, 0xBEEFCAFEL, 0xFFFFFFFFL, -1L, Long.MIN_VALUE};
      int badWrite = 0;
      for (int i = 0; i < wideValues.length; i++) {
        long v = wideValues[i];
        writeWide.handle().invokeExact((Object) seg.addr(0), (long) i, v);
        long got = (long) readWide.handle().invokeExact((Object) seg.addr(0), (long) i);
        if (got != (v & 0xFFFFFFFFL)) {
          badWrite++;
        }
      }
      check("positive-writewide-roundtrip", badWrite == 0, badWrite + " mismatches");
      long[] byteValues = {0L, 1L, 0x7FL, 0x80L, 0xFFL, 0x1ABL, -1L, Long.MIN_VALUE, Long.MAX_VALUE};
      int badWord8 = 0;
      for (int i = 0; i < byteValues.length; i++) {
        long v = byteValues[i];
        writeWord8.handle().invokeExact((Object) seg.addr(0), (long) i, v);
        if (seg.getByte(i) != (byte) v) {
          badWord8++;
        }
      }
      check("positive-writeword8-roundtrip", badWord8 == 0, badWord8 + " mismatches");
    }
  }

  // ---------------------------------------------------------- negatives

  private static Admission.Verdict admit(String op, List<Rep> argReps, List<Rep> docResults) {
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Ident v = new Ident("v" + i, "id", "u", null, "value", "v" + i, null, i);
      Rep rep = argReps.get(i);
      params.add(new Binder(v, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(v));
    }
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null), args, docResults, null);
    List<Rep> top = docResults.isEmpty() ? List.of(Rep.INT) : docResults;
    Bind bind = new Bind(new Binder(f, top, true),
        new Closure("reentrant", "none", List.of(), params, body, docResults, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static final String[] ADMIT_OPS = {
    "setAddrRange#", "catchSTM#", "compactContains#", "compactNew#", "==#", "delay#",
    "anyToAddr#", "closureSize#", "indexCharOffAddr#", "minDouble#", "dataToTagSmall#",
    "tagToEnum#", "mkWeak#", "readWideCharOffAddr#", "writeWideCharOffAddr#",
    "writeWord8OffAddr#"
  };

  private static void negativeRefusals() throws Throwable {
    // Codegen-owned ordinary emitters refuse: status dispatch cannot live in
    // a plain emitter, so direct invocation fails closed with no class bytes.
    for (String op : familyHandlers().keySet()) {
      try {
        familyEmitters().get(op).emit(null, new int[0], new int[0]);
        check("negative-owned-" + op, false, "admitted");
      } catch (IllegalStateException expected) {
        check("negative-owned-" + op, true, "");
      }
    }
    // Phantom names resolve to null everywhere.
    check("negative-phantom-spec", Primops.specOrNull("bogusCtlTagB3#") == null,
        "phantom spec resolved");
    check("negative-phantom-family", !familyEmitters().containsKey("bogusCtlTagB3#")
        && !familyHandlers().containsKey("bogusCtlTagB3#"), "phantom family row resolved");
    // Malformed arity rows refuse fail-closed through production Admission.
    for (String op : ADMIT_OPS) {
      Primops.Spec spec = Primops.spec(op);
      List<Rep> docRes = spec.resultReps().stream().filter(r -> !r.isVoid()).toList();
      Admission.Verdict exact = admit(op, spec.argReps(), docRes);
      check("negative-admit-exact-" + op, exact.refusal() == null,
          "exact shape refused: " + exact.refusal());
      List<Rep> shortArgs = spec.argReps().subList(0, Math.max(0, spec.argReps().size() - 1));
      Admission.Verdict shortV = admit(op, shortArgs, docRes);
      check("negative-admit-short-" + op, shortV.refusal() != null, "short shape admitted");
      List<Rep> longArgs = new ArrayList<>(spec.argReps());
      longArgs.add(Rep.INT);
      Admission.Verdict longV = admit(op, longArgs, docRes);
      check("negative-admit-long-" + op, longV.refusal() != null, "surplus shape admitted");
    }
    // Malformed indices refuse: negative length, overrun, and pure carriers.
    // indexCharOffAddr# likewise refuses past-the-terminator reads and
    // mutable carriers (STATIC literal or read-only NATIVE only).
    Probe indexChar = emitRefWord("indexCharOffAddr#", emitterOf("indexCharOffAddr#"));
    byte[] payload = new byte[8];
    for (int i = 0; i < 8; i++) {
      payload[i] = (byte) (i + 1);
    }
    Addr literal = Addr.staticBytes(payload);
    try {
      long ignored = (long) indexChar.handle().invokeExact((Object) literal, 9L);
      check("negative-indexchar-past-end", false, "admitted " + ignored);
    } catch (IllegalStateException expected) {
      check("negative-indexchar-past-end", true, "");
    }
    // The mutable-carrier refusal lifts only when user FFI is explicitly
    // allowed (the -Xint leg sets it): the leg pins the toggle exactly.
    boolean allowFfi = Boolean.getBoolean("ghcjvm.allowUserFfi");
    try (NativeSegment mutable = new NativeSegment(8)) {
      try {
        long got = (long) indexChar.handle().invokeExact((Object) mutable.addr(0), 0L);
        check("negative-indexchar-mutable", allowFfi && got == 0L, "admitted " + got);
      } catch (IllegalStateException expected) {
        check("negative-indexchar-mutable", !allowFfi, "refused with FFI allowed");
      }
    }
    Probe p = emitVoid3("setAddrRange#", emitterOf("setAddrRange#"));
    try (NativeSegment seg = new NativeSegment(16)) {
      try {
        p.handle().invokeExact((Object) seg.addr(0), -1L, 0L);
        check("negative-bulk-neg-len", false, "admitted");
      } catch (IndexOutOfBoundsException expected) {
        check("negative-bulk-neg-len", true, "");
      }
      try {
        p.handle().invokeExact((Object) seg.addr(0), 17L, 0L);
        check("negative-bulk-overrun", false, "admitted");
      } catch (IndexOutOfBoundsException expected) {
        check("negative-bulk-overrun", true, "");
      }
      try {
        p.handle().invokeExact((Object) Addr.pure(0), 8L, 0x41L);
        check("negative-bulk-pure", false, "admitted");
      } catch (IllegalStateException expected) {
        check("negative-bulk-pure", true, "");
      }
    }
  }
}
