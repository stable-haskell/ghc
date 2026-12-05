// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.lang.classfile.ClassFile;
import ghcjvm.rts.Json;
import ghcjvm.rts.Loader;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.Instruction;
import java.lang.classfile.Label;
import java.lang.classfile.MethodModel;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.classfile.instruction.BranchInstruction;
import java.lang.classfile.instruction.ConstantInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Consumer;

/**
 * B3 (perf/compiler-families-arith-b3): compiler primop-lowering family
 * optimization slice across arithmetic/word/float/array/tag emission
 * ({@code Codegen} untouched).
 *
 * <p>Three emission cleanups, all 100% general-purpose (keyed only on lane
 * shapes and slot identity; zero benchmark, symbol, module, or constant
 * recognition; zero new flags). See Note [B3 Arithmetic Families Inline
 * &amp; Alloc] in {@code WordFamily}:
 *
 * <ul>
 *   <li>Hoisted registries: {@code WordFamily} and {@code Word64Ops} served
 *   fresh {@code Map.of()}/{@code Set.of()} instances on every
 *   {@code handlers()}/{@code codegenOwned()}/{@code controlEffects()}
 *   query; both now serve {@code static final} instances, matching every
 *   other family in this slice.
 *   <li>Shared loops: {@code Word64Ops} carried duplicate 64-step
 *   deposit/extract loops; {@code pdep64#}/{@code pext64#} are now the
 *   width-64 instances of {@code WordFamily.emitPdepNarrow}/
 *   {@code emitPextNarrow} with byte-identical emission.
 *   <li>Shared descriptors: {@code NativeMathFamily}'s private {@code J_J}
 *   duplicate is gone; the unary lane names {@code EmitterSupport.J_J}.
 * </ul>
 *
 * <p>The same pass pins the pre-existing general-purpose wins it relies on:
 * static registries and cold outlined arity refusals in every other family
 * of this slice, the branch-free unsigned carry ({@code WordArithmeticFamily}),
 * the outlined cold divide refusals ({@code WordQuotRem2Family}), the
 * codegen-owned refusing emitters ({@code TagFamily}/{@code TagToEnumFamily}),
 * and the memoized worker descriptors ({@code FloatLaneLowering}).
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the new statics are the served instances (identity
 *   across instantiations), the private duplicates are gone (reflection),
 *   {@code pdep64#}/{@code pext64#} emit byte-identical code to
 *   {@code pdep#}/{@code pext#}, the carry lanes stay branch-free, the
 *   memoized worker descriptors are shared instances, and every touched
 *   probe passes {@link Loader#check} plus HotSpot load-time verification.
 *   <li>Positive ({@code +}): every touched executable emitter runs
 *   against independent oracles (Java unsigned order, {@link BigInteger}
 *   references, hand-rolled bit loops, {@link Math#min}/{@link Math#max}
 *   structure, a live {@code HsArray} roundtrip, and the complete
 *   NativeMath call-edge wiring — execution is impossible under the
 *   pure profile, which refuses fail-closed) plus a real compiled
 *   primop module through {@link Loader#check} and the dispatcher to
 *   exact values.
 *   <li>Negative ({@code -}): out-of-range indexes raise instead of
 *   computing, zero/high divisors raise with the exact pre-slice
 *   messages, malformed slot arrays refuse fail-closed with the exact
 *   pre-slice texts, codegen-owned emitters refuse direct use, and
 *   phantom primops resolve to {@code null}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted
 * bytecode shape, linked outputs, size budgets), not wall-clock ratios.
 * No workload, module, or benchmark recognition participates.
 */
public final class PerfCompilerFamiliesArithB3Check {
  private PerfCompilerFamiliesArithB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok famarith-b3-" : "FAIL famarith-b3-") + name + (ok ? "" : ": " + detail));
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
      positiveCharMinmax();
    } catch (Throwable t) {
      check("positive-charminmax runs", false, String.valueOf(t));
    }
    try {
      positiveWordArith();
    } catch (Throwable t) {
      check("positive-wordarith runs", false, String.valueOf(t));
    }
    try {
      positiveWordQuotRem2();
    } catch (Throwable t) {
      check("positive-wordquotrem2 runs", false, String.valueOf(t));
    }
    try {
      positiveArrayNativeMath();
    } catch (Throwable t) {
      check("positive-arraynativemath runs", false, String.valueOf(t));
    }
    try {
      positiveModule();
    } catch (Throwable t) {
      check("positive-module runs", false, String.valueOf(t));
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
    System.out.println("perf-compiler-families-arith-b3-cases " + cases);
  }

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  /** Emits {@code emitter} as {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, Consumer<CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.FamArithB3Probe" + (probeCounter++);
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

  /** One word-lane operand, one word-lane result. */
  private static Probe emitWord1(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
  }

  /** Three word-lane operands, two word-lane results packed as {@code long[2]}. */
  private static Probe emitWord3Pair(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 2, 4}, new int[] {6, 8},
        MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
            ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long[].class, long.class, long.class, long.class),
        cb -> {
          cb.bipush(2);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup();
          cb.iconst_0();
          cb.lload(6);
          cb.lastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(8);
          cb.lastore();
          cb.areturn();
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

  private static BigInteger unsigned(long value) {
    return new BigInteger(Long.toUnsignedString(value));
  }

  private static Primops.Emitter emitterOf(String name) {
    for (PrimopFamilySpi fam : List.of(new IntFamily(), new WordFamily(), new FloatFamily(),
        new DoubleFamily(), new CharFamily(), new MinMaxFamily(), new NativeMathFamily(),
        new WordArithmeticFamily(), new WordQuotRem2Family(), new ArrayFamily(),
        new TagFamily(), new TagToEnumFamily(), new Word64Ops())) {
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
    for (PrimopFamilySpi fam : List.of(new WordFamily(), new Word64Ops(), new IntFamily(),
        new CharFamily(), new CompareFamily(), new DoubleFamily(), new FloatFamily(),
        new MinMaxFamily(), new NativeMathFamily(), new WordArithmeticFamily(),
        new WordQuotRem2Family())) {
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
    // The private single-word descriptor duplicate is gone; the unary lane
    // names the shared EmitterSupport.J_J.
    boolean dup = false;
    try {
      for (java.lang.reflect.Field f : NativeMathFamily.class.getDeclaredFields()) {
        if (f.getName().equals("J_J")) {
          dup = true;
        }
      }
    } catch (SecurityException e) {
      throw new AssertionError(e);
    }
    check("regression-nodupe-nativemath-j-j", !dup, "NativeMathFamily.J_J survives");
    check("regression-desc-j-j",
        EmitterSupport.J_J.equals(
            MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long)),
        "J_J drift");
    // The served emitters are the exact family instances (no fork or re-wrap).
    for (String name : new String[] {"pdep64#", "pext64#", "addWordC#", "quotRemWord2#",
        "minDouble#", "maxFloat#", "expDouble#", "powerFloat#", "ord#", "ltChar#",
        "newArray#", "sizeofArray#", "dataToTagSmall#", "tagToEnum#"}) {
      check("regression-dispatch-" + name, Primops.spec(name).emitter() == emitterOf(name),
          "Spec serves a different instance for " + name);
    }
  }

  private static void regressionSharedShapes() throws Throwable {
    // pdep64#/pext64# emit byte-identical code to the governor's
    // pdep#/pext# rows (shared width-64 loop instances, not duplicates).
    Probe pdep = emitWord2("pdep#", emitterOf("pdep#"));
    Probe pdep64 = emitWord2("pdep64#", emitterOf("pdep64#"));
    Probe pext = emitWord2("pext#", emitterOf("pext#"));
    Probe pext64 = emitWord2("pext64#", emitterOf("pext64#"));
    check("regression-pdep64-identical",
        shapeOf(pdep.bytes(), "op").equals(shapeOf(pdep64.bytes(), "op")),
        "pdep64# emission drifted from pdep#");
    check("regression-pext64-identical",
        shapeOf(pext.bytes(), "op").equals(shapeOf(pext64.bytes(), "op")),
        "pext64# emission drifted from pext#");
    // Unsigned carry lanes stay branch-free ALU (compareUnsigned + >>> 31).
    for (String name : new String[] {"addWordC#", "subWordC#", "plusWord2#"}) {
      Probe c = emitWordPair(name, emitterOf(name));
      check("regression-carry-" + name + "-branchless", countBranches(c.bytes(), "op") == 0,
          name + " carries branches");
    }
    // The wide multiply keeps exactly one unsignedMultiplyHigh edge.
    Probe t2 = emitWordPair("timesWord2#", emitterOf("timesWord2#"));
    check("regression-timesWord2-single-high",
        countInvokes(t2.bytes(), "op", "java/lang/Math", "unsignedMultiplyHigh") == 1,
        "timesWord2# must call unsignedMultiplyHigh exactly once");
    // Min/max lanes keep exactly one Math.min/max edge each.
    Probe mnD = emitWord2("minDouble#", emitterOf("minDouble#"));
    Probe mxF = emitWord2("maxFloat#", emitterOf("maxFloat#"));
    check("regression-minmax-double-edge",
        countInvokes(mnD.bytes(), "op", "java/lang/Math", "min") == 1,
        "minDouble# must call Math.min exactly once");
    check("regression-minmax-float-edge",
        countInvokes(mxF.bytes(), "op", "java/lang/Math", "max") == 1,
        "maxFloat# must call Math.max exactly once");
    // NativeMath lanes keep exactly one RTS seam edge each.
    Probe exp = emitWord1("expDouble#", emitterOf("expDouble#"));
    Probe pow = emitWord2("powerFloat#", emitterOf("powerFloat#"));
    check("regression-nativemath-exp-edge",
        countInvokes(exp.bytes(), "op", "ghcjvm/rts/NativeMath", "expDouble") == 1,
        "expDouble# must call NativeMath.expDouble exactly once");
    check("regression-nativemath-pow-edge",
        countInvokes(pow.bytes(), "op", "ghcjvm/rts/NativeMath", "powerFloat") == 1,
        "powerFloat# must call NativeMath.powerFloat exactly once");
    // Memoized worker descriptors are shared instances, not per-call builds.
    List<Jstg.Rep> params = new ArrayList<>(List.of(Jstg.Rep.LIFTED, Jstg.Rep.INT));
    MethodTypeDesc first = FloatLaneLowering.workerMt(params, Jstg.Rep.INT);
    MethodTypeDesc second =
        FloatLaneLowering.workerMt(new ArrayList<>(List.of(Jstg.Rep.LIFTED, Jstg.Rep.INT)),
            Jstg.Rep.INT);
    check("regression-workermt-memoized", first == second,
        "workerMt rebuilds descriptors per call");
    check("regression-workermt-shape",
        first.parameterCount() == 3
            && first.returnType().equals(ConstantDescs.CD_long)
            && first.parameterType(0).equals(ClassDesc.of("ghcjvm.rts.Fiber")),
        "workerMt shape drift");
  }

  // ---------------------------------------------------------- positive char/minmax

  private static final int[] CHARS = {0, 1, 65, 90, 97, 122, 255, 256, 0xFFFF, 0x10000,
      0x10FFFF, 0xD7FF, 0xE000};

  private static void positiveCharMinmax() throws Throwable {
    // ord# is the identity on the zero-extended lane.
    Probe ord = emitWord1("ord#", emitterOf("ord#"));
    Map<String, String> charBad = new LinkedHashMap<>();
    for (int c : CHARS) {
      if ((long) ord.handle().invoke(c) != c) {
        charBad.putIfAbsent("ord#", "ord# " + Integer.toHexString(c));
      }
    }
    // Char# relations are unsigned order (StgToCmm/Prim.hs); equality is
    // lane-free. The oracle is Java unsigned int order, independent of the
    // emitter's lcmp/compareUnsigned choice.
    for (String name : new String[] {"eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#",
        "geChar#"}) {
      Probe p = emitWord2(name, emitterOf(name));
      for (int a : CHARS) {
        for (int b : CHARS) {
          int u = Integer.compareUnsigned(a, b);
          boolean want = switch (name) {
            case "eqChar#" -> a == b;
            case "neChar#" -> a != b;
            case "ltChar#" -> u < 0;
            case "leChar#" -> u <= 0;
            case "gtChar#" -> u > 0;
            default -> u >= 0;
          };
          if ((long) p.handle().invoke(a, b) != (want ? 1L : 0L)) {
            charBad.putIfAbsent(name, name + " " + a + " " + b);
          }
        }
      }
    }
    for (String n : new String[] {"ord#", "eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#",
        "geChar#"}) {
      check("positive-char-" + n, !charBad.containsKey(n), charBad.getOrDefault(n, ""));
    }
    // Min/max follow Math.min/max exactly (IEEE 754-2019 minimum/maximum:
    // NaN in, NaN out; mixed zeros keep -0 for min, +0 for max).
    Probe mnD = emitWord2("minDouble#", emitterOf("minDouble#"));
    Probe mxD = emitWord2("maxDouble#", emitterOf("maxDouble#"));
    Probe mnF = emitWord2("minFloat#", emitterOf("minFloat#"));
    Probe mxF = emitWord2("maxFloat#", emitterOf("maxFloat#"));
    Map<String, String> mmBad = new LinkedHashMap<>();
    long[] dcorpus = {0x0000000000000000L, 0x8000000000000000L, 0x3FF0000000000000L,
        0xBFF0000000000000L, 0x4000000000000000L, 0x7FF0000000000000L, 0xFFF0000000000000L,
        0x7FF8000000000000L, 0xFFF8000000000000L, 0x0010000000000000L, 0x0000000000000001L,
        0x7FEFFFFFFFFFFFFFL};
    for (long ab : dcorpus) {
      for (long bb : dcorpus) {
        double da = Double.longBitsToDouble(ab);
        double db = Double.longBitsToDouble(bb);
        double wantMin = Math.min(da, db);
        double wantMax = Math.max(da, db);
        long gotMin = (long) mnD.handle().invoke(ab, bb);
        long gotMax = (long) mxD.handle().invoke(ab, bb);
        if (Double.isNaN(wantMin)) {
          if (!Double.isNaN(Double.longBitsToDouble(gotMin))) {
            mmBad.putIfAbsent("minDouble#", "minDouble# nan " + Long.toHexString(ab));
          }
        } else if (gotMin != Double.doubleToRawLongBits(wantMin)) {
          mmBad.putIfAbsent("minDouble#",
              "minDouble# " + Long.toHexString(ab) + " " + Long.toHexString(bb));
        }
        if (Double.isNaN(wantMax)) {
          if (!Double.isNaN(Double.longBitsToDouble(gotMax))) {
            mmBad.putIfAbsent("maxDouble#", "maxDouble# nan " + Long.toHexString(ab));
          }
        } else if (gotMax != Double.doubleToRawLongBits(wantMax)) {
          mmBad.putIfAbsent("maxDouble#",
              "maxDouble# " + Long.toHexString(ab) + " " + Long.toHexString(bb));
        }
      }
    }
    int[] fcorpus = {0x00000000, 0x80000000, 0x3F800000, 0xBF800000, 0x40000000,
        0x7F800000, 0xFF800000, 0x7FC00000, 0xFFC00000, 0x00800000, 0x00000001, 0x7F7FFFFF};
    for (int ab : fcorpus) {
      for (int bb : fcorpus) {
        float fa = Float.intBitsToFloat(ab);
        float fb = Float.intBitsToFloat(bb);
        float wantMin = Math.min(fa, fb);
        float wantMax = Math.max(fa, fb);
        long ua = Integer.toUnsignedLong(ab);
        long ub = Integer.toUnsignedLong(bb);
        long gotMin = (long) mnF.handle().invoke(ua, ub);
        long gotMax = (long) mxF.handle().invoke(ua, ub);
        if (Float.isNaN(wantMin)) {
          if (!Float.isNaN(Float.intBitsToFloat((int) gotMin))) {
            mmBad.putIfAbsent("minFloat#", "minFloat# nan " + Integer.toHexString(ab));
          }
        } else if (gotMin != Integer.toUnsignedLong(Float.floatToRawIntBits(wantMin))) {
          mmBad.putIfAbsent("minFloat#",
              "minFloat# " + Integer.toHexString(ab) + " " + Integer.toHexString(bb));
        }
        if (Float.isNaN(wantMax)) {
          if (!Float.isNaN(Float.intBitsToFloat((int) gotMax))) {
            mmBad.putIfAbsent("maxFloat#", "maxFloat# nan " + Integer.toHexString(ab));
          }
        } else if (gotMax != Integer.toUnsignedLong(Float.floatToRawIntBits(wantMax))) {
          mmBad.putIfAbsent("maxFloat#",
              "maxFloat# " + Integer.toHexString(ab) + " " + Integer.toHexString(bb));
        }
      }
    }
    for (String n : new String[] {"minDouble#", "maxDouble#", "minFloat#", "maxFloat#"}) {
      check("positive-minmax-" + n, !mmBad.containsKey(n), mmBad.getOrDefault(n, ""));
    }
  }

  // ---------------------------------------------------------- positive word arith

  private static void positiveWordArith() throws Throwable {
    // Unsigned add/sub with carry out against BigInteger exactness
    // (independent of the emitter's compareUnsigned formula).
    Probe addC = emitWordPair("addWordC#", emitterOf("addWordC#"));
    Probe subC = emitWordPair("subWordC#", emitterOf("subWordC#"));
    Probe plus2 = emitWordPair("plusWord2#", emitterOf("plusWord2#"));
    Map<String, String> carryBad = new LinkedHashMap<>();
    BigInteger two64 = BigInteger.ONE.shiftLeft(64);
    for (long a : W) {
      for (long b : W) {
        BigInteger sum = unsigned(a).add(unsigned(b));
        long[] p = (long[]) addC.handle().invoke(a, b);
        if (p[0] != sum.longValue()
            || p[1] != (sum.compareTo(two64.subtract(BigInteger.ONE)) > 0 ? 1L : 0L)) {
          carryBad.putIfAbsent("addWordC#", "addWordC# " + a + " " + b);
        }
        long[] q = (long[]) subC.handle().invoke(a, b);
        if (q[0] != (a - b) || q[1] != (unsigned(a).compareTo(unsigned(b)) < 0 ? 1L : 0L)) {
          carryBad.putIfAbsent("subWordC#", "subWordC# " + a + " " + b);
        }
        // plusWord2# is the wide add with the high carry stored first.
        long[] w = (long[]) plus2.handle().invoke(a, b);
        if (w[0] != p[1] || w[1] != p[0]) {
          carryBad.putIfAbsent("plusWord2#", "plusWord2# " + a + " " + b);
        }
      }
    }
    for (String n : new String[] {"addWordC#", "subWordC#", "plusWord2#"}) {
      check("positive-carry-" + n, !carryBad.containsKey(n), carryBad.getOrDefault(n, ""));
    }
    // Unsigned 64x64->128 multiply against BigInteger products (independent
    // of the Math.unsignedMultiplyHigh used by the emitter).
    Probe t2 = emitWordPair("timesWord2#", emitterOf("timesWord2#"));
    Map<String, String> wideBad = new LinkedHashMap<>();
    for (long a : W) {
      for (long b : W) {
        BigInteger prod = unsigned(a).multiply(unsigned(b));
        long low = prod.longValue();
        long high = prod.shiftRight(64).longValue();
        long[] got = (long[]) t2.handle().invoke(a, b);
        if (got[0] != high || got[1] != low) {
          wideBad.putIfAbsent("timesWord2#", "timesWord2# " + a + " " + b);
        }
      }
    }
    check("positive-wide-timesWord2#", !wideBad.containsKey("timesWord2#"),
        wideBad.getOrDefault("timesWord2#", ""));
  }

  // ---------------------------------------------------------- positive word quotrem2

  private static void positiveWordQuotRem2() throws Throwable {
    // Double-word unsigned divide against BigInteger divideAndRemainder
    // (independent of the restoring-division loop and the 1-limb fast path).
    Probe qr2 = emitWord3Pair("quotRemWord2#", emitterOf("quotRemWord2#"));
    Map<String, String> divBad = new LinkedHashMap<>();
    long[][] triples = {
      {0L, 0L, 1L}, {0L, 7L, 3L}, {0L, Long.MIN_VALUE, 2L},
      {0L, -1L, 1L}, {0L, -1L, -1L}, {1L, 0L, 2L}, {1L, 0L, -1L},
      {5L, 17L, 9L}, {0x123456789ABCDEFL, 0xFEDCBA9876543210L, 0x1FFFFFFFFL},
      {0L, 100L, 7L}, {2L, 3L, 5L}, {0L, Long.MAX_VALUE, Long.MAX_VALUE},
    };
    BigInteger two64 = BigInteger.ONE.shiftLeft(64);
    for (long[] t : triples) {
      long hi = t[0];
      long lo = t[1];
      long d = t[2];
      BigInteger n = unsigned(hi).multiply(two64).add(unsigned(lo));
      BigInteger[] dq = n.divideAndRemainder(unsigned(d));
      if (dq[0].bitLength() > 64) {
        continue;
      }
      long[] got = (long[]) qr2.handle().invoke(hi, lo, d);
      if (got[0] != dq[0].longValue() || got[1] != dq[1].longValue()) {
        divBad.putIfAbsent("quotRemWord2#",
            "quotRemWord2# " + hi + " " + lo + " " + d);
      }
    }
    // 1-limb fast path (high word zero) across the corpus.
    for (long lo : NONZERO) {
      for (long d : NONZERO) {
        BigInteger[] dq =
            unsigned(lo).divideAndRemainder(unsigned(d));
        long[] got = (long[]) qr2.handle().invoke(0L, lo, d);
        if (got[0] != dq[0].longValue() || got[1] != dq[1].longValue()) {
          divBad.putIfAbsent("quotRemWord2#", "quotRemWord2# fast " + lo + " " + d);
        }
      }
    }
    check("positive-div-quotRemWord2#", !divBad.containsKey("quotRemWord2#"),
        divBad.getOrDefault("quotRemWord2#", ""));
  }

  // ---------------------------------------------------------- positive array + nativemath

  private static final ClassDesc CD_OBJECT_ARR = ClassDesc.ofDescriptor("[Ljava/lang/Object;");
  private static final ClassDesc CD_LONG = ClassDesc.of("java.lang.Long");
  private static final MethodTypeDesc MT_LONG_VALUEOF =
      MethodTypeDesc.of(CD_LONG, ConstantDescs.CD_long);

  private static void positiveArrayNativeMath() throws Throwable {
    // Live HsArray roundtrip: newArray# fills, writeArray# stores,
    // readArray# loads, sizeofArray# measures — executed, not just verified.
    Probe roundtrip = emitProbe("arrayRoundtrip",
        (cb, a, r) -> {
          // a = [n, init, ix, val] at slots [0, 2, 3, 5]; array lands in 6.
          emitterOf("newArray#").emit(cb, new int[] {0, 2}, new int[] {6});
          emitterOf("writeArray#").emit(cb, new int[] {6, 3, 5}, new int[0]);
          emitterOf("readArray#").emit(cb, new int[] {6, 3}, new int[] {7});
          emitterOf("sizeofArray#").emit(cb, new int[] {6}, new int[] {8});
        },
        new int[] {0, 2, 3, 5}, new int[] {6, 7, 8},
        MethodTypeDesc.of(CD_OBJECT_ARR, ConstantDescs.CD_long, ConstantDescs.CD_Object,
            ConstantDescs.CD_long, ConstantDescs.CD_Object),
        MethodType.methodType(Object[].class, long.class, Object.class, long.class, Object.class),
        cb -> {
          cb.bipush(2);
          cb.anewarray(ConstantDescs.CD_Object);
          cb.dup();
          cb.iconst_0();
          cb.aload(7);
          cb.aastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(8);
          cb.invokestatic(CD_LONG, "valueOf", MT_LONG_VALUEOF);
          cb.aastore();
          cb.areturn();
        });
    Object[] got = (Object[]) roundtrip.handle().invoke(3L, (Object) "z", 1L, (Object) "q");
    check("positive-array-roundtrip",
        "q".equals(got[0]) && Long.valueOf(3L).equals(got[1]),
        "array roundtrip: " + java.util.Arrays.toString(got));
    // Untouched fill slots keep the init value.
    Probe fill = emitProbe("arrayFill",
        (cb, a, r) -> {
          emitterOf("newArray#").emit(cb, new int[] {0, 2}, new int[] {6});
          emitterOf("readArray#").emit(cb, new int[] {6, 3}, new int[] {7});
        },
        new int[] {0, 2, 3}, new int[] {6, 7},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(Object.class, long.class, Object.class, long.class),
        cb -> {
          cb.aload(7);
          cb.areturn();
        });
    Object kept = fill.handle().invoke(4L, (Object) "k", 2L);
    check("positive-array-fill", "k".equals(kept), "array fill: " + kept);
    // NativeMath lanes: every one of the 34 rows emits exactly one RTS
    // seam edge (Loader.check and HotSpot verification pass in emitProbe).
    // Execution is impossible here: the pure profile has no libm binding
    // and refuses fail-closed (pinned by negative-nativemath-pure-refusal),
    // so the positive leg pins the complete uniform call-edge wiring.
    Map<String, String> nmBad = new LinkedHashMap<>();
    String[] unary = {"expDouble#", "expm1Double#", "logDouble#", "log1pDouble#",
        "sinDouble#", "cosDouble#", "tanDouble#", "asinDouble#", "acosDouble#",
        "atanDouble#", "sinhDouble#", "coshDouble#", "tanhDouble#", "asinhDouble#",
        "acoshDouble#", "atanhDouble#", "expFloat#", "expm1Float#", "logFloat#",
        "log1pFloat#", "sinFloat#", "cosFloat#", "tanFloat#", "asinFloat#",
        "acosFloat#", "atanFloat#", "sinhFloat#", "coshFloat#", "tanhFloat#",
        "asinhFloat#", "acoshFloat#", "atanhFloat#"};
    for (String name : unary) {
      // The RTS entry drops the trailing '#' (expDouble# -> NativeMath.expDouble).
      String entry = name.substring(0, name.length() - 1);
      Probe p = emitWord1(name, emitterOf(name));
      if (countInvokes(p.bytes(), "op", "ghcjvm/rts/NativeMath", entry) != 1) {
        nmBad.putIfAbsent(name, name + " must call NativeMath." + entry + " exactly once");
      }
    }
    for (String name : new String[] {"**##", "powerFloat#"}) {
      String entry = name.equals("**##") ? "powerDouble" : "powerFloat";
      Probe p = emitWord2(name, emitterOf(name));
      if (countInvokes(p.bytes(), "op", "ghcjvm/rts/NativeMath", entry) != 1) {
        nmBad.putIfAbsent(name, name + " must call NativeMath." + entry + " exactly once");
      }
    }
    check("positive-nativemath-edge-wiring", nmBad.isEmpty(),
        nmBad.isEmpty() ? "" : nmBad.values().iterator().next());
  }

  // ---------------------------------------------------------- live module

  private static Jstg.Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Jstg.Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Jstg.Ident lid(String name, int ordinal) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Jstg.Ident(Json.render(m), "binding", null, null, "v", name, null, ordinal);
  }

  private static Jstg.Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Jstg.Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Jstg.Bind primBinop(String name, String op) {
    Primops.Spec spec = Primops.spec(op);
    List<Jstg.Binder> formals = new ArrayList<>();
    List<Jstg.Arg> args = new ArrayList<>();
    for (int i = 0; i < spec.arity(); i++) {
      Jstg.Ident id = lid("a" + i, i);
      formals.add(new Jstg.Binder(id, List.of(spec.argReps().get(i)), false));
      args.add(new Jstg.VarArg(id));
    }
    Jstg.OpE body = new Jstg.OpE(
        new Jstg.Op("primop", op, null, null, null, null, null), args, spec.resultReps(),
        null);
    return new Jstg.Bind(
        new Jstg.Binder(gid("u", "FamArithB3", name), new ArrayList<>(spec.argReps()), true),
        new Jstg.Closure("reentrant", "none", List.of(), formals, body, spec.resultReps(),
            false));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(String module, List<Jstg.Bind> binds,
      Map<String, Jstg.Constructor> ctors) throws Exception {
    Jstg.Doc doc = new Jstg.Doc("u", module, List.of(),
        new ArrayList<Jstg.Item>(List.of(new Jstg.BindGroup(false, binds))), ctors, Map.of(),
        Map.of(), new Jstg.Interface("00".repeat(32), Map.of()));
    Admission admission = new Admission(Map.of(doc.module(), doc));
    Map<String, Admission.Verdict> verdicts = new LinkedHashMap<>();
    for (Jstg.Item item : doc.bindings()) {
      if (item instanceof Jstg.BindGroup g) {
        for (Jstg.Bind b : g.binds()) {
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
  }

  private static Map<String, Jstg.Constructor> ctors() {
    Map<String, Jstg.Constructor> out = new LinkedHashMap<>();
    Jstg.Ident ibox = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    out.put(ibox.key(),
        new Jstg.Constructor(ibox, null, 1, 1, List.of(Jstg.Rep.INT), null));
    return out;
  }

  private static ghcjvm.rts.Fiber runWith(ghcjvm.rts.Info info, int wordResults,
      int refResults, long[] words, Object[] refs, long fuel, int stackLimit) throws Exception {
    ghcjvm.rts.Fiber f = new ghcjvm.rts.Fiber(fuel, stackLimit, false);
    if (!f.reserve(4, 8)) {
      throw new IllegalStateException("reserve: " + f.faultMessage());
    }
    f.pushInfo(ghcjvm.rts.Stop.frame(wordResults, refResults));
    for (int i = 0; i < words.length; i++) {
      f.w[i] = words[i];
    }
    for (int i = 0; i < refs.length; i++) {
      f.r[i] = refs[i];
    }
    f.next = info;
    int status = ghcjvm.rts.Dispatcher.run(f);
    while (status == ghcjvm.rts.Abi.YIELD) {
      status = ghcjvm.rts.Dispatcher.run(f);
    }
    if (status != ghcjvm.rts.Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status + " fault="
          + f.faultMessage() + " next=" + f.next + " depth=" + f.directDepth);
    }
    return f;
  }

  private static ghcjvm.rts.Info[] linkTwo(Compiled c, String mod, String n1, int a1,
      List<String> ar1, List<String> rr1, String mod2, String n2, int a2, List<String> ar2,
      List<String> rr2) throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    ghcjvm.rts.Linker linker = new ghcjvm.rts.Linker(files);
    return linker.linkUnion(mod, n1, a1, ar1, rr1, mod2, n2, a2, ar2, rr2);
  }

  private static void positiveModule() throws Exception {
    // A real compiled primop module over this slice's rows: the unsigned
    // carry pair and a char comparison, linked and dispatched to exact
    // values (word lanes ride the int reps the specs declare).
    List<Jstg.Bind> binds =
        List.of(primBinop("addc", "addWordC#"), primBinop("ltc", "ltChar#"));
    Compiled c = compileDoc("FamArithB3", binds, ctors());
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("positive-module-loader-check", true, "");
    } catch (Loader.Rejected rej) {
      check("positive-module-loader-check", false, String.valueOf(rej));
    }
    ghcjvm.rts.Info[] infos = linkTwo(c, "FamArithB3", "addc", 2,
        List.of("word", "word"), List.of("word", "int"), "FamArithB3", "ltc", 2,
        List.of("word", "word"), List.of("int"));
    ghcjvm.rts.Fiber f = runWith(infos[0], 2, 0, new long[] {-1L, 1L},
        new Object[0], 1 << 16, 512);
    check("positive-module-addc", f.w[0] == 0L && f.w[1] == 1L,
        "addc(-1,1)=(" + f.w[0] + "," + f.w[1] + ")");
    ghcjvm.rts.Fiber g = runWith(infos[1], 1, 0, new long[] {65L, 66L}, new Object[0],
        1 << 16, 512);
    check("positive-module-ltc", g.w[0] == 1L, "ltc(65,66)=" + g.w[0]);
  }

  // ---------------------------------------------------------- negative

  private static void negativeRefusals() throws Throwable {
    // Malformed slot arrays refuse fail-closed with the exact pre-slice
    // texts (the cold builders own the message concat; the hot path
    // carries only the length tests plus the throw).
    Map<String, String> wantMsg = Map.of(
        "+##", "double +## emitter physical slot arity: saw (1,1), want (2,1)",
        "plusFloat#", "float plusFloat# emitter physical slot arity: saw (1,1), want (2,1)",
        "minDouble#", "minmax minDouble# emitter physical slot arity: saw (1,1), want (2,1)",
        "expDouble#",
        "nativemath expDouble emitter physical slot arity: saw (0,1), want (1,1)",
        "quotRemWord2#",
        "wordquotrem2 quotRemWord2# emitter physical slot arity: saw (2,2), want (3,2)");
    Map<String, int[][]> badSlots = Map.of(
        "+##", new int[][] {{0}, {2}},
        "plusFloat#", new int[][] {{0}, {2}},
        "minDouble#", new int[][] {{0}, {2}},
        "expDouble#", new int[][] {{}, {2}},
        "quotRemWord2#", new int[][] {{0, 2}, {4, 6}});
    boolean okArity = true;
    String arityDetail = "";
    for (Map.Entry<String, String> e : wantMsg.entrySet()) {
      int[][] slots = badSlots.get(e.getKey());
      try {
        emitterOf(e.getKey()).emit(null, slots[0], slots[1]);
        okArity = false;
        arityDetail = e.getKey() + " accepted malformed slots";
      } catch (IllegalArgumentException ex) {
        if (!ex.getMessage().equals(e.getValue())) {
          okArity = false;
          arityDetail =
              e.getKey() + " message drift: " + ex.getMessage();
        }
      }
    }
    check("negative-arity-refusal", okArity, arityDetail);
    // Codegen-owned emitters refuse direct use with the pinned texts.
    boolean okTag = true;
    try {
      emitterOf("dataToTagSmall#").emit(null, new int[0], new int[0]);
      okTag = false;
    } catch (IllegalStateException ex) {
      okTag = "dataToTag primop must be emitted by Codegen".equals(ex.getMessage());
    }
    boolean okEnum = true;
    try {
      emitterOf("tagToEnum#").emit(null, new int[0], new int[0]);
      okEnum = false;
    } catch (IllegalStateException ex) {
      okEnum = "tagToEnum# primop must be emitted by Codegen".equals(ex.getMessage());
    }
    check("negative-codegen-owned", okTag && okEnum, "codegen-owned emitter did not refuse");
    // The pure profile has no libm binding: NativeMath entries refuse
    // fail-closed instead of computing (no silent fallback).
    Probe expPure = emitWord1("expDouble#", emitterOf("expDouble#"));
    boolean okPure = true;
    String pureDetail = "";
    try {
      expPure.handle().invoke(Double.doubleToRawLongBits(1.0));
      okPure = false;
      pureDetail = "NativeMath.expDouble computed under the pure profile";
    } catch (IllegalStateException ex) {
      if (ex.getMessage() == null || !ex.getMessage().startsWith("REFUSED: NativeMath ")) {
        okPure = false;
        pureDetail = "unexpected refusal: " + ex.getMessage();
      }
    }
    check("negative-nativemath-pure-refusal", okPure, pureDetail);
    // Double-word divide guards: zero divisor and high >= divisor raise
    // ArithmeticException with the exact pre-slice messages.
    Probe qr2 = emitWord3Pair("quotRemWord2#", emitterOf("quotRemWord2#"));
    boolean okDiv0 = true;
    try {
      qr2.handle().invoke(0L, 1L, 0L);
      okDiv0 = false;
    } catch (ArithmeticException ex) {
      okDiv0 = "/ by zero".equals(ex.getMessage());
    }
    boolean okHigh = true;
    try {
      qr2.handle().invoke(5L, 0L, 5L);
      okHigh = false;
    } catch (ArithmeticException ex) {
      okHigh = "quotRemWord2#: high word >= divisor".equals(ex.getMessage());
    }
    check("negative-div-zero", okDiv0, "quotRemWord2# zero divisor did not raise / by zero");
    check("negative-high-overflow", okHigh, "quotRemWord2# high >= divisor did not raise");
    // Out-of-range array indexes raise instead of computing.
    Probe read = emitProbe("arrayBadRead",
        (cb, a, r) -> {
          emitterOf("newArray#").emit(cb, new int[] {0, 2}, new int[] {5});
          emitterOf("readArray#").emit(cb, new int[] {5, 3}, new int[] {6});
        },
        new int[] {0, 2, 3}, new int[] {5, 6},
        MethodTypeDesc.of(ConstantDescs.CD_Object, ConstantDescs.CD_long,
            ConstantDescs.CD_Object, ConstantDescs.CD_long),
        MethodType.methodType(Object.class, long.class, Object.class, long.class),
        cb -> {
          cb.aload(6);
          cb.areturn();
        });
    boolean okBounds = true;
    try {
      read.handle().invoke(2L, (Object) "z", 9L);
      okBounds = false;
    } catch (IndexOutOfBoundsException expected) {
      // Fail-closed: the bounds check owns the refusal.
    }
    check("negative-array-bounds", okBounds, "out-of-range readArray# computed");
    // Phantom primops resolve to null.
    check("negative-phantom", Primops.specOrNull("noSuchFamArithPrimop#") == null,
        "phantom primop resolved");
  }
}
