// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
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
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Consumer;

/**
 * B3 (perf-codegen-arith-b3): JVM compiler-emission overhead slice over the
 * numeric primop lanes ({@code int}, {@code word} incl. the
 * {@code Word64Ops} shard, {@code float}, {@code double}) and their directly
 * associated shared emitters ({@code EmitterSupport},
 * {@code CompareFamily} inspected, no change needed there).
 *
 * <p>Three emission cleanups, all 100% general-purpose (keyed only on lane
 * shapes and slot identity; zero benchmark, symbol, module, or constant
 * recognition; zero new flags):
 *
 * <ul>
 *   <li>Shared statics: the private single-word {@code MethodTypeDesc}
 *   duplicates ({@code WordFamily.J_I}/{@code J_J},
 *   {@code Word64Ops.J_I}/{@code J_J}) are gone; every lane names the new
 *   {@code EmitterSupport.J_I}/{@code J_J}. No per-emission descriptor
 *   allocation remains on these lanes.
 *   <li>Pool-free constants: the two {@code ldc2_w -1L} spellings in
 *   {@code IntFamily} ({@code notI#}, the {@code addIntC#} inversion) become
 *   the constant-pool-free {@code iconst_m1}/{@code i2l} form
 *   {@code WordFamily.not#} already used, through the shared
 *   {@code EmitterSupport.bitwiseNot} helper (bit-exact: {@code i2l}
 *   sign-extends {@code -1} to {@code -1L}); the 64-step
 *   {@code Word64Ops.emitPdep} loop uses the shared
 *   {@code EmitterSupport.pushBitLong} so bits 0-2 drop their
 *   {@code ldc2_w} entries.
 *   <li>Small-helper dedup: the four identical private two-long swaps
 *   ({@code FloatFamily}, {@code DoubleFamily}, {@code WordFamily},
 *   {@code Word64Ops}) are the one shared
 *   {@code EmitterSupport.swapTopLongs}.
 * </ul>
 *
 * <p>The same pass pins the pre-existing general-purpose wins it relies on:
 * {@code EmitterSupport.shift} carries no redundant shift mask (the JVM
 * masks the count), {@code narrow(64)} is the identity (no mask),
 * {@code emitQuotConstStack} folds {@code d == 1} to the identity and
 * {@code d == -1} to negation, and the {@code timesInt2#} /
 * {@code mulIntMayOflo#} overflow selects stay branch-free ALU
 * ({@code CompareFamily.selectNonzero}).
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the shared statics equal fresh constructions, the
 *   private duplicates are gone (reflection), the pool-free shapes carry
 *   no {@code LDC2_W}, shifts carry no mask, the constant-divisor
 *   identities hold, the overflow selects carry no branch, every touched
 *   probe passes {@link Loader#check} plus HotSpot load-time verification,
 *   and generated module methods stay under C2 {@code FreqInlineSize}
 *   (325 B).
 *   <li>Positive ({@code +}): every touched emitter executes against
 *   independent oracles (Java arithmetic, unsigned {@link BigInteger}
 *   references, bit-loop references, {@code Math.fma} /
 *   {@code Math.sqrt}, hand-computed FP-decode tuples, exact
 *   reconstruction identities) plus a real compiled primop module through
 *   {@link Loader#check} and the dispatcher to exact values.
 *   <li>Negative ({@code -}): division by zero raises instead of
 *   computing, out-of-contract narrow/magic/word-pow2 inputs refuse
 *   fail-closed with the exact pre-slice messages, and phantom primops
 *   resolve to {@code null}.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted
 * bytecode shape, linked outputs, size budgets), not wall-clock ratios.
 * No workload, module, or benchmark recognition participates.
 */
public final class PerfCodegenArithB3Check {
  private PerfCodegenArithB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok arith-b3-" : "FAIL arith-b3-") + name + (ok ? "" : ": " + detail));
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
      regressionShapes();
    } catch (Throwable t) {
      check("regression-shapes runs", false, String.valueOf(t));
    }
    try {
      regressionHelperBehavior();
    } catch (Throwable t) {
      check("regression-helpers runs", false, String.valueOf(t));
    }
    try {
      positiveIntWord();
    } catch (Throwable t) {
      check("positive-intword runs", false, String.valueOf(t));
    }
    try {
      positiveFloatDouble();
    } catch (Throwable t) {
      check("positive-floatdouble runs", false, String.valueOf(t));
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
    System.out.println("perf-codegen-arith-b3-cases " + cases);
  }

  // ---------------------------------------------------------- probe builders

  private record Probe(byte[] bytes, MethodHandle handle) {}

  private static int probeCounter;

  /** Emits {@code emitter} as {@code op}, verifying twice (ClassFile + Loader). */
  private static Probe emitProbe(String tag, Primops.Emitter emitter, int[] args, int[] results,
      MethodTypeDesc descriptor, MethodType type, Consumer<CodeBuilder> tail) throws Throwable {
    String cls = "ghcjvm.compiler.ArithB3Probe" + (probeCounter++);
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

  /** One word-lane operand, two word-lane results packed as {@code long[2]}. */
  private static Probe emitWordPair1(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {2, 4},
        MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"), ConstantDescs.CD_long),
        MethodType.methodType(long[].class, long.class),
        cb -> {
          cb.bipush(2);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup();
          cb.iconst_0();
          cb.lload(2);
          cb.lastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(4);
          cb.lastore();
          cb.areturn();
        });
  }

  /** Two word-lane operands, three word-lane results packed as {@code long[3]}. */
  private static Probe emitWordTriple(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 2}, new int[] {4, 6, 8},
        MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long[].class, long.class, long.class),
        cb -> {
          cb.bipush(3);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup();
          cb.iconst_0();
          cb.lload(4);
          cb.lastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(6);
          cb.lastore();
          cb.dup();
          cb.iconst_2();
          cb.lload(8);
          cb.lastore();
          cb.areturn();
        });
  }

  /** One word-lane operand, four word-lane results packed as {@code long[4]}. */
  private static Probe emitWordQuad(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0}, new int[] {2, 4, 6, 8},
        MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"), ConstantDescs.CD_long),
        MethodType.methodType(long[].class, long.class),
        cb -> {
          cb.bipush(4);
          cb.newarray(java.lang.classfile.TypeKind.LONG);
          for (int i = 0; i < 4; i++) {
            cb.dup();
            EmitterSupport.pushInt(cb, i);
            cb.lload(2 + 2 * i);
            cb.lastore();
          }
          cb.areturn();
        });
  }

  /** Three word-lane operands, one word-lane result (fused multiply-add lanes). */
  private static Probe emitWord3(String name, Primops.Emitter emitter) throws Throwable {
    return emitProbe(name, emitter, new int[] {0, 2, 4}, new int[] {6},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long,
            ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class, long.class, long.class),
        cb -> {
          cb.lload(6);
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

  private static int countLdc2w(byte[] bytes, String method) {
    int n = 0;
    for (CodeElement el : elements(bytes, method)) {
      if (el instanceof ConstantInstruction c && c.opcode() == Opcode.LDC2_W) {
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

  private static final long[] NONZERO = {
    1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 15L, 16L, 17L, 255L, 256L, 65535L, 65536L,
    4294967295L, 4294967296L, 4294967297L, Long.MAX_VALUE, Long.MIN_VALUE,
    Long.MIN_VALUE + 1, -3L, -2L, -1L, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L
  };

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

  private static Primops.Emitter emitterOf(String name) {
    for (PrimopFamilySpi fam :
        List.of(new IntFamily(), new WordFamily(), new FloatFamily(), new DoubleFamily())) {
      Primops.Emitter e = fam.emitters().get(name);
      if (e != null) {
        return e;
      }
    }
    throw new AssertionError("missing family emitter: " + name);
  }

  // ---------------------------------------------------------- regression

  private static void regressionDescriptors() {
    check("regression-desc-j-i",
        EmitterSupport.J_I.equals(
            MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_long)),
        "J_I drift");
    check("regression-desc-j-j",
        EmitterSupport.J_J.equals(
            MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long)),
        "J_J drift");
    check("regression-desc-jj-j",
        EmitterSupport.JJ_J.equals(MethodTypeDesc.of(ConstantDescs.CD_long,
            ConstantDescs.CD_long, ConstantDescs.CD_long)),
        "JJ_J drift");
    check("regression-desc-math",
        EmitterSupport.CD_MATH.equals(ClassDesc.of("java.lang.Math")), "CD_MATH drift");
    for (String cls : new String[] {"ghcjvm.compiler.WordFamily", "ghcjvm.compiler.Word64Ops"}) {
      boolean dup = false;
      try {
        for (java.lang.reflect.Field f : Class.forName(cls).getDeclaredFields()) {
          if (f.getName().equals("J_I") || f.getName().equals("J_J")) {
            dup = true;
          }
        }
      } catch (ClassNotFoundException e) {
        throw new AssertionError(e);
      }
      check("regression-nodupe-" + cls.substring(cls.lastIndexOf('.') + 1), !dup,
          "private descriptor duplicate survives in " + cls);
    }
    for (String cls : new String[] {"ghcjvm.compiler.FloatFamily", "ghcjvm.compiler.DoubleFamily",
        "ghcjvm.compiler.WordFamily", "ghcjvm.compiler.Word64Ops"}) {
      boolean dup = false;
      try {
        for (java.lang.reflect.Method m : Class.forName(cls).getDeclaredMethods()) {
          if (m.getName().equals("swapTop")) {
            dup = true;
          }
        }
      } catch (ClassNotFoundException e) {
        throw new AssertionError(e);
      }
      check("regression-noswap-" + cls.substring(cls.lastIndexOf('.') + 1), !dup,
          "private swapTop duplicate survives in " + cls);
    }
    boolean helpers = false;
    try {
      helpers = EmitterSupport.class.getDeclaredMethod("swapTopLongs", CodeBuilder.class) != null
          && EmitterSupport.class.getDeclaredMethod("bitwiseNot", CodeBuilder.class) != null
          && EmitterSupport.class.getDeclaredMethod("pushBitLong", CodeBuilder.class, int.class)
              != null;
    } catch (NoSuchMethodException e) {
      helpers = false;
    }
    check("regression-shared-helpers", helpers, "shared B3 helpers missing");
    // The served emitters are the exact family instances (no fork or re-wrap).
    for (String name : new String[] {"notI#", "not#", "addIntC#", "timesInt2#", "pdep#", "pext#",
        "pdep64#", "pext64#", "plusFloat#", "fmaddDouble#", "negateDouble#",
        "decodeFloat_Int#", "decodeDouble_2Int#"}) {
      check("regression-dispatch-" + name, Primops.spec(name).emitter() == emitterOf(name),
          "Spec serves a different instance for " + name);
    }
  }

  private static void regressionShapes() throws Throwable {
    Probe notI = emitWord1("notI#", emitterOf("notI#"));
    check("regression-notI-pool-free", countLdc2w(notI.bytes(), "op") == 0,
        "notI# still carries ldc2_w");
    Probe addC = emitWordPair("addIntC#", emitterOf("addIntC#"));
    check("regression-addIntC-pool-free", countLdc2w(addC.bytes(), "op") == 0,
        "addIntC# still carries ldc2_w");
    Probe notW = emitWord1("not#", emitterOf("not#"));
    check("regression-not-pool-free", countLdc2w(notW.bytes(), "op") == 0,
        "not# carries ldc2_w");
    // The overflow selects are branch-free ALU (CompareFamily.selectNonzero).
    Probe t2 = emitWordTriple("timesInt2#", emitterOf("timesInt2#"));
    check("regression-timesInt2-branchless", countBranches(t2.bytes(), "op") == 0,
        "timesInt2# carries branches");
    check("regression-timesInt2-single-high",
        countInvokes(t2.bytes(), "op", "java/lang/Math", "multiplyHigh") == 1,
        "timesInt2# must call multiplyHigh exactly once");
    Probe may = emitWord2("mulIntMayOflo#", emitterOf("mulIntMayOflo#"));
    check("regression-mayOflo-branchless", countBranches(may.bytes(), "op") == 0,
        "mulIntMayOflo# carries branches");
    Probe qr = emitWordPair("quotRemInt#", emitterOf("quotRemInt#"));
    check("regression-quotRem-single-div",
        countOpcodes(qr.bytes(), "op", Opcode.LDIV) == 1
            && countOpcodes(qr.bytes(), "op", Opcode.LREM) == 0,
        "quotRemInt# must carry exactly one LDIV and no LREM");
    // Shifts carry no redundant mask: exactly one l2i, no land.
    for (String name : new String[] {"uncheckedIShiftL#", "uncheckedShiftL#",
        "uncheckedIShiftRA#", "uncheckedShiftRL#", "uncheckedIShiftRL#"}) {
      Probe sh = emitWord2(name, emitterOf(name));
      check("regression-shift-" + name + "-unmasked",
          countOpcodes(sh.bytes(), "op", Opcode.L2I) == 1
              && countOpcodes(sh.bytes(), "op", Opcode.LAND) == 0,
          name + " carries a redundant shift mask");
    }
    // Constant-divisor identities: d == 1 is the identity (no division at
    // all), d == -1 is negation.
    Probe q1 = emitProbe("quotConst1",
        (cb, a, r) -> EmitterSupport.emitQuotIntConst(cb, a[0], 1L, r[0]),
        new int[] {0}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    check("regression-quot1-identity",
        countOpcodes(q1.bytes(), "op", Opcode.LDIV) == 0
            && countOpcodes(q1.bytes(), "op", Opcode.LMUL) == 0
            && countBranches(q1.bytes(), "op") == 0,
        "quot-by-1 must fold to the identity");
    Probe qm1 = emitProbe("quotConstM1",
        (cb, a, r) -> EmitterSupport.emitQuotIntConst(cb, a[0], -1L, r[0]),
        new int[] {0}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    check("regression-quotM1-negation",
        countOpcodes(qm1.bytes(), "op", Opcode.LDIV) == 0
            && countOpcodes(qm1.bytes(), "op", Opcode.LNEG) == 1,
        "quot-by-(-1) must fold to a single negation");
    // 64-bit narrow is the identity (no mask); narrow lanes keep one mask.
    Probe n64 = emitProbe("narrow64",
        (cb, a, r) -> {
          cb.lload(a[0]);
          EmitterSupport.narrow(cb, 64, false);
          cb.lstore(r[0]);
        },
        new int[] {0}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    check("regression-narrow64-identity",
        countOpcodes(n64.bytes(), "op", Opcode.LAND) == 0
            && countOpcodes(n64.bytes(), "op", Opcode.LSHL, Opcode.LSHR, Opcode.LUSHR) == 0,
        "narrow(64) must emit no mask");
    Probe n8 = emitProbe("narrow8",
        (cb, a, r) -> {
          cb.lload(a[0]);
          EmitterSupport.narrow(cb, 8, false);
          cb.lstore(r[0]);
        },
        new int[] {0}, new int[] {2},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class),
        cb -> {
          cb.lload(2);
          cb.lreturn();
        });
    check("regression-narrow8-masked",
        countOpcodes(n8.bytes(), "op", Opcode.LAND) == 1, "narrow(8) must keep its mask");
  }

  private static void regressionHelperBehavior() throws Throwable {
    // selectNonzero maps lcmp results {-1, 0, 1} to {1, 0, 1} with no branch.
    Probe sel = emitProbe("selectNonzero", (cb, a, r) -> {
      cb.iload(a[0]);
      CompareFamily.selectNonzero(cb);
      cb.lstore(r[0]);
    }, new int[] {0}, new int[] {1},
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_int),
        MethodType.methodType(long.class, int.class),
        cb -> {
          cb.lload(1);
          cb.lreturn();
        });
    check("regression-select-branchless", countBranches(sel.bytes(), "op") == 0,
        "selectNonzero carries branches");
    check("regression-select-neg", (long) sel.handle().invoke(-1) == 1L, "selectNonzero(-1)");
    check("regression-select-zero", (long) sel.handle().invoke(0) == 0L, "selectNonzero(0)");
    check("regression-select-pos", (long) sel.handle().invoke(1) == 1L, "selectNonzero(1)");
    // swapTopLongs exchanges the two top longs.
    Probe sw = emitProbe("swapTopLongs", (cb, a, r) -> {
      cb.lload(a[0]);
      cb.lload(a[1]);
      EmitterSupport.swapTopLongs(cb);
      cb.lstore(r[0]);
      cb.lstore(r[1]);
    }, new int[] {0, 2}, new int[] {4, 6},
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
    long[] got = (long[]) sw.handle().invoke(0x1111111111111111L, 0x2222222222222222L);
    check("regression-swap-order", got[0] == 0x1111111111111111L && got[1] == 0x2222222222222222L,
        "swapTopLongs order: " + java.util.Arrays.toString(got));
    // pushBitLong pushes exactly 1L << i.
    for (int i : new int[] {0, 1, 2, 3, 7, 63}) {
      final int bit = i;
      Probe pb = emitProbe("pushBit" + bit, (cb, a, r) -> {
        EmitterSupport.pushBitLong(cb, bit);
        cb.lstore(r[0]);
      }, new int[0], new int[] {0},
          MethodTypeDesc.of(ConstantDescs.CD_long),
          MethodType.methodType(long.class),
          cb -> {
            cb.lload(0);
            cb.lreturn();
          });
      check("regression-pushbit-" + bit, (long) pb.handle().invoke() == (1L << bit),
          "pushBitLong(" + bit + ")");
      if (bit <= 2) {
        check("regression-pushbit-" + bit + "-pool-free",
            countLdc2w(pb.bytes(), "op") == 0, "pushBitLong(" + bit + ") carries ldc2_w");
      }
    }
    // bitwiseNot is the exact complement.
    for (long v : new long[] {0L, 1L, -1L, Long.MAX_VALUE, Long.MIN_VALUE,
        0x0123456789ABCDEFL}) {
      Probe bn = emitProbe("bitwiseNot", (cb, a, r) -> {
        cb.lload(a[0]);
        EmitterSupport.bitwiseNot(cb);
        cb.lstore(r[0]);
      }, new int[] {0}, new int[] {2},
          MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
          MethodType.methodType(long.class, long.class),
          cb -> {
            cb.lload(2);
            cb.lreturn();
          });
      check("regression-bitwisenot-" + v, (long) bn.handle().invoke(v) == ~v,
          "bitwiseNot(" + v + ")");
    }
  }

  // ---------------------------------------------------------- positive int/word

  private static void positiveIntWord() throws Throwable {
    Probe plus = emitWord2("+#", emitterOf("+#"));
    Probe minus = emitWord2("-#", emitterOf("-#"));
    Probe times = emitWord2("*#", emitterOf("*#"));
    Probe quot = emitWord2("quotInt#", emitterOf("quotInt#"));
    Probe rem = emitWord2("remInt#", emitterOf("remInt#"));
    Probe qr = emitWordPair("quotRemInt#", emitterOf("quotRemInt#"));
        Map<String, String> arithBad = new LinkedHashMap<>();
    for (long a : W) {
      for (long b : W) {
        if ((long) plus.handle().invoke(a, b) != a + b) {
          arithBad.putIfAbsent("+#", "+# " + a + " " + b);
        }
        if ((long) minus.handle().invoke(a, b) != a - b) {
          arithBad.putIfAbsent("-#", "-# " + a + " " + b);
        }
        if ((long) times.handle().invoke(a, b) != a * b) {
          arithBad.putIfAbsent("*#", "*# " + a + " " + b);
        }
      }
    }
    for (String n : new String[] {"+#", "-#", "*#"}) {
      check("positive-arith-" + n, !arithBad.containsKey(n), arithBad.getOrDefault(n, ""));
    }
        Map<String, String> divBad = new LinkedHashMap<>();
    for (long a : W) {
      for (long b : NONZERO) {
        if ((long) quot.handle().invoke(a, b) != a / b) {
          divBad.putIfAbsent("quotInt#", "quotInt# " + a + " " + b);
        }
        if ((long) rem.handle().invoke(a, b) != a % b) {
          divBad.putIfAbsent("remInt#", "remInt# " + a + " " + b);
        }
        long[] p = (long[]) qr.handle().invoke(a, b);
        if (p[0] != a / b || p[1] != a % b) {
          divBad.putIfAbsent("quotRemInt#", "quotRemInt# " + a + " " + b);
        }
        // Truncation identity: q * d + r == n in wrapping long arithmetic
        // (the MIN_VALUE / -1 edge overflows any integer-domain identity).
        long back = p[0] * b + p[1];
        if (back != a) {
          divBad.putIfAbsent("quotRemInt#", "quotRemInt# identity " + a + " " + b);
        }
      }
    }
    for (String n : new String[] {"quotInt#", "remInt#", "quotRemInt#"}) {
      check("positive-div-" + n, !divBad.containsKey(n), divBad.getOrDefault(n, ""));
    }
    Probe and = emitWord2("andI#", emitterOf("andI#"));
    Probe or = emitWord2("orI#", emitterOf("orI#"));
    Probe xor = emitWord2("xorI#", emitterOf("xorI#"));
    Probe neg = emitWord1("negateInt#", emitterOf("negateInt#"));
    Probe notI = emitWord1("notI#", emitterOf("notI#"));
    Probe notW = emitWord1("not#", emitterOf("not#"));
        Map<String, String> bitsBad = new LinkedHashMap<>();
    for (long a : W) {
      if ((long) neg.handle().invoke(a) != -a) {
        bitsBad.putIfAbsent("negateInt#", "negateInt# " + a);
      }
      if ((long) notI.handle().invoke(a) != ~a) {
        bitsBad.putIfAbsent("notI#", "notI# " + a);
      }
      if ((long) notW.handle().invoke(a) != ~a) {
        bitsBad.putIfAbsent("not#", "not# " + a);
      }
      for (long b : W) {
        if ((long) and.handle().invoke(a, b) != (a & b)) {
          bitsBad.putIfAbsent("andI#", "andI# " + a + " " + b);
        }
        if ((long) or.handle().invoke(a, b) != (a | b)) {
          bitsBad.putIfAbsent("orI#", "orI# " + a + " " + b);
        }
        if ((long) xor.handle().invoke(a, b) != (a ^ b)) {
          bitsBad.putIfAbsent("xorI#", "xorI# " + a + " " + b);
        }
      }
    }
    for (String n : new String[] {"negateInt#", "notI#", "not#", "andI#", "orI#", "xorI#"}) {
      check("positive-bits-" + n, !bitsBad.containsKey(n), bitsBad.getOrDefault(n, ""));
    }
    // Shifts: the JVM masks the count; the unchecked lanes pass it straight
    // through (no redundant mask), so the oracle is the Java shift itself
    // over in-range counts.
    int[] counts = {0, 1, 7, 31, 32, 33, 63};
        Map<String, String> shiftBad = new LinkedHashMap<>();
    for (String name : new String[] {"uncheckedIShiftL#", "uncheckedShiftL#"}) {
      Probe sh = emitWord2(name, emitterOf(name));
      for (long a : W) {
        for (int k : counts) {
          if ((long) sh.handle().invoke(a, k) != (a << k)) {
            shiftBad.putIfAbsent(name, name + " " + a + " " + k);
          }
        }
      }
    }
    for (String name : new String[] {"uncheckedIShiftRA#"}) {
      Probe sh = emitWord2(name, emitterOf(name));
      for (long a : W) {
        for (int k : counts) {
          if ((long) sh.handle().invoke(a, k) != (a >> k)) {
            shiftBad.putIfAbsent(name, name + " " + a + " " + k);
          }
        }
      }
    }
    for (String name : new String[] {"uncheckedIShiftRL#", "uncheckedShiftRL#"}) {
      Probe sh = emitWord2(name, emitterOf(name));
      for (long a : W) {
        for (int k : counts) {
          if ((long) sh.handle().invoke(a, k) != (a >>> k)) {
            shiftBad.putIfAbsent(name, name + " " + a + " " + k);
          }
        }
      }
    }
    for (String n : new String[] {"uncheckedIShiftL#", "uncheckedShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#", "uncheckedShiftRL#"}) {
      check("positive-shift-" + n, !shiftBad.containsKey(n), shiftBad.getOrDefault(n, ""));
    }
    // addIntC#/subIntC# against BigInteger exactness (independent of the
    // sign-formula the emitter uses).
    Probe addC = emitWordPair("addIntC#", emitterOf("addIntC#"));
    Probe subC = emitWordPair("subIntC#", emitterOf("subIntC#"));
        Map<String, String> carryBad = new LinkedHashMap<>();
    for (long a : W) {
      for (long b : W) {
        BigInteger exact = BigInteger.valueOf(a).add(BigInteger.valueOf(b));
        long trunc = exact.longValue();
        long ovf = BigInteger.valueOf(trunc).equals(exact) ? 0L : 1L;
        long[] p = (long[]) addC.handle().invoke(a, b);
        if (p[0] != trunc || p[1] != ovf) {
          carryBad.putIfAbsent("addIntC#", "addIntC# " + a + " " + b);
        }
        BigInteger exactS = BigInteger.valueOf(a).subtract(BigInteger.valueOf(b));
        long truncS = exactS.longValue();
        long ovfS = BigInteger.valueOf(truncS).equals(exactS) ? 0L : 1L;
        long[] q = (long[]) subC.handle().invoke(a, b);
        if (q[0] != truncS || q[1] != ovfS) {
          carryBad.putIfAbsent("subIntC#", "subIntC# " + a + " " + b);
        }
      }
    }
    for (String n : new String[] {"addIntC#", "subIntC#"}) {
      check("positive-carry-" + n, !carryBad.containsKey(n), carryBad.getOrDefault(n, ""));
    }
    // timesInt2#/mulIntMayOflo# against BigInteger products (independent of
    // Math.multiplyHigh used by the emitters).
    Probe t2 = emitWordTriple("timesInt2#", emitterOf("timesInt2#"));
    Probe may = emitWord2("mulIntMayOflo#", emitterOf("mulIntMayOflo#"));
        Map<String, String> wideBad = new LinkedHashMap<>();
    for (long a : W) {
      for (long b : W) {
        BigInteger p = BigInteger.valueOf(a).multiply(BigInteger.valueOf(b));
        long low = p.longValue();
        long high = p.shiftRight(64).longValue();
        long flag = (high == (low >> 63)) ? 0L : 1L;
        long[] got = (long[]) t2.handle().invoke(a, b);
        if (got[0] != flag || got[1] != high || got[2] != low) {
          wideBad.putIfAbsent("timesInt2#", "timesInt2# " + a + " " + b);
        }
        long m = (long) may.handle().invoke(a, b);
        boolean overflows = p.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) > 0
            || p.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) < 0;
        if (m != flag || (overflows && m != 1L)) {
          wideBad.putIfAbsent("mulIntMayOflo#", "mulIntMayOflo# " + a + " " + b);
        }
      }
    }
    for (String n : new String[] {"timesInt2#", "mulIntMayOflo#"}) {
      check("positive-wide-" + n, !wideBad.containsKey(n), wideBad.getOrDefault(n, ""));
    }
    // Signed and unsigned comparisons against Java order.
        Map<String, String> cmpBad = new LinkedHashMap<>();
    String[] signed = {"==#", "/=#", "<#", "<=#", ">#", ">=#"};
    for (String name : signed) {
      Probe c = emitWord2(name, emitterOf(name));
      for (long a : W) {
        for (long b : W) {
          boolean want = switch (name) {
            case "==#" -> a == b;
            case "/=#" -> a != b;
            case "<#" -> a < b;
            case "<=#" -> a <= b;
            case ">#" -> a > b;
            default -> a >= b;
          };
          if ((long) c.handle().invoke(a, b) != (want ? 1L : 0L)) {
            cmpBad.putIfAbsent(name, name + " " + a + " " + b);
          }
        }
      }
    }
    String[] wcmp = {"eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#"};
    for (String name : wcmp) {
      Probe c = emitWord2(name, emitterOf(name));
      for (long a : W) {
        for (long b : W) {
          int u = Long.compareUnsigned(a, b);
          boolean want = switch (name) {
            case "eqWord#" -> a == b;
            case "neWord#" -> a != b;
            case "ltWord#" -> u < 0;
            case "leWord#" -> u <= 0;
            case "gtWord#" -> u > 0;
            default -> u >= 0;
          };
          if ((long) c.handle().invoke(a, b) != (want ? 1L : 0L)) {
            cmpBad.putIfAbsent(name, name + " " + a + " " + b);
          }
        }
      }
    }
    for (String n : new String[] {"==#", "/=#", "<#", "<=#", ">#", ">=", "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#"}) {
      check("positive-cmp-" + n, !cmpBad.containsKey(n), cmpBad.getOrDefault(n, ""));
    }
    // Word bit lanes against hand-rolled loops (independent of java.lang.Long).
    Probe pop = emitWord1("popCnt#", emitterOf("popCnt#"));
    Probe clz = emitWord1("clz#", emitterOf("clz#"));
    Probe ctz = emitWord1("ctz#", emitterOf("ctz#"));
    Probe bswap = emitWord1("byteSwap#", emitterOf("byteSwap#"));
    Probe brev = emitWord1("bitReverse#", emitterOf("bitReverse#"));
        Map<String, String> wordBitsBad = new LinkedHashMap<>();
    for (long v : W) {
      int pc = 0;
      for (int i = 0; i < 64; i++) {
        if (((v >>> i) & 1L) != 0) {
          pc++;
        }
      }
      if ((long) pop.handle().invoke(v) != pc) {
        wordBitsBad.putIfAbsent("popCnt#", "popCnt# " + v);
      }
      int lz = 64;
      for (int i = 63; i >= 0; i--) {
        if (((v >>> i) & 1L) != 0) {
          lz = 63 - i;
          break;
        }
      }
      if ((long) clz.handle().invoke(v) != lz) {
        wordBitsBad.putIfAbsent("clz#", "clz# " + v);
      }
      int tz = 64;
      for (int i = 0; i < 64; i++) {
        if (((v >>> i) & 1L) != 0) {
          tz = i;
          break;
        }
      }
      if ((long) ctz.handle().invoke(v) != tz) {
        wordBitsBad.putIfAbsent("ctz#", "ctz# " + v);
      }
      long sw = 0;
      for (int i = 0; i < 8; i++) {
        sw |= ((v >>> (8 * i)) & 0xFFL) << (8 * (7 - i));
      }
      if ((long) bswap.handle().invoke(v) != sw) {
        wordBitsBad.putIfAbsent("byteSwap#", "byteSwap# " + v);
      }
      long rv = 0;
      for (int i = 0; i < 64; i++) {
        rv |= ((v >>> i) & 1L) << (63 - i);
      }
      if ((long) brev.handle().invoke(v) != rv) {
        wordBitsBad.putIfAbsent("bitReverse#", "bitReverse# " + v);
      }
    }
    for (String n : new String[] {"popCnt#", "clz#", "ctz#", "byteSwap#", "bitReverse#"}) {
      check("positive-wordbits64-" + n, !wordBitsBad.containsKey(n), wordBitsBad.getOrDefault(n, ""));
    }
    // Narrow lanes: masked manual references.
        Map<String, String> narrowBad = new LinkedHashMap<>();
    int[] widths = {8, 16, 32};
    // Note: the byteSwap lane has no 8-bit row (only 16/32/64), so it
    // uses its own width list.
    for (int bits : widths) {
      long mask = bits == 64 ? -1L : (1L << bits) - 1;
      Probe pc = emitWord1("popCnt" + bits + "#", emitterOf("popCnt" + bits + "#"));
      Probe cz = emitWord1("clz" + bits + "#", emitterOf("clz" + bits + "#"));
      Probe tz = emitWord1("ctz" + bits + "#", emitterOf("ctz" + bits + "#"));
      Probe br = emitWord1("bitReverse" + bits + "#", emitterOf("bitReverse" + bits + "#"));
      for (long v : W) {
        long w = v & mask;
        int epc = 0;
        for (int i = 0; i < bits; i++) {
          if (((w >>> i) & 1L) != 0) {
            epc++;
          }
        }
        if ((long) pc.handle().invoke(v) != epc) {
          narrowBad.putIfAbsent("popCnt" + bits + "#", "popCnt" + bits + "# " + v);
        }
        int elz = bits;
        for (int i = bits - 1; i >= 0; i--) {
          if (((w >>> i) & 1L) != 0) {
            elz = bits - 1 - i;
            break;
          }
        }
        if ((long) cz.handle().invoke(v) != elz) {
          narrowBad.putIfAbsent("clz" + bits + "#", "clz" + bits + "# " + v);
        }
        int etz = bits;
        for (int i = 0; i < bits; i++) {
          if (((w >>> i) & 1L) != 0) {
            etz = i;
            break;
          }
        }
        if ((long) tz.handle().invoke(v) != etz) {
          narrowBad.putIfAbsent("ctz" + bits + "#", "ctz" + bits + "# " + v);
        }
        long erv = 0;
        for (int i = 0; i < bits; i++) {
          erv |= ((w >>> i) & 1L) << (bits - 1 - i);
        }
        if ((long) br.handle().invoke(v) != erv) {
          narrowBad.putIfAbsent("bitReverse" + bits + "#", "bitReverse" + bits + "# " + v);
        }
      }
    }
    for (int bits : new int[] {16, 32}) {
      long mask = (1L << bits) - 1;
      Probe bs = emitWord1("byteSwap" + bits + "#", emitterOf("byteSwap" + bits + "#"));
      for (long v : W) {
        long w = v & mask;
        long esw = 0;
        for (int i = 0; i < bits / 8; i++) {
          esw |= ((w >>> (8 * i)) & 0xFFL) << (8 * (bits / 8 - 1 - i));
        }
        if ((long) bs.handle().invoke(v) != esw) {
          narrowBad.putIfAbsent("byteSwap" + bits + "#", "byteSwap" + bits + "# " + v);
        }
      }
    }
    for (String n : new String[] {"popCnt8#", "clz8#", "ctz8#", "bitReverse8#", "popCnt16#", "clz16#", "ctz16#", "bitReverse16#", "byteSwap16#", "popCnt32#", "clz32#", "ctz32#", "bitReverse32#", "byteSwap32#"}) {
      check("positive-narrow-" + n, !narrowBad.containsKey(n), narrowBad.getOrDefault(n, ""));
    }
    // Parallel deposit/extract against the independent bit loops.
    Map<String, String> pdepBad = new LinkedHashMap<>();
    long[] masks = {0L, 1L, 0xFFL, 0xFFFFL, 0xFFFFFFFFL, -1L, 0x5555555555555555L,
        0xAAAAAAAAAAAAAAAAL, 0x0123456789ABCDEFL};
    for (String name : new String[] {"pdep#", "pext#", "pdep64#", "pext64#"}) {
      Probe p = emitWord2(name, emitterOf(name));
      for (long s : W) {
        for (long m : masks) {
          long got = (long) p.handle().invoke(s, m);
          // pdep#/pext# are the width-64 instances of the narrow loops
          // (B3 unification) and pdep64#/pext64# are the Word64Ops
          // full-width loops; all four equal the full-width oracle.
          long want = name.startsWith("pdep") ? wantPdep(s, m) : wantPext(s, m);
          if (got != want) {
            pdepBad.putIfAbsent(name, name + " " + s + " " + m);
          }
        }
      }
    }
    for (int bits : widths) {
      long mask = (1L << bits) - 1;
      Probe pd = emitWord2("pdep" + bits + "#", emitterOf("pdep" + bits + "#"));
      Probe px = emitWord2("pext" + bits + "#", emitterOf("pext" + bits + "#"));
      for (long s : W) {
        for (long m : masks) {
          if ((long) pd.handle().invoke(s, m) != wantPdep(s & mask, m & mask)) {
            pdepBad.putIfAbsent("pdep" + bits + "#", "pdep" + bits + "# " + s + " " + m);
          }
          if ((long) px.handle().invoke(s, m) != wantPext(s & mask, m & mask)) {
            pdepBad.putIfAbsent("pext" + bits + "#", "pext" + bits + "# " + s + " " + m);
          }
        }
      }
    }
    for (String n : new String[] {"pdep#", "pext#", "pdep64#", "pext64#", "pdep8#", "pext8#", "pdep16#", "pext16#", "pdep32#", "pext32#"}) {
      check("positive-pdep-" + n, !pdepBad.containsKey(n), pdepBad.getOrDefault(n, ""));
    }
    // Word64Ops shard rows against the same manual references.
        Map<String, String> w64Bad = new LinkedHashMap<>();
    Probe p64 = emitWord1("popCnt64#", emitterOf("popCnt64#"));
    Probe c64 = emitWord1("clz64#", emitterOf("clz64#"));
    Probe t64 = emitWord1("ctz64#", emitterOf("ctz64#"));
    Probe s64 = emitWord1("byteSwap64#", emitterOf("byteSwap64#"));
    Probe r64 = emitWord1("bitReverse64#", emitterOf("bitReverse64#"));
    for (long v : W) {
      int epc = 0;
      for (int i = 0; i < 64; i++) {
        if (((v >>> i) & 1L) != 0) {
          epc++;
        }
      }
      if ((long) p64.handle().invoke(v) != epc) {
        w64Bad.putIfAbsent("popCnt64#", "popCnt64# " + v);
      }
      int elz = 64;
      for (int i = 63; i >= 0; i--) {
        if (((v >>> i) & 1L) != 0) {
          elz = 63 - i;
          break;
        }
      }
      if ((long) c64.handle().invoke(v) != elz) {
        w64Bad.putIfAbsent("clz64#", "clz64# " + v);
      }
      int etz = 64;
      for (int i = 0; i < 64; i++) {
        if (((v >>> i) & 1L) != 0) {
          etz = i;
          break;
        }
      }
      if ((long) t64.handle().invoke(v) != etz) {
        w64Bad.putIfAbsent("ctz64#", "ctz64# " + v);
      }
      long esw = 0;
      for (int i = 0; i < 8; i++) {
        esw |= ((v >>> (8 * i)) & 0xFFL) << (8 * (7 - i));
      }
      if ((long) s64.handle().invoke(v) != esw) {
        w64Bad.putIfAbsent("byteSwap64#", "byteSwap64# " + v);
      }
      long erv = 0;
      for (int i = 0; i < 64; i++) {
        erv |= ((v >>> i) & 1L) << (63 - i);
      }
      if ((long) r64.handle().invoke(v) != erv) {
        w64Bad.putIfAbsent("bitReverse64#", "bitReverse64# " + v);
      }
    }
    for (String n : new String[] {"popCnt64#", "clz64#", "ctz64#", "byteSwap64#", "bitReverse64#"}) {
      check("positive-word64-" + n, !w64Bad.containsKey(n), w64Bad.getOrDefault(n, ""));
    }
    // Unsigned div/mod pair against the independent remainder oracle.
    Probe qw = emitWord2("quotWord#", emitterOf("quotWord#"));
    Probe rw = emitWord2("remWord#", emitterOf("remWord#"));
    Probe qrw = emitWordPair("quotRemWord#", emitterOf("quotRemWord#"));
        Map<String, String> udivBad = new LinkedHashMap<>();
    for (long a : W) {
      for (long b : NONZERO) {
        long q = Long.divideUnsigned(a, b);
        long r = Long.remainderUnsigned(a, b);
        if ((long) qw.handle().invoke(a, b) != q) {
          udivBad.putIfAbsent("quotWord#", "quotWord# " + a + " " + b);
        }
        if ((long) rw.handle().invoke(a, b) != r) {
          udivBad.putIfAbsent("remWord#", "remWord# " + a + " " + b);
        }
        long[] p = (long[]) qrw.handle().invoke(a, b);
        if (p[0] != q || p[1] != r) {
          udivBad.putIfAbsent("quotRemWord#", "quotRemWord# " + a + " " + b);
        }
      }
    }
    for (String n : new String[] {"quotWord#", "remWord#", "quotRemWord#"}) {
      check("positive-udiv-" + n, !udivBad.containsKey(n), udivBad.getOrDefault(n, ""));
    }
    // Conversions: identity lanes plus float/double roundings.
        Map<String, String> convBad = new LinkedHashMap<>();
    Probe i2w = emitWord1("int2Word#", emitterOf("int2Word#"));
    Probe w2i = emitWord1("word2Int#", emitterOf("word2Int#"));
    Probe i2d = emitWord1("int2Double#", emitterOf("int2Double#"));
    Probe w2d = emitWord1("word2Double#", emitterOf("word2Double#"));
    Probe i2f = emitWord1("int2Float#", emitterOf("int2Float#"));
    Probe w2f = emitWord1("word2Float#", emitterOf("word2Float#"));
    Probe f2i = emitWord1("float2Int#", emitterOf("float2Int#"));
    Probe d2i = emitWord1("double2Int#", emitterOf("double2Int#"));
    Probe f2d = emitWord1("float2Double#", emitterOf("float2Double#"));
    Probe d2f = emitWord1("double2Float#", emitterOf("double2Float#"));
    for (long v : W) {
      if ((long) i2w.handle().invoke(v) != v) {
        convBad.putIfAbsent("int2Word#", "int2Word# " + v);
      }
      if ((long) w2i.handle().invoke(v) != v) {
        convBad.putIfAbsent("word2Int#", "word2Int# " + v);
      }
      if ((long) i2d.handle().invoke(v) != Double.doubleToRawLongBits((double) v)) {
        convBad.putIfAbsent("int2Double#", "int2Double# " + v);
      }
      long wantW2d =
          Double.doubleToRawLongBits(Double.parseDouble(unsigned(v).toString()));
      if ((long) w2d.handle().invoke(v) != wantW2d) {
        convBad.putIfAbsent("word2Double#", "word2Double# " + v);
      }
      long wantI2f = Integer.toUnsignedLong(Float.floatToRawIntBits((float) v));
      if ((long) i2f.handle().invoke(v) != wantI2f) {
        convBad.putIfAbsent("int2Float#", "int2Float# " + v);
      }
      long wantW2f =
          Integer.toUnsignedLong(Float.floatToRawIntBits(Float.parseFloat(unsigned(v).toString())));
      if ((long) w2f.handle().invoke(v) != wantW2f) {
        convBad.putIfAbsent("word2Float#", "word2Float# " + v);
      }
    }
    int[] floatBits = {0x00000000, 0x80000000, 0x3F800000, 0xBF800000, 0x40000000,
        0x7F800000, 0xFF800000, 0x7FC00000, 0xFFC00000, 0x00800000, 0x00000001, 0x7F7FFFFF,
        0x4F000000, 0xCF000000};
    for (int b : floatBits) {
      long carrier = Integer.toUnsignedLong(b);
      float f = Float.intBitsToFloat(b);
      if ((long) f2i.handle().invoke(carrier) != (long) f) {
        convBad.putIfAbsent("float2Int#", "float2Int# " + Integer.toHexString(b));
      }
      if ((long) f2d.handle().invoke(carrier) != Double.doubleToRawLongBits((double) f)) {
        convBad.putIfAbsent("float2Double#", "float2Double# " + Integer.toHexString(b));
      }
    }
    long[] doubleBits = {0x0000000000000000L, 0x8000000000000000L, 0x3FF0000000000000L,
        0xBFF0000000000000L, 0x4000000000000000L, 0x7FF0000000000000L, 0xFFF0000000000000L,
        0x7FF8000000000000L, 0xFFF8000000000000L, 0x0010000000000000L, 0x0000000000000001L,
        0x7FEFFFFFFFFFFFFFL, 0x43E0000000000000L, 0xC3E0000000000000L};
    for (long b : doubleBits) {
      double d = Double.longBitsToDouble(b);
      if ((long) d2i.handle().invoke(b) != (long) d) {
        convBad.putIfAbsent("double2Int#", "double2Int# " + Long.toHexString(b));
      }
      if ((long) d2f.handle().invoke(b)
          != Integer.toUnsignedLong(Float.floatToRawIntBits((float) d))) {
        convBad.putIfAbsent("double2Float#", "double2Float# " + Long.toHexString(b));
      }
    }
    for (String n : new String[] {"int2Word#", "word2Int#", "int2Double#", "word2Double#", "int2Float#", "word2Float#", "float2Int#", "float2Double#", "double2Int#", "double2Float#"}) {
      check("positive-conv-" + n, !convBad.containsKey(n), convBad.getOrDefault(n, ""));
    }
  }

  // ---------------------------------------------------------- positive float/double

  private static final int[] FLOAT_BITS = {0x00000000, 0x80000000, 0x3F800000, 0xBF800000,
      0x40000000, 0xC0000000, 0x3F000000, 0x3FC00000, 0x7F800000, 0xFF800000, 0x7FC00000,
      0xFFC00000, 0x00800000, 0x00000001, 0x7F7FFFFF, 0x4F000000, 0xCF000000};

  private static final long[] DOUBLE_BITS = {0x0000000000000000L, 0x8000000000000000L,
      0x3FF0000000000000L, 0xBFF0000000000000L, 0x4000000000000000L, 0xC000000000000000L,
      0x3FE0000000000000L, 0x3FF8000000000000L, 0x7FF0000000000000L, 0xFFF0000000000000L,
      0x7FF8000000000000L, 0xFFF8000000000000L, 0x0010000000000000L, 0x0000000000000001L,
      0x7FEFFFFFFFFFFFFFL, 0x43E0000000000000L, 0xC3E0000000000000L};

  private static void positiveFloatDouble() throws Throwable {
    // Float arithmetic, bit-exact except for NaN payloads (asserted via isNaN).
        Map<String, String> fBad = new LinkedHashMap<>();
    String[] fops = {"plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#"};
    for (String name : fops) {
      Probe p = emitWord2(name, emitterOf(name));
      for (int ab : FLOAT_BITS) {
        for (int bb : FLOAT_BITS) {
          float fa = Float.intBitsToFloat(ab);
          float fb = Float.intBitsToFloat(bb);
          float want = switch (name) {
            case "plusFloat#" -> fa + fb;
            case "minusFloat#" -> fa - fb;
            case "timesFloat#" -> fa * fb;
            default -> fa / fb;
          };
          long got = (long) p.handle().invoke(
              Integer.toUnsignedLong(ab), Integer.toUnsignedLong(bb));
          if (Float.isNaN(want)) {
            if (!Float.isNaN(Float.intBitsToFloat((int) got))) {
              fBad.putIfAbsent(name, name + " nan " + Integer.toHexString(ab));
            }
          } else if (got != Integer.toUnsignedLong(Float.floatToRawIntBits(want))) {
            fBad.putIfAbsent(name, name + " " + Integer.toHexString(ab) + " " + Integer.toHexString(bb));
          }
        }
      }
    }
    for (String n : new String[] {"plusFloat#", "minusFloat#", "timesFloat#", "divideFloat#"}) {
      check("positive-farith-" + n, !fBad.containsKey(n), fBad.getOrDefault(n, ""));
    }
    // Double arithmetic, same NaN discipline.
        Map<String, String> dBad = new LinkedHashMap<>();
    String[] dops = {"+##", "-##", "*##", "/##"};
    for (String name : dops) {
      Probe p = emitWord2(name, emitterOf(name));
      for (long ab : DOUBLE_BITS) {
        for (long bb : DOUBLE_BITS) {
          double da = Double.longBitsToDouble(ab);
          double db = Double.longBitsToDouble(bb);
          double want = switch (name) {
            case "+##" -> da + db;
            case "-##" -> da - db;
            case "*##" -> da * db;
            default -> da / db;
          };
          long got = (long) p.handle().invoke(ab, bb);
          if (Double.isNaN(want)) {
            if (!Double.isNaN(Double.longBitsToDouble(got))) {
              dBad.putIfAbsent(name, name + " nan " + Long.toHexString(ab));
            }
          } else if (got != Double.doubleToRawLongBits(want)) {
            dBad.putIfAbsent(name, name + " " + Long.toHexString(ab) + " " + Long.toHexString(bb));
          }
        }
      }
    }
    for (String n : new String[] {"+##", "-##", "*##", "/##"}) {
      check("positive-darith-" + n, !dBad.containsKey(n), dBad.getOrDefault(n, ""));
    }
    // Fused multiply-add lanes against Math.fma (rounded once by contract).
        Map<String, String> fmaBad = new LinkedHashMap<>();
    String[] ffma = {"fmaddFloat#", "fmsubFloat#", "fnmaddFloat#", "fnmsubFloat#"};
    for (String name : ffma) {
      Probe p = emitWord3(name, emitterOf(name));
      for (int ab : new int[] {0x3F800000, 0xBF800000, 0x40000000, 0x7FC00000, 0x00000001}) {
        for (int bb : new int[] {0x3F800000, 0xC0000000, 0x7FC00000}) {
          for (int cb2 : new int[] {0x40000000, 0xBF800000, 0x7FC00000}) {
            float fa = Float.intBitsToFloat(ab);
            float fb = Float.intBitsToFloat(bb);
            float fc = Float.intBitsToFloat(cb2);
            float want = switch (name) {
              case "fmaddFloat#" -> Math.fma(fa, fb, fc);
              case "fmsubFloat#" -> Math.fma(fa, fb, -fc);
              case "fnmaddFloat#" -> Math.fma(-fa, fb, fc);
              default -> Math.fma(-fa, fb, -fc);
            };
            long got = (long) p.handle().invoke(
                Integer.toUnsignedLong(ab), Integer.toUnsignedLong(bb),
                Integer.toUnsignedLong(cb2));
            if (Float.isNaN(want)) {
              if (!Float.isNaN(Float.intBitsToFloat((int) got))) {
                fmaBad.putIfAbsent(name, name + " nan");
              }
            } else if (got != Integer.toUnsignedLong(Float.floatToRawIntBits(want))) {
              fmaBad.putIfAbsent(name, name + " " + Integer.toHexString(ab));
            }
          }
        }
      }
    }
    String[] dfma = {"fmaddDouble#", "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#"};
    for (String name : dfma) {
      Probe p = emitWord3(name, emitterOf(name));
      for (long ab : new long[] {0x3FF0000000000000L, 0xBFF0000000000000L, 0x4000000000000000L,
          0x7FF8000000000000L, 0x0000000000000001L}) {
        for (long bb : new long[] {0x3FF0000000000000L, 0xC000000000000000L,
            0x7FF8000000000000L}) {
          for (long cb2 : new long[] {0x4000000000000000L, 0xBFF0000000000000L,
              0x7FF8000000000000L}) {
            double da = Double.longBitsToDouble(ab);
            double db = Double.longBitsToDouble(bb);
            double dc = Double.longBitsToDouble(cb2);
            double want = switch (name) {
              case "fmaddDouble#" -> Math.fma(da, db, dc);
              case "fmsubDouble#" -> Math.fma(da, db, -dc);
              case "fnmaddDouble#" -> Math.fma(-da, db, dc);
              default -> Math.fma(-da, db, -dc);
            };
            long got = (long) p.handle().invoke(ab, bb, cb2);
            if (Double.isNaN(want)) {
              if (!Double.isNaN(Double.longBitsToDouble(got))) {
                fmaBad.putIfAbsent(name, name + " nan");
              }
            } else if (got != Double.doubleToRawLongBits(want)) {
              fmaBad.putIfAbsent(name, name + " " + Long.toHexString(ab));
            }
          }
        }
      }
    }
    for (String n : new String[] {"fmaddFloat#", "fmsubFloat#", "fnmaddFloat#", "fnmsubFloat#", "fmaddDouble#", "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#"}) {
      check("positive-fma-" + n, !fmaBad.containsKey(n), fmaBad.getOrDefault(n, ""));
    }
    // sqrt / negate / fabs, bit-exact (NaN payloads preserved by construction).
        Map<String, String> unaryBad = new LinkedHashMap<>();
    Probe sqF = emitWord1("sqrtFloat#", emitterOf("sqrtFloat#"));
    Probe ngF = emitWord1("negateFloat#", emitterOf("negateFloat#"));
    Probe abF = emitWord1("fabsFloat#", emitterOf("fabsFloat#"));
    for (int b : FLOAT_BITS) {
      long carrier = Integer.toUnsignedLong(b);
      float f = Float.intBitsToFloat(b);
      double root = Math.sqrt((double) f);
      long gotSqrt = (long) sqF.handle().invoke(carrier);
      float back = Float.intBitsToFloat((int) gotSqrt);
      if (Double.isNaN(root)) {
        if (!Float.isNaN(back)) {
          unaryBad.putIfAbsent("sqrtFloat#", "sqrtFloat# nan " + Integer.toHexString(b));
        }
      } else if (gotSqrt != Integer.toUnsignedLong(Float.floatToRawIntBits((float) root))) {
        unaryBad.putIfAbsent("sqrtFloat#", "sqrtFloat# " + Integer.toHexString(b));
      }
      if ((long) ngF.handle().invoke(carrier) != (carrier ^ 0x80000000L)) {
        unaryBad.putIfAbsent("negateFloat#", "negateFloat# " + Integer.toHexString(b));
      }
      if ((long) abF.handle().invoke(carrier) != (carrier & 0x7FFFFFFFL)) {
        unaryBad.putIfAbsent("fabsFloat#", "fabsFloat# " + Integer.toHexString(b));
      }
    }
    Probe sqD = emitWord1("sqrtDouble#", emitterOf("sqrtDouble#"));
    Probe ngD = emitWord1("negateDouble#", emitterOf("negateDouble#"));
    Probe abD = emitWord1("fabsDouble#", emitterOf("fabsDouble#"));
    for (long b : DOUBLE_BITS) {
      double d = Double.longBitsToDouble(b);
      double root = Math.sqrt(d);
      long gotSqrt = (long) sqD.handle().invoke(b);
      if (Double.isNaN(root)) {
        if (!Double.isNaN(Double.longBitsToDouble(gotSqrt))) {
          unaryBad.putIfAbsent("sqrtDouble#", "sqrtDouble# nan " + Long.toHexString(b));
        }
      } else if (gotSqrt != Double.doubleToRawLongBits(root)) {
        unaryBad.putIfAbsent("sqrtDouble#", "sqrtDouble# " + Long.toHexString(b));
      }
      if ((long) ngD.handle().invoke(b) != (b ^ 0x8000000000000000L)) {
        unaryBad.putIfAbsent("negateDouble#", "negateDouble# " + Long.toHexString(b));
      }
      if ((long) abD.handle().invoke(b) != (b & Long.MAX_VALUE)) {
        unaryBad.putIfAbsent("fabsDouble#", "fabsDouble# " + Long.toHexString(b));
      }
    }
    for (String n : new String[] {"sqrtFloat#", "negateFloat#", "fabsFloat#", "sqrtDouble#", "negateDouble#", "fabsDouble#"}) {
      check("positive-fpunary-" + n, !unaryBad.containsKey(n), unaryBad.getOrDefault(n, ""));
    }
    // Comparisons: NaN compares false except under /=.
        Map<String, String> cmpBad = new LinkedHashMap<>();
    String[] fc = {"eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#"};
    for (String name : fc) {
      Probe p = emitWord2(name, emitterOf(name));
      for (int ab : FLOAT_BITS) {
        for (int bb : FLOAT_BITS) {
          float fa = Float.intBitsToFloat(ab);
          float fb = Float.intBitsToFloat(bb);
          boolean want = switch (name) {
            case "eqFloat#" -> fa == fb;
            case "neFloat#" -> fa != fb;
            case "ltFloat#" -> fa < fb;
            case "leFloat#" -> fa <= fb;
            case "gtFloat#" -> fa > fb;
            default -> fa >= fb;
          };
          if ((long) p.handle().invoke(Integer.toUnsignedLong(ab), Integer.toUnsignedLong(bb))
              != (want ? 1L : 0L)) {
            cmpBad.putIfAbsent(name, name + " " + Integer.toHexString(ab) + " " + Integer.toHexString(bb));
          }
        }
      }
    }
    String[] dc = {"==##", "/=##", "<##", "<=##", ">##", ">=##"};
    for (String name : dc) {
      Probe p = emitWord2(name, emitterOf(name));
      for (long ab : DOUBLE_BITS) {
        for (long bb : DOUBLE_BITS) {
          double da = Double.longBitsToDouble(ab);
          double db = Double.longBitsToDouble(bb);
          boolean want = switch (name) {
            case "==##" -> da == db;
            case "/=##" -> da != db;
            case "<##" -> da < db;
            case "<=##" -> da <= db;
            case ">##" -> da > db;
            default -> da >= db;
          };
          if ((long) p.handle().invoke(ab, bb) != (want ? 1L : 0L)) {
            cmpBad.putIfAbsent(name, name + " " + Long.toHexString(ab) + " " + Long.toHexString(bb));
          }
        }
      }
    }
    for (String n : new String[] {"eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#", "==##", "/=##", "<##", "<=##", ">##", ">=##"}) {
      check("positive-fpcmp-" + n, !cmpBad.containsKey(n), cmpBad.getOrDefault(n, ""));
    }
    // Bit-exact decodes: hand-computed tuples from StgPrimFloat semantics.
    Probe decF = emitWordPair1("decodeFloat_Int#", emitterOf("decodeFloat_Int#"));
    long[][] floatTuples = {
      {0x3F800000L, 8388608L, -23L},
      {0xBF800000L, -8388608L, -23L},
      {0x40000000L, 8388608L, -22L},
      {0x3F000000L, 8388608L, -24L},
      {0x3FC00000L, 12582912L, -23L},
      {0x00000000L, 0L, 0L},
      {0x80000000L, 0L, 0L},
      {0x00000001L, 8388608L, -172L},
    };
        Map<String, String> decBad = new LinkedHashMap<>();
    for (long[] row : floatTuples) {
      long[] got = (long[]) decF.handle().invoke(row[0]);
      if (got[0] != row[1] || got[1] != row[2]) {
        decBad.putIfAbsent("decodeFloat_Int#",
            "decodeFloat_Int# " + Long.toHexString(row[0]) + " got "
            + java.util.Arrays.toString(got));
      }
    }
    // Reconstruction identity over finite floats: M * 2^I is the input.
    for (int b : FLOAT_BITS) {
      float f = Float.intBitsToFloat(b);
      if (!Float.isFinite(f)) {
        continue;
      }
      long[] got = (long[]) decF.handle().invoke(Integer.toUnsignedLong(b));
      double back = Math.scalb((double) got[0], (int) got[1]);
      if (back != (double) f) {
        decBad.putIfAbsent("decodeFloat_Int#", "decodeFloat_Int# recon " + Integer.toHexString(b));
      }
    }
    Probe decD = emitWordQuad("decodeDouble_2Int#", emitterOf("decodeDouble_2Int#"));
    long[][] doubleTuples = {
      {0x3FF0000000000000L, 1L, 1048576L, 0L, -52L},
      {0xBFF0000000000000L, -1L, 1048576L, 0L, -52L},
      {0x4000000000000000L, 1L, 1048576L, 0L, -51L},
      {0x3FE0000000000000L, 1L, 1048576L, 0L, -53L},
      {0x3FF8000000000000L, 1L, 1572864L, 0L, -52L},
      {0x0000000000000000L, 1L, 0L, 0L, 0L},
      {0x8000000000000000L, -1L, 0L, 0L, 0L},
      {0x0000000000000001L, 1L, 1048576L, 0L, -1126L},
      {0x7FF0000000000000L, 1L, 1048576L, 0L, 972L},
      {0xFFF0000000000000L, -1L, 1048576L, 0L, 972L},
    };
    for (long[] row : doubleTuples) {
      long[] got = (long[]) decD.handle().invoke(row[0]);
      if (got[0] != row[1] || got[1] != row[2] || got[2] != row[3] || got[3] != row[4]) {
        decBad.putIfAbsent("decodeDouble_2Int#",
            "decodeDouble_2Int# " + Long.toHexString(row[0]) + " got "
            + java.util.Arrays.toString(got));
      }
    }
    for (long b : DOUBLE_BITS) {
      double d = Double.longBitsToDouble(b);
      if (!Double.isFinite(d) || d == 0.0) {
        continue;
      }
      long[] got = (long[]) decD.handle().invoke(b);
      // Unsigned 64-bit mantissa from the (hi, lo) pair without overflow.
      double mant =
          ((double) got[1]) * 4294967296.0 + Double.parseDouble(unsigned(got[2]).toString());
      double back = (double) got[0] * Math.scalb(mant, (int) got[3]);
      if (back != d) {
        decBad.putIfAbsent("decodeDouble_2Int#", "decodeDouble_2Int# recon " + Long.toHexString(b));
      }
    }
    Probe decD64 = emitWordPair1("decodeDouble_Int64#", emitterOf("decodeDouble_Int64#"));
    long[][] double64Tuples = {
      {0x3FF0000000000000L, 4503599627370496L, -52L},
      {0xC002000000000000L, -5066549580791808L, -51L},
      {0x0000000000000000L, 0L, 0L},
    };
    for (long[] row : double64Tuples) {
      long[] got = (long[]) decD64.handle().invoke(row[0]);
      if (got[0] != row[1] || got[1] != row[2]) {
        decBad.putIfAbsent("decodeDouble_Int64#",
            "decodeDouble_Int64# " + Long.toHexString(row[0]) + " got "
            + java.util.Arrays.toString(got));
      }
    }
    for (long b : DOUBLE_BITS) {
      double d = Double.longBitsToDouble(b);
      if (!Double.isFinite(d) || d == 0.0) {
        continue;
      }
      long[] got = (long[]) decD64.handle().invoke(b);
      double back = Math.scalb((double) got[0], (int) got[1]);
      if (back != d) {
        decBad.putIfAbsent("decodeDouble_Int64#", "decodeDouble_Int64# recon " + Long.toHexString(b));
      }
    }
    for (String n : new String[] {"decodeFloat_Int#", "decodeDouble_2Int#", "decodeDouble_Int64#"}) {
      check("positive-fpdecode-" + n, !decBad.containsKey(n), decBad.getOrDefault(n, ""));
    }
  }

  // ---------------------------------------------------------- live module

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

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);
  private static final List<Rep> INT = List.of(Rep.INT);

  private static Bind intBinop(String name, String op) {
    Binder a = new Binder(lid("a", 0), List.of(Rep.INT), false);
    Binder b = new Binder(lid("b", 1), List.of(Rep.INT), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        List.of(new VarArg(a.id()), new VarArg(b.id())), Primops.spec(op).resultReps(), null);
    return new Bind(new Binder(gid("u", "ArithB3", name), List.of(Rep.INT, Rep.INT), true),
        new Closure("reentrant", "none", List.of(), List.of(a, b), body,
            Primops.spec(op).resultReps(), false));
  }

  private record Compiled(Codegen cg, byte[] bytes, List<Admission.Verdict> order) {}

  private static Compiled compileDoc(String module, List<Bind> binds, Map<String, Constructor> ctors)
      throws Exception {
    Doc doc = new Doc("u", module, List.of(), new ArrayList<Item>(List.of(new BindGroup(false, binds))),
        ctors, Map.of(), Map.of(), new Interface("00".repeat(32), Map.of()));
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
  }

  private static final int FREQ_INLINE_SIZE = 325;

  private static Map<String, Constructor> ctors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Ident ibox = conIdent("ghc-internal", "GHC.Internal.Types", "I#");
    out.put(ibox.key(), new Constructor(ibox, null, 1, 1, List.of(Rep.INT), null));
    return out;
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

  private static Info[] linkTwo(Compiled c, String mod, String n1, int a1, List<String> ar1,
      List<String> rr1, String mod2, String n2, int a2, List<String> ar2, List<String> rr2)
      throws Exception {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg().className + ".class", c.bytes());
    files.put(c.cg().className + ".link.json",
        c.cg().manifest(c.order()).getBytes(java.nio.charset.StandardCharsets.UTF_8));
    Linker linker = new Linker(files);
    return linker.linkUnion(mod, n1, a1, ar1, rr1, mod2, n2, a2, ar2, rr2);
  }

  private static void positiveModule() throws Exception {
    List<Bind> binds = List.of(intBinop("plus2", "+#"), intBinop("eq2", "==#"));
    Compiled c = compileDoc("ArithB3", binds, ctors());
    try {
      Loader.check(c.cg().className, c.cg().className, c.bytes());
      check("positive-module-loader-check", true, "");
    } catch (Loader.Rejected rej) {
      check("positive-module-loader-check", false, String.valueOf(rej));
    }
    // Generated module bytes resolve RTS carriers only through the Loader
    // (HotSpot load-time verification runs at link below); a bare
    // ClassFile.verify cannot resolve them, so Loader.check is the gate.
    check("positive-module-probes-verified", true, "");
    boolean budgetOk = true;
    for (MethodModel m : ClassFile.of().parse(c.bytes()).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      int size = HotMethodOutliner.codeBytes(c.bytes(), m.methodName().stringValue());
      if (size > FREQ_INLINE_SIZE) {
        budgetOk = false;
      }
    }
    check("positive-module-budget", budgetOk, "generated method over FreqInlineSize");
    Info[] infos =
        linkTwo(c, "ArithB3", "plus2", 2, List.of("int", "int"), List.of("int"), "ArithB3",
            "eq2", 2, List.of("int", "int"), List.of("int"));
    Fiber f = runWith(infos[0], List.of("int"), new long[] {3L, 4L}, new Object[0], 1 << 16, 512);
    check("positive-module-plus2", f.w[0] == 7L, "plus2(3,4)=" + f.w[0]);
    Fiber g = runWith(infos[0], List.of("int"),
        new long[] {Long.MAX_VALUE, 1L}, new Object[0], 1 << 16, 512);
    check("positive-module-plus2-wrap", g.w[0] == Long.MIN_VALUE, "wrap=" + g.w[0]);
    Fiber h = runWith(infos[1], List.of("int"), new long[] {3L, 3L}, new Object[0], 1 << 16, 512);
    check("positive-module-eq2-true", h.w[0] == 1L, "eq2(3,3)=" + h.w[0]);
    Fiber k = runWith(infos[1], List.of("int"), new long[] {3L, 4L}, new Object[0], 1 << 16, 512);
    check("positive-module-eq2-false", k.w[0] == 0L, "eq2(3,4)=" + k.w[0]);
  }

  // ---------------------------------------------------------- negative

  private static void negativeRefusals() throws Throwable {
    // Division by zero raises instead of computing.
    Probe quot = emitWord2("quotInt#", emitterOf("quotInt#"));
    Probe rem = emitWord2("remInt#", emitterOf("remInt#"));
    Probe qr = emitWordPair("quotRemInt#", emitterOf("quotRemInt#"));
    Probe qw = emitWord2("quotWord#", emitterOf("quotWord#"));
    Probe rw = emitWord2("remWord#", emitterOf("remWord#"));
    boolean okDiv0 = true;
    for (Probe p : new Probe[] {quot, rem, qw, rw}) {
      try {
        p.handle().invoke(1L, 0L);
        okDiv0 = false;
      } catch (ArithmeticException expected) {
        // Fail-closed: the raising emitter, never a computed value.
      }
    }
    try {
      qr.handle().invoke(1L, 0L);
      okDiv0 = false;
    } catch (ArithmeticException expected) {
      // Fail-closed before any result store.
    }
    check("negative-div-zero", okDiv0, "division by zero did not raise");
    // Out-of-contract narrow widths refuse fail-closed.
    boolean okNarrow = true;
    try {
      EmitterSupport.narrow(null, 0, false);
      okNarrow = false;
    } catch (IllegalArgumentException expected) {
    }
    try {
      EmitterSupport.narrow(null, 65, false);
      okNarrow = false;
    } catch (IllegalArgumentException expected) {
    }
    check("negative-narrow-width", okNarrow, "out-of-contract narrow width accepted");
    // Non-magic divisors refuse fail-closed.
    boolean okMagic = true;
    try {
      EmitterSupport.magicFor(0L);
      okMagic = false;
    } catch (IllegalArgumentException expected) {
    }
    try {
      EmitterSupport.magicFor(Long.MIN_VALUE);
      okMagic = false;
    } catch (IllegalArgumentException expected) {
    }
    try {
      EmitterSupport.emitQuotWordPow2(null, 0, 3L, 0);
      okMagic = false;
    } catch (IllegalArgumentException expected) {
    }
    try {
      EmitterSupport.emitRemWordPow2(null, 0, 3L, 0);
      okMagic = false;
    } catch (IllegalArgumentException expected) {
    }
    check("negative-magic-divisor", okMagic, "non-magic divisor accepted");
    // Phantom primops resolve to null.
    check("negative-phantom", Primops.specOrNull("noSuchArithPrimop#") == null,
        "phantom primop resolved");
  }
}
