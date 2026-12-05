// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import java.io.InputStream;
import java.lang.classfile.ClassFile;
import java.lang.classfile.ClassModel;
import java.lang.classfile.CodeBuilder;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.TypeKind;
import java.lang.classfile.instruction.LookupSwitchInstruction;
import java.lang.classfile.instruction.TableSwitchInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.lang.reflect.Modifier;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Consumer;

/**
 * B3 (perf-compiler-codegen-support-b3): hot-path optimization slice for the
 * seven owned compiler codegen support/primop files.
 *
 * <p>Seven general-purpose allocation/lookup removals (keyed only on lane
 * shape, relation identity, and compile-time width/arity; zero benchmark,
 * symbol, module, or constant recognition; zero new flags):
 *
 * <ul>
 *   <li>{@code CodegenCtx}: the over-budget refusal (owner rendering plus
 *   {@link Codegen.Failure} build) is outlined into a cold private helper
 *   (see Note [B3 Outlined Context Refusal]); the hot default method keeps
 *   one constant int compare.
 *   <li>{@code EmitterSupport}: the unsigned {@code narrow} mask becomes one
 *   hoisted 65-entry table with an indexed load, and the int/float
 *   small-constant pushes become indexed switches (tableswitch/
 *   lookupswitch) instead of linear {@code ==} chains (see Note [B3 Hoisted
 *   Narrow Masks and Indexed Small-Constant Pushes]); the long-lane pushes
 *   keep their two-pattern chains (Java switches reject {@code long}).
 *   <li>{@code CompareFamily}: the six relation rows move from
 *   {@code List.of} plus an iterator loop to a plain array with an indexed
 *   loop, and gain a static {@code compareEmitters} accessor (see Note [B3
 *   Indexed Compare Rows]).
 *   <li>{@code CharFamily}: the six relation rows move from a per-row
 *   call-site chain to a row array with an indexed loop (see Note [B3
 *   Indexed Char Rows]).
 *   <li>{@code IntFamily}/{@code WordArithmeticFamily}: the empty
 *   registries become shared statics (the ArrayFamily precedent) instead of
 *   a fresh {@code Map.of}/{@code Set.of} per query; {@code IntFamily}
 *   re-exports the shared compare map without a throwaway instantiation
 *   and pre-sizes its 30-row build map.
 *   <li>{@code PrimopFamilySpi}: frozen SPI with no hot path by design
 *   (carries no seam, like {@code CodegenCtx}/{@code Handler} in the
 *   core-b3 precedent); pinned by the registry-shape legs below.
 * </ul>
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 *
 * <ul>
 *   <li>Regression: the new tables, row arrays, shared accessors, and
 *   outlined helpers exist only with the slice (reflection seam pins that
 *   fail pre-slice); the empty registries are allocation-free
 *   (reference-identity across queries, false pre-slice); the int pushes
 *   contain indexed switch instructions (bytecode scan, absent pre-slice).
 *   <li>Positive ({@code +}): descriptor value parity, exact emitter
 *   key-set parity, every owned emitter executed through the classfile
 *   verifier and hidden-class linkage against independent Java/BigInteger
 *   oracles over boundary corpora, and the under-budget context path.
 *   <li>Negative ({@code -}): out-of-contract widths/divisors refuse with
 *   the exact pre-slice messages before touching the builder; division by
 *   zero still raises; the over-budget context refusal carries the exact
 *   pre-slice owner-attributed message; the registries stay empty.
 * </ul>
 *
 * <p>No timing assertions: this check pins the mechanism (emitted bytecode
 * shape, linked outputs, refusal identity), not wall-clock ratios. No
 * workload, module, or benchmark recognition participates.
 */
public final class PerfCompilerCodegenSupportB3Check {
  private PerfCompilerCodegenSupportB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok support-b3-" : "FAIL support-b3-") + name + (ok ? "" : ": " + detail));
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
      regressionRegistryIdentity();
    } catch (Throwable t) {
      check("regression-registry-identity runs", false, String.valueOf(t));
    }
    try {
      regressionCompareShared();
    } catch (Throwable t) {
      check("regression-compare-shared runs", false, String.valueOf(t));
    }
    try {
      regressionNarrowMasks();
    } catch (Throwable t) {
      check("regression-narrow-masks runs", false, String.valueOf(t));
    }
    try {
      regressionPushSwitch();
    } catch (Throwable t) {
      check("regression-push-switch runs", false, String.valueOf(t));
    }
    try {
      regressionOutlineRefusal();
    } catch (Throwable t) {
      check("regression-outline-refusal runs", false, String.valueOf(t));
    }
    try {
      positiveDescriptorParity();
    } catch (Throwable t) {
      check("positive-descriptor-parity runs", false, String.valueOf(t));
    }
    try {
      positiveEmitterKeys();
    } catch (Throwable t) {
      check("positive-emitter-keys runs", false, String.valueOf(t));
    }
    try {
      positiveWordArith();
    } catch (Throwable t) {
      check("positive-word-arith runs", false, String.valueOf(t));
    }
    try {
      positiveQuotRem();
    } catch (Throwable t) {
      check("positive-quot-rem runs", false, String.valueOf(t));
    }
    try {
      positiveCarryOverflow();
    } catch (Throwable t) {
      check("positive-carry-overflow runs", false, String.valueOf(t));
    }
    try {
      positiveCompare();
    } catch (Throwable t) {
      check("positive-compare runs", false, String.valueOf(t));
    }
    try {
      positiveSelectNonzero();
    } catch (Throwable t) {
      check("positive-select-nonzero runs", false, String.valueOf(t));
    }
    try {
      positiveCharUnsigned();
    } catch (Throwable t) {
      check("positive-char-unsigned runs", false, String.valueOf(t));
    }
    try {
      positivePushCorpus();
    } catch (Throwable t) {
      check("positive-push-corpus runs", false, String.valueOf(t));
    }
    try {
      positiveNarrowCorpus();
    } catch (Throwable t) {
      check("positive-narrow-corpus runs", false, String.valueOf(t));
    }
    try {
      positiveDoubleFloatConv();
    } catch (Throwable t) {
      check("positive-double-float-conv runs", false, String.valueOf(t));
    }
    try {
      positivePow2Boundary();
    } catch (Throwable t) {
      check("positive-pow2-boundary runs", false, String.valueOf(t));
    }
    try {
      positiveCtxBudget();
    } catch (Throwable t) {
      check("positive-ctx-budget runs", false, String.valueOf(t));
    }
    try {
      negativeNarrowWidth();
    } catch (Throwable t) {
      check("negative-narrow-width runs", false, String.valueOf(t));
    }
    try {
      negativeMagicDivisor();
    } catch (Throwable t) {
      check("negative-magic-divisor runs", false, String.valueOf(t));
    }
    try {
      negativeQuotZero();
    } catch (Throwable t) {
      check("negative-quot-zero runs", false, String.valueOf(t));
    }
    try {
      negativePow2Divisor();
    } catch (Throwable t) {
      check("negative-pow2-divisor runs", false, String.valueOf(t));
    }
    try {
      negativeDivZero();
    } catch (Throwable t) {
      check("negative-div-zero runs", false, String.valueOf(t));
    }
    try {
      negativeCtxBudget();
    } catch (Throwable t) {
      check("negative-ctx-budget runs", false, String.valueOf(t));
    }
    try {
      negativeRegistriesEmpty();
    } catch (Throwable t) {
      check("negative-registries-empty runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-compiler-codegen-support-b3-cases " + cases);
  }

  // ---------------------------------------------------------- regression

  private static void regressionRegistryIdentity() {
    IntFamily ints = new IntFamily();
    require(ints.handlers() == ints.handlers(), "IntFamily.handlers allocates per query");
    require(ints.codegenOwned() == ints.codegenOwned(), "IntFamily.codegenOwned allocates per query");
    require(ints.controlEffects() == ints.controlEffects(), "IntFamily.controlEffects allocates per query");
    WordArithmeticFamily words = new WordArithmeticFamily();
    require(words.handlers() == words.handlers(), "WordArithmeticFamily.handlers allocates per query");
    require(words.codegenOwned() == words.codegenOwned(), "WordArithmeticFamily.codegenOwned allocates");
    require(words.controlEffects() == words.controlEffects(), "WordArithmeticFamily.controlEffects allocates");
    CompareFamily cmps = new CompareFamily();
    require(cmps.handlers() == cmps.handlers(), "CompareFamily.handlers allocates per query");
    CharFamily chars = new CharFamily();
    require(chars.handlers() == chars.handlers(), "CharFamily.handlers allocates per query");
    check("regression-registry-identity", true, "");
  }

  private static void regressionCompareShared() throws Exception {
    Map<String, Primops.Emitter> shared = CompareFamily.compareEmitters();
    require(shared == new CompareFamily().emitters(), "compareEmitters is not the owning map");
    Map<String, Primops.Emitter> ints = new IntFamily().emitters();
    for (String name : new String[] {"==#", "/=#", "<#", "<=#", ">#", ">=#"}) {
      require(ints.get(name) == shared.get(name), "IntFamily re-export copies: " + name);
    }
    check("regression-compare-shared", true, "");
  }

  private static void regressionNarrowMasks() throws Exception {
    java.lang.reflect.Field f = EmitterSupport.class.getDeclaredField("NARROW_MASKS");
    require(f.getType().isArray(), "NARROW_MASKS is not an array");
    f.setAccessible(true);
    long[] masks = (long[]) f.get(null);
    require(masks.length == 65, "NARROW_MASKS length " + masks.length);
    for (int bits = 1; bits <= 64; bits++) {
      long want = bits == 64 ? -1L : (1L << bits) - 1;
      require(masks[bits] == want, "NARROW_MASKS[" + bits + "] mismatch");
    }
    check("regression-narrow-masks", true, "");
  }

  private static byte[] classBytes(Class<?> cls) throws Exception {
    String path = "/" + cls.getName().replace('.', '/') + ".class";
    try (InputStream in = cls.getResourceAsStream(path)) {
      require(in != null, "no class bytes: " + path);
      return in.readAllBytes();
    }
  }

  private static boolean hasSwitch(byte[] bytes, String method) {
    ClassModel cm = ClassFile.of().parse(bytes);
    for (MethodModel mm : cm.methods()) {
      if (mm.methodName().equalsString(method) && mm.code().isPresent()) {
        for (CodeElement e : mm.code().get().elementList()) {
          if (e instanceof TableSwitchInstruction || e instanceof LookupSwitchInstruction) {
            return true;
          }
        }
      }
    }
    return false;
  }

  private static void regressionPushSwitch() throws Exception {
    byte[] bytes = classBytes(EmitterSupport.class);
    require(hasSwitch(bytes, "pushInt"), "pushInt has no indexed switch");
    require(hasSwitch(bytes, "pushFloatBits"), "pushFloatBits has no indexed switch");
    check("regression-push-switch", true, "");
  }

  private static void regressionOutlineRefusal() throws Exception {
    java.lang.reflect.Method m =
        CodegenCtx.class.getDeclaredMethod("refuseOverBudget", CodegenCtx.class, String.class, int.class);
    require(Modifier.isPrivate(m.getModifiers()), "refuseOverBudget is not private");
    require(Modifier.isStatic(m.getModifiers()), "refuseOverBudget is not static");
    require(CompareFamily.class.getDeclaredField("CMP_ROWS").getType().isArray(), "CMP_ROWS not an array");
    require(CharFamily.class.getDeclaredField("CHAR_ROWS").getType().isArray(), "CHAR_ROWS not an array");
    check("regression-outline-refusal", true, "");
  }

  // ---------------------------------------------------------- positive scaffolding

  private static void positiveDescriptorParity() {
    require(EmitterSupport.JJ_J.equals(MethodTypeDesc.of(ConstantDescs.CD_long,
        ConstantDescs.CD_long, ConstantDescs.CD_long)), "JJ_J drift");
    require(EmitterSupport.JJ_I.equals(MethodTypeDesc.of(ConstantDescs.CD_int,
        ConstantDescs.CD_long, ConstantDescs.CD_long)), "JJ_I drift");
    require(EmitterSupport.J_I.equals(MethodTypeDesc.of(ConstantDescs.CD_int,
        ConstantDescs.CD_long)), "J_I drift");
    require(EmitterSupport.J_J.equals(MethodTypeDesc.of(ConstantDescs.CD_long,
        ConstantDescs.CD_long)), "J_J drift");
    require(EmitterSupport.J_D.equals(MethodTypeDesc.of(ConstantDescs.CD_double,
        ConstantDescs.CD_long)), "J_D drift");
    require(EmitterSupport.D_J.equals(MethodTypeDesc.of(ConstantDescs.CD_long,
        ConstantDescs.CD_double)), "D_J drift");
    require(EmitterSupport.D_D.equals(MethodTypeDesc.of(ConstantDescs.CD_double,
        ConstantDescs.CD_double)), "D_D drift");
    require(EmitterSupport.I_F.equals(MethodTypeDesc.of(ConstantDescs.CD_float,
        ConstantDescs.CD_int)), "I_F drift");
    require(EmitterSupport.F_I.equals(MethodTypeDesc.of(ConstantDescs.CD_int,
        ConstantDescs.CD_float)), "F_I drift");
    require(EmitterSupport.MT_TO_INT_EXACT.equals(MethodTypeDesc.of(ConstantDescs.CD_int,
        ConstantDescs.CD_long)), "MT_TO_INT_EXACT drift");
    require(EmitterSupport.CD_MATH.equals(ClassDesc.of("java.lang.Math")), "CD_MATH drift");
    require(EmitterSupport.CD_FIBER.equals(ClassDesc.of("ghcjvm.rts.Fiber")), "CD_FIBER drift");
    check("positive-descriptor-parity", true, "");
  }

  private static void positiveEmitterKeys() {
    require(new CompareFamily().emitters().keySet()
        .equals(Set.of("==#", "/=#", "<#", "<=#", ">#", ">=#")), "compare keys drift");
    require(new CharFamily().emitters().keySet()
        .equals(Set.of("ord#", "eqChar#", "neChar#", "ltChar#", "leChar#", "gtChar#", "geChar#")),
        "char keys drift");
    require(new WordArithmeticFamily().emitters().keySet()
        .equals(Set.of("addWordC#", "subWordC#", "plusWord2#", "timesWord2#")),
        "wordarithmetic keys drift");
    require(new IntFamily().emitters().keySet().equals(Set.of("+#", "-#", "*#",
        "addIntC#", "subIntC#", "timesInt2#", "mulIntMayOflo#", "quotInt#", "remInt#",
        "andI#", "orI#", "xorI#", "negateInt#", "notI#",
        "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#",
        "==#", "/=#", "<#", "<=#", ">#", ">=#",
        "quotRemInt#", "int2Word#", "chr#",
        "int2Double#", "word2Double#", "int2Float#", "word2Float#")), "int keys drift");
    require(new IntFamily().emitters().size() == 30, "int map size drift");
    check("positive-emitter-keys", true, "");
  }

  // ---------------------------------------------------------- live probes

  private static int probeCounter;

  private static MethodHandle emitLink(
      String tag, MethodTypeDesc descriptor, MethodType type, Consumer<CodeBuilder> body)
      throws Throwable {
    String cls = "ghcjvm.compiler.SupportB3Probe" + (probeCounter++);
    byte[] bytes = ClassFile.of().build(ClassDesc.of(cls),
        clb -> clb.withMethodBody("op", descriptor,
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, body));
    List<?> errors = ClassFile.of().verify(bytes);
    require(errors.isEmpty(), "classfile verification failed: " + tag + ": " + errors);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op", type);
  }

  private static final MethodTypeDesc MT_JJJ = MethodTypeDesc.of(
      ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long);
  private static final MethodType MT_JJJ_TYPE =
      MethodType.methodType(long.class, long.class, long.class);
  private static final MethodTypeDesc MT_JJ_ARR = MethodTypeDesc.of(
      ClassDesc.ofDescriptor("[J"), ConstantDescs.CD_long, ConstantDescs.CD_long);
  private static final MethodType MT_JJ_ARR_TYPE =
      MethodType.methodType(long[].class, long.class, long.class);

  /** Two word-lane operands, one word-lane result. */
  private static MethodHandle word2Handle(String tag, Primops.Emitter emitter) throws Throwable {
    return emitLink(tag, MT_JJJ, MT_JJJ_TYPE, cb -> {
      emitter.emit(cb, new int[] {0, 2}, new int[] {4});
      cb.lload(4);
      cb.lreturn();
    });
  }

  /** Two word-lane operands, {@code count} word-lane results packed as {@code long[]}. */
  private static MethodHandle wordPairHandle(
      String tag, Primops.Emitter emitter, int[] results, int count) throws Throwable {
    return emitLink(tag, MT_JJ_ARR, MT_JJ_ARR_TYPE, cb -> {
      emitter.emit(cb, new int[] {0, 2}, results);
      cb.bipush(count);
      cb.newarray(TypeKind.LONG);
      for (int i = 0; i < count; i++) {
        cb.dup();
        EmitterSupport.pushInt(cb, i);
        cb.lload(results[i]);
        cb.lastore();
      }
      cb.areturn();
    });
  }

  /** One word-lane operand, one word-lane result. */
  private static MethodHandle word1Handle(String tag, Primops.Emitter emitter) throws Throwable {
    return emitLink(tag, MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class), cb -> {
          emitter.emit(cb, new int[] {0}, new int[] {2});
          cb.lload(2);
          cb.lreturn();
        });
  }

  private static final long[] WORD_CORPUS = {
      0L, 1L, -1L, 2L, 63L, 64L, 65L, 127L, 128L, 255L, 256L,
      1000003L, -1000003L, 0x123456789ABCDEF0L, -0x123456789ABCDEF0L,
      Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1, Long.MAX_VALUE - 1};

  private static final long[] DIV_CORPUS = {
      1L, -1L, 2L, -2L, 3L, -3L, 7L, -7L, 1000003L, Long.MAX_VALUE, Long.MIN_VALUE};

  private static void positiveWordArith() throws Throwable {
    Map<String, Primops.Emitter> ints = new IntFamily().emitters();
    MethodHandle add = word2Handle("add", ints.get("+#"));
    MethodHandle sub = word2Handle("sub", ints.get("-#"));
    MethodHandle mul = word2Handle("mul", ints.get("*#"));
    MethodHandle and = word2Handle("and", ints.get("andI#"));
    MethodHandle or = word2Handle("or", ints.get("orI#"));
    MethodHandle xor = word2Handle("xor", ints.get("xorI#"));
    MethodHandle shl = word2Handle("shl", ints.get("uncheckedIShiftL#"));
    MethodHandle shr = word2Handle("shr", ints.get("uncheckedIShiftRA#"));
    MethodHandle ushr = word2Handle("ushr", ints.get("uncheckedIShiftRL#"));
    MethodHandle neg = word1Handle("neg", ints.get("negateInt#"));
    MethodHandle not = word1Handle("not", ints.get("notI#"));
    MethodHandle idW = word1Handle("idW", ints.get("int2Word#"));
    MethodHandle chr = word1Handle("chr", ints.get("chr#"));
    MethodHandle ord = word1Handle("ord", new CharFamily().emitters().get("ord#"));
    long[] counts = {0L, 1L, 2L, 31L, 32L, 63L, 64L, 65L, -1L, 0x1_0000_0001L};
    for (long a : WORD_CORPUS) {
      for (long b : WORD_CORPUS) {
        require((long) add.invokeExact(a, b) == a + b, "add " + a + " " + b);
        require((long) sub.invokeExact(a, b) == a - b, "sub " + a + " " + b);
        require((long) mul.invokeExact(a, b) == a * b, "mul " + a + " " + b);
        require((long) and.invokeExact(a, b) == (a & b), "and " + a + " " + b);
        require((long) or.invokeExact(a, b) == (a | b), "or " + a + " " + b);
        require((long) xor.invokeExact(a, b) == (a ^ b), "xor " + a + " " + b);
      }
      for (long c : counts) {
        require((long) shl.invokeExact(a, c) == (a << c), "shl " + a + " " + c);
        require((long) shr.invokeExact(a, c) == (a >> c), "shr " + a + " " + c);
        require((long) ushr.invokeExact(a, c) == (a >>> c), "ushr " + a + " " + c);
      }
      require((long) neg.invokeExact(a) == -a, "neg " + a);
      require((long) not.invokeExact(a) == ~a, "not " + a);
      require((long) idW.invokeExact(a) == a, "int2Word " + a);
      require((long) chr.invokeExact(a) == a, "chr " + a);
      require((long) ord.invokeExact(a) == a, "ord " + a);
    }
    check("positive-word-arith", true, "");
  }

  private static void positiveQuotRem() throws Throwable {
    Map<String, Primops.Emitter> ints = new IntFamily().emitters();
    MethodHandle quot = word2Handle("quot", ints.get("quotInt#"));
    MethodHandle rem = word2Handle("rem", ints.get("remInt#"));
    MethodHandle quotRem = wordPairHandle("quotRem", ints.get("quotRemInt#"), new int[] {4, 6}, 2);
    long[] dividends = {0L, 1L, -1L, 7L, -7L, 1000003L, -1000003L,
        Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1, 0x123456789ABCDEF0L};
    for (long n : dividends) {
      for (long d : DIV_CORPUS) {
        long q = n / d;
        long r = n % d;
        require((long) quot.invokeExact(n, d) == q, "quot " + n + " " + d);
        require((long) rem.invokeExact(n, d) == r, "rem " + n + " " + d);
        long[] qr = (long[]) quotRem.invokeExact(n, d);
        require(qr[0] == q && qr[1] == r, "quotRem " + n + " " + d);
      }
    }
    check("positive-quot-rem", true, "");
  }

  private static final BigInteger MASK64 = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);

  private static BigInteger u(long v) {
    return new BigInteger(Long.toUnsignedString(v));
  }

  private static void positiveCarryOverflow() throws Throwable {
    Map<String, Primops.Emitter> ints = new IntFamily().emitters();
    Map<String, Primops.Emitter> words = new WordArithmeticFamily().emitters();
    MethodHandle addC = wordPairHandle("addC", ints.get("addIntC#"), new int[] {4, 6}, 2);
    MethodHandle subC = wordPairHandle("subC", ints.get("subIntC#"), new int[] {4, 6}, 2);
    MethodHandle times2 = wordPairHandle("times2", ints.get("timesInt2#"), new int[] {4, 6, 8}, 3);
    MethodHandle mayOflo = word2Handle("mayOflo", ints.get("mulIntMayOflo#"));
    MethodHandle addW = wordPairHandle("addW", words.get("addWordC#"), new int[] {4, 6}, 2);
    MethodHandle subW = wordPairHandle("subW", words.get("subWordC#"), new int[] {4, 6}, 2);
    MethodHandle plus2 = wordPairHandle("plus2", words.get("plusWord2#"), new int[] {4, 6}, 2);
    MethodHandle timesW = wordPairHandle("timesW", words.get("timesWord2#"), new int[] {4, 6}, 2);
    long[][] pairs = {
        {0L, 0L}, {0L, 1L}, {1L, 0L}, {Long.MAX_VALUE, 1L}, {Long.MAX_VALUE, Long.MAX_VALUE},
        {Long.MIN_VALUE, -1L}, {Long.MIN_VALUE, 1L}, {Long.MIN_VALUE, Long.MIN_VALUE},
        {-1L, 1L}, {1L, -1L}, {-1L, -1L}, {0x123456789ABCDEF0L, 0x0FEDCBA987654321L}};
    for (long[] p : pairs) {
      long a = p[0];
      long b = p[1];
      // Signed add/sub overflow oracles (pinned GHC Int{Add,Sub}COp semantics).
      long rAdd = a + b;
      long ofAdd = ((a ^ b) >= 0 && (a ^ rAdd) < 0) ? 1L : 0L;
      long[] gotAdd = (long[]) addC.invokeExact(a, b);
      require(gotAdd[0] == rAdd && gotAdd[1] == ofAdd, "addIntC " + a + " " + b);
      long rSub = a - b;
      long ofSub = ((a ^ b) < 0 && (a ^ rSub) < 0) ? 1L : 0L;
      long[] gotSub = (long[]) subC.invokeExact(a, b);
      require(gotSub[0] == rSub && gotSub[1] == ofSub, "subIntC " + a + " " + b);
      // Wide signed multiply oracle (exact 128-bit product).
      BigInteger prod = BigInteger.valueOf(a).multiply(BigInteger.valueOf(b));
      long lo = prod.longValue();
      long hi = prod.shiftRight(64).longValue();
      long flag = hi == (lo >> 63) ? 0L : 1L;
      require(lo == a * b, "times2 low " + a + " " + b);
      long[] gotTimes = (long[]) times2.invokeExact(a, b);
      require(gotTimes[0] == flag && gotTimes[1] == hi && gotTimes[2] == lo,
          "timesInt2 " + a + " " + b);
      require((long) mayOflo.invokeExact(a, b) == flag, "mulIntMayOflo " + a + " " + b);
      // Unsigned word oracles (exact arithmetic over the naturals).
      BigInteger ua = u(a);
      BigInteger ub = u(b);
      BigInteger sum = ua.add(ub);
      long[] gotAddW = (long[]) addW.invokeExact(a, b);
      require(gotAddW[0] == sum.and(MASK64).longValue()
          && gotAddW[1] == (sum.testBit(64) ? 1L : 0L), "addWordC " + a + " " + b);
      BigInteger diff = ua.subtract(ub);
      long[] gotSubW = (long[]) subW.invokeExact(a, b);
      require(gotSubW[0] == diff.and(MASK64).longValue()
          && gotSubW[1] == (ua.compareTo(ub) < 0 ? 1L : 0L), "subWordC " + a + " " + b);
      long[] gotPlus = (long[]) plus2.invokeExact(a, b);
      require(gotPlus[0] == (sum.testBit(64) ? 1L : 0L)
          && gotPlus[1] == sum.and(MASK64).longValue(), "plusWord2 order " + a + " " + b);
      BigInteger wprod = ua.multiply(ub);
      long[] gotTimesW = (long[]) timesW.invokeExact(a, b);
      require(gotTimesW[0] == wprod.shiftRight(64).longValue()
          && gotTimesW[1] == a * b, "timesWord2 " + a + " " + b);
    }
    check("positive-carry-overflow", true, "");
  }

  private static void positiveCompare() throws Throwable {
    Map<String, Primops.Emitter> cmps = new CompareFamily().emitters();
    MethodHandle eq = word2Handle("eq", cmps.get("==#"));
    MethodHandle ne = word2Handle("ne", cmps.get("/=#"));
    MethodHandle lt = word2Handle("lt", cmps.get("<#"));
    MethodHandle le = word2Handle("le", cmps.get("<=#"));
    MethodHandle gt = word2Handle("gt", cmps.get(">#"));
    MethodHandle ge = word2Handle("ge", cmps.get(">=#"));
    long[][] pairs = {
        {0L, 0L}, {0L, 1L}, {1L, 0L}, {-1L, 1L}, {1L, -1L}, {5L, 5L},
        {Long.MIN_VALUE, Long.MAX_VALUE}, {Long.MAX_VALUE, Long.MIN_VALUE},
        {Long.MIN_VALUE, Long.MIN_VALUE}, {Long.MAX_VALUE, Long.MAX_VALUE},
        {Long.MIN_VALUE, -1L}, {-1L, Long.MIN_VALUE}, {0x123456789ABCDEF0L, 0x123456789ABCDEF0L}};
    for (long[] p : pairs) {
      long a = p[0];
      long b = p[1];
      require((long) eq.invokeExact(a, b) == (a == b ? 1L : 0L), "== " + a + " " + b);
      require((long) ne.invokeExact(a, b) == (a != b ? 1L : 0L), "/= " + a + " " + b);
      require((long) lt.invokeExact(a, b) == (a < b ? 1L : 0L), "< " + a + " " + b);
      require((long) le.invokeExact(a, b) == (a <= b ? 1L : 0L), "<= " + a + " " + b);
      require((long) gt.invokeExact(a, b) == (a > b ? 1L : 0L), "> " + a + " " + b);
      require((long) ge.invokeExact(a, b) == (a >= b ? 1L : 0L), ">= " + a + " " + b);
    }
    check("positive-compare", true, "");
  }

  private static void positiveSelectNonzero() throws Throwable {
    MethodHandle sel = emitLink("sel",
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_int),
        MethodType.methodType(long.class, int.class), cb -> {
          cb.iload(0);
          CompareFamily.selectNonzero(cb);
          cb.lreturn();
        });
    int[] corpus = {-1, 0, 1, 2, -2, Integer.MIN_VALUE, Integer.MAX_VALUE};
    for (int c : corpus) {
      require((long) sel.invokeExact(c) == (c == 0 ? 0L : 1L), "selectNonzero " + c);
    }
    check("positive-select-nonzero", true, "");
  }

  private static void positiveCharUnsigned() throws Throwable {
    Map<String, Primops.Emitter> chars = new CharFamily().emitters();
    MethodHandle eq = word2Handle("ceq", chars.get("eqChar#"));
    MethodHandle ne = word2Handle("cne", chars.get("neChar#"));
    MethodHandle lt = word2Handle("clt", chars.get("ltChar#"));
    MethodHandle le = word2Handle("cle", chars.get("leChar#"));
    MethodHandle gt = word2Handle("cgt", chars.get("gtChar#"));
    MethodHandle ge = word2Handle("cge", chars.get("geChar#"));
    // High-bit values prove the unsigned lane (signed order disagrees here).
    long[][] pairs = {
        {0L, 0L}, {0L, 1L}, {1L, 0L}, {5L, 5L}, {42L, 43L},
        {0xFFFFFFFFFFFFFFFFL, 1L}, {1L, 0xFFFFFFFFFFFFFFFFL},
        {0x8000000000000000L, 0x7FFFFFFFFFFFFFFFL},
        {0x7FFFFFFFFFFFFFFFL, 0x8000000000000000L},
        {0x123456789ABCDEF0L, 0x123456789ABCDEF0L},
        {0xFFFFFFFFFFFFFFFEL, 0xFFFFFFFFFFFFFFFFL}};
    for (long[] p : pairs) {
      long a = p[0];
      long b = p[1];
      int u = Long.compareUnsigned(a, b);
      require((long) eq.invokeExact(a, b) == (a == b ? 1L : 0L), "eqChar " + a + " " + b);
      require((long) ne.invokeExact(a, b) == (a != b ? 1L : 0L), "neChar " + a + " " + b);
      require((long) lt.invokeExact(a, b) == (u < 0 ? 1L : 0L), "ltChar " + a + " " + b);
      require((long) le.invokeExact(a, b) == (u <= 0 ? 1L : 0L), "leChar " + a + " " + b);
      require((long) gt.invokeExact(a, b) == (u > 0 ? 1L : 0L), "gtChar " + a + " " + b);
      require((long) ge.invokeExact(a, b) == (u >= 0 ? 1L : 0L), "geChar " + a + " " + b);
    }
    check("positive-char-unsigned", true, "");
  }

  private static void positivePushCorpus() throws Throwable {
    int[] intCorpus = {-2, -1, 0, 1, 2, 3, 4, 5, 6, 127, 128, -128, -129,
        32767, 32768, -32768, -32769, 100000, Integer.MIN_VALUE, Integer.MAX_VALUE};
    for (int v : intCorpus) {
      MethodHandle h = emitLink("pushI",
          MethodTypeDesc.of(ConstantDescs.CD_int), MethodType.methodType(int.class),
          cb -> {
            EmitterSupport.pushInt(cb, v);
            cb.ireturn();
          });
      require((int) h.invokeExact() == v, "pushInt " + v);
    }
    long[] longCorpus = {0L, 1L, -1L, 2L, 127L, Long.MIN_VALUE, Long.MAX_VALUE,
        0x123456789ABCDEF0L};
    for (long v : longCorpus) {
      MethodHandle h = emitLink("pushL",
          MethodTypeDesc.of(ConstantDescs.CD_long), MethodType.methodType(long.class),
          cb -> {
            EmitterSupport.pushLong(cb, v);
            cb.lreturn();
          });
      require((long) h.invokeExact() == v, "pushLong " + v);
    }
    int[] floatCorpus = {0x00000000, 0x3F800000, 0x40000000, 0x80000000,
        0x3F800001, 0x7F800000, 0x7FC00000, 0xBF800000};
    for (int bits : floatCorpus) {
      MethodHandle h = emitLink("pushF",
          MethodTypeDesc.of(ConstantDescs.CD_float), MethodType.methodType(float.class),
          cb -> {
            EmitterSupport.pushFloatBits(cb, bits);
            cb.freturn();
          });
      require(Float.floatToRawIntBits((float) h.invokeExact()) == bits, "pushFloatBits " + bits);
      float v = Float.intBitsToFloat(bits);
      MethodHandle h2 = emitLink("pushF2",
          MethodTypeDesc.of(ConstantDescs.CD_float), MethodType.methodType(float.class),
          cb -> {
            EmitterSupport.pushFloat(cb, v);
            cb.freturn();
          });
      require(Float.floatToRawIntBits((float) h2.invokeExact()) == bits, "pushFloat " + bits);
    }
    long[] doubleCorpus = {0x0000000000000000L, 0x3FF0000000000000L, 0x8000000000000000L,
        0x3FF0000000000001L, 0x7FF0000000000000L, 0xBFF0000000000000L};
    for (long bits : doubleCorpus) {
      MethodHandle h = emitLink("pushD",
          MethodTypeDesc.of(ConstantDescs.CD_double), MethodType.methodType(double.class),
          cb -> {
            EmitterSupport.pushDoubleBits(cb, bits);
            cb.dreturn();
          });
      require(Double.doubleToRawLongBits((double) h.invokeExact()) == bits, "pushDoubleBits " + bits);
      double v = Double.longBitsToDouble(bits);
      MethodHandle h2 = emitLink("pushD2",
          MethodTypeDesc.of(ConstantDescs.CD_double), MethodType.methodType(double.class),
          cb -> {
            EmitterSupport.pushDouble(cb, v);
            cb.dreturn();
          });
      require(Double.doubleToRawLongBits((double) h2.invokeExact()) == bits, "pushDouble " + bits);
    }
    check("positive-push-corpus", true, "");
  }

  private static void positiveNarrowCorpus() throws Throwable {
    int[] widths = {1, 2, 7, 8, 31, 32, 63, 64};
    long[] values = {0L, 1L, -1L, 127L, 128L, 255L, Long.MIN_VALUE, Long.MAX_VALUE,
        0x123456789ABCDEF0L};
    for (int bits : widths) {
      for (boolean signed : new boolean[] {true, false}) {
        MethodHandle h = emitLink("narrow",
            MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
            MethodType.methodType(long.class, long.class), cb -> {
              cb.lload(0);
              EmitterSupport.narrow(cb, bits, signed);
              cb.lreturn();
            });
        for (long v : values) {
          long want;
          if (bits == 64) {
            want = v;
          } else if (signed) {
            want = (v << (64 - bits)) >> (64 - bits);
          } else {
            want = v & ((1L << bits) - 1);
          }
          require((long) h.invokeExact(v) == want, "narrow " + v + " bits=" + bits + " s=" + signed);
        }
      }
    }
    check("positive-narrow-corpus", true, "");
  }

  private static void positivePow2Boundary() throws Throwable {
    // Long.MIN_VALUE is 2^63, a valid unsigned power of two: q = n >>> 63,
    // r = n & (2^63 - 1). Boundary general case for the pow2-only word lanes.
    MethodHandle q = emitLink("pow2q",
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class), cb -> {
          EmitterSupport.emitQuotWordPow2(cb, 0, Long.MIN_VALUE, 2);
          cb.lload(2);
          cb.lreturn();
        });
    MethodHandle r = emitLink("pow2r",
        MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long),
        MethodType.methodType(long.class, long.class), cb -> {
          EmitterSupport.emitRemWordPow2(cb, 0, Long.MIN_VALUE, 2);
          cb.lload(2);
          cb.lreturn();
        });
    for (long n : WORD_CORPUS) {
      require((long) q.invokeExact(n) == (n >>> 63), "quotWordPow2 MIN " + n);
      require((long) r.invokeExact(n) == (n & (Long.MIN_VALUE - 1)), "remWordPow2 MIN " + n);
    }
    check("positive-pow2-boundary", true, "");
  }

  private static double u2d(long v) {
    if (v >= 0) {
      return (double) v;
    }
    long half = (v >>> 1) | (v & 1L);
    return ((double) half) * 2.0;
  }

  private static float u2f(long v) {
    if (v >= 0) {
      return (float) v;
    }
    long half = (v >>> 1) | (v & 1L);
    return ((float) half) * 2.0f;
  }

  private static void positiveDoubleFloatConv() throws Throwable {
    Map<String, Primops.Emitter> ints = new IntFamily().emitters();
    MethodHandle i2d = word1Handle("i2d", ints.get("int2Double#"));
    MethodHandle w2d = word1Handle("w2d", ints.get("word2Double#"));
    MethodHandle i2f = word1Handle("i2f", ints.get("int2Float#"));
    MethodHandle w2f = word1Handle("w2f", ints.get("word2Float#"));
    for (long a : WORD_CORPUS) {
      require((long) i2d.invokeExact(a) == Double.doubleToRawLongBits((double) a), "int2Double " + a);
      require((long) w2d.invokeExact(a) == Double.doubleToRawLongBits(u2d(a)), "word2Double " + a);
      require((long) i2f.invokeExact(a)
          == (Float.floatToRawIntBits((float) a) & 0xFFFF_FFFFL), "int2Float " + a);
      require((long) w2f.invokeExact(a)
          == (Float.floatToRawIntBits(u2f(a)) & 0xFFFF_FFFFL), "word2Float " + a);
    }
    check("positive-double-float-conv", true, "");
  }

  // ---------------------------------------------------------- context budget

  /** Minimal {@link CodegenCtx}: only {@code ownerPretty} carries behavior for the budget legs. */
  private static final class TestCtx implements CodegenCtx {
    @Override
    public Codegen.Val argVal(Jstg.Arg arg, Codegen.Method m) {
      return null;
    }

    @Override
    public void pushReturnFrameIfNeeded(Codegen.Cont k, Codegen.Method m) {}

    @Override
    public void enterNullary(int targetSlot, Codegen.Method m) {}

    @Override
    public Consumer<CodeBuilder> infoLoad(int label) {
      return null;
    }

    @Override
    public int catchHandlerTrampoline() {
      return 0;
    }

    @Override
    public int catchPopFrame(java.util.List<Jstg.Rep> incoming) {
      return 0;
    }

    @Override
    public void deliver(java.util.List<Codegen.Val> vals, Codegen.Cont k, Codegen.Method m) {}

    @Override
    public String ownerPretty(String fallback) {
      return "owner:" + fallback;
    }

    @Override
    public java.util.Set<Jstg.Ident> freeCont(Codegen.Cont k, Codegen.Method m) {
      return Set.of();
    }

    @Override
    public int[] laneCountsOfIdents(java.util.List<Jstg.Ident> ids, Codegen.Method m) {
      return new int[0];
    }

    @Override
    public void load(Codegen.Val v, CodeBuilder cb) {}

    @Override
    public int dataToTagReturnBlock(
        String name, Codegen.Cont k, java.util.List<Jstg.Ident> saved, Codegen.Method m) {
      return 0;
    }

    @Override
    public void emitTagToEnum(Jstg.OpE op, Codegen.Cont k, Codegen.Method m) {}
  }

  private static void positiveCtxBudget() throws Exception {
    TestCtx ctx = new TestCtx();
    ctx.requireMethodCode("op", 10);
    ctx.requireMethodCode("op", ClassLimits.METHOD_CODE_MAX);
    check("positive-ctx-budget", true, "");
  }

  // ---------------------------------------------------------- negative

  private static void negativeNarrowWidth() {
    for (int bits : new int[] {0, 65, -1, 100}) {
      try {
        // Null builder: the IAE must fire before the builder is touched.
        EmitterSupport.narrow(null, bits, true);
        require(false, "narrow accepted width " + bits);
      } catch (IllegalArgumentException expected) {
        require(expected.getMessage().equals("narrow: width " + bits
            + " outside 1..64 (see Note [Constant-Divisor and Width Preconditions])"),
            "narrow message drift: " + expected.getMessage());
      }
    }
    check("negative-narrow-width", true, "");
  }

  private static void negativeMagicDivisor() {
    for (long d : new long[] {0L, Long.MIN_VALUE}) {
      try {
        EmitterSupport.magicFor(d);
        require(false, "magicFor accepted " + d);
      } catch (IllegalArgumentException expected) {
        require(expected.getMessage().equals("magicFor: divisor " + d
            + " must satisfy isMagicDivisor (nonzero, not Long.MIN_VALUE)"
            + " (see Note [Constant-Divisor and Width Preconditions])"),
            "magicFor message drift: " + expected.getMessage());
      }
    }
    check("negative-magic-divisor", true, "");
  }

  private static void negativeQuotZero() {
    try {
      EmitterSupport.emitQuotConstStack(null, 0, 0L);
      require(false, "emitQuotConstStack accepted zero");
    } catch (IllegalArgumentException expected) {
      require(expected.getMessage().equals("emitQuotConstStack: zero divisor must keep"
          + " the raising ldiv emitter"
          + " so division by zero raises (see Note [Constant-Divisor and Width Preconditions])"),
          "quot-zero message drift: " + expected.getMessage());
    }
    check("negative-quot-zero", true, "");
  }

  private static void negativePow2Divisor() {
    // Note: Long.MIN_VALUE (2^63) is a valid unsigned power of two and is
    // covered by the positive word lanes; Long.MIN_VALUE + 1 is not.
    long[] bad = {0L, 3L, 6L, -4L, Long.MIN_VALUE + 1, Long.MAX_VALUE};
    for (long d : bad) {
      try {
        EmitterSupport.emitQuotWordPow2(null, 0, d, 1);
        require(false, "emitQuotWordPow2 accepted " + d);
      } catch (IllegalArgumentException expected) {
        require(expected.getMessage().equals("emitQuotWordPow2: divisor " + d
            + " must satisfy isPow2Divisor"
            + " (see Note [Constant-Divisor and Width Preconditions])"),
            "quot-pow2 message drift: " + expected.getMessage());
      }
      try {
        EmitterSupport.emitRemWordPow2(null, 0, d, 1);
        require(false, "emitRemWordPow2 accepted " + d);
      } catch (IllegalArgumentException expected) {
        require(expected.getMessage().equals("emitRemWordPow2: divisor " + d
            + " must satisfy isPow2Divisor"
            + " (see Note [Constant-Divisor and Width Preconditions])"),
            "rem-pow2 message drift: " + expected.getMessage());
      }
    }
    check("negative-pow2-divisor", true, "");
  }

  private static void negativeDivZero() throws Throwable {
    Map<String, Primops.Emitter> ints = new IntFamily().emitters();
    MethodHandle quot = word2Handle("quot0", ints.get("quotInt#"));
    MethodHandle rem = word2Handle("rem0", ints.get("remInt#"));
    MethodHandle quotRem = wordPairHandle("quotRem0", ints.get("quotRemInt#"), new int[] {4, 6}, 2);
    for (long n : new long[] {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE}) {
      try {
        // The cast keeps the polymorphic call-site type (long,long)long;
        // a discarded result would call it as (long,long)void instead.
        long leaked = (long) quot.invokeExact(n, 0L);
        require(false, "quotInt# accepted divisor 0 (returned " + leaked + ")");
      } catch (ArithmeticException expected) {
        require("/ by zero".equals(expected.getMessage()), "quotInt# wrong raise: " + expected);
      }
      try {
        long leaked = (long) rem.invokeExact(n, 0L);
        require(false, "remInt# accepted divisor 0 (returned " + leaked + ")");
      } catch (ArithmeticException expected) {
        require("/ by zero".equals(expected.getMessage()), "remInt# wrong raise: " + expected);
      }
      try {
        long[] leaked = (long[]) quotRem.invokeExact(n, 0L);
        require(false, "quotRemInt# accepted divisor 0 (returned length " + leaked.length + ")");
      } catch (ArithmeticException expected) {
        require("/ by zero".equals(expected.getMessage()), "quotRemInt# wrong raise: " + expected);
      }
    }
    check("negative-div-zero", true, "");
  }

  private static void negativeCtxBudget() throws Exception {
    TestCtx ctx = new TestCtx();
    int over = ClassLimits.METHOD_CODE_MAX + 1;
    String expected;
    try {
      ClassLimits.requireMethodCode(ctx.ownerPretty("op"), over);
      require(false, "direct budget accepted over-max");
      return;
    } catch (Codegen.Failure f) {
      expected = f.getMessage();
    }
    try {
      ctx.requireMethodCode("op", over);
      require(false, "ctx budget accepted over-max");
    } catch (Codegen.Failure f) {
      require(expected.equals(f.getMessage()), "ctx budget message drift: " + f.getMessage());
      require(f.getMessage().contains("owner:op"), "ctx budget lost owner: " + f.getMessage());
    }
    check("negative-ctx-budget", true, "");
  }

  private static void negativeRegistriesEmpty() {
    PrimopFamilySpi[] fams = {
        new CompareFamily(), new CharFamily(), new IntFamily(), new WordArithmeticFamily()};
    Set<String> ids = Set.of("compare", "char", "int", "wordarithmetic");
    for (PrimopFamilySpi fam : fams) {
      require(fam.handlers().isEmpty(), fam.id() + " handlers not empty");
      require(fam.codegenOwned().isEmpty(), fam.id() + " codegenOwned not empty");
      require(fam.controlEffects().isEmpty(), fam.id() + " controlEffects not empty");
      require(ids.contains(fam.id()), "unexpected family id: " + fam.id());
    }
    check("negative-registries-empty", true, "");
  }
}
