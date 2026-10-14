// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.*;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;

/**
 * Goal 0024 fp-exact slice (minmax lane): real family emitters, verifier,
 * relocated physical slots and fixed IEEE edges for {@code minDouble#},
 * {@code maxDouble#}, {@code minFloat#} and {@code maxFloat#}. Every
 * observation corresponds to one fixed Haskell entry index, in order; the
 * observations mode matches the separately compiled Haskell fixture.
 *
 * <p>Frozen policy (criterion 10; see {@code FpExactSlice.hs}): min/max of
 * two non-NaN operands outside mixed zero pairs use exact result bits;
 * NaN-involved min/max use only the self-inequality predicate, never
 * payloads; mixed zero pairs are observation-only in haskell mode, pinned
 * exactly in family mode.
 *
 * <p>Modes: {@code family} (default) runs the 92 probes against the real
 * emitters; {@code observations} prints the 92 corpus lines;
 * {@code refusals} proves malformed shapes are refused (regime-aware: the
 * refusal must name the missing support pre-integration and a shape
 * mismatch post-integration, so the verdicts survive the wiring change);
 * {@code registered} checks the shared Spec/admission owner wiring and
 * needs the governor hookups; {@code --haskell PROGRAM.jar NATIVE.txt}
 * runs the compiled fixture differentially (also post-integration).
 */
public final class MinMaxCheck {
  private MinMaxCheck() {}

  private record Probe(String op, String name, long x, long y, int comp,
      long expected, boolean nan) {}

  // Indices 0-91: min/max selections are hand-derived (the smaller/larger
  // operand, or the Math.min/max zero rule); NaN observations are
  // predicates.
  private static final List<Probe> PROBES = List.of(
      // minDouble# (0-22).
      new Probe("minDouble#", "one-two", 0x3ff0000000000000L, 0x4000000000000000L, 0, 0x3ff0000000000000L, false),
      new Probe("minDouble#", "two-one", 0x4000000000000000L, 0x3ff0000000000000L, 0, 0x3ff0000000000000L, false),
      new Probe("minDouble#", "neg-two-neg-one", 0xc000000000000000L, 0xbff0000000000000L, 0, 0xc000000000000000L, false),
      new Probe("minDouble#", "neg-one-one", 0xbff0000000000000L, 0x3ff0000000000000L, 0, 0xbff0000000000000L, false),
      new Probe("minDouble#", "plus-zero-plus-zero", 0x0000000000000000L, 0x0000000000000000L, 0, 0x0000000000000000L, false),
      new Probe("minDouble#", "minus-zero-minus-zero", 0x8000000000000000L, 0x8000000000000000L, 0, 0x8000000000000000L, false),
      new Probe("minDouble#", "plus-zero-minus-zero", 0x0000000000000000L, 0x8000000000000000L, 0, 0x8000000000000000L, false),
      new Probe("minDouble#", "minus-zero-plus-zero", 0x8000000000000000L, 0x0000000000000000L, 0, 0x8000000000000000L, false),
      new Probe("minDouble#", "plus-inf-one", 0x7ff0000000000000L, 0x3ff0000000000000L, 0, 0x3ff0000000000000L, false),
      new Probe("minDouble#", "one-plus-inf", 0x3ff0000000000000L, 0x7ff0000000000000L, 0, 0x3ff0000000000000L, false),
      new Probe("minDouble#", "minus-inf-one", 0xfff0000000000000L, 0x3ff0000000000000L, 0, 0xfff0000000000000L, false),
      new Probe("minDouble#", "one-minus-inf", 0x3ff0000000000000L, 0xfff0000000000000L, 0, 0xfff0000000000000L, false),
      new Probe("minDouble#", "plus-inf-plus-inf", 0x7ff0000000000000L, 0x7ff0000000000000L, 0, 0x7ff0000000000000L, false),
      new Probe("minDouble#", "minus-inf-minus-inf", 0xfff0000000000000L, 0xfff0000000000000L, 0, 0xfff0000000000000L, false),
      new Probe("minDouble#", "plus-inf-minus-inf", 0x7ff0000000000000L, 0xfff0000000000000L, 0, 0xfff0000000000000L, false),
      new Probe("minDouble#", "min-subnormal-plus-zero", 0x0000000000000001L, 0x0000000000000000L, 0, 0x0000000000000000L, false),
      new Probe("minDouble#", "min-subnormal-min-normal", 0x0000000000000001L, 0x0010000000000000L, 0, 0x0000000000000001L, false),
      new Probe("minDouble#", "max-double-plus-inf", 0x7fefffffffffffffL, 0x7ff0000000000000L, 0, 0x7fefffffffffffffL, false),
      new Probe("minDouble#", "neg-max-double-minus-inf", 0xffefffffffffffffL, 0xfff0000000000000L, 0, 0xfff0000000000000L, false),
      new Probe("minDouble#", "nan-one", 0x7ff8000000000000L, 0x3ff0000000000000L, 0, 1L, true),
      new Probe("minDouble#", "one-nan", 0x3ff0000000000000L, 0x7ff8000000000000L, 0, 1L, true),
      new Probe("minDouble#", "nan-nan", 0x7ff8000000000000L, 0x7ff8000000000000L, 0, 1L, true),
      new Probe("minDouble#", "neg-nan-payload-plus-zero", 0xfff8123456789abcL, 0x0000000000000000L, 0, 1L, true),
      // maxDouble# (23-45).
      new Probe("maxDouble#", "one-two", 0x3ff0000000000000L, 0x4000000000000000L, 0, 0x4000000000000000L, false),
      new Probe("maxDouble#", "two-one", 0x4000000000000000L, 0x3ff0000000000000L, 0, 0x4000000000000000L, false),
      new Probe("maxDouble#", "neg-two-neg-one", 0xc000000000000000L, 0xbff0000000000000L, 0, 0xbff0000000000000L, false),
      new Probe("maxDouble#", "neg-one-one", 0xbff0000000000000L, 0x3ff0000000000000L, 0, 0x3ff0000000000000L, false),
      new Probe("maxDouble#", "plus-zero-plus-zero", 0x0000000000000000L, 0x0000000000000000L, 0, 0x0000000000000000L, false),
      new Probe("maxDouble#", "minus-zero-minus-zero", 0x8000000000000000L, 0x8000000000000000L, 0, 0x8000000000000000L, false),
      new Probe("maxDouble#", "plus-zero-minus-zero", 0x0000000000000000L, 0x8000000000000000L, 0, 0x0000000000000000L, false),
      new Probe("maxDouble#", "minus-zero-plus-zero", 0x8000000000000000L, 0x0000000000000000L, 0, 0x0000000000000000L, false),
      new Probe("maxDouble#", "plus-inf-one", 0x7ff0000000000000L, 0x3ff0000000000000L, 0, 0x7ff0000000000000L, false),
      new Probe("maxDouble#", "one-plus-inf", 0x3ff0000000000000L, 0x7ff0000000000000L, 0, 0x7ff0000000000000L, false),
      new Probe("maxDouble#", "minus-inf-one", 0xfff0000000000000L, 0x3ff0000000000000L, 0, 0x3ff0000000000000L, false),
      new Probe("maxDouble#", "one-minus-inf", 0x3ff0000000000000L, 0xfff0000000000000L, 0, 0x3ff0000000000000L, false),
      new Probe("maxDouble#", "plus-inf-plus-inf", 0x7ff0000000000000L, 0x7ff0000000000000L, 0, 0x7ff0000000000000L, false),
      new Probe("maxDouble#", "minus-inf-minus-inf", 0xfff0000000000000L, 0xfff0000000000000L, 0, 0xfff0000000000000L, false),
      new Probe("maxDouble#", "plus-inf-minus-inf", 0x7ff0000000000000L, 0xfff0000000000000L, 0, 0x7ff0000000000000L, false),
      new Probe("maxDouble#", "min-subnormal-plus-zero", 0x0000000000000001L, 0x0000000000000000L, 0, 0x0000000000000001L, false),
      new Probe("maxDouble#", "min-subnormal-min-normal", 0x0000000000000001L, 0x0010000000000000L, 0, 0x0010000000000000L, false),
      new Probe("maxDouble#", "max-double-plus-inf", 0x7fefffffffffffffL, 0x7ff0000000000000L, 0, 0x7ff0000000000000L, false),
      new Probe("maxDouble#", "neg-max-double-minus-inf", 0xffefffffffffffffL, 0xfff0000000000000L, 0, 0xffefffffffffffffL, false),
      new Probe("maxDouble#", "nan-one", 0x7ff8000000000000L, 0x3ff0000000000000L, 0, 1L, true),
      new Probe("maxDouble#", "one-nan", 0x3ff0000000000000L, 0x7ff8000000000000L, 0, 1L, true),
      new Probe("maxDouble#", "nan-nan", 0x7ff8000000000000L, 0x7ff8000000000000L, 0, 1L, true),
      new Probe("maxDouble#", "neg-nan-payload-minus-inf", 0xfff8123456789abcL, 0xfff0000000000000L, 0, 1L, true),
      // minFloat# (46-68).
      new Probe("minFloat#", "one-two", 0x3f800000L, 0x40000000L, 0, 0x3f800000L, false),
      new Probe("minFloat#", "two-one", 0x40000000L, 0x3f800000L, 0, 0x3f800000L, false),
      new Probe("minFloat#", "neg-two-neg-one", 0xc0000000L, 0xbf800000L, 0, 0xc0000000L, false),
      new Probe("minFloat#", "neg-one-one", 0xbf800000L, 0x3f800000L, 0, 0xbf800000L, false),
      new Probe("minFloat#", "plus-zero-plus-zero", 0x00000000L, 0x00000000L, 0, 0x00000000L, false),
      new Probe("minFloat#", "minus-zero-minus-zero", 0x80000000L, 0x80000000L, 0, 0x80000000L, false),
      new Probe("minFloat#", "plus-zero-minus-zero", 0x00000000L, 0x80000000L, 0, 0x80000000L, false),
      new Probe("minFloat#", "minus-zero-plus-zero", 0x80000000L, 0x00000000L, 0, 0x80000000L, false),
      new Probe("minFloat#", "plus-inf-one", 0x7f800000L, 0x3f800000L, 0, 0x3f800000L, false),
      new Probe("minFloat#", "one-plus-inf", 0x3f800000L, 0x7f800000L, 0, 0x3f800000L, false),
      new Probe("minFloat#", "minus-inf-one", 0xff800000L, 0x3f800000L, 0, 0xff800000L, false),
      new Probe("minFloat#", "one-minus-inf", 0x3f800000L, 0xff800000L, 0, 0xff800000L, false),
      new Probe("minFloat#", "plus-inf-plus-inf", 0x7f800000L, 0x7f800000L, 0, 0x7f800000L, false),
      new Probe("minFloat#", "minus-inf-minus-inf", 0xff800000L, 0xff800000L, 0, 0xff800000L, false),
      new Probe("minFloat#", "plus-inf-minus-inf", 0x7f800000L, 0xff800000L, 0, 0xff800000L, false),
      new Probe("minFloat#", "min-subnormal-plus-zero", 0x00000001L, 0x00000000L, 0, 0x00000000L, false),
      new Probe("minFloat#", "min-subnormal-min-normal", 0x00000001L, 0x00800000L, 0, 0x00000001L, false),
      new Probe("minFloat#", "max-float-plus-inf", 0x7f7fffffL, 0x7f800000L, 0, 0x7f7fffffL, false),
      new Probe("minFloat#", "neg-max-float-minus-inf", 0xff7fffffL, 0xff800000L, 0, 0xff800000L, false),
      new Probe("minFloat#", "nan-one", 0x7fc00000L, 0x3f800000L, 0, 1L, true),
      new Probe("minFloat#", "one-nan", 0x3f800000L, 0x7fc00000L, 0, 1L, true),
      new Probe("minFloat#", "nan-nan", 0x7fc00000L, 0x7fc00000L, 0, 1L, true),
      new Probe("minFloat#", "neg-nan-payload-plus-zero", 0xffc12345L, 0x00000000L, 0, 1L, true),
      // maxFloat# (69-91).
      new Probe("maxFloat#", "one-two", 0x3f800000L, 0x40000000L, 0, 0x40000000L, false),
      new Probe("maxFloat#", "two-one", 0x40000000L, 0x3f800000L, 0, 0x40000000L, false),
      new Probe("maxFloat#", "neg-two-neg-one", 0xc0000000L, 0xbf800000L, 0, 0xbf800000L, false),
      new Probe("maxFloat#", "neg-one-one", 0xbf800000L, 0x3f800000L, 0, 0x3f800000L, false),
      new Probe("maxFloat#", "plus-zero-plus-zero", 0x00000000L, 0x00000000L, 0, 0x00000000L, false),
      new Probe("maxFloat#", "minus-zero-minus-zero", 0x80000000L, 0x80000000L, 0, 0x80000000L, false),
      new Probe("maxFloat#", "plus-zero-minus-zero", 0x00000000L, 0x80000000L, 0, 0x00000000L, false),
      new Probe("maxFloat#", "minus-zero-plus-zero", 0x80000000L, 0x00000000L, 0, 0x00000000L, false),
      new Probe("maxFloat#", "plus-inf-one", 0x7f800000L, 0x3f800000L, 0, 0x7f800000L, false),
      new Probe("maxFloat#", "one-plus-inf", 0x3f800000L, 0x7f800000L, 0, 0x7f800000L, false),
      new Probe("maxFloat#", "minus-inf-one", 0xff800000L, 0x3f800000L, 0, 0x3f800000L, false),
      new Probe("maxFloat#", "one-minus-inf", 0x3f800000L, 0xff800000L, 0, 0x3f800000L, false),
      new Probe("maxFloat#", "plus-inf-plus-inf", 0x7f800000L, 0x7f800000L, 0, 0x7f800000L, false),
      new Probe("maxFloat#", "minus-inf-minus-inf", 0xff800000L, 0xff800000L, 0, 0xff800000L, false),
      new Probe("maxFloat#", "plus-inf-minus-inf", 0x7f800000L, 0xff800000L, 0, 0x7f800000L, false),
      new Probe("maxFloat#", "min-subnormal-plus-zero", 0x00000001L, 0x00000000L, 0, 0x00000001L, false),
      new Probe("maxFloat#", "min-subnormal-min-normal", 0x00000001L, 0x00800000L, 0, 0x00800000L, false),
      new Probe("maxFloat#", "max-float-plus-inf", 0x7f7fffffL, 0x7f800000L, 0, 0x7f800000L, false),
      new Probe("maxFloat#", "neg-max-float-minus-inf", 0xff7fffffL, 0xff800000L, 0, 0xff7fffffL, false),
      new Probe("maxFloat#", "nan-one", 0x7fc00000L, 0x3f800000L, 0, 1L, true),
      new Probe("maxFloat#", "one-nan", 0x3f800000L, 0x7fc00000L, 0, 1L, true),
      new Probe("maxFloat#", "nan-nan", 0x7fc00000L, 0x7fc00000L, 0, 1L, true),
      new Probe("maxFloat#", "neg-nan-payload-minus-inf", 0xffc12345L, 0xff800000L, 0, 1L, true));

  /**
   * Observation-only haskell indices, frozen before capture: 24 P2/P3
   * min/max indices (NaN-involved or mixed zero pairs, vendor-unspecified).
   * Recorded, never asserted, in haskell mode.
   */
  private static final Set<Integer> UNDEF_INDICES = Set.of(
      6, 7, 19, 20, 21, 22, 29, 30, 42, 43, 44, 45,
      52, 53, 65, 66, 67, 68, 75, 76, 88, 89, 90, 91);

  /** Frozen Spec shapes: arity, results, argument reps, result reps. */
  private record Shape(int arity, int results, List<Rep> args, List<Rep> res) {}

  private static final Map<String, Shape> SHAPES = Map.of(
      "minDouble#", new Shape(2, 1, List.of(Rep.DOUBLE, Rep.DOUBLE), List.of(Rep.DOUBLE)),
      "maxDouble#", new Shape(2, 1, List.of(Rep.DOUBLE, Rep.DOUBLE), List.of(Rep.DOUBLE)),
      "minFloat#", new Shape(2, 1, List.of(Rep.FLOAT, Rep.FLOAT), List.of(Rep.FLOAT)),
      "maxFloat#", new Shape(2, 1, List.of(Rep.FLOAT, Rep.FLOAT), List.of(Rep.FLOAT)));

  private static final List<String> OPS = List.of("minDouble#", "maxDouble#",
      "minFloat#", "maxFloat#");

  private static final List<String> REFUSE_FIXTURES = List.of(
      "MmRefuseArity.jstg.json", "MmRefuseArity3.jstg.json",
      "MmRefuseLane.jstg.json", "MmRefuseResult.jstg.json");

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
  }

  private static Map<String, Primops.Emitter> emitters() {
    MinMaxFamily family = new MinMaxFamily();
    check("family identity", family.id().equals("minmax"));
    check("pure emitters", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (String op : OPS) {
      Primops.Emitter emitter = family.emitters().get(op);
      check("missing emitter " + op, emitter != null);
      out.put(op, emitter);
    }
    return out;
  }

  private static boolean isFloatOp(String op) {
    return op.equals("minFloat#") || op.equals("maxFloat#");
  }

  private static MethodHandle emitted(String op, Primops.Emitter emitter) throws Exception {
    return emittedBinary(op, emitter);
  }

  private static MethodHandle emittedBinary(String op, Primops.Emitter emitter) throws Exception {
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.MinMaxBinaryStub");
    ClassDesc word = ConstantDescs.CD_long;
    MethodTypeDesc type = MethodTypeDesc.of(word.arrayType(), word, word);
    byte[] bytes = ClassFile.of().build(owner, cl -> cl.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          // Relocated nonadjacent locals expose hardcoded argument/result slots.
          cb.lload(0); cb.lstore(9);
          cb.lload(2); cb.lstore(13);
          cb.lconst_0(); cb.lstore(0);
          cb.lconst_0(); cb.lstore(2);
          cb.ldc(0x123456789abcdef0L); cb.lstore(19);
          cb.ldc(0x0fedcba987654321L); cb.lstore(23);
          emitter.emit(cb, new int[] {9, 13}, new int[] {21});
          cb.iconst_3(); cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup(); cb.iconst_0(); cb.lload(21); cb.lastore();
          cb.dup(); cb.iconst_1(); cb.lload(19); cb.lastore();
          cb.dup(); cb.iconst_2(); cb.lload(23); cb.lastore();
          cb.areturn();
        }));
    check(op + " classfile verifier", ClassFile.of().verify(bytes).isEmpty());
    String want = op.startsWith("min") ? "min" : "max";
    long selects = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals("java/lang/Math")
            && invoke.method().name().stringValue().equals(want))
        .count();
    check(op + " exactly one Math." + want + " call", selects == 1);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(long[].class, long.class, long.class));
  }

  private static long observe(Probe p, MethodHandle code) throws Throwable {
    long[] values = (long[]) code.invokeExact(p.x(), p.y());
    check(p.op() + " result slot neighbors", values[1] == 0x123456789abcdef0L
        && values[2] == 0x0fedcba987654321L);
    long bits = values[0];
    if (isFloatOp(p.op())) {
      check(p.op() + " zero extended binary32", (bits & 0xffffffff00000000L) == 0);
      return p.nan() ? (Float.isNaN(Float.intBitsToFloat((int) bits)) ? 1 : 0) : bits;
    }
    return p.nan() ? (Double.isNaN(Double.longBitsToDouble(bits)) ? 1 : 0) : bits;
  }

  private static String admit(String op, Rep argRep, int args, List<Rep> results) {
    Ident top = new Ident("top", "binding", "u", "M", "v", "f", null, -1);
    Ident arg = new Ident("arg", "binding", "u", null, "v", "x", null, -1);
    Binder parameter = new Binder(arg, List.of(argRep), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        java.util.Collections.nCopies(args, new VarArg(arg)), results, null);
    List<Rep> topReps = results.isEmpty() ? List.of(argRep) : results;
    Bind bind = new Bind(new Binder(top, topReps, true),
        new Closure("reentrant", "none", List.of(), List.of(parameter), body,
            topReps, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind).refusal();
  }

  /** Malformed shapes must be refused in both wiring regimes (refusal-preservation). */
  private static void checkRefused(String name, String op, String refusal) {
    check(name + ": refused", refusal != null);
    if (Primops.supported(op)) {
      check(name + ": shape mismatch, not missing support",
          !refusal.contains("is not supported"));
    } else {
      check(name + ": names the missing support", refusal.contains("is not supported"));
    }
  }

  private static void refusalBattery(String op) {
    Shape shape = SHAPES.get(op);
    Rep arg = shape.args().get(0);
    List<Rep> res = shape.res();
    Rep wrongArg = arg == Rep.DOUBLE ? Rep.INT : Rep.DOUBLE;
    if (arg == Rep.FLOAT) {
      wrongArg = Rep.INT;
    }
    List<Rep> wrongRes = new java.util.ArrayList<>(res);
    wrongRes.set(res.size() - 1, res.get(res.size() - 1) == Rep.INT ? Rep.DOUBLE : Rep.INT);
    List<Rep> tooMany = new java.util.ArrayList<>(res);
    tooMany.add(res.get(0));
    String tag = "refuse " + op;
    checkRefused(tag + " zero arguments", op, admit(op, arg, 0, res));
    checkRefused(tag + " surplus arguments", op, admit(op, arg, shape.arity() + 1, res));
    checkRefused(tag + " zero results", op, admit(op, arg, shape.arity(), List.of()));
    checkRefused(tag + " surplus results", op, admit(op, arg, shape.arity(), tooMany));
    checkRefused(tag + " wrong argument lane", op, admit(op, wrongArg, shape.arity(), res));
    checkRefused(tag + " wrong result lane", op, admit(op, arg, shape.arity(), wrongRes));
  }

  private static Path fixture(String name) {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/minmax/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    Path alt = Path.of("test/ghcjvm/compiler/fixtures/minmax/" + name);
    return Files.isRegularFile(alt) ? alt : null;
  }

  private static Doc readFixture(String name) throws Exception {
    Path path = fixture(name);
    check("fixture present " + name, path != null);
    return Reader.read(Files.readAllBytes(path));
  }

  private static void refusals() throws Exception {
    for (String op : OPS) {
      refusalBattery(op);
    }
    int files = 0;
    for (String name : REFUSE_FIXTURES) {
      Doc doc = readFixture(name);
      check(name + " single bind group", doc.bindings().size() == 1);
      for (Item item : doc.bindings()) {
        BindGroup group = (BindGroup) item;
        for (Bind bind : group.binds()) {
          String refusal = new Admission(Map.of("MMinMax", doc)).admitBind(doc, bind).refusal();
          Expr body = ((Closure) bind.rhs()).body();
          String op = ((OpE) body).op().name();
          checkRefused("fixture " + name + " " + op, op, refusal);
          files++;
        }
      }
    }
    check("four refusal fixtures consumed", files == 4);
    pinPositiveFixture();
    System.out.println("minmax refusals passed: 24 inline shape refusals, "
        + "4 fixture refusals, positive shapes pinned");
  }

  /** Pin the committed positive fixture shapes without needing Spec wiring. */
  private static void pinPositiveFixture() throws Exception {
    Doc doc = readFixture("MmPositive.jstg.json");
    Map<String, Shape> seen = new HashMap<>();
    for (Item item : doc.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        Expr body = ((Closure) bind.rhs()).body();
        check("positive bind " + bind.binder().id().name() + " is a primop",
            body instanceof OpE op && op.op().k().equals("primop"));
        OpE op = (OpE) body;
        Shape shape = SHAPES.get(op.op().name());
        check("positive bind claims a slice op " + op.op().name(), shape != null);
        check("positive " + op.op().name() + " arg count",
            op.args().size() == shape.arity());
        check("positive " + op.op().name() + " result lanes",
            op.resultReps().equals(shape.res()));
        List<Rep> params = ((Closure) bind.rhs()).args().stream()
            .flatMap(b -> b.reps().stream()).toList();
        check("positive " + op.op().name() + " argument lanes", params.equals(shape.args()));
        check("positive " + op.op().name() + " closure results",
            ((Closure) bind.rhs()).typeReps().equals(shape.res()));
        seen.put(op.op().name(), shape);
      }
    }
    check("positive fixture covers all 4 ops", seen.keySet().equals(SHAPES.keySet()));
  }

  private static void registered(Map<String, Primops.Emitter> emitters) throws Exception {
    for (String op : emitters.keySet()) {
      Shape shape = SHAPES.get(op);
      check(op + " registered", Primops.supported(op));
      Primops.Spec spec = Primops.spec(op);
      check(op + " formal and physical shapes", spec.arity() == shape.arity()
          && spec.results() == shape.results()
          && spec.argSlots() == shape.arity() && spec.resultSlots() == shape.results()
          && spec.argReps().equals(shape.args())
          && spec.resultReps().equals(shape.res()));
      check(op + " positive admission",
          admit(op, shape.args().get(0), shape.arity(), shape.res()) == null);
    }
    Doc doc = readFixture("MmPositive.jstg.json");
    int accepted = 0;
    for (Item item : doc.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        String refusal =
            new Admission(Map.of("MMinMax", doc)).admitBind(doc, bind).refusal();
        Expr body = ((Closure) bind.rhs()).body();
        check("positive fixture admits " + ((OpE) body).op().name(), refusal == null);
        accepted++;
      }
    }
    check("positive fixture admits all 4 binds", accepted == 4);
    System.out.println("minmax registered/admission checks passed");
  }

  /** Execute the actual frontend/compiler fixture without deriving an oracle from Java. */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (entry.getName().endsWith(".class") || entry.getName().endsWith(".link.json")) {
          try (var input = jar.getInputStream(entry)) {
            check("duplicate program entry " + entry.getName(),
                files.putIfAbsent(entry.getName(), input.readAllBytes()) == null);
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Info entry = linker.link("FpExactSlice", "entry", 1, List.of("int"), List.of("int"));
    List<String> expected = Files.readAllLines(nativeOutput);
    check("native corpus contains all 196 fixed observations", expected.size() == 196);
    // Minmax slice: the first 92 entries (0-91) only.
    for (int index = 0; index < 92; index++) {
      String line = expected.get(index);
      check("native observation index " + index, line.startsWith(index + " "));
      Fiber fiber = new Fiber(100_000, 1000, true);
      check("reserve STOP frame", fiber.reserve(0, 1));
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = index;
      fiber.next = entry;
      check("compiled Haskell execution " + index, Dispatcher.run(fiber) == Abi.DONE);
      check("compiled Haskell fault clear " + index, fiber.faultMessage() == null);
      String actual = index + " " + fiber.w[0];
      if (UNDEF_INDICES.contains(index)) {
        // Vendor-unspecified or native-undefined: record both sides, assert neither.
        System.out.println("UNDEF " + index + " native=" + line.substring((index + " ").length())
            + " jvm=" + fiber.w[0]);
        continue;
      }
      // Exact output comparison preserves the previously fixed observation
      // policy, including signed-zero bits and the fixture's NaN predicates.
      check("native/JVM mismatch: expected=" + line + " actual=" + actual, line.equals(actual));
      System.out.println(actual);
    }
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    // Fail closed: no arguments, exactly one simple mode, or exactly the
    // three --haskell arguments. Anything else is refused, never coerced.
    boolean simple = args.length == 0
        || (args.length == 1 && (args[0].equals("family")
            || args[0].equals("registered") || args[0].equals("observations")
            || args[0].equals("refusals")));
    if (!simple) {
      System.err.println("usage: MinMaxCheck [family|registered|observations|refusals]");
      System.err.println("   or: MinMaxCheck --haskell PROGRAM.jar NATIVE.txt");
      System.exit(2);
      throw new AssertionError("unreachable");
    }
    String mode = args.length == 0 ? "family" : args[0];
    Map<String, Primops.Emitter> emitters = emitters();
    if (mode.equals("registered")) {
      registered(emitters);
      return;
    }
    if (mode.equals("refusals")) {
      refusals();
      return;
    }
    check("known mode", mode.equals("family") || mode.equals("observations"));
    check("92 min/max probes", PROBES.size() == 92);
    Map<String, MethodHandle> code = new LinkedHashMap<>();
    for (var entry : emitters.entrySet()) {
      code.put(entry.getKey(), emitted(entry.getKey(), entry.getValue()));
    }
    int index = 0;
    for (Probe p : PROBES) {
      long result = observe(p, code.get(p.op()));
      check(p.op() + " " + p.name() + ": expected=" + Long.toHexString(p.expected())
          + " actual=" + Long.toHexString(result), result == p.expected());
      // Every observation corresponds to one fixed Haskell entry index.
      if (mode.equals("observations")) {
        System.out.println(index + " " + result);
      }
      index++;
    }
    if (mode.equals("family")) {
      System.out.println("minmax checks passed: 4 verified emitters, "
          + index + " edges (24 P2/P3 observations pinned, "
          + "observation-only in haskell mode)");
    }
  }
}
