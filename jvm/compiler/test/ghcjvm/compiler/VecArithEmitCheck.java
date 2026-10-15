// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.VecArithOps;
import ghcjvm.rts.VecCarrier;
import java.lang.classfile.ClassFile;
import java.lang.classfile.Opcode;
import java.lang.classfile.instruction.FieldInstruction;
import java.lang.classfile.instruction.InvokeInstruction;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

/**
 * Goal 0024 SIMD-ARITH emit check: the 114 {@link VecArithFamily} emitters
 * through local Specs (frozen shapes, not live registration) with relocated
 * slots and decoys. Every stub is verified, its exact RTS call shape is
 * asserted from the classfile (one {@code VecArithOps} call and nothing
 * else), and behavior is run: emitted results must equal the direct {@link
 * VecArithOps} call on the same carriers (this isolates the emitter wiring;
 * lane VALUES are pinned by {@code ghcjvm.rts.VecArithCheck} and the
 * scalar-model differential, whose NaN lanes compare {@code isNaN} ONLY with
 * payload/sign hardware-defined and documented target-defined).
 *
 * <p>Refusal fixtures and the inline admission battery are regime-aware:
 * pre-integration every admission refuses naming the missing support,
 * post-integration malformed shapes refuse as shape mismatches. Fixtures
 * live under {@code tests/primops/fixtures/vecarith/} (repo-root
 * relative): the S2b fixture golden holds an exact allowlist over the
 * compiler-test fixtures directory, so this slice keeps its {@code
 * .jstg.json} documents out of that census.
 *
 * <p>Modes: default runs {@code family} + {@code refusals}; {@code
 * registered} proves live {@code Primops.spec} shapes, positive admission,
 * AND the negative battery with its specific arity/operand/result
 * diagnostics (post-coordinator wiring; red on the parent, which is the
 * failing-first signal). {@code --survival <jstg.json>...} audits O0/O1
 * primop survival on EMITTED documents (coordinator heavy): source
 * call-site presence alone is not primop coverage. Run: {@code timeout
 * 120 java -Xmx1g -cp <classes> ghcjvm.compiler.VecArithEmitCheck
 * [family|refusals|registered]} from the repository root.
 */
public final class VecArithEmitCheck {
  private VecArithEmitCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  /** Template base name, RTS method, and kind-suffix indices (pinned order). */
  private record Template(String base, String method, int[] kinds, boolean binary) {}

  private static final List<Template> TEMPLATES = List.of(
      new Template("plus", "add", allKinds(), true),
      new Template("minus", "sub", allKinds(), true),
      new Template("times", "mul", allKinds(), true),
      new Template("divide", "div", VecArithFamily.FLOAT_KINDS.clone(), true),
      new Template("negate", "neg", VecArithFamily.SIGNED_KINDS.clone(), false));

  private static int[] allKinds() {
    int[] kinds = new int[VecArithFamily.KIND_SUFFIXES.length];
    for (int i = 0; i < kinds.length; i++) {
      kinds[i] = i;
    }
    return kinds;
  }

  /** Concrete name to template (114 entries). */
  private static final Map<String, Template> BY_NAME = buildByName();

  private static Map<String, Template> buildByName() {
    Map<String, Template> out = new LinkedHashMap<>();
    for (Template t : TEMPLATES) {
      for (int kind : t.kinds()) {
        String name = t.base() + VecArithFamily.KIND_SUFFIXES[kind] + "#";
        if (out.put(name, t) != null) {
          throw new AssertionError("duplicate concrete name " + name);
        }
      }
    }
    return Map.copyOf(out);
  }

  private static final Set<String> NAMES = BY_NAME.keySet();

  /** Concrete name to carrier kind, re-derived from the name spelling. */
  private static VecCarrier.Kind kindOf(String name) {
    Template t = BY_NAME.get(name);
    if (t == null) {
      throw new AssertionError("unknown op " + name);
    }
    String suffix = name.substring(t.base().length(), name.length() - 1);
    int at = suffix.indexOf('X');
    String elem = suffix.substring(0, at);
    int lanes = Integer.parseInt(suffix.substring(at + 1));
    int elemBits = switch (elem) {
      case "Int8", "Word8" -> 8;
      case "Int16", "Word16" -> 16;
      case "Int32", "Word32", "Float" -> 32;
      case "Int64", "Word64", "Double" -> 64;
      default -> throw new AssertionError("bad element " + elem);
    };
    boolean signed = elem.startsWith("Int");
    boolean isFloat = elem.equals("Float") || elem.equals("Double");
    for (VecCarrier.Kind kind : VecCarrier.Kind.values()) {
      if (kind.lanes == lanes && kind.elemBits == elemBits
          && kind.signed == signed && kind.isFloat == isFloat) {
        // The name spelling must also round-trip through the family table
        // (enum order differs from pinned order, so compare spellings).
        boolean tabled = false;
        for (String s : VecArithFamily.KIND_SUFFIXES) {
          tabled |= s.equals(suffix);
        }
        if (!tabled) {
          throw new AssertionError("suffix not tabled: " + suffix);
        }
        return kind;
      }
    }
    throw new AssertionError("no kind for " + name);
  }

  /** Frozen Spec shapes: arity, results, argument reps, result reps. */
  private record Shape(int arity, int results, List<Rep> args, List<Rep> res) {}

  private static Rep vecRep(VecCarrier.Kind kind) {
    String elem = switch (kind.elemBits) {
      case 8 -> kind.signed ? "int8" : "word8";
      case 16 -> kind.signed ? "int16" : "word16";
      case 32 -> kind.isFloat ? "float" : (kind.signed ? "int32" : "word32");
      default -> kind.isFloat ? "double" : (kind.signed ? "int64" : "word64");
    };
    return Rep.vec(kind.lanes, elem);
  }

  private static final Map<String, Shape> SHAPES = buildShapes();

  private static Map<String, Shape> buildShapes() {
    Map<String, Shape> out = new LinkedHashMap<>();
    for (String name : NAMES) {
      Template t = BY_NAME.get(name);
      Rep vec = vecRep(kindOf(name));
      if (t.binary()) {
        out.put(name, new Shape(2, 1, List.of(vec, vec), List.of(vec)));
      } else {
        out.put(name, new Shape(1, 1, List.of(vec), List.of(vec)));
      }
    }
    return Map.copyOf(out);
  }

  private static final List<String> REFUSE_FIXTURES = List.of(
      "VecArithRefuseArity.jstg.json", "VecArithRefuseRep.jstg.json",
      "VecArithRefuseCount.jstg.json", "VecArithRefuseElement.jstg.json");

  private static void familyIdentity() {
    VecArithFamily family = new VecArithFamily();
    check("family-identity", family.id().equals("vecarith"));
    check("family-114-names", NAMES.size() == 114);
    check("family-114-emitters", family.emitters().keySet().equals(NAMES));
    check("family-no-dispatch", family.handlers().isEmpty()
        && family.codegenOwned().isEmpty() && family.controlEffects().isEmpty());
    // Semantic name/Kind mapping (object identity is an implementation
    // detail): the family's tabled enum constant per concrete name equals
    // the spelling-derived carrier kind, and every tabled name resolves.
    check("family-kind-tables-parallel",
        VecArithFamily.KIND_SUFFIXES.length == VecArithFamily.KIND_ENUMS.length);
    Set<String> distinctEnums = new TreeSet<>();
    for (String e : VecArithFamily.KIND_ENUMS) {
      boolean resolves;
      try {
        VecCarrier.Kind.valueOf(e);
        resolves = true;
      } catch (IllegalArgumentException bad) {
        resolves = false;
      }
      check("family-kind-enum-resolves-" + e, resolves);
      distinctEnums.add(e);
    }
    check("family-kind-enums-distinct-30", distinctEnums.size() == 30);
    Map<String, String> suffixToEnum = new LinkedHashMap<>();
    for (int i = 0; i < VecArithFamily.KIND_SUFFIXES.length; i++) {
      suffixToEnum.put(VecArithFamily.KIND_SUFFIXES[i], VecArithFamily.KIND_ENUMS[i]);
    }
    for (String name : NAMES.stream().sorted().toList()) {
      Template t = BY_NAME.get(name);
      String suffix = name.substring(t.base().length(), name.length() - 1);
      String tabled = suffixToEnum.get(suffix);
      check("family-kind-mapping-" + name,
          tabled != null && tabled.equals(kindOf(name).name()));
    }
    // Template-to-helper mapping is pinned per name by the emitted
    // single-RTS-call checks in runAllEmitters (plus->add, minus->sub,
    // times->mul, divide->div, negate->neg), not by object identity.
  }

  private static Primops.Spec localSpec(String name) {
    Shape shape = SHAPES.get(name);
    if (shape == null) {
      throw new AssertionError("unknown op " + name);
    }
    Primops.Emitter emitter = new VecArithFamily().emitters().get(name);
    if (emitter == null) {
      throw new AssertionError("missing emitter " + name);
    }
    return new Primops.Spec(shape.arity(), shape.results(), shape.args(), shape.res(), emitter);
  }

  private static void specShapes() {
    for (String name : NAMES.stream().sorted().toList()) {
      Primops.Spec s = localSpec(name);
      Shape shape = SHAPES.get(name);
      check("shape-" + name, s.arity() == shape.arity() && s.results() == shape.results()
          && s.argSlots() == shape.args().size() && s.resultSlots() == 1
          && s.argReps().equals(shape.args()) && s.resultReps().equals(shape.res()));
    }
  }

  private static long rtsInvokes(byte[] bytes, String owner, String method) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals(owner)
            && invoke.method().name().stringValue().equals(method))
        .count();
  }

  private static long allInvokes(byte[] bytes) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof InvokeInstruction)
        .count();
  }

  /**
   * Counts {@code getstatic VecCarrier$Kind} loads in the stub: all of them
   * when {@code kindEnum} is null, or only the named constant otherwise.
   */
  private static long kindGetstatics(byte[] bytes, String kindEnum) {
    return ClassFile.of().parse(bytes).methods().stream()
        .flatMap(m -> m.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof FieldInstruction field
            && field.opcode() == Opcode.GETSTATIC
            && field.field().owner().asInternalName().equals("ghcjvm/rts/VecCarrier$Kind")
            && (kindEnum == null || field.field().name().stringValue().equals(kindEnum)))
        .count();
  }

  private static MethodHandles.Lookup hidden(byte[] bytes, String tag) throws Exception {
    if (!ClassFile.of().verify(bytes).isEmpty()) {
      throw new AssertionError("verify failed " + tag);
    }
    return MethodHandles.lookup().defineHiddenClass(bytes, true);
  }

  /**
   * Emit an (Object, Object) {@code ->} Object[] binary stub with relocated
   * slots and long decoys; the array carries the result plus the decoys so
   * slot confusion is observable.
   */
  private static MethodHandle emitBinary(
      String tag, Primops.Spec spec, String method, String kindEnum) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.VecArithStub" + tag);
    ClassDesc obj = ConstantDescs.CD_Object;
    MethodTypeDesc type =
        MethodTypeDesc.of(obj.arrayType(), obj, obj);
    MethodTypeDesc valueOf = MethodTypeDesc.of(ConstantDescs.CD_Long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("run", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.aload(1);
          cb.astore(5);
          cb.aconst_null();
          cb.astore(0);
          cb.aconst_null();
          cb.astore(1);
          cb.ldc(0x123456789abcdef0L);
          cb.lstore(12);
          cb.ldc(0x0fedcba987654321L);
          cb.lstore(14);
          spec.emitter().emit(cb, new int[] {4, 5}, new int[] {10});
          cb.iconst_3();
          cb.anewarray(obj);
          cb.dup();
          cb.iconst_0();
          cb.aload(10);
          cb.aastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(12);
          cb.invokestatic(ConstantDescs.CD_Long, "valueOf", valueOf);
          cb.aastore();
          cb.dup();
          cb.iconst_2();
          cb.lload(14);
          cb.invokestatic(ConstantDescs.CD_Long, "valueOf", valueOf);
          cb.aastore();
          cb.areturn();
        }));
    MethodHandles.Lookup lookup = hidden(bytes, tag);
    check(tag + "-single-rts-call " + method,
        rtsInvokes(bytes, "ghcjvm/rts/VecArithOps", method) == 1);
    check(tag + "-kind-getstatic " + kindEnum,
        kindGetstatics(bytes, null) == 1 && kindGetstatics(bytes, kindEnum) == 1);
    return lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(Object[].class, Object.class, Object.class));
  }

  /** Emit an (Object) {@code ->} Object[] unary stub, same discipline. */
  private static MethodHandle emitUnary(
      String tag, Primops.Spec spec, String method, String kindEnum) throws Exception {
    ClassDesc cls = ClassDesc.of("ghcjvm.compiler.VecArithStub" + tag);
    ClassDesc obj = ConstantDescs.CD_Object;
    MethodTypeDesc type = MethodTypeDesc.of(obj.arrayType(), obj);
    MethodTypeDesc valueOf = MethodTypeDesc.of(ConstantDescs.CD_Long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cls, clb ->
        clb.withMethodBody("run", type, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          cb.aload(0);
          cb.astore(4);
          cb.aconst_null();
          cb.astore(0);
          cb.ldc(0x123456789abcdef0L);
          cb.lstore(12);
          cb.ldc(0x0fedcba987654321L);
          cb.lstore(14);
          spec.emitter().emit(cb, new int[] {4}, new int[] {10});
          cb.iconst_3();
          cb.anewarray(obj);
          cb.dup();
          cb.iconst_0();
          cb.aload(10);
          cb.aastore();
          cb.dup();
          cb.iconst_1();
          cb.lload(12);
          cb.invokestatic(ConstantDescs.CD_Long, "valueOf", valueOf);
          cb.aastore();
          cb.dup();
          cb.iconst_2();
          cb.lload(14);
          cb.invokestatic(ConstantDescs.CD_Long, "valueOf", valueOf);
          cb.aastore();
          cb.areturn();
        }));
    MethodHandles.Lookup lookup = hidden(bytes, tag);
    check(tag + "-single-rts-call " + method,
        rtsInvokes(bytes, "ghcjvm/rts/VecArithOps", method) == 1);
    check(tag + "-kind-getstatic " + kindEnum,
        kindGetstatics(bytes, null) == 1 && kindGetstatics(bytes, kindEnum) == 1);
    return lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(Object[].class, Object.class));
  }

  private static Object[] runBinary(MethodHandle mh, Object x, Object y) throws Throwable {
    return (Object[]) mh.invokeExact(x, y);
  }

  private static Object[] runUnary(MethodHandle mh, Object x) throws Throwable {
    return (Object[]) mh.invokeExact(x);
  }

  private static VecCarrier emittedResult(Object[] cells) {
    if (!cells[1].equals(0x123456789abcdef0L) || !cells[2].equals(0x0fedcba987654321L)) {
      throw new AssertionError("result slot neighbors clobbered");
    }
    return (VecCarrier) cells[0];
  }

  private static long laneA(VecCarrier.Kind kind) {
    if (!kind.isFloat) {
      return 3L;
    }
    return kind.elemBits == 32 ? 0x3FC00000L : 0x3FF8000000000000L;
  }

  private static long laneB(VecCarrier.Kind kind) {
    if (!kind.isFloat) {
      return 5L;
    }
    return kind.elemBits == 32 ? 0x40200000L : 0x4004000000000000L;
  }

  private static VecCarrier directCall(
      String method, VecCarrier.Kind kind, VecCarrier x, VecCarrier y) {
    return switch (method) {
      case "add" -> VecArithOps.add(kind, x, y);
      case "sub" -> VecArithOps.sub(kind, x, y);
      case "mul" -> VecArithOps.mul(kind, x, y);
      case "div" -> VecArithOps.div(kind, x, y);
      default -> throw new AssertionError("bad binary method " + method);
    };
  }

  private static String tagOf(String name) {
    return name.replace("#", "").replace("X", "x");
  }

  /** Emit, verify, call-shape-pin, and run every one of the 114 emitters. */
  private static void runAllEmitters() throws Throwable {
    for (String name : NAMES.stream().sorted().toList()) {
      Template t = BY_NAME.get(name);
      VecCarrier.Kind kind = kindOf(name);
      VecCarrier x = VecCarrier.broadcast(kind, laneA(kind));
      if (t.binary()) {
        VecCarrier y = VecCarrier.broadcast(kind, laneB(kind));
        MethodHandle mh = emitBinary(tagOf(name), localSpec(name), t.method(), kind.name());
        VecCarrier got = emittedResult(runBinary(mh, x, y));
        VecCarrier want = directCall(t.method(), kind, x, y);
        check("run-" + name, got.equals(want) && got.kind() == kind);
      } else {
        MethodHandle mh = emitUnary(tagOf(name), localSpec(name), t.method(), kind.name());
        VecCarrier got = emittedResult(runUnary(mh, x));
        VecCarrier want = VecArithOps.neg(kind, x);
        check("run-" + name, got.equals(want) && got.kind() == kind);
      }
    }
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expectEmit(String name, String fragment, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      Throwable cause = failure instanceof java.lang.invoke.WrongMethodTypeException
          ? failure
          : (failure.getCause() != null ? failure.getCause() : failure);
      // MethodHandle.invokeExact wraps checked failures; the RTS refusal
      // (IllegalArgumentException) may arrive directly or as the cause.
      Throwable checkable = failure instanceof IllegalArgumentException ? failure : cause;
      if (checkable instanceof IllegalArgumentException ex
          && ex.getMessage() != null && ex.getMessage().contains(fragment)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected IllegalArgumentException(" + fragment + ") got "
          + failure, failure);
    }
    throw new AssertionError(name + ": expected refusal");
  }

  /** Neighboring lane count in the same element family (for width probes). */
  private static VecCarrier.Kind neighborKind(VecCarrier.Kind kind) {
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      if (k != kind && k.elemBits == kind.elemBits && k.signed == kind.signed
          && k.isFloat == kind.isFloat) {
        return k;
      }
    }
    throw new AssertionError("no neighbor kind for " + kind);
  }

  /** Same lane count and element width, but another element family. */
  private static VecCarrier.Kind crossFamilyKind(VecCarrier.Kind kind) {
    for (VecCarrier.Kind k : VecCarrier.Kind.values()) {
      if (k != kind && k.lanes == kind.lanes && k.elemBits == kind.elemBits
          && (k.signed != kind.signed || k.isFloat != kind.isFloat)) {
        return k;
      }
    }
    throw new AssertionError("no cross-family kind for " + kind);
  }

  /** Representative fail-closed arms through emitted stubs (all 5 methods). */
  private static void negatives() throws Throwable {
    record Arm(String name) {}
    Arm[] arms = {
        new Arm("plusInt8X16#"), new Arm("minusWord8X64#"), new Arm("timesFloatX16#"),
        new Arm("divideDoubleX8#"), new Arm("negateInt8X64#"), new Arm("negateDoubleX2#"),
    };
    for (Arm arm : arms) {
      Template t = BY_NAME.get(arm.name());
      VecCarrier.Kind kind = kindOf(arm.name());
      VecCarrier x = VecCarrier.broadcast(kind, laneA(kind));
      if (t.binary()) {
        VecCarrier y = VecCarrier.broadcast(kind, laneB(kind));
        MethodHandle mh = emitBinary(
            tagOf(arm.name()) + "Neg", localSpec(arm.name()), t.method(), kind.name());
        String tag = "neg-" + arm.name();
        expectEmit(tag + "-foreign-left", "not a VecCarrier",
            () -> runBinary(mh, "nope", y));
        expectEmit(tag + "-foreign-right", "not a VecCarrier",
            () -> runBinary(mh, x, "nope"));
        expectEmit(tag + "-null", "not a VecCarrier",
            () -> runBinary(mh, null, y));
        // Kind mismatch under the baked expected kind: x matches, the
        // neighboring-count z does not, so the expected-kind gate fires.
        VecCarrier.Kind other = neighborKind(kind);
        VecCarrier z = VecCarrier.broadcast(other, laneB(other));
        expectEmit(tag + "-kind-mismatch", "expected " + kind.name() + " but got",
            () -> runBinary(mh, x, z));
        // Same WRONG kind on both operands (mismatching x/y alone cannot
        // catch this): same count/width, another element family ...
        VecCarrier.Kind wrongFamily = crossFamilyKind(kind);
        VecCarrier wa = VecCarrier.broadcast(wrongFamily, laneA(wrongFamily));
        VecCarrier wb = VecCarrier.broadcast(wrongFamily, laneB(wrongFamily));
        expectEmit(tag + "-same-wrong-kind",
            "expected " + kind.name() + " but got " + wrongFamily.name(),
            () -> runBinary(mh, wa, wb));
        // ... and wrong count/width with both operands the neighbor kind.
        VecCarrier za = VecCarrier.broadcast(other, laneA(other));
        expectEmit(tag + "-same-wrong-kind-width",
            "expected " + kind.name() + " but got " + other.name(),
            () -> runBinary(mh, za, z));
      } else {
        MethodHandle mh = emitUnary(
            tagOf(arm.name()) + "Neg", localSpec(arm.name()), t.method(), kind.name());
        String tag = "neg-" + arm.name();
        expectEmit(tag + "-foreign", "not a VecCarrier",
            () -> runUnary(mh, "nope"));
        expectEmit(tag + "-null", "not a VecCarrier",
            () -> runUnary(mh, null));
        // Wrong-kind unary probe: same element family, neighboring count.
        VecCarrier.Kind other = neighborKind(kind);
        VecCarrier z = VecCarrier.broadcast(other, laneA(other));
        expectEmit(tag + "-wrong-kind",
            "expected " + kind.name() + " but got " + other.name(),
            () -> runUnary(mh, z));
      }
    }
  }

  private static void familyMode() throws Throwable {
    familyIdentity();
    specShapes();
    runAllEmitters();
    negatives();
    System.out.println("vecarith-emit-checks " + checks);
  }

  // ---- Admission battery + fixtures (regime-aware, MinMax/Bap shape). ----

  private static String admit(String op, List<Rep> argReps, List<Rep> docResults) {
    Ident top = new Ident("top", "binding", "u", "M", "v", "f", null, -1);
    List<Binder> params = new ArrayList<>();
    List<Arg> args = new ArrayList<>();
    for (int i = 0; i < argReps.size(); i++) {
      Rep rep = argReps.get(i);
      // V3.4: ord is per (ns, parent, name); the first occurrence of each
      // distinct local name is ord 0, not a positional index.
      Ident id = new Ident("p" + i, "binding", null, null, "v", "x" + i, null, 0);
      // State# actuals carry empty reps (the zero-width JSTG encoding).
      params.add(new Binder(id, rep.isVoid() ? List.of() : List.of(rep), false));
      args.add(new VarArg(id));
    }
    if (params.isEmpty()) {
      // A closure with no arguments refuses before the primop shape is
      // reached; keep one dummy parameter so the battery always exercises
      // the primop path itself (the MinMax single-parameter precedent).
      // V3.4: the dummy's first (only) occurrence is ord 0, not 99.
      Ident dummy = new Ident("dummy", "binding", null, null, "v", "xd", null, 0);
      params.add(new Binder(dummy, List.of(Rep.INT), false));
    }
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        args, docResults, null);
    Rep first = argReps.stream().filter(r -> !r.isVoid()).findFirst().orElse(Rep.INT);
    List<Rep> typeReps = docResults.isEmpty() ? List.of(first) : docResults;
    // The committed fixtures' shape: requires vec, a lifted function
    // binder, and the intended closure result type.
    Bind bind = new Bind(new Binder(top, List.of(Rep.LIFTED), true),
        new Closure("reentrant", "none", List.of(), params, body, typeReps, false));
    Doc doc = new Doc("u", "M", List.of("vec"), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind).refusal();
  }

  private static List<Rep> docResults(String op) {
    List<Rep> out = new ArrayList<>();
    for (Rep r : SHAPES.get(op).res()) {
      if (!r.isVoid()) {
        out.add(r);
      }
    }
    return out;
  }

  /**
   * Malformed shapes must be refused in both wiring regimes
   * (refusal-preservation). Pre-registration the refusal names the missing
   * support; post-registration it must be the probe's SPECIFIC
   * arity/operand/result diagnostic (an arbitrary non-support refusal is
   * not evidence for the intended guard).
   */
  private static void checkRefused(String name, String op, String refusal, String diagnostic) {
    check(name + "-refused", refusal != null);
    if (Primops.supported(op)) {
      check(name + "-shape-mismatch", !refusal.contains("is not supported"));
      check(name + "-diagnostic", refusal.contains(diagnostic));
    } else {
      check(name + "-missing-support", refusal.contains("is not supported"));
    }
  }

  private static void refusalBattery(String op) {
    Shape shape = SHAPES.get(op);
    List<Rep> docRes = docResults(op);
    String tag = "refuse-" + op;
    checkRefused(tag + "-zero-args", op, admit(op, List.of(), docRes), "arguments, arity");
    List<Rep> surplus = new ArrayList<>(shape.args());
    surplus.add(shape.args().get(shape.args().size() - 1));
    checkRefused(tag + "-surplus-args", op, admit(op, surplus, docRes), "arguments, arity");
    if (!docRes.isEmpty()) {
      checkRefused(tag + "-zero-results", op, admit(op, shape.args(), List.of()),
          "results, expected");
      List<Rep> tooMany = new ArrayList<>(docRes);
      tooMany.add(docRes.get(0));
      checkRefused(tag + "-surplus-results", op, admit(op, shape.args(), tooMany),
          "results, expected");
      List<Rep> wrongRes = new ArrayList<>(docRes);
      wrongRes.set(wrongRes.size() - 1, Rep.INT);
      checkRefused(tag + "-wrong-result-lane", op, admit(op, shape.args(), wrongRes),
          "result 0 expects");
    }
    List<Rep> wrongArg = new ArrayList<>(shape.args());
    wrongArg.set(0, Rep.INT);
    checkRefused(tag + "-wrong-arg-lane", op, admit(op, wrongArg, docRes), "argument 0 expects");
  }

  private static Path fixture(String name) {
    Path src = Path.of("tests/primops/fixtures/vecarith/" + name);
    if (Files.isRegularFile(src)) {
      return src;
    }
    return null;
  }

  private static Doc readFixture(String name) throws Exception {
    Path path = fixture(name);
    check("fixture-present-" + name, path != null);
    return Reader.read(Files.readAllBytes(path));
  }

  /**
   * Canonical whole-document shape for the committed fixtures (V2.4/V3.4/V5.1).
   * Reader accepts structural shapes without checking singleton groups or
   * per-name ordinals, and per-bind Admission never sees the whole document;
   * without these assertions a malformed fixture (one 114-bind rec:false
   * group, positional ords) would pass silently. Asserted BEFORE any
   * behavioral (admission/shape) checks.
   */
  private static void checkCanonicalShape(Doc doc, int expectedGroups, String tag) {
    check(tag + "-requires-vec", doc.requires().equals(List.of("vec")));
    check(tag + "-module", "main".equals(doc.unit()) && "MVecArith".equals(doc.module()));
    check(tag + "-groups", doc.bindings().size() == expectedGroups);
    for (Item item : doc.bindings()) {
      check(tag + "-is-bind-group", item instanceof BindGroup);
      BindGroup group = (BindGroup) item;
      check(tag + "-nonrec", !group.rec());
      check(tag + "-singleton", group.binds().size() == 1);
      for (Bind bind : group.binds()) {
        check(tag + "-binder-exported", bind.binder().exported());
        check(tag + "-binder-reps-lifted",
            bind.binder().reps().equals(List.of(Rep.LIFTED)));
        Ident top = bind.binder().id();
        check(tag + "-binder-global", "binding".equals(top.entity())
            && "main".equals(top.unit()) && "MVecArith".equals(top.module())
            && "v".equals(top.ns()) && top.ord() < 0);
        check(tag + "-rhs-closure", bind.rhs() instanceof Closure);
        Closure cl = (Closure) bind.rhs();
        check(tag + "-free-empty", cl.free().isEmpty());
        // V3.4: the first occurrence of each distinct local name is ord 0.
        Set<String> seenNames = new java.util.HashSet<>();
        for (Binder param : cl.args()) {
          Ident id = param.id();
          check(tag + "-param-local-" + id.name(), id.isLocal() && id.ord() == 0);
          check(tag + "-param-distinct-" + id.name(), seenNames.add(id.name()));
        }
        if (cl.body() instanceof OpE op) {
          for (Arg arg : op.args()) {
            if (arg instanceof VarArg v) {
              check(tag + "-ref-ord-0-" + v.id().name(), v.id().ord() == 0);
              boolean matches = cl.args().stream().anyMatch(p ->
                  p.id().name().equals(v.id().name()) && p.id().ord() == v.id().ord());
              check(tag + "-ref-matches-binder-" + v.id().name(), matches);
            }
          }
        }
      }
    }
  }

  /** Pin the committed positive fixture shapes without needing Spec wiring. */
  private static void pinPositiveFixture() throws Exception {
    Doc doc = readFixture("VecArithPositive.jstg.json");
    checkCanonicalShape(doc, 114, "positive-canonical");
    Map<String, Shape> seen = new HashMap<>();
    for (Item item : doc.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        Expr body = ((Closure) bind.rhs()).body();
        check("positive-" + bind.binder().id().name() + "-is-primop",
            body instanceof OpE op && op.op().k().equals("primop"));
        OpE op = (OpE) body;
        Shape shape = SHAPES.get(op.op().name());
        check("positive-claims-slice-op-" + op.op().name(), shape != null);
        check("positive-" + op.op().name() + "-arg-count",
            op.args().size() == shape.arity());
        check("positive-" + op.op().name() + "-result-lanes",
            op.resultReps().equals(docResults(op.op().name())));
        List<Rep> params = ((Closure) bind.rhs()).args().stream()
            .flatMap(b -> b.reps().stream()).toList();
        List<Rep> wantArgs = new ArrayList<>();
        for (Rep r : shape.args()) {
          if (!r.isVoid()) {
            wantArgs.add(r);
          }
        }
        check("positive-" + op.op().name() + "-argument-lanes", params.equals(wantArgs));
        check("positive-" + op.op().name() + "-closure-results",
            ((Closure) bind.rhs()).typeReps().equals(docResults(op.op().name())));
        seen.put(op.op().name(), shape);
      }
    }
    check("positive-covers-all-114-ops", seen.keySet().equals(SHAPES.keySet()));
  }

  /** Post-registration diagnostic each committed refusal fixture must carry. */
  private static final Map<String, String> FIXTURE_DIAGNOSTICS = Map.of(
      "VecArithRefuseArity.jstg.json", "arguments, arity",
      "VecArithRefuseRep.jstg.json", "result 0 expects",
      "VecArithRefuseCount.jstg.json", "result 0 expects",
      "VecArithRefuseElement.jstg.json", "result 0 expects");

  /** The negative battery (inline probes + committed fixtures), any regime. */
  private static void negativeBattery() throws Exception {
    for (String op : NAMES.stream().sorted().toList()) {
      refusalBattery(op);
    }
    int files = 0;
    for (String name : REFUSE_FIXTURES) {
      Doc doc = readFixture(name);
      checkCanonicalShape(doc, 1, "canonical-" + name);
      check(name + "-single-bind-group", doc.bindings().size() == 1);
      for (Item item : doc.bindings()) {
        BindGroup group = (BindGroup) item;
        for (Bind bind : group.binds()) {
          String refusal =
              new Admission(Map.of("MVecArith", doc)).admitBind(doc, bind).refusal();
          Expr body = ((Closure) bind.rhs()).body();
          String op = ((OpE) body).op().name();
          checkRefused("fixture-" + name + "-" + op, op, refusal,
              FIXTURE_DIAGNOSTICS.get(name));
          files++;
        }
      }
    }
    check("four-refusal-fixtures-consumed", files == 4);
  }

  private static void refusalsMode() throws Exception {
    negativeBattery();
    pinPositiveFixture();
    System.out.println("vecarith refusals passed: inline shape refusals, "
        + "4 fixture refusals, positive shapes pinned");
  }

  private static void registeredMode() throws Exception {
    // Post-coordinator wiring: all 114 Specs registered with frozen shapes,
    // and the positive fixture admits. Pre-wiring Primops.spec throws
    // IllegalArgumentException("unsupported primop ..."), the failing-first red.
    for (String name : NAMES.stream().sorted().toList()) {
      Primops.Spec s = Primops.spec(name);
      Primops.Spec local = localSpec(name);
      check("registered-" + name, s.arity() == local.arity()
          && s.results() == local.results()
          && s.argReps().equals(local.argReps())
          && s.resultReps().equals(local.resultReps()));
    }
    Doc doc = readFixture("VecArithPositive.jstg.json");
    checkCanonicalShape(doc, 114, "positive-canonical-registered");
    int accepted = 0;
    for (Item item : doc.bindings()) {
      BindGroup group = (BindGroup) item;
      for (Bind bind : group.binds()) {
        String refusal =
            new Admission(Map.of("MVecArith", doc)).admitBind(doc, bind).refusal();
        Expr body = ((Closure) bind.rhs()).body();
        check("positive-admits-" + ((OpE) body).op().name(), refusal == null);
        accepted++;
      }
    }
    check("positive-admits-all-114-binds", accepted == 114);
    // Registered mode alone only proves positive Admission and Spec
    // equality: run the negative battery post-registration as well, where
    // every probe must carry its specific arity/operand/result diagnostic.
    negativeBattery();
    System.out.println("vecarith-registered 114");
  }

  private static void collectPrimops(Expr e, Set<String> out) {
    switch (e) {
      case OpE op -> {
        if ("primop".equals(op.op().k())) {
          out.add(op.op().name());
        }
      }
      case CaseE c -> {
        collectPrimops(c.scrut(), out);
        for (Alt alt : c.alts()) {
          collectPrimops(alt.rhs(), out);
        }
      }
      case LetE let -> {
        for (Bind b : let.binds()) {
          if (b.rhs() instanceof Closure cl) {
            collectPrimops(cl.body(), out);
          }
        }
        collectPrimops(let.body(), out);
      }
      case TickE tick -> collectPrimops(tick.body(), out);
      default -> {}
    }
  }

  /**
   * O0/O1 primop-survival audit over emitted JSTG documents (coordinator
   * heavy): every listed document must name all 114 concrete primops as
   * primop ops. Fixed operand construction can be optimized away, so this
   * audits the EMITTED documents at both levels, never the source text.
   */
  private static void survivalMode(List<String> paths) throws Exception {
    List<String> verdicts = new ArrayList<>();
    for (String path : paths) {
      Doc doc = Reader.read(Files.readAllBytes(Path.of(path)));
      Set<String> seen = new TreeSet<>();
      for (Item item : doc.bindings()) {
        // Only binding groups carry expressions (string items are addrs).
        if (item instanceof BindGroup group) {
          for (Bind bind : group.binds()) {
            if (bind.rhs() instanceof Closure cl) {
              collectPrimops(cl.body(), seen);
            }
          }
        }
      }
      List<String> missing =
          NAMES.stream().sorted().filter(n -> !seen.contains(n)).toList();
      String file = Path.of(path).getFileName().toString();
      long hits = NAMES.stream().filter(seen::contains).count();
      verdicts.add(file + "=" + hits + "/114");
      if (!missing.isEmpty()) {
        System.out.println("survival-missing-" + file + " " + missing);
      }
      check("survival-" + file + "-114/114", missing.isEmpty());
    }
    System.out.println("vecarith-survival " + String.join(" ", verdicts));
  }

  public static void main(String[] args) throws Throwable {
    if (args.length >= 1 && args[0].equals("--survival")) {
      if (args.length < 2) {
        System.err.println("usage: VecArithEmitCheck --survival <jstg.json>...");
        System.exit(2);
        throw new AssertionError("unreachable");
      }
      survivalMode(List.of(args).subList(1, args.length));
      return;
    }
    boolean simple = args.length == 0
        || (args.length == 1 && (args[0].equals("family")
            || args[0].equals("registered") || args[0].equals("refusals")));
    if (!simple) {
      System.err.println("usage: VecArithEmitCheck [family|refusals|registered]");
      System.exit(2);
      throw new AssertionError("unreachable");
    }
    String mode = args.length == 0 ? "both" : args[0];
    if (mode.equals("registered")) {
      registeredMode();
      return;
    }
    if (mode.equals("both") || mode.equals("family")) {
      familyMode();
    }
    if (mode.equals("both") || mode.equals("refusals")) {
      refusalsMode();
    }
  }
}
