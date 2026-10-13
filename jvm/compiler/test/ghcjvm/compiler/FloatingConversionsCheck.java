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
 * Goal 0024 float-conversions slice: real family emitters, verifier,
 * relocated physical slots and fixed IEEE edges for {@code sqrtFloat#},
 * {@code float2Int#}, {@code float2Double#} and {@code double2Float#}.
 * All four are unary one-word-slot pure primops. The observations mode
 * matches the separately compiled Haskell fixture; NaN observations are
 * predicates, never payloads. Indices 27-31 (float2Int# out of range,
 * infinities, NaN) are native-undefined observation-only cases: family
 * mode pins the JVM {@code f2l} behaviour (saturate, NaN to zero) as
 * JVM-defined, while haskell mode records both sides without asserting.
 * Registered mode additionally checks the shared Spec/admission owner
 * wiring once the coordinator wires the four Spec rows.
 */
public final class FloatingConversionsCheck {
  private FloatingConversionsCheck() {}

  private record Probe(String op, String name, long x, long expected, boolean nan, boolean undef) {}

  // Every observation corresponds to one fixed Haskell entry index, in order.
  // sqrtFloat# expectations pin the double-intermediate seam on these fixed
  // edges only. A C sweep was reported over 2139095040 non-negative finite
  // patterns incl +0 with zero observed double-rounding divergences, but no
  // retained run record exists, so no universal sqrtf claim is made here.
  private static final List<Probe> PROBES = List.of(
      new Probe("sqrtFloat#", "plus-zero", 0x00000000L, 0x00000000L, false, false),
      new Probe("sqrtFloat#", "minus-zero", 0x80000000L, 0x80000000L, false, false),
      new Probe("sqrtFloat#", "one", 0x3f800000L, 0x3f800000L, false, false),
      new Probe("sqrtFloat#", "four", 0x40800000L, 0x40000000L, false, false),
      new Probe("sqrtFloat#", "two", 0x40000000L, 0x3fb504f3L, false, false),
      new Probe("sqrtFloat#", "min-subnormal", 0x00000001L, 0x1a3504f3L, false, false),
      new Probe("sqrtFloat#", "max-subnormal", 0x007fffffL, 0x1fffffffL, false, false),
      new Probe("sqrtFloat#", "min-normal", 0x00800000L, 0x20000000L, false, false),
      new Probe("sqrtFloat#", "max-float", 0x7f7fffffL, 0x5f7fffffL, false, false),
      new Probe("sqrtFloat#", "plus-infinity", 0x7f800000L, 0x7f800000L, false, false),
      new Probe("sqrtFloat#", "negative-one", 0xbf800000L, 0x1L, true, false),
      new Probe("sqrtFloat#", "minus-infinity", 0xff800000L, 0x1L, true, false),
      new Probe("sqrtFloat#", "nan-input", 0x7fc12345L, 0x1L, true, false),
      new Probe("sqrtFloat#", "negative-subnormal", 0x80000001L, 0x1L, true, false),
      new Probe("sqrtFloat#", "half", 0x3f000000L, 0x3f3504f3L, false, false),
      new Probe("sqrtFloat#", "tenth-float", 0x3dcccccdL, 0x3ea1e89bL, false, false),
      new Probe("float2Int#", "plus-zero", 0x00000000L, 0L, false, false),
      new Probe("float2Int#", "minus-zero", 0x80000000L, 0L, false, false),
      new Probe("float2Int#", "one-and-half", 0x3fc00000L, 1L, false, false),
      new Probe("float2Int#", "minus-one-and-half", 0xbfc00000L, -1L, false, false),
      new Probe("float2Int#", "below-two", 0x3fffffffL, 1L, false, false),
      new Probe("float2Int#", "above-minus-two", 0xbfffffffL, -1L, false, false),
      new Probe("float2Int#", "two-to-62", 0x5e800000L, 4611686018427387904L, false, false),
      new Probe("float2Int#", "minus-two-to-63", 0xdf000000L, 0x8000000000000000L, false, false),
      new Probe("float2Int#", "largest-below-two-to-63", 0x5effffffL, 9223371487098961920L, false, false),
      new Probe("float2Int#", "fraction-123", 0x42f6e979L, 123L, false, false),
      new Probe("float2Int#", "minus-fraction-zero", 0xbf666666L, 0L, false, false),
      new Probe("float2Int#", "below-minus-two-to-63", 0xdf000001L, 0x8000000000000000L, false, true),
      new Probe("float2Int#", "plus-two-to-63", 0x5f000000L, 0x7fffffffffffffffL, false, true),
      new Probe("float2Int#", "plus-infinity", 0x7f800000L, 0x7fffffffffffffffL, false, true),
      new Probe("float2Int#", "minus-infinity", 0xff800000L, 0x8000000000000000L, false, true),
      new Probe("float2Int#", "nan-input", 0x7fc00000L, 0L, false, true),
      new Probe("float2Double#", "plus-zero", 0x00000000L, 0x0000000000000000L, false, false),
      new Probe("float2Double#", "minus-zero", 0x80000000L, 0x8000000000000000L, false, false),
      new Probe("float2Double#", "one", 0x3f800000L, 0x3ff0000000000000L, false, false),
      new Probe("float2Double#", "minus-one", 0xbf800000L, 0xbff0000000000000L, false, false),
      new Probe("float2Double#", "min-subnormal", 0x00000001L, 0x36a0000000000000L, false, false),
      new Probe("float2Double#", "max-subnormal", 0x007fffffL, 0x380fffffc0000000L, false, false),
      new Probe("float2Double#", "min-normal", 0x00800000L, 0x3810000000000000L, false, false),
      new Probe("float2Double#", "max-float", 0x7f7fffffL, 0x47efffffe0000000L, false, false),
      new Probe("float2Double#", "tenth-float", 0x3dcccccdL, 0x3fb99999a0000000L, false, false),
      new Probe("float2Double#", "two-and-half", 0x40200000L, 0x4004000000000000L, false, false),
      new Probe("float2Double#", "one-plus-ulp", 0x3f800001L, 0x3ff0000020000000L, false, false),
      new Probe("float2Double#", "plus-infinity", 0x7f800000L, 0x7ff0000000000000L, false, false),
      new Probe("float2Double#", "minus-infinity", 0xff800000L, 0xfff0000000000000L, false, false),
      new Probe("float2Double#", "nan-canonical", 0x7fc00000L, 0x1L, true, false),
      new Probe("float2Double#", "nan-payload", 0x7fc12345L, 0x1L, true, false),
      new Probe("float2Double#", "minus-max-float", 0xff7fffffL, 0xc7efffffe0000000L, false, false),
      new Probe("double2Float#", "plus-zero", 0x0000000000000000L, 0x00000000L, false, false),
      new Probe("double2Float#", "minus-zero", 0x8000000000000000L, 0x80000000L, false, false),
      new Probe("double2Float#", "one", 0x3ff0000000000000L, 0x3f800000L, false, false),
      new Probe("double2Float#", "tenth-double", 0x3fb999999999999aL, 0x3dcccccdL, false, false),
      new Probe("double2Float#", "midpoint-even-to-one", 0x3ff0000010000000L, 0x3f800000L, false, false),
      new Probe("double2Float#", "midpoint-even-to-two-ulp", 0x3ff0000030000000L, 0x3f800002L, false, false),
      new Probe("double2Float#", "half-min-subnormal", 0x3690000000000000L, 0x00000000L, false, false),
      new Probe("double2Float#", "three-half-min-subnormal", 0x36a8000000000000L, 0x00000002L, false, false),
      new Probe("double2Float#", "double-min-subnormal", 0x0000000000000001L, 0x00000000L, false, false),
      new Probe("double2Float#", "double-max", 0x7fefffffffffffffL, 0x7f800000L, false, false),
      new Probe("double2Float#", "overflow-below-threshold", 0x47efffffefffffffL, 0x7f7fffffL, false, false),
      new Probe("double2Float#", "overflow-at-threshold", 0x47effffff0000000L, 0x7f800000L, false, false),
      new Probe("double2Float#", "overflow-above-threshold", 0x47effffff0000001L, 0x7f800000L, false, false),
      new Probe("double2Float#", "plus-infinity", 0x7ff0000000000000L, 0x7f800000L, false, false),
      new Probe("double2Float#", "minus-infinity", 0xfff0000000000000L, 0xff800000L, false, false),
      new Probe("double2Float#", "nan-input", 0x7ff8123456789abcL, 0x1L, true, false));

  /** Native-undefined float2Int# indices: recorded, never asserted, in haskell mode. */
  private static final Set<Integer> UNDEF_INDICES = Set.of(27, 28, 29, 30, 31);

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
  }

  private static Map<String, Primops.Emitter> emitters() {
    FloatFamily floats = new FloatFamily();
    DoubleFamily doubles = new DoubleFamily();
    check("family identities", floats.id().equals("float") && doubles.id().equals("double"));
    check("pure emitters", floats.handlers().isEmpty() && doubles.handlers().isEmpty()
        && floats.codegenOwned().isEmpty() && doubles.codegenOwned().isEmpty()
        && floats.controlEffects().isEmpty() && doubles.controlEffects().isEmpty());
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (String op : List.of("sqrtFloat#", "float2Int#", "float2Double#", "double2Float#")) {
      Primops.Emitter emitter =
          (op.equals("double2Float#") ? doubles : floats).emitters().get(op);
      check("missing emitter " + op, emitter != null);
      out.put(op, emitter);
    }
    return out;
  }

  private static MethodHandle emitted(String op, Primops.Emitter emitter) throws Exception {
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.FloatingConversionsExactStub");
    ClassDesc word = ConstantDescs.CD_long;
    MethodTypeDesc type = MethodTypeDesc.of(word.arrayType(), word);
    byte[] bytes = ClassFile.of().build(owner, cl -> cl.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          // Relocated nonadjacent locals expose hardcoded argument/result slots.
          cb.lload(0); cb.lstore(9);
          cb.lconst_0(); cb.lstore(0);
          cb.ldc(0x123456789abcdef0L); cb.lstore(19);
          cb.ldc(0x0fedcba987654321L); cb.lstore(23);
          emitter.emit(cb, new int[] {9}, new int[] {21});
          cb.iconst_3(); cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup(); cb.iconst_0(); cb.lload(21); cb.lastore();
          cb.dup(); cb.iconst_1(); cb.lload(19); cb.lastore();
          cb.dup(); cb.iconst_2(); cb.lload(23); cb.lastore();
          cb.areturn();
        }));
    check(op + " classfile verifier", ClassFile.of().verify(bytes).isEmpty());
    long mathCalls = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals("java/lang/Math"))
        .count();
    if (op.equals("sqrtFloat#")) {
      check(op + " exactly one Math.sqrt call", mathCalls == 1);
    } else {
      check(op + " pure bytecode without Math calls", mathCalls == 0);
    }
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(long[].class, long.class));
  }

  private static long observe(Probe p, MethodHandle code) throws Throwable {
    long[] values = (long[]) code.invokeExact(p.x());
    check(p.op() + " result slot neighbors", values[1] == 0x123456789abcdef0L
        && values[2] == 0x0fedcba987654321L);
    long bits = values[0];
    return switch (p.op()) {
      case "sqrtFloat#", "double2Float#" -> {
        check(p.op() + " zero extended binary32", (bits & 0xffffffff00000000L) == 0);
        yield p.nan() ? (Float.isNaN(Float.intBitsToFloat((int) bits)) ? 1 : 0) : bits;
      }
      case "float2Double#" ->
        p.nan() ? (Double.isNaN(Double.longBitsToDouble(bits)) ? 1 : 0) : bits;
      default -> bits;
    };
  }

  private static String admit(String op, Rep argRep, int args, List<Rep> results) {
    Ident top = new Ident("top", "binding", "u", "M", "v", "f", null, -1);
    Ident arg = new Ident("arg", "binding", "u", null, "v", "x", null, -1);
    Binder parameter = new Binder(arg, List.of(argRep), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        java.util.Collections.nCopies(args, new VarArg(arg)), results, null);
    Rep topRep = results.isEmpty() ? argRep : results.get(0);
    Bind bind = new Bind(new Binder(top, List.of(topRep), true),
        new Closure("reentrant", "none", List.of(), List.of(parameter), body,
            List.of(topRep), false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind).refusal();
  }

  private static void registered(Map<String, Primops.Emitter> emitters) {
    Map<String, List<Rep>> lanes = Map.of(
        "sqrtFloat#", List.of(Rep.FLOAT, Rep.FLOAT),
        "float2Int#", List.of(Rep.FLOAT, Rep.INT),
        "float2Double#", List.of(Rep.FLOAT, Rep.DOUBLE),
        "double2Float#", List.of(Rep.DOUBLE, Rep.FLOAT));
    for (String op : emitters.keySet()) {
      Rep arg = lanes.get(op).get(0);
      Rep res = lanes.get(op).get(1);
      check(op + " registered", Primops.supported(op));
      Primops.Spec spec = Primops.spec(op);
      check(op + " formal and physical shapes", spec.arity() == 1 && spec.results() == 1
          && spec.argSlots() == 1 && spec.resultSlots() == 1
          && spec.argReps().equals(List.of(arg))
          && spec.resultReps().equals(List.of(res)));
      Rep wrongArg = arg == Rep.FLOAT ? Rep.INT : Rep.FLOAT;
      Rep wrongRes = res == Rep.FLOAT ? Rep.INT : Rep.FLOAT;
      check(op + " positive admission", admit(op, arg, 1, List.of(res)) == null);
      check(op + " refuse zero arguments", admit(op, arg, 0, List.of(res)) != null);
      check(op + " refuse two arguments", admit(op, arg, 2, List.of(res)) != null);
      check(op + " refuse zero results", admit(op, arg, 1, List.of()) != null);
      check(op + " refuse two results", admit(op, arg, 1, List.of(res, res)) != null);
      check(op + " refuse wrong argument lane", admit(op, wrongArg, 1, List.of(res)) != null);
      check(op + " refuse wrong result lane", admit(op, arg, 1, List.of(wrongRes)) != null);
    }
    System.out.println("floating-conversions registered/admission checks passed");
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
    Info entry = linker.link("FloatingConversionsSlice", "entry", 1, List.of("int"), List.of("int"));
    List<String> expected = Files.readAllLines(nativeOutput);
    check("native corpus contains all 64 fixed observations", expected.size() == 64);
    for (int index = 0; index < 64; index++) {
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
        // Native-undefined: record both sides, assert neither direction.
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
    String mode = args.length == 0 ? "family" : args[0];
    Map<String, Primops.Emitter> emitters = emitters();
    if (mode.equals("registered")) {
      registered(emitters);
      return;
    }
    check("known mode", mode.equals("family") || mode.equals("observations"));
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
      System.out.println("floating-conversions checks passed: 4 verified emitters, "
          + index + " edges (5 f2i JVM-defined observations)");
    }
  }
}
