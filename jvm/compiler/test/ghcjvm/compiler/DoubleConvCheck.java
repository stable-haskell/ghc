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
 * Goal 0024 double-conversions slice: real family emitters, verifier,
 * relocated physical slots and fixed IEEE edges for {@code double2Int#}
 * and {@code sqrtDouble#}. Both are unary one-word-slot pure primops.
 * The observations mode matches the separately compiled Haskell
 * fixture; NaN observations are predicates, never payloads. Indices
 * 15-19 (double2Int# of plus-2^63, below-minus-2^63, infinities, NaN)
 * are native-undefined observation-only cases: family mode pins the
 * JVM {@code d2l} behaviour (saturate, NaN to zero) as JVM-defined,
 * while haskell mode records both sides without asserting. Registered
 * mode checks the shared Spec/admission owner wiring.
 */
public final class DoubleConvCheck {
  private DoubleConvCheck() {}

  private record Probe(String op, String name, long x, long expected, boolean nan, boolean undef) {}

  // Every observation corresponds to one fixed Haskell entry index, in order.
  // sqrtDouble# expectations are exact raw binary64 bits; double2Int#
  // expectations are truncated values. Vendor reference:
  // primops/vendor/primops.txt.pp ("Truncates a 'Double#' value ... Results
  // are undefined if the truncation yields a value outside the range of
  // 'Int#'") and target_defined.json D5-05.
  private static final List<Probe> PROBES = List.of(
      new Probe("double2Int#", "plus-zero", 0x0000000000000000L, 0L, false, false),
      new Probe("double2Int#", "minus-zero", 0x8000000000000000L, 0L, false, false),
      new Probe("double2Int#", "one-and-half", 0x3ff8000000000000L, 1L, false, false),
      new Probe("double2Int#", "minus-one-and-half", 0xbff8000000000000L, -1L, false, false),
      new Probe("double2Int#", "below-two", 0x3fffffffffffffffL, 1L, false, false),
      new Probe("double2Int#", "above-minus-two", 0xbfffffffffffffffL, -1L, false, false),
      new Probe("double2Int#", "half", 0x3fe0000000000000L, 0L, false, false),
      new Probe("double2Int#", "minus-half", 0xbfe0000000000000L, 0L, false, false),
      new Probe("double2Int#", "fraction-123", 0x405edd2f1a9fbe77L, 123L, false, false),
      new Probe("double2Int#", "minus-fraction-123", 0xc05edd2f1a9fbe77L, -123L, false, false),
      new Probe("double2Int#", "two-to-62", 0x43d0000000000000L, 4611686018427387904L, false, false),
      new Probe("double2Int#", "minus-two-to-63", 0xc3e0000000000000L, 0x8000000000000000L, false, false),
      new Probe("double2Int#", "largest-below-two-to-63", 0x43dfffffffffffffL, 9223372036854774784L, false, false),
      new Probe("double2Int#", "nine-e18", 0x43df399b1438a100L, 9000000000000000000L, false, false),
      new Probe("double2Int#", "min-subnormal", 0x0000000000000001L, 0L, false, false),
      new Probe("double2Int#", "plus-two-to-63", 0x43e0000000000000L, 9223372036854775807L, false, true),
      new Probe("double2Int#", "below-minus-two-to-63", 0xc3e0000000000001L, 0x8000000000000000L, false, true),
      new Probe("double2Int#", "plus-infinity", 0x7ff0000000000000L, 9223372036854775807L, false, true),
      new Probe("double2Int#", "minus-infinity", 0xfff0000000000000L, 0x8000000000000000L, false, true),
      new Probe("double2Int#", "nan-input", 0x7ff8000000000000L, 0L, false, true),
      new Probe("sqrtDouble#", "plus-zero", 0x0000000000000000L, 0x0000000000000000L, false, false),
      new Probe("sqrtDouble#", "minus-zero", 0x8000000000000000L, 0x8000000000000000L, false, false),
      new Probe("sqrtDouble#", "one", 0x3ff0000000000000L, 0x3ff0000000000000L, false, false),
      new Probe("sqrtDouble#", "four", 0x4010000000000000L, 0x4000000000000000L, false, false),
      new Probe("sqrtDouble#", "two", 0x4000000000000000L, 0x3ff6a09e667f3bcdL, false, false),
      new Probe("sqrtDouble#", "half", 0x3fe0000000000000L, 0x3fe6a09e667f3bcdL, false, false),
      new Probe("sqrtDouble#", "tenth", 0x3fb999999999999aL, 0x3fd43d136248490fL, false, false),
      new Probe("sqrtDouble#", "min-subnormal", 0x0000000000000001L, 0x1e60000000000000L, false, false),
      new Probe("sqrtDouble#", "max-subnormal", 0x000fffffffffffffL, 0x1fffffffffffffffL, false, false),
      new Probe("sqrtDouble#", "min-normal", 0x0010000000000000L, 0x2000000000000000L, false, false),
      new Probe("sqrtDouble#", "max-double", 0x7fefffffffffffffL, 0x5fefffffffffffffL, false, false),
      new Probe("sqrtDouble#", "plus-infinity", 0x7ff0000000000000L, 0x7ff0000000000000L, false, false),
      new Probe("sqrtDouble#", "negative-one", 0xbff0000000000000L, 0x1L, true, false),
      new Probe("sqrtDouble#", "minus-infinity", 0xfff0000000000000L, 0x1L, true, false),
      new Probe("sqrtDouble#", "nan-input", 0x7ff8123456789abcL, 0x1L, true, false),
      new Probe("sqrtDouble#", "negative-subnormal", 0x8000000000000001L, 0x1L, true, false),
      new Probe("sqrtDouble#", "hundred", 0x4059000000000000L, 0x4024000000000000L, false, false),
      new Probe("sqrtDouble#", "quarter", 0x3fd0000000000000L, 0x3fe0000000000000L, false, false));

  /** Native-undefined double2Int# indices: recorded, never asserted, in haskell mode. */
  private static final Set<Integer> UNDEF_INDICES = Set.of(15, 16, 17, 18, 19);

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
  }

  private static Map<String, Primops.Emitter> emitters() {
    DoubleFamily doubles = new DoubleFamily();
    check("family identity", doubles.id().equals("double"));
    check("pure emitters", doubles.handlers().isEmpty()
        && doubles.codegenOwned().isEmpty() && doubles.controlEffects().isEmpty());
    Map<String, Primops.Emitter> out = new LinkedHashMap<>();
    for (String op : List.of("double2Int#", "sqrtDouble#")) {
      Primops.Emitter emitter = doubles.emitters().get(op);
      check("missing emitter " + op, emitter != null);
      out.put(op, emitter);
    }
    return out;
  }

  private static MethodHandle emitted(String op, Primops.Emitter emitter) throws Exception {
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.DoubleConvExactStub");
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
    if (op.equals("sqrtDouble#")) {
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
      case "sqrtDouble#" ->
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
        "double2Int#", List.of(Rep.DOUBLE, Rep.INT),
        "sqrtDouble#", List.of(Rep.DOUBLE, Rep.DOUBLE));
    for (String op : emitters.keySet()) {
      Rep arg = lanes.get(op).get(0);
      Rep res = lanes.get(op).get(1);
      check(op + " registered", Primops.supported(op));
      Primops.Spec spec = Primops.spec(op);
      check(op + " formal and physical shapes", spec.arity() == 1 && spec.results() == 1
          && spec.argSlots() == 1 && spec.resultSlots() == 1
          && spec.argReps().equals(List.of(arg))
          && spec.resultReps().equals(List.of(res)));
      Rep wrongArg = arg == Rep.DOUBLE ? Rep.INT : Rep.DOUBLE;
      Rep wrongRes = res == Rep.DOUBLE ? Rep.INT : Rep.DOUBLE;
      check(op + " positive admission", admit(op, arg, 1, List.of(res)) == null);
      check(op + " refuse zero arguments", admit(op, arg, 0, List.of(res)) != null);
      check(op + " refuse two arguments", admit(op, arg, 2, List.of(res)) != null);
      check(op + " refuse zero results", admit(op, arg, 1, List.of()) != null);
      check(op + " refuse two results", admit(op, arg, 1, List.of(res, res)) != null);
      check(op + " refuse wrong argument lane", admit(op, wrongArg, 1, List.of(res)) != null);
      check(op + " refuse wrong result lane", admit(op, arg, 1, List.of(wrongRes)) != null);
    }
    System.out.println("double-conv registered/admission checks passed");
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
    Info entry = linker.link("DoubleConvSlice", "entry", 1, List.of("int"), List.of("int"));
    List<String> expected = Files.readAllLines(nativeOutput);
    check("native corpus contains all 38 fixed observations", expected.size() == 38);
    for (int index = 0; index < 38; index++) {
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
    // Fail closed: no arguments, exactly one simple mode, or exactly the
    // three --haskell arguments. Anything else is refused, never coerced.
    boolean simple = args.length == 0
        || (args.length == 1 && (args[0].equals("family")
            || args[0].equals("registered") || args[0].equals("observations")));
    if (!simple) {
      System.err.println("usage: DoubleConvCheck [family|registered|observations]");
      System.err.println("   or: DoubleConvCheck --haskell PROGRAM.jar NATIVE.txt");
      System.exit(2);
      throw new AssertionError("unreachable");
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
      System.out.println("double-conv checks passed: 2 verified emitters, "
          + index + " edges (5 d2i JVM-defined observations)");
    }
  }
}
