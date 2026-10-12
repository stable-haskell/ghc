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
import java.util.jar.JarFile;

/**
 * Goal 0024 FMA slice: real family emitters, verifier, relocated physical
 * slots and fixed IEEE edges. The observations mode matches the separately
 * compiled Haskell fixture; NaN observations are predicates, never payloads.
 * Registered mode additionally checks the shared Spec/admission owner wiring.
 */
public final class FloatingNegativeFmaCheck {
  private FloatingNegativeFmaCheck() {}

  private record Probe(String op, String name, long x, long y, long z,
      long expected, boolean nan) {}

  // -(1+2^-p)*(1-2^-p)+1 = 2^(-2p), p=23 or 52, distinguishes
  // the fused sign/rounding result from a separately rounded multiply.
  private static final List<Probe> PROBES = List.of(
      new Probe("fnmaddFloat#", "simple", 0x40000000L, 0x40400000L, 0x40800000L, 0xc0000000L, false),
      new Probe("fnmaddFloat#", "fused-positive", 0x3f800001L, 0x3f7ffffeL, 0x3f800000L, 0x28800000L, false),
      new Probe("fnmaddFloat#", "plus-zero-plus-zero", 0x0L, 0x3f800000L, 0x0L, 0x0L, false),
      new Probe("fnmaddFloat#", "plus-zero-minus-zero", 0x0L, 0x3f800000L, 0x80000000L, 0x80000000L, false),
      new Probe("fnmaddFloat#", "minus-zero-plus-zero", 0x80000000L, 0x3f800000L, 0x0L, 0x0L, false),
      new Probe("fnmaddFloat#", "minus-zero-minus-zero", 0x80000000L, 0x3f800000L, 0x80000000L, 0x0L, false),
      new Probe("fnmaddFloat#", "negative-half-min-normal", 0x800000L, 0x3f000000L, 0x0L, 0x80400000L, false),
      new Probe("fnmaddFloat#", "negative-subnormal-tie-even", 0x1L, 0x3f000000L, 0x80000001L, 0x80000002L, false),
      new Probe("fnmaddFloat#", "negative-underflow-tie-even", 0x1L, 0x3f000000L, 0x80000000L, 0x80000000L, false),
      new Probe("fnmaddFloat#", "negative-overflow-cancellation", 0x7f7fffffL, 0x40000000L, 0x7f7fffffL, 0xff7fffffL, false),
      new Probe("fnmaddFloat#", "positive-infinity", 0xff800000L, 0x3f800000L, 0x0L, 0x7f800000L, false),
      new Probe("fnmaddFloat#", "negative-infinity", 0x7f800000L, 0x3f800000L, 0x0L, 0xff800000L, false),
      new Probe("fnmaddFloat#", "invalid-infinity-zero", 0x7f800000L, 0x0L, 0x3f800000L, 0x1L, true),
      new Probe("fnmaddFloat#", "nan-input", 0x7fc12345L, 0x3f800000L, 0x0L, 0x1L, true),
      new Probe("fnmaddFloat#", "exact-cancellation", 0x3f800000L, 0x3f800000L, 0x3f800000L, 0x0L, false),
      new Probe("fnmaddFloat#", "negative-x", 0xc0000000L, 0x40400000L, 0x40800000L, 0x41200000L, false),
      new Probe("fnmsubFloat#", "simple", 0x40000000L, 0x40400000L, 0x40800000L, 0xc1200000L, false),
      new Probe("fnmsubFloat#", "fused-positive", 0x3f800001L, 0x3f7ffffeL, 0xbf800000L, 0x28800000L, false),
      new Probe("fnmsubFloat#", "plus-zero-plus-zero", 0x0L, 0x3f800000L, 0x80000000L, 0x0L, false),
      new Probe("fnmsubFloat#", "plus-zero-minus-zero", 0x0L, 0x3f800000L, 0x0L, 0x80000000L, false),
      new Probe("fnmsubFloat#", "minus-zero-plus-zero", 0x80000000L, 0x3f800000L, 0x80000000L, 0x0L, false),
      new Probe("fnmsubFloat#", "minus-zero-minus-zero", 0x80000000L, 0x3f800000L, 0x0L, 0x0L, false),
      new Probe("fnmsubFloat#", "negative-half-min-normal", 0x800000L, 0x3f000000L, 0x80000000L, 0x80400000L, false),
      new Probe("fnmsubFloat#", "negative-subnormal-tie-even", 0x1L, 0x3f000000L, 0x1L, 0x80000002L, false),
      new Probe("fnmsubFloat#", "negative-underflow-tie-even", 0x1L, 0x3f000000L, 0x0L, 0x80000000L, false),
      new Probe("fnmsubFloat#", "negative-overflow-cancellation", 0x7f7fffffL, 0x40000000L, 0xff7fffffL, 0xff7fffffL, false),
      new Probe("fnmsubFloat#", "positive-infinity", 0xff800000L, 0x3f800000L, 0x80000000L, 0x7f800000L, false),
      new Probe("fnmsubFloat#", "negative-infinity", 0x7f800000L, 0x3f800000L, 0x80000000L, 0xff800000L, false),
      new Probe("fnmsubFloat#", "invalid-infinity-zero", 0x7f800000L, 0x0L, 0xbf800000L, 0x1L, true),
      new Probe("fnmsubFloat#", "nan-input", 0x7fc12345L, 0x3f800000L, 0x80000000L, 0x1L, true),
      new Probe("fnmsubFloat#", "exact-cancellation", 0x3f800000L, 0x3f800000L, 0xbf800000L, 0x0L, false),
      new Probe("fnmsubFloat#", "negative-x", 0xc0000000L, 0x40400000L, 0x40800000L, 0x40000000L, false),
      new Probe("fnmaddDouble#", "simple", 0x4000000000000000L, 0x4008000000000000L, 0x4010000000000000L, 0xc000000000000000L, false),
      new Probe("fnmaddDouble#", "fused-positive", 0x3ff0000000000001L, 0x3feffffffffffffeL, 0x3ff0000000000000L, 0x3970000000000000L, false),
      new Probe("fnmaddDouble#", "plus-zero-plus-zero", 0x0L, 0x3ff0000000000000L, 0x0L, 0x0L, false),
      new Probe("fnmaddDouble#", "plus-zero-minus-zero", 0x0L, 0x3ff0000000000000L, 0x8000000000000000L, 0x8000000000000000L, false),
      new Probe("fnmaddDouble#", "minus-zero-plus-zero", 0x8000000000000000L, 0x3ff0000000000000L, 0x0L, 0x0L, false),
      new Probe("fnmaddDouble#", "minus-zero-minus-zero", 0x8000000000000000L, 0x3ff0000000000000L, 0x8000000000000000L, 0x0L, false),
      new Probe("fnmaddDouble#", "negative-half-min-normal", 0x10000000000000L, 0x3fe0000000000000L, 0x0L, 0x8008000000000000L, false),
      new Probe("fnmaddDouble#", "negative-subnormal-tie-even", 0x1L, 0x3fe0000000000000L, 0x8000000000000001L, 0x8000000000000002L, false),
      new Probe("fnmaddDouble#", "negative-underflow-tie-even", 0x1L, 0x3fe0000000000000L, 0x8000000000000000L, 0x8000000000000000L, false),
      new Probe("fnmaddDouble#", "negative-overflow-cancellation", 0x7fefffffffffffffL, 0x4000000000000000L, 0x7fefffffffffffffL, 0xffefffffffffffffL, false),
      new Probe("fnmaddDouble#", "positive-infinity", 0xfff0000000000000L, 0x3ff0000000000000L, 0x0L, 0x7ff0000000000000L, false),
      new Probe("fnmaddDouble#", "negative-infinity", 0x7ff0000000000000L, 0x3ff0000000000000L, 0x0L, 0xfff0000000000000L, false),
      new Probe("fnmaddDouble#", "invalid-infinity-zero", 0x7ff0000000000000L, 0x0L, 0x3ff0000000000000L, 0x1L, true),
      new Probe("fnmaddDouble#", "nan-input", 0x7ff8123456789abcL, 0x3ff0000000000000L, 0x0L, 0x1L, true),
      new Probe("fnmaddDouble#", "exact-cancellation", 0x3ff0000000000000L, 0x3ff0000000000000L, 0x3ff0000000000000L, 0x0L, false),
      new Probe("fnmaddDouble#", "negative-x", 0xc000000000000000L, 0x4008000000000000L, 0x4010000000000000L, 0x4024000000000000L, false),
      new Probe("fnmsubDouble#", "simple", 0x4000000000000000L, 0x4008000000000000L, 0x4010000000000000L, 0xc024000000000000L, false),
      new Probe("fnmsubDouble#", "fused-positive", 0x3ff0000000000001L, 0x3feffffffffffffeL, 0xbff0000000000000L, 0x3970000000000000L, false),
      new Probe("fnmsubDouble#", "plus-zero-plus-zero", 0x0L, 0x3ff0000000000000L, 0x8000000000000000L, 0x0L, false),
      new Probe("fnmsubDouble#", "plus-zero-minus-zero", 0x0L, 0x3ff0000000000000L, 0x0L, 0x8000000000000000L, false),
      new Probe("fnmsubDouble#", "minus-zero-plus-zero", 0x8000000000000000L, 0x3ff0000000000000L, 0x8000000000000000L, 0x0L, false),
      new Probe("fnmsubDouble#", "minus-zero-minus-zero", 0x8000000000000000L, 0x3ff0000000000000L, 0x0L, 0x0L, false),
      new Probe("fnmsubDouble#", "negative-half-min-normal", 0x10000000000000L, 0x3fe0000000000000L, 0x8000000000000000L, 0x8008000000000000L, false),
      new Probe("fnmsubDouble#", "negative-subnormal-tie-even", 0x1L, 0x3fe0000000000000L, 0x1L, 0x8000000000000002L, false),
      new Probe("fnmsubDouble#", "negative-underflow-tie-even", 0x1L, 0x3fe0000000000000L, 0x0L, 0x8000000000000000L, false),
      new Probe("fnmsubDouble#", "negative-overflow-cancellation", 0x7fefffffffffffffL, 0x4000000000000000L, 0xffefffffffffffffL, 0xffefffffffffffffL, false),
      new Probe("fnmsubDouble#", "positive-infinity", 0xfff0000000000000L, 0x3ff0000000000000L, 0x8000000000000000L, 0x7ff0000000000000L, false),
      new Probe("fnmsubDouble#", "negative-infinity", 0x7ff0000000000000L, 0x3ff0000000000000L, 0x8000000000000000L, 0xfff0000000000000L, false),
      new Probe("fnmsubDouble#", "invalid-infinity-zero", 0x7ff0000000000000L, 0x0L, 0xbff0000000000000L, 0x1L, true),
      new Probe("fnmsubDouble#", "nan-input", 0x7ff8123456789abcL, 0x3ff0000000000000L, 0x8000000000000000L, 0x1L, true),
      new Probe("fnmsubDouble#", "exact-cancellation", 0x3ff0000000000000L, 0x3ff0000000000000L, 0xbff0000000000000L, 0x0L, false),
      new Probe("fnmsubDouble#", "negative-x", 0xc000000000000000L, 0x4008000000000000L, 0x4010000000000000L, 0x4000000000000000L, false));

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
    for (String op : List.of("fnmaddFloat#", "fnmsubFloat#", "fnmaddDouble#", "fnmsubDouble#")) {
      Primops.Emitter emitter = (op.endsWith("Float#") ? floats : doubles).emitters().get(op);
      check("missing emitter " + op, emitter != null);
      out.put(op, emitter);
    }
    return out;
  }

  private static MethodHandle emitted(String op, Primops.Emitter emitter) throws Exception {
    ClassDesc owner = ClassDesc.of("ghcjvm.compiler.FloatingNegativeFmaExactStub");
    ClassDesc word = ConstantDescs.CD_long;
    MethodTypeDesc type = MethodTypeDesc.of(word.arrayType(), word, word, word);
    byte[] bytes = ClassFile.of().build(owner, cl -> cl.withMethodBody("run", type,
        ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          // Relocated nonadjacent locals expose hardcoded argument/result slots.
          cb.lload(0); cb.lstore(9);
          cb.lload(2); cb.lstore(13);
          cb.lload(4); cb.lstore(17);
          cb.lconst_0(); cb.lstore(0);
          cb.lconst_0(); cb.lstore(2);
          cb.lconst_0(); cb.lstore(4);
          cb.ldc(0x123456789abcdef0L); cb.lstore(19);
          cb.ldc(0x0fedcba987654321L); cb.lstore(23);
          emitter.emit(cb, new int[] {9, 13, 17}, new int[] {21});
          cb.iconst_3(); cb.newarray(java.lang.classfile.TypeKind.LONG);
          cb.dup(); cb.iconst_0(); cb.lload(21); cb.lastore();
          cb.dup(); cb.iconst_1(); cb.lload(19); cb.lastore();
          cb.dup(); cb.iconst_2(); cb.lload(23); cb.lastore();
          cb.areturn();
        }));
    check(op + " classfile verifier", ClassFile.of().verify(bytes).isEmpty());
    long fmaCalls = ClassFile.of().parse(bytes).methods().stream()
        .flatMap(method -> method.code().stream())
        .flatMap(code -> code.elementStream())
        .filter(e -> e instanceof InvokeInstruction invoke
            && invoke.method().owner().asInternalName().equals("java/lang/Math")
            && invoke.method().name().stringValue().equals("fma"))
        .count();
    check(op + " exactly one fused call", fmaCalls == 1);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(
        bytes, true, MethodHandles.Lookup.ClassOption.NESTMATE);
    return lookup.findStatic(lookup.lookupClass(), "run",
        MethodType.methodType(long[].class, long.class, long.class, long.class));
  }

  private static long observe(Probe p, MethodHandle code) throws Throwable {
    long[] values = (long[]) code.invokeExact(p.x(), p.y(), p.z());
    check(p.op() + " result slot neighbors", values[1] == 0x123456789abcdef0L
        && values[2] == 0x0fedcba987654321L);
    long bits = values[0];
    if (p.op().endsWith("Float#")) {
      check(p.op() + " zero extended binary32", (bits & 0xffffffff00000000L) == 0);
      return p.nan() ? (Float.isNaN(Float.intBitsToFloat((int) bits)) ? 1 : 0) : bits;
    }
    return p.nan() ? (Double.isNaN(Double.longBitsToDouble(bits)) ? 1 : 0) : bits;
  }

  private static String admit(String op, Rep rep, int args, List<Rep> results) {
    Ident top = new Ident("top", "binding", "u", "M", "v", "f", null, -1);
    Ident arg = new Ident("arg", "binding", "u", null, "v", "x", null, -1);
    Binder parameter = new Binder(arg, List.of(rep), false);
    OpE body = new OpE(new Op("primop", op, null, null, null, null, null),
        java.util.Collections.nCopies(args, new VarArg(arg)), results, null);
    Bind bind = new Bind(new Binder(top, List.of(rep), true),
        new Closure("reentrant", "none", List.of(), List.of(parameter), body,
            List.of(rep), false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind).refusal();
  }

  private static void registered(Map<String, Primops.Emitter> emitters) {
    for (String op : emitters.keySet()) {
      Rep rep = op.endsWith("Float#") ? Rep.FLOAT : Rep.DOUBLE;
      Primops.Spec spec = Primops.spec(op);
      check(op + " registered", spec != null);
      check(op + " formal and physical shapes", spec.arity() == 3 && spec.results() == 1
          && spec.argSlots() == 3 && spec.resultSlots() == 1
          && spec.argReps().equals(List.of(rep, rep, rep))
          && spec.resultReps().equals(List.of(rep)));
      check(op + " positive admission", admit(op, rep, 3, List.of(rep)) == null);
      check(op + " refuse too few arguments", admit(op, rep, 2, List.of(rep)) != null);
      check(op + " refuse too many arguments", admit(op, rep, 4, List.of(rep)) != null);
      check(op + " refuse wrong result count", admit(op, rep, 3, List.of(rep, rep)) != null);
      check(op + " refuse wrong argument lane", admit(op, Rep.INT, 3, List.of(rep)) != null);
      check(op + " refuse wrong result lane", admit(op, rep, 3, List.of(Rep.INT)) != null);
    }
    System.out.println("floating-negative-fma registered/admission checks passed");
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
    Info entry = linker.link("FloatingNegativeFmaSlice", "entry", 1, List.of("int"), List.of("int"));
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
      // Exact output comparison preserves the previously fixed observation
      // policy, including signed-zero bits and the fixture's NaN predicates.
      String actual = index + " " + fiber.w[0];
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
      if (mode.equals("observations") && index < 64) {
        System.out.println(index + " " + result);
      }
      index++;
    }
    if (mode.equals("family")) {
      System.out.println("floating-negative-fma checks passed: 4 verified emitters, " + index + " edges");
    }
  }
}
