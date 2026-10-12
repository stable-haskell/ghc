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
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/** Focused Goal 0024 signed-overflow and sized quotient/remainder checks. */
public final class IntegerArithmeticCheck {
  private IntegerArithmeticCheck() {}

  private record Row(String name, Rep rep, PrimopFamilySpi family) {}

  private static final List<Row> ROWS = List.of(
      new Row("addIntC#", Rep.INT, new IntFamily()),
      new Row("subIntC#", Rep.INT, new IntFamily()),
      new Row("quotRemInt8#", Rep.INT8, new SizedFamily()),
      new Row("quotRemWord8#", Rep.WORD8, new SizedFamily()),
      new Row("quotRemInt16#", Rep.INT16, new SizedFamily()),
      new Row("quotRemWord16#", Rep.WORD16, new SizedFamily()));

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  /** Emit both result slots, verify the class, then invoke it through the JVM. */
  private static MethodHandle emit(String name, Primops.Emitter emitter) throws Throwable {
    require(emitter != null, "missing family emitter: " + name);
    ClassDesc cd = ClassDesc.of("ghcjvm.compiler.IntegerArithmeticStub");
    MethodTypeDesc mt = MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
        ConstantDescs.CD_long, ConstantDescs.CD_long);
    byte[] bytes = ClassFile.of().build(cd, clb -> clb.withMethodBody(
        "op", mt, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
          emitter.emit(cb, new int[] {0, 2}, new int[] {4, 6});
          cb.iconst_2();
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
        }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long[].class, long.class, long.class));
  }

  private static void pair(MethodHandle op, long a, long b, long first, long second)
      throws Throwable {
    long[] got = (long[]) op.invokeExact(a, b);
    require(Arrays.equals(got, new long[] {first, second}),
        a + "," + b + " expected " + first + "," + second + " got " + Arrays.toString(got));
  }

  private static void overflow(MethodHandle op, boolean subtract) throws Throwable {
    long[] edges = {Long.MIN_VALUE, Long.MIN_VALUE + 1, -2, -1, 0, 1, 2,
        Long.MAX_VALUE - 1, Long.MAX_VALUE};
    for (long a : edges) {
      for (long b : edges) {
        BigInteger exact = subtract
            ? BigInteger.valueOf(a).subtract(BigInteger.valueOf(b))
            : BigInteger.valueOf(a).add(BigInteger.valueOf(b));
        pair(op, a, b, exact.longValue(), exact.bitLength() > 63 ? 1 : 0);
      }
    }
    // Adjacent carry/sign cases differ: -1+1 and MIN-1 distinguish unsigned carry.
    long seed = 0x4a53544700240001L;
    for (int i = 0; i < 512; i++) {
      seed ^= seed << 13;
      seed ^= seed >>> 7;
      seed ^= seed << 17;
      long a = seed;
      seed ^= seed << 13;
      seed ^= seed >>> 7;
      seed ^= seed << 17;
      long b = seed;
      BigInteger exact = subtract
          ? BigInteger.valueOf(a).subtract(BigInteger.valueOf(b))
          : BigInteger.valueOf(a).add(BigInteger.valueOf(b));
      pair(op, a, b, exact.longValue(), exact.bitLength() > 63 ? 1 : 0);
    }
  }

  private static long sizedResult(BigInteger value, int bits, boolean signed) {
    if (!signed) {
      return value.longValueExact();
    }
    return bits == 8 ? value.byteValue() : value.shortValue();
  }

  private static void quotientPair(MethodHandle op, long a, long b, int bits, boolean signed)
      throws Throwable {
    BigInteger[] exact = BigInteger.valueOf(a).divideAndRemainder(BigInteger.valueOf(b));
    pair(op, a, b, sizedResult(exact[0], bits, signed), sizedResult(exact[1], bits, signed));
  }

  private static void quotient(MethodHandle op, int bits, boolean signed) throws Throwable {
    long min = signed ? -(1L << (bits - 1)) : 0;
    long max = signed ? (1L << (bits - 1)) - 1 : (1L << bits) - 1;
    long[] edges = signed
        ? new long[] {min, min + 1, -7, -3, -1, 0, 1, 3, 7, max - 1, max}
        : new long[] {0, 1, 3, 7, 1L << (bits - 1), max - 1, max};
    for (long a : edges) {
      for (long b : edges) {
        if (b != 0) {
          quotientPair(op, a, b, bits, signed);
        }
      }
    }
    if (bits == 8) {
      for (long a = min; a <= max; a++) {
        for (long b = min; b <= max; b++) {
          if (b != 0) {
            quotientPair(op, a, b, bits, signed);
          }
        }
      }
    }
    try {
      long[] ignored = (long[]) op.invokeExact(1L, 0L);
      throw new AssertionError("division by zero returned " + Arrays.toString(ignored));
    } catch (ArithmeticException expected) {
      // Same fail-fast JVM path as the existing scalar quot/rem emitters.
    }
  }

  private static Admission.Verdict admit(
      Row row, List<Rep> operands, List<Rep> results, int argumentCount) {
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    Ident a = new Ident("a", "id", "u", null, "value", "a", null, 0);
    Ident b = new Ident("b", "id", "u", null, "value", "b", null, 1);
    List<Binder> params = List.of(new Binder(a, List.of(operands.get(0)), false),
        new Binder(b, List.of(operands.get(1)), false));
    List<Arg> args = List.<Arg>of(new VarArg(a), new VarArg(b)).subList(0, argumentCount);
    OpE body = new OpE(new Op("primop", row.name(), null, null, null, null, null),
        args, results, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void registered(Row row) {
    Primops.Spec spec = Primops.spec(row.name());
    List<Rep> pair = List.of(row.rep(), row.rep());
    require(spec.arity() == 2 && spec.results() == 2
        && spec.argReps().equals(pair) && spec.resultReps().equals(pair),
        "wrong registered shape: " + row.name());
    require(admit(row, pair, pair, 2).refusal() == null, "positive admission: " + row.name());
    require(admit(row, pair, pair, 1).refusal() != null,
        "wrong arity admitted: " + row.name());
    require(admit(row, pair, List.of(row.rep()), 2).refusal() != null,
        "wrong result count admitted: " + row.name());
    require(admit(row, List.of(Rep.DOUBLE, row.rep()), pair, 2).refusal() != null,
        "wrong operand rep admitted: " + row.name());
    require(admit(row, pair, List.of(row.rep(), Rep.DOUBLE), 2).refusal() != null,
        "wrong result rep admitted: " + row.name());
  }

  /** Run actual frontend/compiler output against independently captured native cases. */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var entries = jar.entries();
      while (entries.hasMoreElements()) {
        var entry = entries.nextElement();
        if (!entry.isDirectory()) {
          try (var input = jar.getInputStream(entry)) {
            files.put(entry.getName(), input.readAllBytes());
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Pattern tuple = Pattern.compile(
        "\\(\"([a-zA-Z0-9]+)\",(-?\\d+),(-?\\d+),\\((-?\\d+),(-?\\d+)\\)\\)");
    Set<String> seen = new HashSet<>();
    Map<String, Info> entries = new HashMap<>();
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      Matcher parsed = tuple.matcher(line);
      require(parsed.matches(), "invalid native case: " + line);
      String name = parsed.group(1);
      require(Set.of("addC", "subC", "quot8", "word8", "quot16", "word16").contains(name),
          "unknown native entry: " + name);
      Info entry = entries.get(name);
      if (entry == null) {
        String rep = name.startsWith("word") ? "word" : "int";
        entry = linker.link("IntegerArithmeticSlice", name, 2,
            List.of(rep, rep), List.of(rep, rep));
        entries.put(name, entry);
      }
      Fiber fiber = new Fiber(100_000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(2, 0));
      fiber.w[0] = Long.parseLong(parsed.group(2));
      fiber.w[1] = Long.parseLong(parsed.group(3));
      fiber.next = entry;
      require(Dispatcher.run(fiber) == Abi.DONE, "Haskell execution failed: " + line);
      require(fiber.w[0] == Long.parseLong(parsed.group(4))
          && fiber.w[1] == Long.parseLong(parsed.group(5)),
          "native/JVM mismatch: " + line + " JVM=(" + fiber.w[0] + "," + fiber.w[1] + ")");
      seen.add(name);
      count++;
      // Identical output is earned only after both JVM result slots match.
      System.out.println(line);
    }
    require(count == 52 && seen.size() == 6, "incomplete native corpus: " + count + " " + seen);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    boolean integrated = List.of(args).contains("--registered");
    for (Row row : ROWS) {
      if (integrated) {
        registered(row);
      }
      MethodHandle op = emit(row.name(), integrated ? Primops.spec(row.name()).emitter()
          : row.family().emitters().get(row.name()));
      switch (row.name()) {
        case "addIntC#" -> overflow(op, false);
        case "subIntC#" -> overflow(op, true);
        case "quotRemInt8#" -> quotient(op, 8, true);
        case "quotRemWord8#" -> quotient(op, 8, false);
        case "quotRemInt16#" -> quotient(op, 16, true);
        case "quotRemWord16#" -> quotient(op, 16, false);
        default -> throw new AssertionError(row.name());
      }
      System.out.println("ok " + row.name() + " verified emit/run" + (integrated ? " and admission" : ""));
    }
    // Adjacent established rows retain their arithmetic and result order.
    pair(emit("quotRemInt#", new IntFamily().emitters().get("quotRemInt#")), -7, 3, -2, -1);
    System.out.println("ok adjacent quotRemInt#");
  }
}
