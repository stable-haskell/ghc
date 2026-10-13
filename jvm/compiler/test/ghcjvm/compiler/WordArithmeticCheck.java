// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Arg;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.TypeKind;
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

/**
 * Focused Goal 0024 unsigned-carry checks: {@code addWordC#}, {@code subWordC#}
 * and {@code plusWord2#} against an independent unsigned {@link BigInteger}
 * reference, plus native-corpus agreement.
 *
 * <p>Modes: direct emitter emit/verify/run (default); {@code --emitter-corpus
 * NATIVE} runs the same emitted bytecode per native-corpus line (Word lanes
 * parsed with {@link Long#parseUnsignedLong}); {@code --haskell PROGRAM
 * NATIVE} runs the compiled artifact through the launcher's fiber protocol
 * instead (needs coordinator Primops/Codegen wiring); {@code --registered}
 * additionally proves the registered Spec shapes and admission (also
 * post-integration).
 */
public final class WordArithmeticCheck {
  private WordArithmeticCheck() {}

  private record Row(String name, String entry, List<Rep> args, List<Rep> results,
      PrimopFamilySpi family) {}

  private static final List<Row> ROWS = List.of(
      new Row("addWordC#", "addC", List.of(Rep.WORD, Rep.WORD),
          List.of(Rep.WORD, Rep.INT), new WordArithmeticFamily()),
      new Row("subWordC#", "subC", List.of(Rep.WORD, Rep.WORD),
          List.of(Rep.WORD, Rep.INT), new WordArithmeticFamily()),
      new Row("plusWord2#", "wideadd", List.of(Rep.WORD, Rep.WORD),
          List.of(Rep.WORD, Rep.WORD), new WordArithmeticFamily()));

  private static final BigInteger TWO64 = BigInteger.ONE.shiftLeft(64);

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  /** Emit both result slots, verify the class, then invoke it through the JVM. */
  private static MethodHandle emit(String name, Primops.Emitter emitter) throws Throwable {
    require(emitter != null, "missing family emitter: " + name);
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.WordArithmeticStub"),
        clb -> clb.withMethodBody("op", MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
            ConstantDescs.CD_long, ConstantDescs.CD_long),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, new int[] {0, 2}, new int[] {4, 6});
              cb.bipush(2);
              cb.newarray(TypeKind.LONG);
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

  private static BigInteger unsigned(long value) {
    return new BigInteger(Long.toUnsignedString(value));
  }

  private static void addCase(MethodHandle op, long a, long b) throws Throwable {
    BigInteger sum = unsigned(a).add(unsigned(b));
    long carry = sum.compareTo(TWO64) >= 0 ? 1 : 0;
    // The production rule (carry iff low < a unsigned) must agree with the sum.
    require((Long.compareUnsigned(sum.longValue(), a) < 0 ? 1 : 0) == carry,
        "carry rule mismatch: " + a + "," + b);
    pair(op, a, b, sum.longValue(), carry);
  }

  private static void subCase(MethodHandle op, long a, long b) throws Throwable {
    int cmp = unsigned(a).compareTo(unsigned(b));
    long borrow = cmp < 0 ? 1 : 0;
    // Independent formulation of the same rule: BigInteger versus the intrinsic.
    require((Long.compareUnsigned(a, b) < 0 ? 1 : 0) == borrow,
        "borrow rule mismatch: " + a + "," + b);
    pair(op, a, b, unsigned(a).subtract(unsigned(b)).longValue(), borrow);
  }

  private static void wideCase(MethodHandle op, long a, long b) throws Throwable {
    BigInteger sum = unsigned(a).add(unsigned(b));
    // HIGH carry first, LOW sum second: the wide add reverses result order.
    pair(op, a, b, sum.shiftRight(64).longValueExact(), sum.longValue());
  }

  private static long nextSeed(long seed) {
    seed ^= seed << 13;
    seed ^= seed >>> 7;
    seed ^= seed << 17;
    return seed;
  }

  private static void direct(Row row, MethodHandle op) throws Throwable {
    long[] edges = {0, 1, 2, 3, 7, 0xFFFFFFFFL, 0x100000000L, 0x100000001L,
        Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1, -3L, -2L, -1L,
        0x0123456789ABCDEFL, 0xFEDCBA9876543210L};
    for (long a : edges) {
      for (long b : edges) {
        switch (row.name()) {
          case "addWordC#" -> addCase(op, a, b);
          case "subWordC#" -> subCase(op, a, b);
          default -> wideCase(op, a, b);
        }
      }
    }
    long seed = 0x5741524954483234L;
    for (int i = 0; i < 512; i++) {
      seed = nextSeed(seed);
      long a = seed;
      seed = nextSeed(seed);
      switch (row.name()) {
        case "addWordC#" -> addCase(op, a, seed);
        case "subWordC#" -> subCase(op, a, seed);
        default -> wideCase(op, a, seed);
      }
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
    require(spec.arity() == 2 && spec.results() == 2
        && spec.argReps().equals(row.args()) && spec.resultReps().equals(row.results()),
        "wrong registered shape: " + row.name());
    require(admit(row, row.args(), row.results(), 2).refusal() == null,
        "positive admission: " + row.name());
    require(admit(row, row.args(), row.results(), 1).refusal() != null,
        "wrong arity admitted: " + row.name());
    require(admit(row, row.args(), List.of(row.results().get(0)), 2).refusal() != null,
        "wrong result count admitted: " + row.name());
    require(admit(row, List.of(Rep.DOUBLE, row.args().get(1)),
        row.results(), 2).refusal() != null, "wrong operand rep admitted: " + row.name());
    require(admit(row, row.args(),
        List.of(row.results().get(0), Rep.DOUBLE), 2).refusal() != null,
        "wrong result rep admitted: " + row.name());
  }

  private static final Pattern TUPLE = Pattern.compile(
      "\\(\"([a-zA-Z0-9]+)\\\",(-?\\d+),(-?\\d+),\\((-?\\d+),(-?\\d+)\\)\\)");

  private record CorpusLine(String name, long a, long b, long first, long second) {}

  private static CorpusLine parse(String line) {
    Matcher parsed = TUPLE.matcher(line);
    require(parsed.matches(), "invalid native case: " + line);
    String name = parsed.group(1);
    require(Set.of("addC", "subC", "wideadd").contains(name), "unknown native entry: " + name);
    // The first result is a Word lane on every row; the second is a Word
    // lane only for wideadd and the Int# carry otherwise.
    long first = Long.parseUnsignedLong(parsed.group(4));
    long second = name.equals("wideadd")
        ? Long.parseUnsignedLong(parsed.group(5)) : Long.parseLong(parsed.group(5));
    return new CorpusLine(name,
        Long.parseUnsignedLong(parsed.group(2)), Long.parseUnsignedLong(parsed.group(3)),
        first, second);
  }

  /** Run the emitted bytecode per native-corpus line (pre-integration JVM agreement). */
  private static void emitterCorpus(Path nativeOutput) throws Throwable {
    Map<String, MethodHandle> ops = new HashMap<>();
    for (Row row : ROWS) {
      ops.put(row.entry(), emit(row.name(), row.family().emitters().get(row.name())));
    }
    Set<String> seen = new HashSet<>();
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      CorpusLine c = parse(line);
      long[] got = (long[]) ops.get(c.name()).invokeExact(c.a(), c.b());
      require(got[0] == c.first() && got[1] == c.second(),
          "native/JVM mismatch: " + line + " JVM=(" + got[0] + "," + got[1] + ")");
      seen.add(c.name());
      count++;
      System.out.println(line);
    }
    require(count == 36 && seen.size() == 3, "incomplete native corpus: " + count + " " + seen);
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
    Map<String, Info> entries = new HashMap<>();
    Set<String> seen = new HashSet<>();
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      CorpusLine c = parse(line);
      Info entry = entries.get(c.name());
      if (entry == null) {
        String second = c.name().equals("wideadd") ? "word" : "int";
        entry = linker.link("WordCarrySlice", c.name(), 2,
            List.of("word", "word"), List.of("word", second));
        entries.put(c.name(), entry);
      }
      Fiber fiber = new Fiber(100_000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(2, 0));
      fiber.w[0] = c.a();
      fiber.w[1] = c.b();
      fiber.next = entry;
      require(Dispatcher.run(fiber) == Abi.DONE, "Haskell execution failed: " + line);
      require(fiber.w[0] == c.first() && fiber.w[1] == c.second(),
          "native/JVM mismatch: " + line + " JVM=(" + fiber.w[0] + "," + fiber.w[1] + ")");
      seen.add(c.name());
      count++;
      // Identical output is earned only after both JVM result slots match.
      System.out.println(line);
    }
    require(count == 36 && seen.size() == 3, "incomplete native corpus: " + count + " " + seen);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    if (args.length == 2 && args[0].equals("--emitter-corpus")) {
      emitterCorpus(Path.of(args[1]));
      return;
    }
    boolean integrated = List.of(args).contains("--registered");
    for (Row row : ROWS) {
      if (integrated) {
        registered(row);
      }
      MethodHandle op = emit(row.name(), integrated ? Primops.spec(row.name()).emitter()
          : row.family().emitters().get(row.name()));
      direct(row, op);
      System.out.println("ok " + row.name() + " verified emit/run" + (integrated ? " and admission" : ""));
    }
    // Adjacent established rows retain their arithmetic and result order.
    pair(emit("quotRemWord#", new WordFamily().emitters().get("quotRemWord#")),
        -7L, 3L, 6148914691236517203L, 0L);
    System.out.println("ok adjacent quotRemWord#");
  }
}
