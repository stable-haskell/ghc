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
 * Focused Goal 0024 wide-multiply checks: {@code timesWord2#} (unsigned
 * 64x64-&gt;128, high word first) and {@code mulIntMayOflo#} (exact
 * sign-extension overflow test) against independent {@link BigInteger}
 * references, plus native-corpus agreement.
 *
 * <p>Modes: direct emitter emit/verify/run (default); {@code --haskell PROGRAM
 * NATIVE} runs the compiled artifact through the launcher's fiber protocol
 * instead (needs coordinator Primops/Codegen wiring); {@code --registered}
 * additionally proves the registered Spec shapes and admission (also
 * post-integration).
 */
public final class WideMulCheck {
  private WideMulCheck() {}

  private record Row(String name, String entry, List<Rep> args, List<Rep> results,
      PrimopFamilySpi family) {}

  private static final List<Row> ROWS = List.of(
      new Row("timesWord2#", "widemul", List.of(Rep.WORD, Rep.WORD),
          List.of(Rep.WORD, Rep.WORD), new WordArithmeticFamily()),
      new Row("mulIntMayOflo#", "mayoflo", List.of(Rep.INT, Rep.INT),
          List.of(Rep.INT), new IntFamily()));

  private static final BigInteger TWO64 = BigInteger.ONE.shiftLeft(64);

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  /** Emit every result slot, verify the class, then invoke it through the JVM. */
  private static MethodHandle emit(String name, int results, Primops.Emitter emitter)
      throws Throwable {
    require(emitter != null, "missing family emitter: " + name);
    int[] slots = new int[results];
    for (int i = 0; i < results; i++) {
      slots[i] = 4 + 2 * i;
    }
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.WideMulStub"),
        clb -> clb.withMethodBody("op", MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
            ConstantDescs.CD_long, ConstantDescs.CD_long),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, new int[] {0, 2}, slots);
              cb.bipush(results);
              cb.newarray(TypeKind.LONG);
              for (int i = 0; i < results; i++) {
                cb.dup();
                cb.bipush(i);
                cb.lload(slots[i]);
                cb.lastore();
              }
              cb.areturn();
            }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long[].class, long.class, long.class));
  }

  private static void check(MethodHandle op, long a, long b, long... expected)
      throws Throwable {
    long[] got = (long[]) op.invokeExact(a, b);
    require(Arrays.equals(got, expected), a + "," + b + " expected "
        + Arrays.toString(expected) + " got " + Arrays.toString(got));
  }

  private static BigInteger unsigned(long value) {
    return new BigInteger(Long.toUnsignedString(value));
  }

  private static void wideCase(MethodHandle op, long a, long b) throws Throwable {
    BigInteger product = unsigned(a).multiply(unsigned(b));
    // HIGH word first, LOW word second: the vendor order ("Returns
    // (# high, low #)"), matching the plusWord2# precedent. The high word
    // is an unsigned lane, so its bits are the truncation, not the exact
    // long (products above 2^63 in the high word are the norm, e.g. the
    // (maxBound, maxBound) edge).
    check(op, a, b, product.shiftRight(64).longValue(), product.longValue());
  }

  private static void mayoCase(MethodHandle op, long x, long y) throws Throwable {
    BigInteger exact = BigInteger.valueOf(x).multiply(BigInteger.valueOf(y));
    boolean overflow = exact.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) < 0
        || exact.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) > 0;
    long expected = overflow ? 1 : 0;
    long[] got = (long[]) op.invokeExact(x, y);
    require(got.length == 1, "wrong result count: " + got.length);
    // Exact answer, which in turn satisfies the conservative contract: zero
    // only when no overflow can occur.
    require(got[0] == expected,
        x + "," + y + " expected " + expected + " got " + got[0]);
    require(got[0] != 0 || !overflow, "conservative violation: " + x + "," + y);
  }

  private static long nextSeed(long seed) {
    seed ^= seed << 13;
    seed ^= seed >>> 7;
    seed ^= seed << 17;
    return seed;
  }

  private static final long[] WIDE_EDGES = {0, 1, 2, 3, 7, 0xFFFFFFFFL,
      0x100000000L, 0x100000001L, Long.MAX_VALUE, Long.MIN_VALUE,
      Long.MIN_VALUE + 1, -3L, -2L, -1L, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L};

  private static final long[] MAYO_EDGES = {Long.MIN_VALUE, Long.MIN_VALUE + 1,
      -4294967296L, -3037000500L, -3037000499L, -7, -2, -1, 0, 1, 2, 7,
      3037000499L, 3037000500L, 4294967296L, Long.MAX_VALUE - 1, Long.MAX_VALUE};

  private static void direct(Row row, MethodHandle op) throws Throwable {
    long[] edges = row.name().equals("timesWord2#") ? WIDE_EDGES : MAYO_EDGES;
    for (long a : edges) {
      for (long b : edges) {
        if (row.name().equals("timesWord2#")) {
          wideCase(op, a, b);
        } else {
          mayoCase(op, a, b);
        }
      }
    }
    long seed = 0x574944454D554C32L;
    for (int i = 0; i < 512; i++) {
      seed = nextSeed(seed);
      long a = seed;
      seed = nextSeed(seed);
      if (row.name().equals("timesWord2#")) {
        wideCase(op, a, seed);
      } else {
        mayoCase(op, a, seed);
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
    require(spec.arity() == 2 && spec.results() == row.results().size()
        && spec.argReps().equals(row.args()) && spec.resultReps().equals(row.results()),
        "wrong registered shape: " + row.name());
    require(admit(row, row.args(), row.results(), 2).refusal() == null,
        "positive admission: " + row.name());
    List<Rep> wrongCount = row.results().size() == 2
        ? List.of(row.results().get(0)) : List.of(row.results().get(0), Rep.INT);
    require(admit(row, row.args(), wrongCount, 2).refusal() != null,
        "wrong result count admitted: " + row.name());
    require(admit(row, row.args(), row.results(), 1).refusal() != null,
        "wrong arity admitted: " + row.name());
    require(admit(row, List.of(Rep.DOUBLE, row.args().get(1)),
        row.results(), 2).refusal() != null, "wrong operand rep admitted: " + row.name());
    List<Rep> wrongRep = row.results().size() == 2
        ? List.of(row.results().get(0), Rep.DOUBLE) : List.of(Rep.DOUBLE);
    require(admit(row, row.args(), wrongRep, 2).refusal() != null,
        "wrong result rep admitted: " + row.name());
  }

  private static final Pattern WIDE =
      Pattern.compile("\\(\"widemul\",(\\d+),(\\d+),\\((\\d+),(\\d+)\\)\\)");
  private static final Pattern MAYO =
      Pattern.compile("\\(\"mayoflo\",(-?\\d+),(-?\\d+),(-?\\d+)\\)");

  private record CorpusLine(String name, long a, long b, long[] expected) {}

  private static CorpusLine parse(String line) {
    Matcher wide = WIDE.matcher(line);
    if (wide.matches()) {
      return new CorpusLine("widemul",
          Long.parseUnsignedLong(wide.group(1)), Long.parseUnsignedLong(wide.group(2)),
          new long[] {Long.parseUnsignedLong(wide.group(3)),
              Long.parseUnsignedLong(wide.group(4))});
    }
    Matcher mayo = MAYO.matcher(line);
    require(mayo.matches(), "invalid native case: " + line);
    return new CorpusLine("mayoflo",
        Long.parseLong(mayo.group(1)), Long.parseLong(mayo.group(2)),
        new long[] {Long.parseLong(mayo.group(3))});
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
        String lane = c.name().equals("widemul") ? "word" : "int";
        int results = c.name().equals("widemul") ? 2 : 1;
        entry = linker.link("WideMulSlice", c.name(), 2,
            List.of(lane, lane), java.util.Collections.nCopies(results, lane));
        entries.put(c.name(), entry);
      }
      Fiber fiber = new Fiber(100_000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(c.expected().length, 0));
      fiber.w[0] = c.a();
      fiber.w[1] = c.b();
      fiber.next = entry;
      require(Dispatcher.run(fiber) == Abi.DONE, "Haskell execution failed: " + line);
      for (int i = 0; i < c.expected().length; i++) {
        require(fiber.w[i] == c.expected()[i],
            "native/JVM mismatch: " + line + " slot " + i + " got " + fiber.w[i]);
      }
      seen.add(c.name());
      count++;
      // Identical output is earned only after every JVM result slot matches.
      System.out.println(line);
    }
    require(count == 24 && seen.size() == 2, "incomplete native corpus: " + count + " " + seen);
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
      MethodHandle op = emit(row.name(), row.results().size(), integrated
          ? Primops.spec(row.name()).emitter() : row.family().emitters().get(row.name()));
      direct(row, op);
      System.out.println("ok " + row.name() + " verified emit/run"
          + (integrated ? " and admission" : ""));
    }
    // Adjacent established rows retain their arithmetic and result order.
    check(emit("plusWord2#", 2, new WordArithmeticFamily().emitters().get("plusWord2#")),
        -1L, 1L, 1L, 0L);
    System.out.println("ok adjacent plusWord2#");
    check(emit("timesInt2#", 3, new IntFamily().emitters().get("timesInt2#")),
        Long.MAX_VALUE, 2L, 1L, 0L, -2L);
    System.out.println("ok adjacent timesInt2#");
  }
}
