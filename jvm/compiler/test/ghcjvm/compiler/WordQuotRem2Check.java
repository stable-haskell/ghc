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
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Focused Goal 0024 double-word-divide checks: {@code quotRemWord2#} against
 * an independent unsigned {@link BigInteger} reference, plus invalid-domain
 * refusal and native-corpus agreement.
 *
 * <p>Valid domain (the only rows ever asserted for results): divisor nonzero
 * and {@code high < divisor} unsigned. The invalid domain (zero divisor, or
 * {@code high >= divisor}) must refuse with {@link ArithmeticException}; the
 * refusal arms assert the throw and never assert a result.
 *
 * <p>Modes: direct emitter emit/verify/run (default, two slot layouts);
 * {@code --emitter-corpus NATIVE} runs the same emitted bytecode per
 * native-corpus line (all lanes parsed with {@link Long#parseUnsignedLong});
 * {@code --haskell PROGRAM NATIVE} runs the compiled artifact through the
 * launcher's fiber protocol instead (needs coordinator Primops/Codegen
 * wiring); {@code --registered} additionally proves the registered Spec shape
 * and admission (also post-integration).
 */
public final class WordQuotRem2Check {
  private WordQuotRem2Check() {}

  private interface Op3 {
    long[] apply(long high, long low, long divisor) throws Throwable;
  }

  private record Row(String name, String entry, List<Rep> args, List<Rep> results,
      PrimopFamilySpi family) {}

  private static final Row ROW = new Row("quotRemWord2#", "wqr2",
      List.of(Rep.WORD, Rep.WORD, Rep.WORD), List.of(Rep.WORD, Rep.WORD),
      new WordQuotRem2Family());

  /** Native corpus line count (valid domain only); bump only with the corpus. */
  private static final int EXPECTED_CORPUS_LINES = 44;

  private static final BigInteger TWO64 = BigInteger.ONE.shiftLeft(64);

  private static long validCount;
  private static long refusalCount;

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  /**
   * Emit the two result slots, verify the class, then invoke it through the
   * JVM. {@code pad} selects the slot layout (0: identity-ish args
   * {@code {0,2,4}}; 1: shifted args {@code {2,4,6}}), proving the emitter is
   * slot-parametric rather than hardcoded.
   */
  private static MethodHandle emit(String name, Primops.Emitter emitter, int pad) throws Throwable {
    require(emitter != null, "missing family emitter: " + name);
    int[] a = pad == 0 ? new int[] {0, 2, 4} : new int[] {2, 4, 6};
    int[] r = pad == 0 ? new int[] {6, 8} : new int[] {8, 10};
    ClassDesc[] params = pad == 0
        ? new ClassDesc[] {ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long}
        : new ClassDesc[] {ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long,
            ConstantDescs.CD_long};
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.WordQuotRem2Stub"),
        clb -> clb.withMethodBody("op", MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"), params),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, a, r);
              cb.bipush(2);
              cb.newarray(TypeKind.LONG);
              cb.dup();
              cb.iconst_0();
              cb.lload(r[0]);
              cb.lastore();
              cb.dup();
              cb.iconst_1();
              cb.lload(r[1]);
              cb.lastore();
              cb.areturn();
            }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + name);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    if (pad == 0) {
      return lookup.findStatic(lookup.lookupClass(), "op",
          MethodType.methodType(long[].class, long.class, long.class, long.class));
    }
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long[].class, long.class, long.class, long.class, long.class));
  }

  private static Op3 opOf(MethodHandle plain, MethodHandle padded, int pad) {
    if (pad == 0) {
      return (h, l, d) -> (long[]) plain.invokeExact(h, l, d);
    }
    return (h, l, d) -> (long[]) padded.invokeExact(0L, h, l, d);
  }

  private static BigInteger unsigned(long value) {
    return new BigInteger(Long.toUnsignedString(value));
  }

  private static void validCase(Op3 op, long high, long low, long divisor) throws Throwable {
    require(divisor != 0 && Long.compareUnsigned(high, divisor) < 0,
        "invalid triple in valid corpus: " + high + "," + low + "," + divisor);
    BigInteger dividend = unsigned(high).multiply(TWO64).add(unsigned(low));
    BigInteger[] qr = dividend.divideAndRemainder(unsigned(divisor));
    require(qr[0].compareTo(TWO64) < 0, "quotient overflows 64 bits: " + high + "," + divisor);
    long[] got = op.apply(high, low, divisor);
    require(Arrays.equals(got, new long[] {qr[0].longValue(), qr[1].longValue()}),
        high + "," + low + "," + divisor + " expected " + qr[0] + "," + qr[1]
            + " got " + Arrays.toString(got));
    validCount++;
  }

  /** Assert refusal; never assert a result on the invalid domain. */
  private static void refusalCase(Op3 op, long high, long low, long divisor, boolean zeroDivisor)
      throws Throwable {
    try {
      long[] got = op.apply(high, low, divisor);
      throw new AssertionError("invalid domain silently defined: " + high + "," + low + ","
          + divisor + " got " + Arrays.toString(got));
    } catch (ArithmeticException expected) {
      if (zeroDivisor) {
        // Parity with Long.divideUnsigned behind quotWord#/remWord#.
        require("/ by zero".equals(expected.getMessage()),
            "zero-divisor message drift: " + expected.getMessage());
      } else {
        require(expected.getMessage() != null && expected.getMessage().contains("high word"),
            "overflow message drift: " + expected.getMessage());
      }
      refusalCount++;
    }
  }

  private static long nextSeed(long seed) {
    seed ^= seed << 13;
    seed ^= seed >>> 7;
    seed ^= seed << 17;
    return seed;
  }

  private static void direct(Op3 op) throws Throwable {
    long[] divisors = {1, 2, 3, 4, 5, 6, 7, 8, 9, 15, 16, 17, 0xFFFFFFFFL, 0x100000000L,
        0x100000001L, Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1, -3L, -2L, -1L,
        0x0123456789ABCDEFL, 0xFEDCBA9876543210L};
    long[] lows = {0, 1, 2, 3, 7, 0xFFFFFFFFL, 0x100000000L, 0x100000001L, Long.MAX_VALUE,
        Long.MIN_VALUE, -3L, -2L, -1L, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L};
    for (long d : divisors) {
      // Valid highs: 0, 1, the max valid d-1, and fractions below d.
      long[] highs = {0, 1, d - 1, d >>> 1, d >>> 2};
      for (long h : highs) {
        if (Long.compareUnsigned(h, d) >= 0) {
          continue;
        }
        for (long l : lows) {
          validCase(op, h, l, d);
        }
      }
    }
    // High-low extremes: full-range low against boundary divisors, and the
    // max-valid high (d - 1) against the max divisor.
    long max = -1L;
    long[][] extremes = {{0, max, 1}, {0, max, 2}, {0, max, max}, {max - 1, max, max},
        {max - 1, 0, max}, {0, Long.MIN_VALUE, 3}, {5, 7, 6}, {1, 0, 2}, {0, 0, 1},
        {0, 1, 0x100000000L}, {0xFFFFFFFFL, max, 0x100000000L}, {0, max, 0x100000001L}};
    for (long[] e : extremes) {
      validCase(op, e[0], e[1], e[2]);
    }
    long seed = 0x51555254454D3234L;
    for (int i = 0; i < 1024; i++) {
      seed = nextSeed(seed);
      long d = (i % 8 == 1) ? 1 + (seed & 0xFF) : seed;
      if (d == 0) {
        d = 1;
      }
      seed = nextSeed(seed);
      // Every 8th triple pins the max-valid high d - 1 (d = 1 gives 0).
      long h = (i % 8 == 0) ? d - 1 : Long.remainderUnsigned(seed, d);
      seed = nextSeed(seed);
      validCase(op, h, seed, d);
    }
  }

  private static void refusals(Op3 op) throws Throwable {
    long max = -1L;
    long[] words = {0, 1, 2, 3, 0xFFFFFFFFL, 0x100000000L, Long.MAX_VALUE, Long.MIN_VALUE, max,
        0x0123456789ABCDEFL, 0xFEDCBA9876543210L};
    for (long h : words) {
      for (long l : words) {
        refusalCase(op, h, l, 0L, true);
      }
    }
    // high >= divisor with a nonzero divisor: never silently defined.
    long[] divs = {1, 2, 3, 7, 0xFFFFFFFFL, 0x100000000L, 0x100000001L, Long.MAX_VALUE,
        Long.MIN_VALUE, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L, max};
    for (long d : divs) {
      refusalCase(op, d, 0L, d, false);
      refusalCase(op, d, max, d, false);
      if (d != max) {
        refusalCase(op, max, 0L, d, false);
        refusalCase(op, max, max, d, false);
      }
    }
  }

  private static Admission.Verdict admit(
      Row row, List<Rep> operands, List<Rep> results, int argumentCount) {
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    Ident a = new Ident("a", "id", "u", null, "value", "a", null, 0);
    Ident b = new Ident("b", "id", "u", null, "value", "b", null, 1);
    Ident c = new Ident("c", "id", "u", null, "value", "c", null, 2);
    List<Binder> params = List.of(new Binder(a, List.of(operands.get(0)), false),
        new Binder(b, List.of(operands.get(1)), false),
        new Binder(c, List.of(operands.get(2)), false));
    List<Arg> args =
        List.<Arg>of(new VarArg(a), new VarArg(b), new VarArg(c)).subList(0, argumentCount);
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
    require(spec.arity() == 3 && spec.results() == 2
        && spec.argReps().equals(row.args()) && spec.resultReps().equals(row.results()),
        "wrong registered shape: " + row.name());
    require(admit(row, row.args(), row.results(), 3).refusal() == null,
        "positive admission: " + row.name());
    require(admit(row, row.args(), row.results(), 2).refusal() != null,
        "wrong arity admitted: " + row.name());
    require(admit(row, row.args(), List.of(row.results().get(0)), 3).refusal() != null,
        "wrong result count admitted: " + row.name());
    require(admit(row, List.of(Rep.DOUBLE, row.args().get(1), row.args().get(2)),
        row.results(), 3).refusal() != null, "wrong operand rep admitted: " + row.name());
    require(admit(row, List.of(row.args().get(0), row.args().get(1), Rep.DOUBLE),
        row.results(), 3).refusal() != null, "wrong divisor rep admitted: " + row.name());
    require(admit(row, row.args(),
        List.of(row.results().get(0), Rep.DOUBLE), 3).refusal() != null,
        "wrong result rep admitted: " + row.name());
  }

  private static final Pattern TUPLE = Pattern.compile(
      "\\(\"([a-zA-Z0-9]+)\",(\\d+),(\\d+),(\\d+),\\((\\d+),(\\d+)\\)\\)");

  private record CorpusLine(long high, long low, long divisor, long quot, long rem) {}

  private static CorpusLine parse(String line) {
    Matcher parsed = TUPLE.matcher(line);
    require(parsed.matches(), "invalid native case: " + line);
    require(ROW.entry().equals(parsed.group(1)), "unknown native entry: " + line);
    return new CorpusLine(Long.parseUnsignedLong(parsed.group(2)),
        Long.parseUnsignedLong(parsed.group(3)), Long.parseUnsignedLong(parsed.group(4)),
        Long.parseUnsignedLong(parsed.group(5)), Long.parseUnsignedLong(parsed.group(6)));
  }

  /** Run the emitted bytecode per native-corpus line (pre-integration JVM agreement). */
  private static void emitterCorpus(Path nativeOutput, Op3 op) throws Throwable {
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      CorpusLine c = parse(line);
      long[] got = op.apply(c.high(), c.low(), c.divisor());
      require(got[0] == c.quot() && got[1] == c.rem(),
          "native/JVM mismatch: " + line + " JVM=(" + got[0] + "," + got[1] + ")");
      count++;
      System.out.println(line);
    }
    require(count == EXPECTED_CORPUS_LINES, "incomplete native corpus: " + count);
  }

  /** Run actual frontend/compiler output against independently captured native cases. */
  private static void haskell(Path program, Path nativeOutput) throws Exception {
    Map<String, byte[]> files = new java.util.HashMap<>();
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
    Info entry = linker.link("WordQuotRem2Slice", ROW.entry(), 3,
        List.of("word", "word", "word"), List.of("word", "word"));
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      CorpusLine c = parse(line);
      Fiber fiber = new Fiber(100_000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(2, 0));
      fiber.w[0] = c.high();
      fiber.w[1] = c.low();
      fiber.w[2] = c.divisor();
      fiber.next = entry;
      require(Dispatcher.run(fiber) == Abi.DONE, "Haskell execution failed: " + line);
      require(fiber.w[0] == c.quot() && fiber.w[1] == c.rem(),
          "native/JVM mismatch: " + line + " JVM=(" + fiber.w[0] + "," + fiber.w[1] + ")");
      count++;
      // Identical output is earned only after both JVM result slots match.
      System.out.println(line);
    }
    require(count == EXPECTED_CORPUS_LINES, "incomplete native corpus: " + count);
  }

  private static void pair2(MethodHandle op, long a, long b, long first, long second)
      throws Throwable {
    long[] got = (long[]) op.invokeExact(a, b);
    require(Arrays.equals(got, new long[] {first, second}),
        a + "," + b + " expected " + first + "," + second + " got " + Arrays.toString(got));
  }

  private static MethodHandle emitPair(String name, Primops.Emitter emitter) throws Throwable {
    require(emitter != null, "missing family emitter: " + name);
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.WordQuotRem2Adjacent"),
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

  public static void main(String[] args) throws Throwable {
    Primops.Emitter emitter = List.of(args).contains("--registered")
        ? Primops.spec(ROW.name()).emitter()
        : ROW.family().emitters().get(ROW.name());
    MethodHandle plain = emit(ROW.name(), emitter, 0);
    MethodHandle padded = emit(ROW.name(), emitter, 1);
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    if (args.length == 2 && args[0].equals("--emitter-corpus")) {
      emitterCorpus(Path.of(args[1]), opOf(plain, padded, 0));
      return;
    }
    boolean integrated = List.of(args).contains("--registered");
    if (integrated) {
      registered(ROW);
    }
    for (int pad = 0; pad < 2; pad++) {
      Op3 op = opOf(plain, padded, pad);
      direct(op);
      refusals(op);
      System.out.println(
          "ok " + ROW.name() + " layout " + pad + " verified emit/run" + (integrated
              ? " and admission" : "") + " valid=" + validCount + " refusals=" + refusalCount);
    }
    // Adjacent established rows retain their arithmetic and result order
    // (read-only probes; this slice modifies no shared file).
    pair2(emitPair("quotRemWord#", new WordFamily().emitters().get("quotRemWord#")),
        -7L, 3L, 6148914691236517203L, 0L);
    System.out.println("ok adjacent quotRemWord#");
    pair2(emitPair("plusWord2#", new WordArithmeticFamily().emitters().get("plusWord2#")),
        -1L, 1L, 1L, 0L);
    System.out.println("ok adjacent plusWord2#");
  }
}
