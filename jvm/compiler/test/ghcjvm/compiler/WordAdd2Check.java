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
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.jar.JarFile;

/**
 * Focused Goal 0024 WordAdd2Op ({@code plusWord2#}) check: the two-word
 * unsigned sum against an independent unsigned {@link BigInteger} reference,
 * plus native-corpus agreement.
 *
 * <p>Pinned semantics ({@code primops/vendor/primops.txt.pp}): {@code
 * plusWord2# :: Word# -> Word# -> (# Word#, Word# #)} returns the HIGH carry
 * first and the LOW sum second. The carry is UNSIGNED (1 iff the addition
 * wrapped) and, as a full {@code Word#} lane, is exactly 0 or 1. A
 * signed-overflow test must not be substituted.
 *
 * <p>Result slots must be distinct from argument slots (see {@link
 * WordArithmeticFamily}): the emitter stores the low lane before reloading
 * the addend for the unsigned carry compare, so slot aliasing is out of
 * contract and is not exercised here. Value aliasing ({@code a == b}) is
 * covered by corpus pairs and the edge-cross diagonal. Two disjoint result
 * layouts prove slot-position independence.
 *
 * <p>Modes: direct emitter emit/verify/run (default); {@code --native-corpus}
 * prints the emitter-computed corpus for byte comparison with the pinned
 * native {@code WordAdd2SliceNativeMain} output; {@code --program
 * PROGRAM.jar} runs the actual frontend/compiler artifact through the
 * launcher's fiber protocol; {@code --registered} additionally proves the
 * registered Spec shape and admission (post-integration).
 */
public final class WordAdd2Check {
  private WordAdd2Check() {}

  private static final String NAME = "plusWord2#";
  private static final String ENTRY = "wideadd2";
  private static final String MODULE = "WordAdd2Slice";

  private static long u(String decimal) {
    return Long.parseUnsignedLong(decimal);
  }

  /** Bit-identical to the pair list in {@code WordAdd2SliceNativeMain}. */
  private static final long[][] PAIRS = {
    {0L, 0L},
    {0L, -1L}, {-1L, 0L},
    {-1L, 1L}, {1L, -1L},
    {-1L, -1L},
    {-2L, 1L}, {-2L, 2L},
    {-8L, 7L}, {7L, -8L},
    {Long.MAX_VALUE, 1L}, {1L, Long.MAX_VALUE},
    {Long.MAX_VALUE, Long.MAX_VALUE},
    {Long.MIN_VALUE, Long.MIN_VALUE},
    {Long.MIN_VALUE, Long.MAX_VALUE},
    {0xFFFFFFFFL, 1L},
    {0xFFFFFFFFL, 0x100000000L},
    {0x100000000L, 0x100000000L},
    {17L, 29L},
    {42L, 42L},
    {0x0123456789ABCDEFL, 0xFEDCBA9876543210L},
    {0xFEDCBA9876543210L, 0x0123456789ABCDEFL},
    {0x8000000000000001L, 0x8000000000000001L},
    {u("12345678901234567890"), u("9876543210987654321")},
    {5L, 7L},
    {0L, 1L},
    {1L, 1L},
    {0x8000000000000000L, 0x7FFFFFFFFFFFFFFFL},
    {0x8000000000000000L, 0x8000000000000000L},
    {3L, -2L},
  };

  private static final BigInteger TWO64 = BigInteger.ONE.shiftLeft(64);

  private static void require(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
  }

  /** Emit both result slots, verify the class, then invoke it through the JVM. */
  private static MethodHandle emit(Primops.Emitter emitter, int lowSlot, int highSlot)
      throws Throwable {
    require(emitter != null, "missing family emitter: " + NAME);
    // plusWord2# result order is (# high, low #): index 0 is the carry.
    int[] results = {highSlot, lowSlot};
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.WordAdd2Probe" + lowSlot + "_" + highSlot),
        clb -> clb.withMethodBody("op", MethodTypeDesc.of(ClassDesc.ofDescriptor("[J"),
            ConstantDescs.CD_long, ConstantDescs.CD_long),
            ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
              emitter.emit(cb, new int[] {0, 2}, results);
              cb.bipush(2);
              cb.newarray(TypeKind.LONG);
              cb.dup();
              cb.iconst_0();
              cb.lload(highSlot);
              cb.lastore();
              cb.dup();
              cb.iconst_1();
              cb.lload(lowSlot);
              cb.lastore();
              cb.areturn();
            }));
    require(ClassFile.of().verify(bytes).isEmpty(), "verification failed: " + NAME);
    MethodHandles.Lookup lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long[].class, long.class, long.class));
  }

  private static BigInteger unsigned(long value) {
    return new BigInteger(Long.toUnsignedString(value));
  }

  /** Independent model: full 65-bit sum split into carry and low word. */
  private static long[] expected(long a, long b) {
    BigInteger sum = unsigned(a).add(unsigned(b));
    long high = sum.shiftRight(64).longValueExact();
    long low = sum.longValue();
    require(high == 0 || high == 1, "carry escapes {0,1}: " + a + "," + b);
    // The production rule (carry iff low < a unsigned) must agree with the sum.
    require((Long.compareUnsigned(low, a) < 0 ? 1 : 0) == high,
        "carry rule mismatch: " + a + "," + b);
    // Result order is HIGH first, LOW second: checkPair compares positionally,
    // so a swapped emitter fails there, never silently.
    return new long[] {high, low};
  }

  private static int checkPair(MethodHandle op, long a, long b) throws Throwable {
    long[] want = expected(a, b);
    long[] got = (long[]) op.invokeExact(a, b);
    require(got[0] == want[0] && got[1] == want[1],
        Long.toUnsignedString(a) + "," + Long.toUnsignedString(b)
            + " expected (" + Long.toUnsignedString(want[0]) + ","
            + Long.toUnsignedString(want[1]) + ") got (" + Long.toUnsignedString(got[0])
            + "," + Long.toUnsignedString(got[1]) + ")");
    return 1;
  }

  private static long nextSeed(long seed) {
    seed ^= seed << 13;
    seed ^= seed >>> 7;
    seed ^= seed << 17;
    return seed;
  }

  private static int direct(MethodHandle first, MethodHandle second) throws Throwable {
    int checks = 0;
    for (long[] pair : PAIRS) {
      checks += checkPair(first, pair[0], pair[1]);
      checks += checkPair(second, pair[0], pair[1]);
    }
    long[] edges = {0, 1, 2, 3, 7, 0xFFFFFFFFL, 0x100000000L, 0x100000001L,
        Long.MAX_VALUE, Long.MIN_VALUE, Long.MIN_VALUE + 1, -3L, -2L, -1L,
        0x0123456789ABCDEFL, 0xFEDCBA9876543210L};
    for (long a : edges) {
      for (long b : edges) {
        checks += checkPair(first, a, b);
      }
    }
    long seed = 0x574F524441444432L;
    for (int i = 0; i < 512; i++) {
      seed = nextSeed(seed);
      long a = seed;
      seed = nextSeed(seed);
      checks += checkPair(i % 2 == 0 ? first : second, a, seed);
    }
    return checks;
  }

  private static String corpusLine(long a, long b, long high, long low) {
    return ENTRY + " " + Long.toUnsignedString(a) + " " + Long.toUnsignedString(b)
        + " " + Long.toUnsignedString(high) + " " + Long.toUnsignedString(low);
  }

  private static void nativeCorpus(MethodHandle op) throws Throwable {
    for (long[] pair : PAIRS) {
      long[] got = (long[]) op.invokeExact(pair[0], pair[1]);
      long[] want = expected(pair[0], pair[1]);
      require(got[0] == want[0] && got[1] == want[1], "emitter/model mismatch");
      System.out.println(corpusLine(pair[0], pair[1], got[0], got[1]));
    }
  }

  /** Run the actual frontend/compiler artifact through the launcher's fiber protocol. */
  private static void programCorpus(Path program) throws Exception {
    Map<String, byte[]> entries = new HashMap<>();
    try (JarFile jar = new JarFile(program.toFile())) {
      var contents = jar.entries();
      while (contents.hasMoreElements()) {
        var entry = contents.nextElement();
        if (!entry.isDirectory()) {
          try (var stream = jar.getInputStream(entry)) {
            entries.put(entry.getName(), stream.readAllBytes());
          }
        }
      }
    }
    Linker linker = new Linker(entries);
    ghcjvm.rts.Info info = linker.link(MODULE, ENTRY, 2,
        List.of("word", "word"), List.of("word", "word"));
    for (long[] pair : PAIRS) {
      Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(2, 0));
      fiber.w[0] = pair[0];
      fiber.w[1] = pair[1];
      fiber.next = info;
      require(Dispatcher.run(fiber) == Abi.DONE,
          "Haskell execution failed: " + Long.toUnsignedString(pair[0]));
      long[] want = expected(pair[0], pair[1]);
      require(fiber.w[0] == want[0] && fiber.w[1] == want[1],
          "program/model mismatch: " + corpusLine(pair[0], pair[1], fiber.w[0], fiber.w[1]));
      System.out.println(corpusLine(pair[0], pair[1], fiber.w[0], fiber.w[1]));
    }
  }

  private static Admission.Verdict admit(
      List<Rep> operands, List<Rep> results, int argumentCount) {
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    Ident a = new Ident("a", "id", "u", null, "value", "a", null, 0);
    Ident b = new Ident("b", "id", "u", null, "value", "b", null, 1);
    List<Binder> params = List.of(new Binder(a, List.of(operands.get(0)), false),
        new Binder(b, List.of(operands.get(1)), false));
    List<Arg> args = List.<Arg>of(new VarArg(a), new VarArg(b)).subList(0, argumentCount);
    OpE body = new OpE(new Op("primop", NAME, null, null, null, null, null),
        args, results, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind);
  }

  private static void registered() {
    List<Rep> args = List.of(Rep.WORD, Rep.WORD);
    List<Rep> results = List.of(Rep.WORD, Rep.WORD);
    Primops.Spec spec = Primops.spec(NAME);
    require(spec.arity() == 2 && spec.results() == 2
        && spec.argReps().equals(args) && spec.resultReps().equals(results),
        "wrong registered shape: " + NAME);
    require(admit(args, results, 2).refusal() == null, "positive admission: " + NAME);
    require(admit(args, results, 1).refusal() != null, "wrong arity admitted: " + NAME);
    require(admit(args, List.of(results.get(0)), 2).refusal() != null,
        "wrong result count admitted: " + NAME);
    require(admit(List.of(Rep.DOUBLE, args.get(1)), results, 2).refusal() != null,
        "wrong operand rep admitted: " + NAME);
    require(admit(args, List.of(results.get(0), Rep.DOUBLE), 2).refusal() != null,
        "wrong result rep admitted: " + NAME);
  }

  public static void main(String[] args) throws Throwable {
    boolean integrated = false;
    String program = null;
    boolean corpus = false;
    for (int i = 0; i < args.length; i++) {
      switch (args[i]) {
        case "--registered" -> integrated = true;
        case "--native-corpus" -> corpus = true;
        case "--program" -> {
          if (i + 1 >= args.length) {
            throw new IllegalArgumentException("usage: WordAdd2Check [--registered]"
                + " [--native-corpus | --program PROGRAM.jar]");
          }
          program = args[++i];
        }
        default -> throw new IllegalArgumentException("usage: WordAdd2Check [--registered]"
            + " [--native-corpus | --program PROGRAM.jar]");
      }
    }
    if (corpus && program != null) {
      throw new IllegalArgumentException("--native-corpus and --program are exclusive");
    }
    if (integrated) {
      registered();
    }
    if (program != null) {
      programCorpus(Path.of(program));
      return;
    }
    Primops.Emitter emitter = integrated ? Primops.spec(NAME).emitter()
        : new WordArithmeticFamily().emitters().get(NAME);
    MethodHandle first = emit(emitter, 4, 6);
    MethodHandle second = emit(emitter, 8, 10);
    if (corpus) {
      nativeCorpus(first);
      return;
    }
    int checks = direct(first, second);
    System.out.println("WordAdd2Check: PASS (" + checks
        + " emitter cases, 2 verified classes" + (integrated ? ", admission proven" : "") + ")");
  }
}
