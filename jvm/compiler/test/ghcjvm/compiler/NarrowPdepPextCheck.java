// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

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
import java.lang.constant.ClassDesc;
import java.lang.constant.MethodTypeDesc;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.invoke.MethodType;
import java.math.BigInteger;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.SplittableRandom;
import java.util.jar.JarFile;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Narrow parallel deposit/extract: {@code pdep8#/16#/32#} and {@code
 * pext8#/16#/32#} binary Word# emitters. The pinned GHC contract deposits to
 * (or extracts from) the low 8/16/32 bits only: mask and source bits at or
 * above the width are ignored and the upper result bits are zero. The
 * emitters are exact unrolled width-step bit-loops using only the operand
 * stack plus the result slot.
 *
 * <p>Modes: direct emitter emit/verify/run (default, pre-wiring);
 * {@code --emitter-corpus NATIVE} replays the pinned-GHC native corpus
 * through the same emitted bytecode and prints it back byte-identically
 * (pre-wiring JVM/native agreement); {@code --registered} proves the shared
 * Spec shapes and admission (post-wiring, coordinator-owned);
 * {@code --haskell PROGRAM NATIVE} runs the actual frontend/compiler
 * artifact through the launcher's fiber protocol against the native corpus
 * (post-wiring). Corpus lines use unsigned decimals to match the native
 * {@code Word} output of {@code NarrowPdepPextSliceNativeMain}.
 */
public final class NarrowPdepPextCheck {
  private NarrowPdepPextCheck() {}

  private static final String[] NAMES = {
    "pdep8#", "pdep16#", "pdep32#", "pext8#", "pext16#", "pext32#"
  };
  private static final String[] ENTRIES = {
    "deposit8", "deposit16", "deposit32", "extract8", "extract16", "extract32"
  };
  private static final int[] WIDTHS = {
    8, 16, 32, 8, 16, 32
  };
  /** Bit-identical to the edge list in {@code NarrowPdepPextSliceNativeMain}. */
  private static final long[][] PAIRS = {
    {0L, 0L},
    {0L, 0xFFFFFFFFFFFFFFFFL},
    {0xFFFFFFFFFFFFFFFFL, 0L},
    {0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL},
    {1L, 0L}, {0L, 1L}, {1L, 1L},
    {1L, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 1L},
    {0x5555555555555555L, 0xAAAAAAAAAAAAAAAAL},
    {0xAAAAAAAAAAAAAAAAL, 0x5555555555555555L},
    {0x5555555555555555L, 0x5555555555555555L},
    {0xAAAAAAAAAAAAAAAAL, 0xAAAAAAAAAAAAAAAAL},
    {0x0123456789ABCDEFL, 0xFEDCBA9876543210L},
    {0xFEDCBA9876543210L, 0x0123456789ABCDEFL},
    {0xFEDCBA9876543210L, 0x0101010101010101L},
    {0x0101010101010101L, 0xFEDCBA9876543210L},
    {0x8000000000000001L, 0x8000000000000001L},
    {0x00000000FFFFFFFFL, 0xFFFFFFFF00000000L},
    {0xFFFFFFFF00000000L, 0x00000000FFFFFFFFL},
    {42L, 0xFFL}, {0xFFL, 42L},
    {7L, 42L}, {42L, 7L},
    // Width-boundary single bits for 8, 16 and 32.
    {0x80L, 0x80L}, {0x100L, 0x100L},
    {0x80L, 0x100L}, {0x100L, 0x80L},
    {0x80L, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 0x80L},
    {0x100L, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 0x100L},
    {0x80L, 0xFFL}, {0xFFL, 0x80L},
    {0x8000L, 0x8000L}, {0x10000L, 0x10000L},
    {0x8000L, 0x10000L}, {0x10000L, 0x8000L},
    {0x8000L, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 0x8000L},
    {0x10000L, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 0x10000L},
    {0x8000L, 0xFFFFL}, {0xFFFFL, 0x8000L},
    {0x80000000L, 0x80000000L}, {0x100000000L, 0x100000000L},
    {0x80000000L, 0x100000000L}, {0x100000000L, 0x80000000L},
    {0x80000000L, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 0x80000000L},
    {0x100000000L, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 0x100000000L},
    {0x80000000L, 0xFFFFFFFFL}, {0xFFFFFFFFL, 0x80000000L},
    // Masks wider than the value and values wider than the mask.
    {0xFFL, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 0xFFL},
    {0xFFFFL, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 0xFFFFL},
    {0xFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFL},
    {0xFFL, 0xFF00L}, {0xFF00L, 0xFFL},
    {0xFFFFL, 0xFFFF0000L}, {0xFFFF0000L, 0xFFFFL},
    {0xFFFFFFFFL, 0xFFFFFFFF00000000L}, {0xFFFFFFFF00000000L, 0xFFFFFFFFL},
    {0xFFL, 0x100L}, {0x100L, 0xFFL},
    {0xFFFFL, 0x10000L}, {0x10000L, 0xFFFFL},
    {0xFFFFFFFFL, 0x100000000L}, {0x100000000L, 0xFFFFFFFFL},
    {0x8000000000000000L, 0x8000000000000000L},
    {0x8000000000000000L, 0x0000000000000001L},
    {0x0000000000000001L, 0x8000000000000000L},
    {0x7FFFFFFFFFFFFFFFL, 0x8000000000000000L},
    {0x8000000000000000L, 0x7FFFFFFFFFFFFFFFL},
  };

  private static final Pattern CORPUS = Pattern.compile(
      "^(deposit8|deposit16|deposit32|extract8|extract16|extract32)"
          + " ([0-9]+) ([0-9]+) ([0-9]+)$");

  private record CorpusLine(String entry, long src, long mask, long result) {}

  private static void check(boolean ok, String detail) {
    if (!ok) {
      throw new AssertionError(detail);
    }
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
    if (args.length == 1 && args[0].equals("--registered")) {
      registered(new WordFamily().emitters());
      return;
    }
    if (args.length != 0) {
      throw new IllegalArgumentException("usage: NarrowPdepPextCheck"
          + " [--emitter-corpus NATIVE | --registered | --haskell PROGRAM NATIVE]");
    }
    direct(new WordFamily().emitters());
  }

  /** Direct emitter emit/verify/run against the independent oracle. */
  private static void direct(Map<String, Primops.Emitter> emitters) throws Throwable {
    int checks = 0;
    for (int op = 0; op < NAMES.length; op++) {
      Primops.Emitter emitter = emitters.get(NAMES[op]);
      if (emitter == null) {
        throw new IllegalStateException("missing emitter: " + NAMES[op]);
      }
      MethodHandle separate = emit(emitter, op, 6);
      MethodHandle aliased = emit(emitter, op, 0);
      MethodHandle aliasedMask = emit(emitter, op, 2);
      MethodHandle degenerate = emitDegenerate(emitter, op);
      for (long[] pair : PAIRS) {
        long src = pair[0];
        long mask = pair[1];
        crossCheck(op, src, mask);
        long got = (long) separate.invokeExact(src, mask);
        require(NAMES[op], src, mask, expected(op, src, mask), got);
        require(NAMES[op] + " aliased-src", src, mask, got,
            (long) aliased.invokeExact(src, mask));
        require(NAMES[op] + " aliased-mask", src, mask, got,
            (long) aliasedMask.invokeExact(src, mask));
        require(NAMES[op] + " degenerate-src", src, src, expected(op, src, src),
            (long) degenerate.invokeExact(src));
        require(NAMES[op] + " degenerate-mask", mask, mask, expected(op, mask, mask),
            (long) degenerate.invokeExact(mask));
        checks += 5;
      }
      // Nibble grid plus one-hot src/mask grids expose placement errors and
      // prove high bits outside the narrow width are ignored.
      for (long src = 0; src < 16; src++) {
        for (long mask = 0; mask < 16; mask++) {
          require(NAMES[op], src, mask, expected(op, src, mask),
              (long) separate.invokeExact(src, mask));
          checks++;
        }
      }
      for (int b = 0; b < 64; b++) {
        long bit = 1L << b;
        for (int c = 0; c < 64; c++) {
          long cell = 1L << c;
          require(NAMES[op], bit, cell, expected(op, bit, cell),
              (long) separate.invokeExact(bit, cell));
          require(NAMES[op], ~bit, cell, expected(op, ~bit, cell),
              (long) separate.invokeExact(~bit, cell));
          require(NAMES[op], bit, ~cell, expected(op, bit, ~cell),
              (long) separate.invokeExact(bit, ~cell));
          checks += 3;
        }
      }
      SplittableRandom random = new SplittableRandom(0x4E50584445585438L ^ op);
      for (int n = 0; n < 512; n++) {
        long src = random.nextLong();
        long mask = random.nextLong();
        require(NAMES[op], src, mask, expected(op, src, mask),
            (long) separate.invokeExact(src, mask));
        checks++;
      }
    }
    System.out.println("NarrowPdepPextCheck: PASS (" + checks
        + " bit/slot cases, 24 verified classes)");
  }

  /** Shared Spec/admission wiring owned by the coordinator (post-wiring). */
  private static void registered(Map<String, Primops.Emitter> emitters) {
    for (String name : NAMES) {
      Primops.Emitter emitter = emitters.get(name);
      check(emitter != null, "missing family emitter: " + name);
      check(Primops.supported(name), "not registered: " + name);
      Primops.Spec spec = Primops.spec(name);
      check(spec.arity() == 2 && spec.results() == 1
          && spec.argReps().equals(List.of(Rep.WORD, Rep.WORD))
          && spec.resultReps().equals(List.of(Rep.WORD)),
          "wrong registered shape: " + name);
      check(admit(name, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD), 2) == null,
          "positive admission: " + name);
      check(admit(name, List.of(Rep.WORD, Rep.WORD), List.of(Rep.WORD), 1) != null,
          "wrong arity admitted: " + name);
      check(admit(name, List.of(Rep.WORD, Rep.WORD),
          List.of(Rep.WORD, Rep.WORD), 2) != null,
          "wrong result count admitted: " + name);
      check(admit(name, List.of(Rep.INT, Rep.WORD), List.of(Rep.WORD), 2) != null,
          "wrong operand rep admitted: " + name);
      check(admit(name, List.of(Rep.WORD, Rep.WORD), List.of(Rep.INT), 2) != null,
          "wrong result rep admitted: " + name);
    }
    System.out.println("narrow-pdep-pext registered/admission checks passed");
  }

  private static String admit(
      String name, List<Rep> operands, List<Rep> results, int argumentCount) {
    Ident f = new Ident("f", "id", "u", "M", "value", "f", null, 0);
    Ident a = new Ident("a", "id", "u", null, "value", "a", null, 0);
    Ident b = new Ident("b", "id", "u", null, "value", "b", null, 1);
    List<Binder> params = List.of(new Binder(a, List.of(operands.get(0)), false),
        new Binder(b, List.of(operands.get(1)), false));
    List<Arg> args = List.<Arg>of(new VarArg(a), new VarArg(b)).subList(0, argumentCount);
    OpE body = new OpE(new Op("primop", name, null, null, null, null, null),
        args, results, null);
    Bind bind = new Bind(new Binder(f, List.of(Rep.INT), true),
        new Closure("reentrant", "none", List.of(), params, body, results, false));
    Doc doc = new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    return new Admission(Map.of("M", doc)).admitBind(doc, bind).refusal();
  }

  private static CorpusLine parse(String line) {
    Matcher parsed = CORPUS.matcher(line);
    check(parsed.matches(), "invalid native case: " + line);
    return new CorpusLine(parsed.group(1),
        Long.parseUnsignedLong(parsed.group(2)), Long.parseUnsignedLong(parsed.group(3)),
        Long.parseUnsignedLong(parsed.group(4)));
  }

  /** Run the emitted bytecode per native-corpus line (pre-integration JVM agreement). */
  private static void emitterCorpus(Path nativeOutput) throws Throwable {
    Map<String, MethodHandle> ops = new HashMap<>();
    Map<String, Integer> indexes = new HashMap<>();
    Map<String, Primops.Emitter> emitters = new WordFamily().emitters();
    for (int op = 0; op < NAMES.length; op++) {
      Primops.Emitter emitter = emitters.get(NAMES[op]);
      check(emitter != null, "missing family emitter: " + NAMES[op]);
      ops.put(ENTRIES[op], emit(emitter, op, 6));
      indexes.put(ENTRIES[op], op);
    }
    Map<String, Integer> seen = new HashMap<>();
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      CorpusLine c = parse(line);
      int op = indexes.get(c.entry());
      crossCheck(op, c.src(), c.mask());
      check(expected(op, c.src(), c.mask()) == c.result(),
          "native/oracle mismatch: " + line);
      long got = (long) ops.get(c.entry()).invokeExact(c.src(), c.mask());
      check(got == c.result(), "native/JVM mismatch: " + line + " JVM=" + got);
      seen.merge(c.entry(), 1, Integer::sum);
      count++;
      System.out.println(line);
    }
    check(seen.size() == NAMES.length, "incomplete native corpus: " + seen.keySet());
    check(new HashSet<>(seen.values()).size() == 1,
        "ragged native corpus: " + seen);
    check(count > 0, "empty native corpus");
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
            check(files.putIfAbsent(entry.getName(), input.readAllBytes()) == null,
                "duplicate program entry " + entry.getName());
          }
        }
      }
    }
    Linker linker = new Linker(files);
    Map<String, Info> entries = new HashMap<>();
    Map<String, Integer> indexes = new HashMap<>();
    for (int op = 0; op < NAMES.length; op++) {
      indexes.put(ENTRIES[op], op);
    }
    Set<String> seen = new HashSet<>();
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      CorpusLine c = parse(line);
      Info entry = entries.get(c.entry());
      if (entry == null) {
        entry = linker.link("NarrowPdepPextSlice", c.entry(), 2,
            List.of("word", "word"), List.of("word"));
        entries.put(c.entry(), entry);
      }
      int op = indexes.get(c.entry());
      crossCheck(op, c.src(), c.mask());
      check(expected(op, c.src(), c.mask()) == c.result(),
          "native/oracle mismatch: " + line);
      Fiber fiber = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
      if (!fiber.reserve(0, 1)) {
        throw new AssertionError("stop frame reserve: " + fiber.faultMessage());
      }
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = c.src();
      fiber.w[1] = c.mask();
      fiber.next = entry;
      int status = Dispatcher.run(fiber);
      if (status != Abi.DONE) {
        throw new AssertionError(c.entry() + " src=" + Long.toUnsignedString(c.src())
            + " mask=" + Long.toUnsignedString(c.mask())
            + " status=" + status + " fault=" + fiber.faultMessage());
      }
      long got = fiber.w[0];
      check(got == c.result(), "native/JVM mismatch: " + line + " JVM=" + got);
      if (Long.parseUnsignedLong(Long.toUnsignedString(got)) != got) {
        throw new AssertionError("unsigned round-trip: " + got);
      }
      seen.add(c.entry());
      count++;
      System.out.println(line);
    }
    check(seen.size() == NAMES.length, "incomplete native corpus: " + seen);
    check(count > 0, "empty native corpus");
  }

  private static MethodHandle emit(Primops.Emitter emitter, int op, int resultSlot)
      throws IllegalAccessException, NoSuchMethodException {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.NarrowPdepPextProbe" + op + "_" + resultSlot), clb ->
          clb.withMethodBody("op", MethodTypeDesc.of(CD_long, CD_long, CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitter.emit(cb, new int[] {0, 2}, new int[] {resultSlot});
                cb.lload(resultSlot);
                cb.lreturn();
              }));
    var errors = ClassFile.of().verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("classfile verification: " + errors);
    }
    var lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class, long.class));
  }

  /** Both arg slots and the result slot are slot 0 (src == mask). */
  private static MethodHandle emitDegenerate(Primops.Emitter emitter, int op)
      throws IllegalAccessException, NoSuchMethodException {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.NarrowPdepPextProbe" + op + "_deg"), clb ->
          clb.withMethodBody("op", MethodTypeDesc.of(CD_long, CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitter.emit(cb, new int[] {0, 0}, new int[] {0});
                cb.lload(0);
                cb.lreturn();
              }));
    var errors = ClassFile.of().verify(bytes);
    if (!errors.isEmpty()) {
      throw new AssertionError("classfile verification: " + errors);
    }
    var lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long.class, long.class));
  }

  private static void require(String name, long src, long mask, long want, long got) {
    if (got != want) {
      throw new AssertionError(name + " src=" + Long.toUnsignedString(src)
          + " mask=" + Long.toUnsignedString(mask)
          + " expected=" + Long.toUnsignedString(want)
          + " got=" + Long.toUnsignedString(got));
    }
  }

  /**
   * The independent bit-loop reference must agree with a BigInteger model
   * and the deposit/extract shape invariants at the op width.
   */
  private static void crossCheck(int op, long src, long mask) {
    int width = WIDTHS[op];
    long lowMask = (1L << width) - 1;
    long want = expected(op, src, mask);
    BigInteger s = toUnsigned(src);
    BigInteger m = toUnsigned(mask);
    BigInteger model = BigInteger.ZERO;
    boolean deposit = op < 3;
    int k = 0;
    for (int i = 0; i < width; i++) {
      if (m.testBit(i)) {
        if (deposit) {
          if (s.testBit(k)) {
            model = model.setBit(i);
          }
          k++;
        } else {
          if (s.testBit(i)) {
            model = model.setBit(k);
          }
          k++;
        }
      }
    }
    long maskLow = mask & lowMask;
    if (deposit) {
      if ((want & ~maskLow) != 0) {
        throw new AssertionError(NAMES[op] + " escapes mask: "
            + Long.toUnsignedString(want));
      }
      int kept = Long.bitCount(maskLow);
      long low = src & ((1L << kept) - 1);
      if (Long.bitCount(want) != Long.bitCount(low)) {
        throw new AssertionError(NAMES[op] + " popcount: "
            + Long.toUnsignedString(want));
      }
    } else {
      int kept = Long.bitCount(maskLow);
      if ((want >>> kept) != 0) {
        throw new AssertionError(NAMES[op] + " escapes width: "
            + Long.toUnsignedString(want));
      }
      if (Long.bitCount(want) != Long.bitCount(src & maskLow)) {
        throw new AssertionError(NAMES[op] + " popcount: "
            + Long.toUnsignedString(want));
      }
    }
    if ((want & ~lowMask) != 0) {
      throw new AssertionError(NAMES[op] + " escapes narrow width: "
          + Long.toUnsignedString(want));
    }
    if (!model.equals(toUnsigned(want))) {
      throw new AssertionError(NAMES[op] + " src=" + Long.toUnsignedString(src)
          + " mask=" + Long.toUnsignedString(mask)
          + " loop=" + Long.toUnsignedString(want) + " BigInteger=" + model);
    }
  }

  private static BigInteger toUnsigned(long value) {
    return new BigInteger(1, new byte[] {
      (byte) (value >>> 56), (byte) (value >>> 48), (byte) (value >>> 40), (byte) (value >>> 32),
      (byte) (value >>> 24), (byte) (value >>> 16), (byte) (value >>> 8), (byte) value});
  }

  // Deliberately independent of the unrolled emitters: LSB-first loops over
  // the low width bits only.
  private static long expected(int op, long src, long mask) {
    int width = WIDTHS[op];
    boolean deposit = op < 3;
    long result = 0;
    int k = 0;
    for (int i = 0; i < width; i++) {
      if (((mask >>> i) & 1L) != 0) {
        if (deposit) {
          result |= ((src >>> k) & 1L) << i;
          k++;
        } else {
          result |= ((src >>> i) & 1L) << k;
          k++;
        }
      }
    }
    return result;
  }
}
