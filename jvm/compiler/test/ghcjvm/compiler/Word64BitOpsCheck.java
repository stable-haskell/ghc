// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.rts.Abi;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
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
import java.util.List;
import java.util.Map;
import java.util.SplittableRandom;
import java.util.jar.JarFile;

/**
 * Word64#-lane Word bit operations: {@code popCnt64#}, {@code clz64#},
 * {@code ctz64#}, {@code byteSwap64#}, {@code bitReverse64#} (unary) and
 * {@code pdep64#}, {@code pext64#} (binary). The pinned machine model gives
 * {@code Word64#} exactly 64 bits, so every lane is the same word-lane
 * {@code long} the {@code Word#} rows use.
 *
 * <p>Emitter behavior is driven through classfile verification, independent
 * bit-loop models, a BigInteger cross-check, and slot-aliasing probes
 * (separate, aliased, and degenerate layouts). Corpus lines use unsigned
 * decimals to match the native {@code Word} output of
 * {@code Word64SliceNativeMain}.
 *
 * <p>Admission probes load the committed {@code fixtures/word64/} documents
 * through {@link Reader} and {@link Admission}: malformed arity, result
 * count, and representation shapes (plus an unknown primop name) are refused
 * in every phase, while the seven well-formed shapes are refused only until
 * the governor applies the shared Spec hookup, and admitted after
 * (refusal preservation). {@code --registered} requires the hookup and pins
 * the seven {@code Spec} shapes against {@code table.jsonl}.
 */
public final class Word64BitOpsCheck {
  private Word64BitOpsCheck() {}

  private static final String[] UNAMES = {
    "popCnt64#", "clz64#", "ctz64#", "byteSwap64#", "bitReverse64#"
  };
  private static final String[] UENTRIES = {
    "popcount64", "leading64", "trailing64", "bswap64", "brev64"
  };
  /** Bit-identical to {@code inputs} in {@code Word64SliceNativeMain}. */
  private static final long[] INPUTS = {
    0, 1, 2, 3, 127, 128, 255, 256, 32767, 32768, 65535, 65536,
    2147483647L, 2147483648L, 4294967295L, 4294967296L,
    Long.MAX_VALUE, Long.MIN_VALUE, -1L, 42L,
    0x0123456789ABCDEFL, 0xFEDCBA9876543210L, 0x8000000000000001L,
    0x5555555555555555L, 0xAAAAAAAAAAAAAAAAL, 0x8000000000000000L
  };
  private static final String[] BNAMES = {
    "pdep64#", "pext64#"
  };
  private static final String[] BENTRIES = {
    "deposit64", "extract64"
  };
  /** Bit-identical to the pair list in {@code Word64SliceNativeMain}. */
  private static final long[][] PAIRS = {
    {0L, 0L},
    {0L, 0xFFFFFFFFFFFFFFFFL},
    {0xFFFFFFFFFFFFFFFFL, 0L},
    {0xFFFFFFFFFFFFFFFFL, 0xFFFFFFFFFFFFFFFFL},
    {1L, 0L}, {0L, 1L}, {1L, 1L},
    {1L, 0xFFFFFFFFFFFFFFFFL}, {0xFFFFFFFFFFFFFFFFL, 1L},
    {0x8000000000000000L, 0x8000000000000000L},
    {1L, 0x8000000000000000L}, {0x8000000000000000L, 1L},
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
    {0xDEADBEEFL, 0x00FF00FF00FF00FFL},
    {0x00FF00FF00FF00FFL, 0xDEADBEEFL},
    {0x8000000000000000L, 0x0000000000000001L},
    {0x0000000000000001L, 0x8000000000000000L},
    {0x7FFFFFFFFFFFFFFFL, 0x8000000000000000L},
    {0x8000000000000000L, 0x7FFFFFFFFFFFFFFFL},
    {7L, 42L}, {42L, 7L},
  };

  private record OkFixture(String file, String name) {}
  private static final OkFixture[] OK_FIXTURES = {
    new OkFixture("W64PopCntOk.jstg.json", "popCnt64#"),
    new OkFixture("W64PdepOk.jstg.json", "pdep64#"),
    new OkFixture("W64PextOk.jstg.json", "pext64#"),
    new OkFixture("W64ClzOk.jstg.json", "clz64#"),
    new OkFixture("W64CtzOk.jstg.json", "ctz64#"),
    new OkFixture("W64BswapOk.jstg.json", "byteSwap64#"),
    new OkFixture("W64BrevOk.jstg.json", "bitReverse64#"),
  };
  private record BadFixture(String file, String name) {}
  private static final BadFixture[] BAD_FIXTURES = {
    new BadFixture("W64BadArityUnary.jstg.json", "popCnt64#"),
    new BadFixture("W64BadArityBinary.jstg.json", "pdep64#"),
    new BadFixture("W64BadOperandRep.jstg.json", "clz64#"),
    new BadFixture("W64BadResultRep.jstg.json", "ctz64#"),
    new BadFixture("W64BadResultCount.jstg.json", "pext64#"),
    new BadFixture("W64UnknownOp.jstg.json", "word64Bogus#"),
  };

  public static void main(String[] args) throws Throwable {
    if (args.length == 2 && args[0].equals("--program")) {
      programCorpus(Path.of(args[1]));
      return;
    }
    boolean corpus = args.length == 1 && args[0].equals("--native-corpus");
    boolean registered = args.length == 1 && args[0].equals("--registered");
    if (args.length != 0 && !corpus && !registered) {
      System.err.println("usage: Word64BitOpsCheck [--native-corpus | --registered"
          + " | --program PROGRAM.jar]");
      System.exit(2);
      return;
    }
    if (registered) {
      registeredShapes();
    }
    int checks = 0;
    checks += unary(corpus, registered);
    checks += binary(corpus, registered);
    int probes = refusalProbes();
    if (!corpus) {
      System.out.println("Word64BitOpsCheck: PASS (" + checks
          + " bit/slot cases, 18 verified classes, " + probes + " refusal probes"
          + (registered ? ", registered" : "") + ")");
    }
  }

  private static Primops.Emitter emitterOf(String name, boolean integrated) {
    if (integrated) {
      return Primops.spec(name).emitter();
    }
    Primops.Emitter emitter = new Word64Ops().emitters().get(name);
    if (emitter == null) {
      throw new IllegalStateException("missing emitter: " + name);
    }
    return emitter;
  }

  private static int unary(boolean corpus, boolean integrated) throws Throwable {
    int checks = 0;
    for (int op = 0; op < UNAMES.length; op++) {
      Primops.Emitter emitter = emitterOf(UNAMES[op], integrated);
      MethodHandle separate = emitUnary(emitter, op, 6);
      MethodHandle aliased = emitUnary(emitter, op, 0);
      for (long input : INPUTS) {
        crossCheckUnary(op, input);
        long got = (long) separate.invokeExact(input);
        requireUnary(UNAMES[op], input, expectedUnary(op, input), got);
        requireUnary(UNAMES[op] + " aliased", input, got,
            (long) aliased.invokeExact(input));
        checks += 2;
        if (corpus) {
          System.out.println(UENTRIES[op] + " " + Long.toUnsignedString(input)
              + " " + Long.toUnsignedString(got));
        }
      }
      // Exhaust the low byte; all 64 bits are defined, so no contaminated
      // high-bit twin exists for these full-width lanes.
      for (long input = 0; input < 256; input++) {
        requireUnary(UNAMES[op], input, expectedUnary(op, input),
            (long) separate.invokeExact(input));
        checks++;
      }
      // All one-hot bits and complements expose placement errors.
      for (int bit = 0; bit < 64; bit++) {
        long input = 1L << bit;
        requireUnary(UNAMES[op], input, expectedUnary(op, input),
            (long) separate.invokeExact(input));
        requireUnary(UNAMES[op], ~input, expectedUnary(op, ~input),
            (long) separate.invokeExact(~input));
        checks += 2;
      }
      SplittableRandom random = new SplittableRandom(0x573634554E4152L + op);
      for (int n = 0; n < 512; n++) {
        long input = random.nextLong();
        requireUnary(UNAMES[op], input, expectedUnary(op, input),
            (long) separate.invokeExact(input));
        checks++;
      }
    }
    return checks;
  }

  private static int binary(boolean corpus, boolean integrated) throws Throwable {
    int checks = 0;
    for (int op = 0; op < BNAMES.length; op++) {
      Primops.Emitter emitter = emitterOf(BNAMES[op], integrated);
      MethodHandle separate = emitBinary(emitter, op, 6);
      MethodHandle aliased = emitBinary(emitter, op, 0);
      MethodHandle aliasedMask = emitBinary(emitter, op, 2);
      MethodHandle degenerate = emitDegenerate(emitter, op);
      for (long[] pair : PAIRS) {
        long src = pair[0];
        long mask = pair[1];
        crossCheckBinary(op, src, mask);
        long got = (long) separate.invokeExact(src, mask);
        requireBinary(BNAMES[op], src, mask, expectedBinary(op, src, mask), got);
        requireBinary(BNAMES[op] + " aliased-src", src, mask, got,
            (long) aliased.invokeExact(src, mask));
        requireBinary(BNAMES[op] + " aliased-mask", src, mask, got,
            (long) aliasedMask.invokeExact(src, mask));
        requireBinary(BNAMES[op] + " degenerate-src", src, src, expectedBinary(op, src, src),
            (long) degenerate.invokeExact(src));
        requireBinary(BNAMES[op] + " degenerate-mask", mask, mask, expectedBinary(op, mask, mask),
            (long) degenerate.invokeExact(mask));
        checks += 5;
        if (corpus) {
          System.out.println(BENTRIES[op] + " " + Long.toUnsignedString(src)
              + " " + Long.toUnsignedString(mask) + " " + Long.toUnsignedString(got));
        }
      }
      // Nibble grid plus one-hot src/mask grids expose placement errors.
      for (long src = 0; src < 16; src++) {
        for (long mask = 0; mask < 16; mask++) {
          requireBinary(BNAMES[op], src, mask, expectedBinary(op, src, mask),
              (long) separate.invokeExact(src, mask));
          checks++;
        }
      }
      for (int b = 0; b < 64; b++) {
        long bit = 1L << b;
        for (int c = 0; c < 64; c++) {
          long cell = 1L << c;
          requireBinary(BNAMES[op], bit, cell, expectedBinary(op, bit, cell),
              (long) separate.invokeExact(bit, cell));
          requireBinary(BNAMES[op], ~bit, cell, expectedBinary(op, ~bit, cell),
              (long) separate.invokeExact(~bit, cell));
          requireBinary(BNAMES[op], bit, ~cell, expectedBinary(op, bit, ~cell),
              (long) separate.invokeExact(bit, ~cell));
          checks += 3;
        }
      }
      SplittableRandom random = new SplittableRandom(0x57363442494E4152L + op);
      for (int n = 0; n < 512; n++) {
        long src = random.nextLong();
        long mask = random.nextLong();
        requireBinary(BNAMES[op], src, mask, expectedBinary(op, src, mask),
            (long) separate.invokeExact(src, mask));
        checks++;
      }
    }
    return checks;
  }

  /** Pin the seven Spec shapes against table.jsonl (governor hookup applied). */
  private static void registeredShapes() {
    for (String name : UNAMES) {
      if (!Primops.supported(name)) {
        throw new IllegalStateException("--registered requires Spec hookup: " + name);
      }
    }
    for (String name : BNAMES) {
      if (!Primops.supported(name)) {
        throw new IllegalStateException("--registered requires Spec hookup: " + name);
      }
    }
    shape("popCnt64#", 1, 1, List.of(Rep.WORD64), List.of(Rep.WORD));
    shape("clz64#", 1, 1, List.of(Rep.WORD64), List.of(Rep.WORD));
    shape("ctz64#", 1, 1, List.of(Rep.WORD64), List.of(Rep.WORD));
    shape("byteSwap64#", 1, 1, List.of(Rep.WORD64), List.of(Rep.WORD64));
    shape("bitReverse64#", 1, 1, List.of(Rep.WORD64), List.of(Rep.WORD64));
    shape("pdep64#", 2, 1, List.of(Rep.WORD64, Rep.WORD64), List.of(Rep.WORD64));
    shape("pext64#", 2, 1, List.of(Rep.WORD64, Rep.WORD64), List.of(Rep.WORD64));
    System.out.println("ok 7 registered Spec shapes");
  }

  private static void shape(String name, int arity, int results,
      List<Rep> args, List<Rep> res) {
    Primops.Spec spec = Primops.spec(name);
    if (spec.arity() != arity || spec.results() != results
        || !spec.argReps().equals(args) || !spec.resultReps().equals(res)) {
      throw new AssertionError("wrong registered shape: " + name
          + " arity=" + spec.arity() + " results=" + spec.results()
          + " args=" + spec.argReps() + " res=" + spec.resultReps());
    }
  }

  /**
   * Load the committed word64 fixtures through Reader intake and admit each
   * through Admission. Malformed and unknown shapes are refused in every
   * phase; well-formed shapes are refused (fail-closed) until the governor
   * applies the Spec hookup, and admitted after.
   */
  private static int refusalProbes() throws Exception {
    int probes = 0;
    for (OkFixture ok : OK_FIXTURES) {
      String refusal = admitFixture(ok.file());
      if (Primops.supported(ok.name())) {
        if (refusal != null) {
          throw new AssertionError("positive admission refused: " + ok.file()
              + ": " + refusal);
        }
      } else if (refusal == null || !refusal.contains("is not supported")) {
        throw new AssertionError("refusal not preserved: " + ok.file()
            + ": " + refusal);
      }
      probes++;
    }
    for (BadFixture bad : BAD_FIXTURES) {
      String refusal = admitFixture(bad.file());
      if (refusal == null || !refusal.contains(bad.name())) {
        throw new AssertionError("malformed shape admitted: " + bad.file()
            + ": " + refusal);
      }
      probes++;
    }
    return probes;
  }

  private static String admitFixture(String file) throws Exception {
    Path src = Path.of("jvm/compiler/test/ghcjvm/compiler/fixtures/word64/" + file);
    if (!Files.isRegularFile(src)) {
      src = Path.of("test/ghcjvm/compiler/fixtures/word64/" + file);
    }
    if (!Files.isRegularFile(src)) {
      throw new IllegalStateException("missing fixture: " + file);
    }
    Doc doc = Reader.read(Files.readAllBytes(src));
    Bind bind = null;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup group) {
        for (Bind b : group.binds()) {
          bind = b;
        }
      }
    }
    if (bind == null) {
      throw new IllegalStateException("no bind in fixture: " + file);
    }
    return new Admission(Map.of(doc.module(), doc)).admitBind(doc, bind).refusal();
  }

  /** Run the actual frontend/compiler artifact through the launcher's fiber protocol. */
  private static void programCorpus(Path program) throws Exception {
    Map<String, byte[]> entries = new HashMap<>();
    try (var jar = new JarFile(program.toFile())) {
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
    var linker = new Linker(entries);
    for (int op = 0; op < UENTRIES.length; op++) {
      var info = linker.link("Word64Slice", UENTRIES[op], 1,
          List.of("word"), List.of("word"));
      for (long input : INPUTS) {
        long got = runWord(linker, info, new long[] {input});
        requireUnary(UENTRIES[op], input, expectedUnary(op, input), got);
        System.out.println(UENTRIES[op] + " " + Long.toUnsignedString(input)
            + " " + Long.toUnsignedString(got));
      }
    }
    for (int op = 0; op < BENTRIES.length; op++) {
      var info = linker.link("Word64Slice", BENTRIES[op], 2,
          List.of("word", "word"), List.of("word"));
      for (long[] pair : PAIRS) {
        long got = runWord(linker, info, pair);
        requireBinary(BENTRIES[op], pair[0], pair[1], expectedBinary(op, pair[0], pair[1]), got);
        System.out.println(BENTRIES[op] + " " + Long.toUnsignedString(pair[0])
            + " " + Long.toUnsignedString(pair[1]) + " " + Long.toUnsignedString(got));
      }
    }
  }

  private static long runWord(Linker linker, ghcjvm.rts.Info info, long[] args) {
    var fiber = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
    if (!fiber.reserve(0, 1)) {
      throw new AssertionError("stop frame reserve: " + fiber.faultMessage());
    }
    fiber.pushInfo(Stop.frame(1, 0));
    for (int i = 0; i < args.length; i++) {
      fiber.w[i] = args[i];
    }
    fiber.next = info;
    int status = Dispatcher.run(fiber);
    if (status != Abi.DONE) {
      throw new AssertionError("status=" + status + " fault=" + fiber.faultMessage());
    }
    return fiber.w[0];
  }

  private static MethodHandle emitUnary(Primops.Emitter emitter, int op, int resultSlot)
      throws IllegalAccessException, NoSuchMethodException {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.Word64UnaryProbe" + op + "_" + resultSlot), clb ->
          clb.withMethodBody("op", MethodTypeDesc.of(CD_long, CD_long),
              ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, cb -> {
                emitter.emit(cb, new int[] {0}, new int[] {resultSlot});
                cb.lload(resultSlot);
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

  private static MethodHandle emitBinary(Primops.Emitter emitter, int op, int resultSlot)
      throws IllegalAccessException, NoSuchMethodException {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.Word64BinaryProbe" + op + "_" + resultSlot), clb ->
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
        ClassDesc.of("ghcjvm.compiler.Word64BinaryProbe" + op + "_deg"), clb ->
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

  private static void requireUnary(String name, long input, long want, long got) {
    if (got != want) {
      throw new AssertionError(name + " input=" + Long.toUnsignedString(input)
          + " expected=" + Long.toUnsignedString(want)
          + " got=" + Long.toUnsignedString(got));
    }
  }

  private static void requireBinary(String name, long src, long mask, long want, long got) {
    if (got != want) {
      throw new AssertionError(name + " src=" + Long.toUnsignedString(src)
          + " mask=" + Long.toUnsignedString(mask)
          + " expected=" + Long.toUnsignedString(want)
          + " got=" + Long.toUnsignedString(got));
    }
  }

  /** The independent bit-loop references must agree with BigInteger models. */
  private static void crossCheckUnary(int op, long input) {
    long want = expectedUnary(op, input);
    BigInteger value = toUnsigned(input);
    long model = switch (op) {
      case 0 -> value.bitCount();
      case 1 -> 64 - value.bitLength();
      case 2 -> value.signum() == 0 ? 64 : value.getLowestSetBit();
      case 3 -> {
        long out = 0;
        for (int b = 0; b < 8; b++) {
          out = (out << 8) | ((input >>> (b * 8)) & 0xFFL);
        }
        yield out;
      }
      case 4 -> {
        BigInteger reversed = BigInteger.ZERO;
        for (int bit = 0; bit < 64; bit++) {
          if (value.testBit(bit)) {
            reversed = reversed.setBit(63 - bit);
          }
        }
        yield reversed.longValue();
      }
      default -> throw new AssertionError("bad op " + op);
    };
    if (model != want) {
      throw new AssertionError(UNAMES[op] + " input=" + Long.toUnsignedString(input)
          + " loop=" + Long.toUnsignedString(want)
          + " model=" + Long.toUnsignedString(model));
    }
  }

  /**
   * The independent bit-loop references must agree with a BigInteger model
   * and the deposit/extract shape invariants.
   */
  private static void crossCheckBinary(int op, long src, long mask) {
    long want = expectedBinary(op, src, mask);
    BigInteger s = toUnsigned(src);
    BigInteger m = toUnsigned(mask);
    BigInteger model = BigInteger.ZERO;
    if (op == 0) {
      int k = 0;
      for (int i = 0; i < 64; i++) {
        if (m.testBit(i)) {
          if (s.testBit(k)) {
            model = model.setBit(i);
          }
          k++;
        }
      }
      if ((want & ~mask) != 0) {
        throw new AssertionError("pdep64# escapes mask: " + Long.toUnsignedString(want));
      }
      int kept = m.bitCount();
      long low = kept == 64 ? src : src & ((1L << kept) - 1);
      if (Long.bitCount(want) != Long.bitCount(low)) {
        throw new AssertionError("pdep64# popcount: " + Long.toUnsignedString(want));
      }
    } else {
      int k = 0;
      for (int i = 0; i < 64; i++) {
        if (m.testBit(i)) {
          if (s.testBit(i)) {
            model = model.setBit(k);
          }
          k++;
        }
      }
      // A 64-bit shift distance is masked by Java, so only test below 64.
      if (m.bitCount() < 64 && (want >>> m.bitCount()) != 0) {
        throw new AssertionError("pext64# escapes width: " + Long.toUnsignedString(want));
      }
      if (Long.bitCount(want) != Long.bitCount(src & mask)) {
        throw new AssertionError("pext64# popcount: " + Long.toUnsignedString(want));
      }
    }
    if (!model.equals(toUnsigned(want))) {
      throw new AssertionError(BNAMES[op] + " src=" + Long.toUnsignedString(src)
          + " mask=" + Long.toUnsignedString(mask)
          + " loop=" + Long.toUnsignedString(want) + " BigInteger=" + model);
    }
  }

  private static BigInteger toUnsigned(long value) {
    return new BigInteger(1, new byte[] {
      (byte) (value >>> 56), (byte) (value >>> 48), (byte) (value >>> 40), (byte) (value >>> 32),
      (byte) (value >>> 24), (byte) (value >>> 16), (byte) (value >>> 8), (byte) value});
  }

  // Deliberately independent of the JDK helpers used by the production emitters.
  private static long expectedUnary(int op, long input) {
    return switch (op) {
      case 0 -> {
        int count = 0;
        for (int i = 0; i < 64; i++) {
          count += (int) ((input >>> i) & 1L);
        }
        yield count;
      }
      case 1 -> {
        int count = 0;
        while (count < 64 && ((input >>> (63 - count)) & 1L) == 0) {
          count++;
        }
        yield count;
      }
      case 2 -> {
        int count = 0;
        while (count < 64 && ((input >>> count) & 1L) == 0) {
          count++;
        }
        yield count;
      }
      case 3 -> {
        long out = 0;
        for (int b = 0; b < 8; b++) {
          out |= ((input >>> (b * 8)) & 0xFFL) << ((7 - b) * 8);
        }
        yield out;
      }
      case 4 -> {
        long out = 0;
        for (int bit = 0; bit < 64; bit++) {
          out = (out << 1) | ((input >>> bit) & 1L);
        }
        yield out;
      }
      default -> throw new AssertionError("bad op " + op);
    };
  }

  // Deliberately independent of the unrolled emitters: LSB-first loops.
  private static long expectedBinary(int op, long src, long mask) {
    long result = 0;
    int k = 0;
    for (int i = 0; i < 64; i++) {
      if (((mask >>> i) & 1L) != 0) {
        if (op == 0) {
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
