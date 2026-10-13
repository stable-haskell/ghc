// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import static java.lang.constant.ConstantDescs.CD_long;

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
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.SplittableRandom;
import java.util.jar.JarFile;

/**
 * Parallel deposit/extract: {@code pdep#}/{@code pext#} binary Word# emitters.
 * JDK 25 Long.expand/Long.compress exist (@IntrinsicCandidate); the emitters
 * are exact unrolled 64-step bit-loops. This check runs them through
 * classfile verification, an
 * independent LSB-first bit-loop, a BigInteger model, and popcount/shape
 * invariants. Corpus lines use unsigned decimals to match the native
 * {@code Word} output of {@code PdepPextSliceNativeMain}.
 */
public final class PdepPextCheck {
  private PdepPextCheck() {}

  private static final String[] NAMES = {
    "pdep#", "pext#"
  };
  private static final String[] ENTRIES = {
    "deposit", "extract"
  };
  /** Bit-identical to the pair list in {@code PdepPextSliceNativeMain}. */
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

  public static void main(String[] args) throws Throwable {
    if (args.length == 2 && args[0].equals("--program")) {
      programCorpus(Path.of(args[1]));
      return;
    }
    boolean corpus = args.length == 1 && args[0].equals("--native-corpus");
    if (args.length != 0 && !corpus) {
      throw new IllegalArgumentException(
          "usage: PdepPextCheck [--native-corpus | --program PROGRAM.jar]");
    }
    Map<String, Primops.Emitter> emitters = new WordFamily().emitters();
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
        if (corpus) {
          System.out.println(corpusLine(op, src, mask, got));
        }
      }
      // Nibble grid plus one-hot src/mask grids expose placement errors.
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
      SplittableRandom random = new SplittableRandom(0x504450455854314CL);
      for (int n = 0; n < 512; n++) {
        long src = random.nextLong();
        long mask = random.nextLong();
        require(NAMES[op], src, mask, expected(op, src, mask),
            (long) separate.invokeExact(src, mask));
        checks++;
      }
    }
    if (!corpus) {
      System.out.println("PdepPextCheck: PASS (" + checks
          + " bit/slot cases, 8 verified classes)");
    }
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
    for (int op = 0; op < ENTRIES.length; op++) {
      var info = linker.link("PdepPextSlice", ENTRIES[op], 2,
          List.of("word", "word"), List.of("word"));
      for (long[] pair : PAIRS) {
        long src = pair[0];
        long mask = pair[1];
        var fiber = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
        if (!fiber.reserve(0, 1)) {
          throw new AssertionError("stop frame reserve: " + fiber.faultMessage());
        }
        fiber.pushInfo(Stop.frame(1, 0));
        fiber.w[0] = src;
        fiber.w[1] = mask;
        fiber.next = info;
        int status = Dispatcher.run(fiber);
        if (status != Abi.DONE) {
          throw new AssertionError(ENTRIES[op] + " src=" + Long.toUnsignedString(src)
              + " mask=" + Long.toUnsignedString(mask)
              + " status=" + status + " fault=" + fiber.faultMessage());
        }
        long got = fiber.w[0];
        require(ENTRIES[op], src, mask, expected(op, src, mask), got);
        // Word outputs compare as unsigned 64-bit values.
        if (Long.parseUnsignedLong(Long.toUnsignedString(got)) != got) {
          throw new AssertionError("unsigned round-trip: " + got);
        }
        System.out.println(corpusLine(op, src, mask, got));
      }
    }
  }

  private static String corpusLine(int op, long src, long mask, long got) {
    return ENTRIES[op] + " " + Long.toUnsignedString(src) + " "
        + Long.toUnsignedString(mask) + " " + Long.toUnsignedString(got);
  }

  private static MethodHandle emit(Primops.Emitter emitter, int op, int resultSlot)
      throws IllegalAccessException, NoSuchMethodException {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.PdepPextProbe" + op + "_" + resultSlot), clb ->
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
        ClassDesc.of("ghcjvm.compiler.PdepPextProbe" + op + "_deg"), clb ->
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
   * and the deposit/extract shape invariants.
   */
  private static void crossCheck(int op, long src, long mask) {
    long want = expected(op, src, mask);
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
        throw new AssertionError("pdep# escapes mask: " + Long.toUnsignedString(want));
      }
      int kept = m.bitCount();
      long low = kept == 64 ? src : src & ((1L << kept) - 1);
      if (Long.bitCount(want) != Long.bitCount(low)) {
        throw new AssertionError("pdep# popcount: " + Long.toUnsignedString(want));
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
        throw new AssertionError("pext# escapes width: " + Long.toUnsignedString(want));
      }
      if (Long.bitCount(want) != Long.bitCount(src & mask)) {
        throw new AssertionError("pext# popcount: " + Long.toUnsignedString(want));
      }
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

  // Deliberately independent of the unrolled emitters: LSB-first loops.
  private static long expected(int op, long src, long mask) {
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
