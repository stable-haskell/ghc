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
 * Narrow bit reversal: low-width reversal, high-input-bit independence and
 * slot reuse. GHC defines only the low 8/16/32 result bits, so every
 * comparison masks the observed output.
 */
public final class WordBitReverseCheck {
  private WordBitReverseCheck() {}

  private static final String[] NAMES = {
    "bitReverse8#", "bitReverse16#", "bitReverse32#"
  };
  private static final String[] ENTRIES = {
    "reverse8", "reverse16", "reverse32"
  };
  private static final long[] INPUTS = {
    0, 1, 2, 3, 127, 128, 255, 256, 32767, 32768, 65535, 65536,
    2147483647L, 2147483648L, 4294967295L, 4294967296L,
    Long.MAX_VALUE, Long.MIN_VALUE, -1, -2, -256, -65536,
    0x0123456789ABCDEFL, 0xFEDCBA9876543210L
  };

  public static void main(String[] args) throws Throwable {
    if (args.length == 2 && args[0].equals("--program")) {
      programCorpus(Path.of(args[1]));
      return;
    }
    boolean corpus = args.length == 1 && args[0].equals("--native-corpus");
    if (args.length != 0 && !corpus) {
      throw new IllegalArgumentException(
          "usage: WordBitReverseCheck [--native-corpus | --program PROGRAM.jar]");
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
      for (long input : INPUTS) {
        crossCheck(op, input);
        long got = observable(op, (long) separate.invokeExact(input));
        require(NAMES[op], input, expected(op, input), got);
        require(NAMES[op] + " aliased", input, got,
            observable(op, (long) aliased.invokeExact(input)));
        checks += 2;
        if (corpus) {
          System.out.println(ENTRIES[op] + " " + input + " " + got);
        }
      }
      // Exhaust the low byte with both clean and contaminated higher bits.
      int width = 8 << op;
      long high = ~((1L << width) - 1);
      for (long input = 0; input < 256; input++) {
        require(NAMES[op], input, expected(op, input),
            observable(op, (long) separate.invokeExact(input)));
        long contaminated = input | high;
        require(NAMES[op], contaminated, expected(op, contaminated),
            observable(op, (long) separate.invokeExact(contaminated)));
        checks += 2;
      }
      // All one-hot bits expose width truncation and reversed bit placement.
      for (int bit = 0; bit < 64; bit++) {
        long input = 1L << bit;
        require(NAMES[op], input, expected(op, input),
            observable(op, (long) separate.invokeExact(input)));
        require(NAMES[op], ~input, expected(op, ~input),
            observable(op, (long) separate.invokeExact(~input)));
        checks += 2;
      }
      SplittableRandom random = new SplittableRandom(0x4252455633313258L);
      for (int n = 0; n < 256; n++) {
        long input = random.nextLong();
        require(NAMES[op], input, expected(op, input),
            observable(op, (long) separate.invokeExact(input)));
        checks++;
      }
    }
    if (!corpus) {
      System.out.println("WordBitReverseCheck: PASS (" + checks
          + " bit/slot cases, 6 verified classes)");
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
      var info = linker.link("WordBitReverseSlice", ENTRIES[op], 1, List.of("int"), List.of("int"));
      for (long input : INPUTS) {
        var fiber = new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, true);
        if (!fiber.reserve(0, 1)) {
          throw new AssertionError("stop frame reserve: " + fiber.faultMessage());
        }
        fiber.pushInfo(Stop.frame(1, 0));
        fiber.w[0] = input;
        fiber.next = info;
        int status = Dispatcher.run(fiber);
        if (status != Abi.DONE) {
          throw new AssertionError(ENTRIES[op] + " input=" + input
              + " status=" + status + " fault=" + fiber.faultMessage());
        }
        long got = observable(op, fiber.w[0]);
        require(ENTRIES[op], input, expected(op, input), got);
        System.out.println(ENTRIES[op] + " " + input + " " + got);
      }
    }
  }

  private static MethodHandle emit(Primops.Emitter emitter, int op, int resultSlot)
      throws IllegalAccessException, NoSuchMethodException {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.WordBitReverseProbe" + op + "_" + resultSlot), clb ->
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
    return lookup.findStatic(lookup.lookupClass(), "op", MethodType.methodType(long.class, long.class));
  }

  private static void require(String name, long input, long want, long got) {
    if (got != want) {
      throw new AssertionError(name + " input=" + input + " expected=" + want + " got=" + got);
    }
  }

  /** GHC defines only the low result bits of the narrow reversals. */
  private static long observable(int op, long result) {
    int width = 8 << op;
    return result & ((1L << width) - 1);
  }

  /** The independent bit-loop reference must agree with the JDK helpers. */
  private static void crossCheck(int op, long input) {
    int width = 8 << op;
    long want = expected(op, input);
    long viaLong = Long.reverse(input) >>> (64 - width);
    if (viaLong != want) {
      throw new AssertionError(
          NAMES[op] + " input=" + input + " loop=" + want + " Long=" + viaLong);
    }
    BigInteger value = BigInteger.valueOf(input & ((1L << width) - 1));
    BigInteger reversed = BigInteger.ZERO;
    for (int bit = 0; bit < width; bit++) {
      if (value.testBit(bit)) {
        reversed = reversed.setBit(width - 1 - bit);
      }
    }
    if (reversed.longValue() != want) {
      throw new AssertionError(
          NAMES[op] + " input=" + input + " loop=" + want + " BigInteger=" + reversed);
    }
  }

  // Deliberately independent of the JDK helpers used by the production emitters.
  private static long expected(int op, long input) {
    int width = 8 << op;
    long result = 0;
    for (int bit = 0; bit < width; bit++) {
      result = (result << 1) | ((input >>> bit) & 1L);
    }
    return result;
  }
}
