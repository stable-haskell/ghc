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
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.SplittableRandom;
import java.util.jar.JarFile;

/** Narrow zero counts: zero-at-width, truncation, bit positions and slot reuse. */
public final class WordBitNarrowCheck {
  private WordBitNarrowCheck() {}

  private static final String[] NAMES = {
    "clz8#", "clz16#", "clz32#", "ctz8#", "ctz16#", "ctz32#"
  };
  private static final String[] ENTRIES = {
    "leading8", "leading16", "leading32", "trailing8", "trailing16", "trailing32"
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
          "usage: WordBitNarrowCheck [--native-corpus | --program PROGRAM.jar]");
    }
    var emitters = new WordFamily().emitters();
    int checks = 0;
    for (int op = 0; op < NAMES.length; op++) {
      var emitter = emitters.get(NAMES[op]);
      if (emitter == null) {
        throw new IllegalStateException("missing emitter: " + NAMES[op]);
      }
      MethodHandle separate = emit(emitter, op, 6);
      MethodHandle aliased = emit(emitter, op, 0);
      for (long input : INPUTS) {
        long got = (long) separate.invokeExact(input);
        require(NAMES[op], input, expected(op, input), got);
        require(NAMES[op] + " aliased", input, got, (long) aliased.invokeExact(input));
        checks += 2;
        if (corpus) {
          System.out.println(ENTRIES[op] + " " + input + " " + got);
        }
      }
      // Exhaust the low byte with both clean and contaminated higher bits.
      int width = 8 << (op % 3);
      long high = ~((1L << width) - 1);
      for (long input = 0; input < 256; input++) {
        require(NAMES[op], input, expected(op, input), (long) separate.invokeExact(input));
        long contaminated = input | high;
        require(NAMES[op], contaminated, expected(op, contaminated),
            (long) separate.invokeExact(contaminated));
        checks += 2;
      }
      for (int bit = 0; bit < 64; bit++) {
        long input = 1L << bit;
        require(NAMES[op], input, expected(op, input), (long) separate.invokeExact(input));
        require(NAMES[op], ~input, expected(op, ~input), (long) separate.invokeExact(~input));
        checks += 2;
      }
      SplittableRandom random = new SplittableRandom(0x4E4152524F57424CL);
      for (int n = 0; n < 256; n++) {
        long input = random.nextLong();
        require(NAMES[op], input, expected(op, input), (long) separate.invokeExact(input));
        checks++;
      }
    }
    if (!corpus) {
      System.out.println("WordBitNarrowCheck: PASS (" + checks
          + " bit/slot cases, 12 verified classes)");
    }
  }

  private static MethodHandle emit(Primops.Emitter emitter, int op, int resultSlot)
      throws IllegalAccessException, NoSuchMethodException {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.WordNarrowProbe" + op + "_" + resultSlot), clb ->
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

  private static void programCorpus(Path program) throws Exception {
    var entries = new HashMap<String, byte[]>();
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
      var info = linker.link("WordBitNarrowSlice", ENTRIES[op], 1, List.of("int"), List.of("int"));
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
        long got = fiber.w[0];
        require(ENTRIES[op], input, expected(op, input), got);
        System.out.println(ENTRIES[op] + " " + input + " " + got);
      }
    }
  }

  private static void require(String name, long input, long want, long got) {
    if (got != want) {
      throw new AssertionError(name + " input=" + input + " expected=" + want + " got=" + got);
    }
  }

  // Independent of Long.numberOfLeadingZeros/numberOfTrailingZeros.
  private static long expected(int op, long input) {
    int width = 8 << (op % 3);
    int count = 0;
    while (count < width && ((input >>> (op < 3 ? width - 1 - count : count)) & 1L) == 0) {
      count++;
    }
    return count;
  }
}
