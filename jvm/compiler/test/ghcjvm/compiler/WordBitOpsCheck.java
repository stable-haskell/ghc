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
import java.util.Map;
import java.util.SplittableRandom;
import java.util.jar.JarFile;

/** Focused verifier and independent bit-loop checks for the first Word-bit slice. */
public final class WordBitOpsCheck {
  private WordBitOpsCheck() {}

  private static final String[] NAMES = {
    "popCnt8#", "popCnt16#", "popCnt32#", "popCnt#", "clz#", "ctz#",
    "byteSwap16#", "byteSwap32#", "byteSwap#", "bitReverse#"
  };
  private static final String[] ENTRIES = {
    "population8", "population16", "population32", "population", "leading", "trailing",
    "swap16", "swap32", "swap", "reverseBits"
  };
  private static final long[] INPUTS = {
    0, 1, 2, 127, 128, 255, 256, 32768, 65535, 65536,
    2147483648L, 4294967295L, 4294967296L, Long.MAX_VALUE,
    Long.MIN_VALUE, -1, -2, -256, 0x0123456789ABCDEFL, 0xFEDCBA9876543210L
  };

  public static void main(String[] args) throws Throwable {
    if (args.length == 2 && args[0].equals("--program")) {
      programCorpus(Path.of(args[1]));
      return;
    }
    boolean corpus = args.length == 1 && args[0].equals("--native-corpus");
    if (args.length != 0 && !corpus) {
      throw new IllegalArgumentException(
          "usage: WordBitOpsCheck [--native-corpus | --program PROGRAM.jar]");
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
        long got = observable(op, (long) separate.invokeExact(input));
        require(NAMES[op], input, expected(op, input), got);
        require(NAMES[op] + " aliased", input, got,
            observable(op, (long) aliased.invokeExact(input)));
        checks += 2;
        if (corpus) {
          System.out.println(ENTRIES[op] + " " + input + " " + got);
        }
      }
      // All one-hot bits expose width truncation and reversed bit placement.
      for (int bit = 0; bit < 64; bit++) {
        long input = 1L << bit;
        require(NAMES[op], input, expected(op, input), observable(op, (long) separate.invokeExact(input)));
        require(NAMES[op], ~input, expected(op, ~input), observable(op, (long) separate.invokeExact(~input)));
        checks += 2;
      }
      SplittableRandom random = new SplittableRandom(0x574F52444249544CL);
      for (int n = 0; n < 256; n++) {
        long input = random.nextLong();
        require(NAMES[op], input, expected(op, input), observable(op, (long) separate.invokeExact(input)));
        checks++;
      }
    }
    if (!corpus) {
      System.out.println("WordBitOpsCheck: PASS (" + checks + " bit/slot cases, 20 verified classes)");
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
      var info = linker.link("WordBitSlice", ENTRIES[op], 1, List.of("int"), List.of("int"));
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

  private static MethodHandle emit(Primops.Emitter emitter, int op, int resultSlot)
      throws IllegalAccessException, NoSuchMethodException {
    byte[] bytes = ClassFile.of().build(
        ClassDesc.of("ghcjvm.compiler.WordBitProbe" + op + "_" + resultSlot), clb ->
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

  /** Upper bits of narrow byte swaps are unspecified by GHC. */
  private static long observable(int op, long result) {
    return op == 6 ? result & 65535L : op == 7 ? result & 4294967295L : result;
  }

  // Deliberately independent of the JDK helpers used by the production emitters.
  private static long expected(int op, long input) {
    if (op <= 3) {
      int width = op == 3 ? 64 : 8 << op;
      long count = 0;
      for (int bit = 0; bit < width; bit++) {
        count += (input >>> bit) & 1L;
      }
      return count;
    }
    if (op == 4 || op == 5) {
      int count = 0;
      while (count < 64 && ((input >>> (op == 4 ? 63 - count : count)) & 1L) == 0) {
        count++;
      }
      return count;
    }
    if (op <= 8) {
      int bytes = op == 6 ? 2 : op == 7 ? 4 : 8;
      long result = 0;
      for (int index = 0; index < bytes; index++) {
        result = (result << 8) | ((input >>> (index * 8)) & 255L);
      }
      return result;
    }
    long result = 0;
    for (int bit = 0; bit < 64; bit++) {
      result = (result << 1) | ((input >>> bit) & 1L);
    }
    return result;
  }
}
