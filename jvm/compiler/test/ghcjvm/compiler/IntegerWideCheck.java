// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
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
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarFile;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/** Independent exact-integer checks for the second Goal 0024 Integer slice. */
public final class IntegerWideCheck {
  private IntegerWideCheck() {}

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static MethodHandle emit(String name, int results, Primops.Emitter emitter)
      throws Throwable {
    require(emitter != null, "missing family emitter: " + name);
    int[] slots = results == 3 ? new int[] {4, 6, 8} : new int[] {4, 6};
    byte[] bytes = ClassFile.of().build(ClassDesc.of("ghcjvm.compiler.IntegerWideStub"),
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
    require(ClassFile.of().verify(bytes).isEmpty(), "verification: " + name);
    var lookup = MethodHandles.lookup().defineHiddenClass(bytes, true);
    return lookup.findStatic(lookup.lookupClass(), "op",
        MethodType.methodType(long[].class, long.class, long.class));
  }

  private static void check(MethodHandle op, long a, long b, long... expected) throws Throwable {
    long[] actual = (long[]) op.invokeExact(a, b);
    require(Arrays.equals(actual, expected), a + "," + b + " expected "
        + Arrays.toString(expected) + " got " + Arrays.toString(actual));
  }

  private static void multiply(MethodHandle op, long a, long b) throws Throwable {
    BigInteger exact = BigInteger.valueOf(a).multiply(BigInteger.valueOf(b));
    check(op, a, b, exact.bitLength() > 63 ? 1 : 0,
        exact.shiftRight(64).longValueExact(), exact.longValue());
  }

  private static void quotient(MethodHandle op, boolean signed) throws Throwable {
    long[] edges = signed
        ? new long[] {-2147483648L, -2147483647L, -7, -1, 0, 1, 3, 2147483647L}
        : new long[] {0, 1, 3, 2147483648L, 4294967294L, 4294967295L};
    for (long a : edges) {
      for (long b : edges) {
        if (b != 0) {
          BigInteger[] exact = BigInteger.valueOf(a).divideAndRemainder(BigInteger.valueOf(b));
          check(op, a, b, signed ? exact[0].intValue() : exact[0].longValueExact(),
              signed ? exact[1].intValue() : exact[1].longValueExact());
        }
      }
    }
    try {
      long[] unexpected = (long[]) op.invokeExact(1L, 0L);
      throw new AssertionError("division by zero returned " + Arrays.toString(unexpected));
    } catch (ArithmeticException expected) {
      // Preserve the established scalar quotient/remainder failure path.
    }
  }

  /** Compare real compiled Haskell pairs/triples with independent native capture. */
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
    Pattern tuple = Pattern.compile(
        "\\(\"(wide|quot32|word32)\",(-?\\d+),(-?\\d+),\\((-?\\d+),(-?\\d+)(?:,(-?\\d+))?\\)\\)");
    Map<String, Info> entries = new HashMap<>();
    Set<String> seen = new HashSet<>();
    int count = 0;
    for (String line : Files.readAllLines(nativeOutput)) {
      Matcher parsed = tuple.matcher(line);
      require(parsed.matches(), "invalid native case: " + line);
      String name = parsed.group(1);
      int results = name.equals("wide") ? 3 : 2;
      require((parsed.group(6) != null) == (results == 3), "wrong native result count: " + line);
      Info entry = entries.get(name);
      if (entry == null) {
        String rep = name.equals("word32") ? "word" : "int";
        entry = linker.link("IntegerWideSlice", name, 2,
            List.of(rep, rep), Collections.nCopies(results, rep));
        entries.put(name, entry);
      }
      Fiber fiber = new Fiber(100_000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP frame");
      fiber.pushInfo(Stop.frame(results, 0));
      fiber.w[0] = Long.parseLong(parsed.group(2));
      fiber.w[1] = Long.parseLong(parsed.group(3));
      fiber.next = entry;
      require(Dispatcher.run(fiber) == Abi.DONE, "Haskell execution failed: " + line);
      for (int i = 0; i < results; i++) {
        require(fiber.w[i] == Long.parseLong(parsed.group(4 + i)),
            "native/JVM mismatch: " + line + " slot " + i + " got " + fiber.w[i]);
      }
      seen.add(name);
      count++;
      System.out.println(line);
    }
    require(count == 28 && seen.size() == 3, "incomplete native corpus: " + count + " " + seen);
  }

  public static void main(String[] args) throws Throwable {
    if (args.length == 3 && args[0].equals("--haskell")) {
      haskell(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    boolean registered = List.of(args).contains("--registered");
    String[] names = {"timesInt2#", "quotRemInt32#", "quotRemWord32#"};
    for (String name : names) {
      int results = name.equals("timesInt2#") ? 3 : 2;
      Primops.Emitter emitter = name.equals("timesInt2#")
          ? new IntFamily().emitters().get(name) : new SizedFamily().emitters().get(name);
      if (registered) {
        Rep rep = name.equals("timesInt2#") ? Rep.INT
            : name.equals("quotRemInt32#") ? Rep.INT32 : Rep.WORD32;
        Primops.Spec spec = Primops.spec(name);
        require(spec.arity() == 2 && spec.results() == results
            && spec.argReps().equals(List.of(rep, rep))
            && spec.resultReps().equals(results == 3 ? List.of(rep, rep, rep) : List.of(rep, rep)),
            "registered shape: " + name);
        emitter = spec.emitter();
      }
      MethodHandle op = emit(name, results, emitter);
      if (results == 3) {
        long[] edges = {Long.MIN_VALUE, Long.MIN_VALUE + 1, -4294967296L, -7, -1,
            0, 1, 7, 4294967296L, Long.MAX_VALUE - 1, Long.MAX_VALUE};
        for (long a : edges) {
          for (long b : edges) {
            multiply(op, a, b);
          }
        }
        long seed = 0x4a53544700240002L;
        for (int i = 0; i < 512; i++) {
          seed ^= seed << 13;
          seed ^= seed >>> 7;
          seed ^= seed << 17;
          long a = seed;
          seed ^= seed << 13;
          seed ^= seed >>> 7;
          seed ^= seed << 17;
          multiply(op, a, seed);
        }
      } else {
        quotient(op, name.equals("quotRemInt32#"));
      }
      System.out.println("ok " + name + " verified emit/run against BigInteger");
    }
  }
}
