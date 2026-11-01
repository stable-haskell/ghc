// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import java.lang.classfile.ClassFile;
import java.lang.reflect.Constructor;
import java.lang.reflect.Method;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Repeatable JVM verify-and-execute leg for the pure-Haskell classfile
 * writer (Goal 0030 step 3/4 hardening). The Haskell
 * {@code classfile-writer-check --emit-arithmetic-dir DIR} writes
 * {@code hs/main/ArithSample.class} and {@code hs/main/RichSample.class};
 * this harness verifies both with {@code ClassFile.of().verify} (the real
 * JVM verifier runs again at load time), instantiates each with
 * {@code (new Info[0], new Object[0], new Info[0])}, and executes the
 * terminating {@code run} arms on a real RTS {@code Fiber}:
 * {@code ArithSample.run(0)} computes {@code (w0 + w1) * 3 - 7} into the
 * word bank, {@code run(1)} is the equality probe, and
 * {@code RichSample.run(10)/run(12)/run(13)} execute the new-array plus
 * {@code <init>} worker, the higher-local-preservation worker, and the
 * reference-join worker (array/Fiber stores joined at
 * {@code java/lang/Object}). The offset-0 loop worker ({@code run(11)})
 * is verify-only: executing it would never return.
 *
 * <p>Run: {@code javac --release 25 -Xlint:all -Werror -cp <rts-classes>
 * -d <classes>
 * jvm/compiler/test/ghcjvm/compiler/finished/NativeClassFileWriterJvmCheck.java
 * && java -cp <classes>:<rts-classes>:<emit-dir>
 * ghcjvm.compiler.finished.NativeClassFileWriterJvmCheck <emit-dir>}.
 */
public final class NativeClassFileWriterJvmCheck {
  private NativeClassFileWriterJvmCheck() {}

  private static int checks;

  private static void require(boolean cond, String message) {
    checks++;
    if (!cond) {
      throw new AssertionError("NativeClassFileWriterJvmCheck failed: " + message);
    }
  }

  private static byte[] readClass(Path dir, String name) throws Throwable {
    Path file = dir.resolve("hs/main/" + name + ".class");
    require(Files.isRegularFile(file), "missing emitted class: " + file);
    byte[] bytes = Files.readAllBytes(file);
    require(bytes.length > 500, name + " is suspiciously small: " + bytes.length);
    return bytes;
  }

  private static void verify(String name, byte[] bytes) {
    require(ClassFile.of().verify(bytes).isEmpty(),
        name + " verification failed: " + ClassFile.of().verify(bytes));
  }

  private static Object instantiate(ClassLoader loader, String binaryName) throws Throwable {
    Class<?> cls = Class.forName(binaryName, true, loader);
    Constructor<?> ctor =
        cls.getConstructor(Info[].class, Object[].class, Info[].class);
    return ctor.newInstance(new Info[0], new Object[0], new Info[0]);
  }

  private static void checkArith(ClassLoader loader) throws Throwable {
    Object code = instantiate(loader, "hs.main.ArithSample");
    Method run = code.getClass().getMethod("run", int.class, Fiber.class);
    Method info = code.getClass().getMethod("info", int.class);
    long[][] rows = {
      {0L, 0L, -7L},
      {1L, 2L, 2L},
      {10L, 20L, 83L},
      {Long.MAX_VALUE, 1L, 9223372036854775801L},
      {Long.MIN_VALUE, -1L, 9223372036854775798L},
    };
    for (long[] row : rows) {
      Fiber fiber = new Fiber(100_000, 1000, true);
      fiber.w[0] = row[0];
      fiber.w[1] = row[1];
      int result = (Integer) run.invoke(code, 0, fiber);
      require(result == Abi.RETURN, "arith run(0) returned " + result);
      require(fiber.w[0] == row[2],
          "arith mismatch at (" + row[0] + "," + row[1] + "): expected="
              + row[2] + " actual=" + fiber.w[0]);
    }
    long[][] eqRows = {
      {5L, 5L, 1L},
      {5L, 6L, 0L},
      {-3L, -3L, 1L},
      {Long.MIN_VALUE, Long.MIN_VALUE, 1L},
    };
    for (long[] row : eqRows) {
      Fiber fiber = new Fiber(100_000, 1000, true);
      fiber.w[0] = row[0];
      fiber.w[1] = row[1];
      int result = (Integer) run.invoke(code, 1, fiber);
      require(result == Abi.RETURN, "equality run(1) returned " + result);
      require(fiber.w[0] == row[2],
          "equality mismatch at (" + row[0] + "," + row[1] + "): expected="
              + row[2] + " actual=" + fiber.w[0]);
    }
    Info info0 = (Info) info.invoke(code, 0);
    Info info1 = (Info) info.invoke(code, 1);
    require(info0.kind == Abi.FUNCTION, "info(0) kind is not FUNCTION");
    require(info1.kind == Abi.FUNCTION, "info(1) kind is not FUNCTION");
    System.out.println("ok arith verify-and-execute over five rows plus four equality rows");
  }

  private static void checkRich(ClassLoader loader) throws Throwable {
    Object code = instantiate(loader, "hs.main.RichSample");
    Method run = code.getClass().getMethod("run", int.class, Fiber.class);
    Fiber fiber10 = new Fiber(100_000, 1000, true);
    int result10 = (Integer) run.invoke(code, 10, fiber10);
    require(result10 == Abi.RETURN, "rich run(10) returned " + result10);
    Fiber fiber12 = new Fiber(100_000, 1000, true);
    int result12 = (Integer) run.invoke(code, 12, fiber12);
    require(result12 == Abi.RETURN, "rich run(12) returned " + result12);
    Fiber fiber13 = new Fiber(100_000, 1000, true);
    int result13 = (Integer) run.invoke(code, 13, fiber13);
    require(result13 == Abi.RETURN, "rich run(13) returned " + result13);
    System.out.println("ok rich verify-and-execute over the newobj, keep, and join workers");
  }

  public static void main(String[] args) throws Throwable {
    require(args.length == 1, "usage: NativeClassFileWriterJvmCheck <emit-dir>");
    Path dir = Path.of(args[0]);
    byte[] arith = readClass(dir, "ArithSample");
    byte[] rich = readClass(dir, "RichSample");
    verify("ArithSample", arith);
    verify("RichSample", rich);
    try (URLClassLoader loader =
        new URLClassLoader(new URL[] {dir.toUri().toURL()},
            NativeClassFileWriterJvmCheck.class.getClassLoader())) {
      checkArith(loader);
      checkRich(loader);
    }
    System.out.println(
        "NativeClassFileWriterJvmCheck: JVM verify-and-execute passed (" + checks + " checks)");
  }
}
