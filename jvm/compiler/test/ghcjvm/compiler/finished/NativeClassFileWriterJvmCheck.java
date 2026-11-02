// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.CafRegistry;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.Arrays;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.jar.JarInputStream;
import java.util.jar.Manifest;

/**
 * Repeatable JVM verify-and-execute leg for the pure-Haskell classfile
 * writer (Goal 0030 step 3/4 hardening). The Haskell
 * {@code classfile-writer-check --emit-arithmetic-dir DIR} writes
 * {@code hs/main/ArithSample.class}, {@code hs/main/RichSample.class},
 * and {@code hs/main/ModuleSample.class}; this harness verifies all three
 * with {@code ClassFile.of().verify} (the real JVM verifier runs again at
 * load time), instantiates each with {@code Info} plus {@code Object} plus
 * {@code Info} arrays (the module sample takes one statics slot for its
 * CAF), and executes the terminating {@code run} arms on a real RTS
 * {@code Fiber}: {@code ArithSample.run(0)} computes
 * {@code (w0 + w1) * 3 - 7} into the word bank, {@code run(1)} is the
 * equality probe, {@code RichSample.run(10)/run(12)/run(13)} execute the
 * new-array plus {@code <init>} worker, the higher-local-preservation
 * worker, and the reference-join worker (array/Fiber stores joined at
 * {@code java/lang/Object}), and {@code ModuleSample.run(0)} returns
 * {@code Abi.RETURN}. The offset-0 loop worker ({@code run(11)})
 * is verify-only: executing it would never return. The module leg
 * additionally pins the public runtime names, the private
 * {@code bodyLiterals} pool bytes, and the {@code CafRegistry} entry.
 *
 * The bundle leg additionally streams {@code SampleBundle.jar} through
 * {@code JarInputStream} (manifest plus CRC-checked entries) and parses
 * the wrapped long {@code Main-Class} of {@code SampleLongManifest.jar}
 * back with {@code java.util.jar.Manifest}.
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

  private static Object instantiateWithStatics(
      ClassLoader loader, String binaryName, int staticsLen) throws Throwable {
    Class<?> cls = Class.forName(binaryName, true, loader);
    Constructor<?> ctor =
        cls.getConstructor(Info[].class, Object[].class, Info[].class);
    return ctor.newInstance(new Info[0], new Object[staticsLen], new Info[0]);
  }

  private static void checkModule(ClassLoader loader) throws Throwable {
    Object code = instantiateWithStatics(loader, "hs.main.ModuleSample", 1);
    Method run = code.getClass().getMethod("run", int.class, Fiber.class);
    Method info = code.getClass().getMethod("info", int.class);
    Info info0 = (Info) info.invoke(code, 0);
    Info info1 = (Info) info.invoke(code, 1);
    Info info2 = (Info) info.invoke(code, 2);
    require(info0.name.equals("Main.main"), "info(0) name is " + info0.name);
    require(info1.name.equals("Main.helper#1"), "info(1) name is " + info1.name);
    require(info2.kind == Abi.THUNK, "info(2) kind is not THUNK: " + info2.kind);
    Field staticsField = code.getClass().getDeclaredField("statics");
    staticsField.setAccessible(true);
    Object[] statics = (Object[]) staticsField.get(code);
    require(statics.length == 1, "statics length is " + statics.length);
    require(statics[0] instanceof Thunk, "statics[0] is not a Thunk");
    require(CafRegistry.RUNTIME.get("Main.caf0") == statics[0],
        "Main.caf0 is not registered to statics[0]");
    Field litsField = code.getClass().getDeclaredField("bodyLiterals");
    litsField.setAccessible(true);
    Object[] lits = (Object[]) litsField.get(code);
    require(lits.length == 2, "bodyLiterals length is " + lits.length);
    require(lits[0] instanceof Addr && lits[1] instanceof Addr,
        "bodyLiterals entries are not Addr");
    require(Arrays.equals(((Addr) lits[0]).staticPayload(),
        new byte[] {0x48, 0x69, 0x00}), "bodyLiterals[0] payload mismatch");
    require(Arrays.equals(((Addr) lits[1]).staticPayload(),
        new byte[] {(byte) 0xde, (byte) 0xad, (byte) 0xbe, (byte) 0xef}),
        "bodyLiterals[1] payload mismatch");
    Fiber fiber = new Fiber(100_000, 1000, true);
    int result = (Integer) run.invoke(code, 0, fiber);
    require(result == Abi.RETURN, "module run(0) returned " + result);
    System.out.println(
        "ok module verify-and-execute over public names, body literals, and the CAF slot");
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

  /** The overlong {@code Main-Class} the Haskell check writes into
   * {@code SampleLongManifest.jar} ({@code "hs.main."} plus forty
   * {@code "éL"} pairs): 88 characters, 128 UTF-8 bytes, so the
   * manifest must wrap it with {@code "\r\n "} continuation lines.
   */
  private static final String LONG_MAIN_CLASS = "hs.main." + "éL".repeat(40);

  private static void checkBundleStream(Path dir) throws Throwable {
    Path jar = dir.resolve("SampleBundle.jar");
    require(Files.isRegularFile(jar), "missing bundle: " + jar);
    try (JarInputStream jarIn = new JarInputStream(Files.newInputStream(jar))) {
      Manifest manifest = jarIn.getManifest();
      require(manifest != null, "JarInputStream manifest is null");
      String mainClass =
          manifest.getMainAttributes().getValue("Main-Class");
      require("hs.main.ArithSample".equals(mainClass),
          "stream Main-Class is " + mainClass);
      int count = 0;
      JarEntry entry;
      while ((entry = jarIn.getNextJarEntry()) != null) {
        byte[] bytes = jarIn.readAllBytes();
        require(bytes.length > 500, entry.getName() + " stream is suspiciously small");
        require(ClassFile.of().verify(bytes).isEmpty(),
            entry.getName() + " stream verification failed");
        count++;
      }
      require(count == 3, "stream entry count is " + count);
    }
    System.out.println(
        "ok bundle JarInputStream manifest, STORED CRC-checked entries, and verify");
  }

  private static void checkLongManifest(Path dir) throws Throwable {
    Path jar = dir.resolve("SampleLongManifest.jar");
    require(Files.isRegularFile(jar), "missing long-manifest bundle: " + jar);
    try (JarInputStream jarIn = new JarInputStream(Files.newInputStream(jar))) {
      Manifest manifest = jarIn.getManifest();
      require(manifest != null, "long-manifest JarInputStream manifest is null");
      String mainClass =
          manifest.getMainAttributes().getValue("Main-Class");
      require(LONG_MAIN_CLASS.equals(mainClass),
          "long Main-Class roundtrip mismatch: " + mainClass);
    }
    System.out.println("ok long Main-Class manifest wraps and parses back exactly");
  }

  private static void checkBundle(Path dir) throws Throwable {
    Path jar = dir.resolve("SampleBundle.jar");
    require(Files.isRegularFile(jar), "missing bundle: " + jar);
    try (JarFile jarFile = new JarFile(jar.toFile(), true)) {
      String mainClass =
          jarFile.getManifest().getMainAttributes().getValue("Main-Class");
      require("hs.main.ArithSample".equals(mainClass),
          "bundle Main-Class is " + mainClass);
      String[] entries = {
        "hs/main/ArithSample.class",
        "hs/main/RichSample.class",
        "hs/main/ModuleSample.class",
      };
      for (String name : entries) {
        JarEntry entry = jarFile.getJarEntry(name);
        require(entry != null, "bundle is missing " + name);
        byte[] bytes;
        try (var in = jarFile.getInputStream(entry)) {
          bytes = in.readAllBytes();
        }
        require(bytes.length > 500, name + " is suspiciously small");
        require(ClassFile.of().verify(bytes).isEmpty(),
            name + " verification failed");
      }
    }
    try (URLClassLoader loader =
        new URLClassLoader(new URL[] {jar.toUri().toURL()},
            NativeClassFileWriterJvmCheck.class.getClassLoader())) {
      Object code = instantiateWithStatics(loader, "hs.main.ModuleSample", 1);
      Method run = code.getClass().getMethod("run", int.class, Fiber.class);
      Fiber fiber = new Fiber(100_000, 1000, true);
      int result = (Integer) run.invoke(code, 0, fiber);
      require(result == Abi.RETURN, "bundled module run(0) returned " + result);
    }
    System.out.println(
        "ok bundle JarFile manifest, CRC-checked entries, verify, and ModuleSample execution");
  }

  public static void main(String[] args) throws Throwable {
    require(args.length == 1, "usage: NativeClassFileWriterJvmCheck <emit-dir>");
    Path dir = Path.of(args[0]);
    byte[] arith = readClass(dir, "ArithSample");
    byte[] rich = readClass(dir, "RichSample");
    byte[] module = readClass(dir, "ModuleSample");
    verify("ArithSample", arith);
    verify("RichSample", rich);
    verify("ModuleSample", module);
    try (URLClassLoader loader =
        new URLClassLoader(new URL[] {dir.toUri().toURL()},
            NativeClassFileWriterJvmCheck.class.getClassLoader())) {
      checkArith(loader);
      checkRich(loader);
      checkModule(loader);
    }
    checkBundle(dir);
    checkBundleStream(dir);
    checkLongManifest(dir);
    System.out.println(
        "NativeClassFileWriterJvmCheck: JVM verify-and-execute passed (" + checks + " checks)");
  }
}
