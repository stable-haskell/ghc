// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.finished;

import ghcjvm.rts.Abi;
import ghcjvm.rts.Addr;
import ghcjvm.rts.CafRegistry;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import java.lang.classfile.ClassFile;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.Arrays;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import java.io.InputStream;
import java.io.OutputStream;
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
 * <p>The Step 6 envelope legs qualify the pure-Haskell packager
 * end to end. {@code HelloPure.jar} is the real Hello document
 * packaged with no Java on the compilation host: the harness checks
 * its {@code Main-Class}, verifies {@code hs/main/Main.class},
 * pins the five info names and kinds plus the {@code Main.main2}
 * CAF registration, and parses the link manifest and entry record
 * with {@code ghcjvm.rts.Json}. {@code PureMultiModule.jar} is a
 * synthetic two-module program built in pure Haskell; the harness
 * verifies both classes, links {@code PureMain.entry} through the
 * real {@code Linker}, and runs it across several {@code Int#}
 * inputs through the real {@code Dispatcher}. {@code
 * HelloStandalonePure.jar} is the Step 7-8 standalone executable
 * (boot archive, RTS, {@code bcprov}, native assets and licenses
 * assembled in pure Haskell); the harness copies only that jar into
 * an isolated directory and runs {@code java -jar} there, requiring
 * exit 0, exact stdout {@code Hello JVM!} (11 bytes) and empty
 * stderr. {@code HelloFromSourcePure.jar} and {@code
 * HelloChangedFromSourcePure.jar} are the Step 9 fresh and changed
 * greeting source-to-JAR executables; the harness copies only each
 * jar into an isolated directory and runs {@code java -jar} there,
 * requiring exit 0, exact stdout {@code Hello JVM!} (11 bytes) and
 * {@code Hello Pure Haskell JVM!} (24 bytes) respectively, and empty
 * stderr.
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

  private static Object instantiateFull(
      ClassLoader loader, String binaryName, int infosLen, int staticsLen, int consLen)
      throws Throwable {
    Class<?> cls = Class.forName(binaryName, true, loader);
    Constructor<?> ctor =
        cls.getConstructor(Info[].class, Object[].class, Info[].class);
    return ctor.newInstance(new Info[infosLen], new Object[staticsLen], new Info[consLen]);
  }

  private static byte[] jarEntryBytes(JarFile jarFile, String name) throws Throwable {
    JarEntry entry = jarFile.getJarEntry(name);
    require(entry != null, "jar is missing " + name);
    try (var in = jarFile.getInputStream(entry)) {
      return in.readAllBytes();
    }
  }

  private static byte[] jarClassBytes(JarFile jarFile, String name) throws Throwable {
    byte[] bytes = jarEntryBytes(jarFile, name);
    require(bytes.length > 500, name + " is suspiciously small: " + bytes.length);
    return bytes;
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

  private static void checkHelloPureJar(Path dir) throws Throwable {
    Path jar = dir.resolve("HelloPure.jar");
    require(Files.isRegularFile(jar), "missing hello pure jar: " + jar);
    try (JarFile jarFile = new JarFile(jar.toFile(), true)) {
      String mainClass =
          jarFile.getManifest().getMainAttributes().getValue("Main-Class");
      require("ghcjvm.rts.JarMain".equals(mainClass),
          "hello pure Main-Class is " + mainClass);
      byte[] main = jarClassBytes(jarFile, "hs/main/Main.class");
      verify("hs/main/Main", main);
      byte[] linkBytes = jarEntryBytes(jarFile, "hs/main/Main.link.json");
      require(linkBytes.length > 500, "link manifest is suspiciously small");
      Map<String, Object> link =
          Json.obj(Json.parse(linkBytes, Json.MAX_MANIFEST_DEPTH), "hs/main/Main.link.json");
      require("ghc-jvm-link".equals(link.get("format")), "link format is " + link.get("format"));
      require(Integer.valueOf(2).equals(link.get("version")),
          "link version is " + link.get("version"));
      require("Main".equals(link.get("module")), "link module is " + link.get("module"));
      require("hs/main/Main".equals(link.get("class")), "link class is " + link.get("class"));
      byte[] entryBytes = jarEntryBytes(jarFile, "META-INF/ghcjvm/entry.json");
      Map<String, Object> record =
          Json.obj(Json.parse(entryBytes, Json.MAX_MANIFEST_DEPTH), "entry.json");
      require("Main".equals(record.get("declaring_module")),
          "entry declaring_module is " + record.get("declaring_module"));
      require(Boolean.TRUE.equals(record.get("io")), "entry io is " + record.get("io"));
      require(Integer.valueOf(1).equals(record.get("schema")),
          "entry schema is " + record.get("schema"));
      Map<String, Object> entry = Json.obj(record.get("entry"), "entry");
      require("binding".equals(entry.get("entity")), "entry entity is " + entry.get("entity"));
      require("main".equals(entry.get("unit")), "entry unit is " + entry.get("unit"));
      require(":Main".equals(entry.get("module")), "entry module is " + entry.get("module"));
      require("main".equals(entry.get("name")), "entry name is " + entry.get("name"));
      require("v".equals(entry.get("ns")), "entry ns is " + entry.get("ns"));
    }
    try (URLClassLoader loader =
        new URLClassLoader(new URL[] {jar.toUri().toURL()},
            NativeClassFileWriterJvmCheck.class.getClassLoader())) {
      Object code = instantiateFull(loader, "hs.main.Main", 3, 4, 0);
      Method info = code.getClass().getMethod("info", int.class);
      String[] names = {"Main.main2", "Main.main1", "Main.main", "Main.main4", ":Main.main"};
      int[] kinds = {Abi.THUNK, Abi.FUNCTION, Abi.FUNCTION, Abi.FUNCTION, Abi.FUNCTION};
      for (int i = 0; i < 5; i++) {
        Info at = (Info) info.invoke(code, i);
        require(names[i].equals(at.name), "info(" + i + ") name is " + at.name);
        require(at.kind == kinds[i], "info(" + i + ") kind is " + at.kind);
      }
      Field staticsField = code.getClass().getDeclaredField("statics");
      staticsField.setAccessible(true);
      Object[] statics = (Object[]) staticsField.get(code);
      require(statics.length == 4, "statics length is " + statics.length);
      require(statics[2] instanceof Thunk, "statics[2] is not a Thunk");
      require(CafRegistry.RUNTIME.get(
          "Main.{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"main2\",\"ns\":\"v\",\"unit\":\"main\"}")
          == statics[2], "Main.main2 is not registered to statics[2]");
    }
    System.out.println(
        "ok hello pure verify over Main-Class, class, info names and kinds, CAF slot, and manifests");
  }

  private static void checkPureMultiModuleJar(Path dir) throws Throwable {
    Path jar = dir.resolve("PureMultiModule.jar");
    require(Files.isRegularFile(jar), "missing pure multi-module jar: " + jar);
    try (JarFile jarFile = new JarFile(jar.toFile(), true)) {
      byte[] helper = jarClassBytes(jarFile, "hs/main/PureHelper.class");
      byte[] main = jarClassBytes(jarFile, "hs/main/PureMain.class");
      verify("hs/main/PureHelper", helper);
      verify("hs/main/PureMain", main);
    }
    Map<String, byte[]> files = new HashMap<>();
    try (JarFile jarFile = new JarFile(jar.toFile())) {
      var entries = jarFile.entries();
      while (entries.hasMoreElements()) {
        JarEntry entry = entries.nextElement();
        if (!entry.isDirectory()) {
          try (var in = jarFile.getInputStream(entry)) {
            files.put(entry.getName(), in.readAllBytes());
          }
        }
      }
    }
    require(files.containsKey("hs/main/PureHelper.class"), "jar is missing PureHelper.class");
    require(files.containsKey("hs/main/PureHelper.link.json"), "jar is missing PureHelper.link.json");
    require(files.containsKey("hs/main/PureMain.class"), "jar is missing PureMain.class");
    require(files.containsKey("hs/main/PureMain.link.json"), "jar is missing PureMain.link.json");
    Linker linker = new Linker(files);
    Info entry = linker.link("PureMain", "entry", 1, List.of("int"), List.of("int"));
    require(entry != null && entry.kind == Abi.FUNCTION, "linked entry is not a FUNCTION");
    long[][] rows = {
      {0L, 26L},
      {7L, 61L},
      {-3L, 11L},
      {100L, 526L},
    };
    for (long[] row : rows) {
      Fiber fiber = new Fiber(1000, 1000, true);
      require(fiber.reserve(0, 1), "cannot reserve STOP: " + fiber.faultMessage());
      fiber.pushInfo(Stop.frame(1, 0));
      fiber.w[0] = row[0];
      fiber.next = entry;
      int status = Dispatcher.run(fiber);
      require(status == Abi.DONE, "dispatch status " + status + ": " + fiber.faultMessage());
      require(fiber.w[0] == row[1],
          "pure entry mismatch at " + row[0] + ": expected=" + row[1] + " actual=" + fiber.w[0]);
    }
    System.out.println(
        "ok pure multi-module Linker plus Dispatcher execution over four Int# rows");
  }

  /**
   * Step 7-8 standalone leg: copy ONLY {@code HelloStandalonePure.jar}
   * into a fresh isolated directory (no {@code .build/jvm/rts} or other
   * jars on any classpath) and run {@code java -jar} there. The jar
   * must be self-contained: exit 0, exact stdout {@code "Hello JVM!\n"}
   * (11 bytes), empty stderr.
   */
  private static void verifyStandalonePureExecutableJar(Path dir) throws Throwable {
    Path jar = dir.resolve("HelloStandalonePure.jar");
    require(Files.isRegularFile(jar), "missing standalone pure jar: " + jar);
    Path isolated = Files.createTempDirectory("ghc-jvm-standalone-pure-verify");
    Path staged = isolated.resolve("HelloStandalonePure.jar");
    Files.copy(jar, staged);
    try (JarFile jarFile = new JarFile(staged.toFile(), true)) {
      require(jarFile.getJarEntry("META-INF/services/java.security.Provider") != null,
          "standalone jar is missing META-INF/services/java.security.Provider");
      var entries = jarFile.entries();
      while (entries.hasMoreElements()) {
        String name = entries.nextElement().getName();
        require(!name.equals("module-info.class") && !name.endsWith("/module-info.class"),
            "standalone jar carries a module descriptor: " + name);
        if (name.endsWith(".class")) {
          require(!name.startsWith("NATIVE/"),
              "standalone .class under NATIVE/: " + name);
          require(!name.startsWith("META-INF/") || name.startsWith("META-INF/versions/"),
              "standalone .class misplaced under META-INF/: " + name);
        }
      }
    }
    String java = ProcessHandle.current().info().command().orElse("java");
    ProcessBuilder builder = new ProcessBuilder(
        java, "--enable-native-access=ALL-UNNAMED", "-jar", staged.toString());
    builder.directory(isolated.toFile());
    Files.write(isolated.resolve("empty-stdin"), new byte[0]);
    builder.redirectInput(isolated.resolve("empty-stdin").toFile());
    Process child = builder.start();
    byte[] out = child.getInputStream().readAllBytes();
    byte[] err = child.getErrorStream().readAllBytes();
    boolean finished = child.waitFor(120, TimeUnit.SECONDS);
    require(finished, "standalone jar did not finish within 120s: " + staged);
    require(child.exitValue() == 0,
        "standalone jar exit " + child.exitValue() + ": " + staged);
    byte[] want = "Hello JVM!\n".getBytes(StandardCharsets.UTF_8);
    require(Arrays.equals(out, want),
        "standalone jar stdout is not exactly Hello JVM! (11B): " + Arrays.toString(out));
    require(err.length == 0,
        "standalone jar stderr is not empty: " + new String(err, StandardCharsets.UTF_8));
    checks++;
    System.out.println("ok standalone pure executable jar runs Hello JVM! (11B, empty stderr)");
  }

  /**
   * Step 9 source-to-JAR leg: copy ONLY the named source-built jar
   * into a fresh isolated directory (no {@code .build} entries on any
   * classpath) and run {@code java -jar} there. The jar must be
   * self-contained: exit 0, exact expected stdout, empty stderr.
   */
  private static void verifySourceBuiltPureExecutableJar(
      Path dir, String jarName, String wantStdout) throws Throwable {
    Path jar = dir.resolve(jarName);
    require(Files.isRegularFile(jar), "missing source-built pure jar: " + jar);
    Path isolated = Files.createTempDirectory("ghc-jvm-source-pure-verify");
    Path staged = isolated.resolve(jarName);
    Files.copy(jar, staged);
    String java = ProcessHandle.current().info().command().orElse("java");
    ProcessBuilder builder = new ProcessBuilder(
        java, "--enable-native-access=ALL-UNNAMED", "-jar", staged.toString());
    builder.directory(isolated.toFile());
    Files.write(isolated.resolve("empty-stdin"), new byte[0]);
    builder.redirectInput(isolated.resolve("empty-stdin").toFile());
    Process child = builder.start();
    byte[] out = child.getInputStream().readAllBytes();
    byte[] err = child.getErrorStream().readAllBytes();
    boolean finished = child.waitFor(120, TimeUnit.SECONDS);
    require(finished, "source-built jar did not finish within 120s: " + staged);
    require(child.exitValue() == 0,
        "source-built jar exit " + child.exitValue() + ": " + staged);
    byte[] want = wantStdout.getBytes(StandardCharsets.UTF_8);
    require(Arrays.equals(out, want),
        "source-built jar stdout mismatch for " + jarName + ": " + Arrays.toString(out));
    require(err.length == 0,
        "source-built jar stderr is not empty: " + new String(err, StandardCharsets.UTF_8));
    checks++;
    System.out.println(
        "ok source-built pure executable " + jarName + " runs (" + want.length + "B, empty stderr)");
  }

  /**
   * Bound-corpus catch-stm leg: verify both classes, pin the worker
   * counts ({@code 48 + 3 = 51} on {@code CatchStmEntry},
   * {@code 42 + 3 = 45} on {@code Main}), then copy ONLY the jar to
   * a fresh isolated directory and run {@code java -jar} there,
   * requiring exit 0, empty stderr and the exact 70-byte stdout.
   */
  private static void verifyCatchStmPureJar(Path dir) throws Throwable {
    Path jar = dir.resolve("CatchStmPure.jar");
    require(Files.isRegularFile(jar), "missing catch-stm pure jar: " + jar);
    try (JarFile jarFile = new JarFile(jar.toFile(), true)) {
      byte[] entry = jarClassBytes(jarFile, "hs/main/CatchStmEntry.class");
      byte[] main = jarClassBytes(jarFile, "hs/main/Main.class");
      Files.createDirectories(dir.resolve("hs/main"));
      Files.write(dir.resolve("hs/main/CatchStmEntry.class"), entry);
      Files.write(dir.resolve("hs/main/Main.class"), main);
      verify("CatchStmPure:CatchStmEntry", entry);
      verify("CatchStmPure:Main", main);
      int entryMethods = ClassFile.of().parse(entry).methods().size();
      int mainMethods = ClassFile.of().parse(main).methods().size();
      require(entryMethods == 48 + 3,
          "CatchStmEntry method count is " + entryMethods + ", want 51");
      require(mainMethods == 42 + 3,
          "CatchStm Main method count is " + mainMethods + ", want 45");
    }
    Path isolated = Files.createTempDirectory("ghc-jvm-catchstm-pure-verify");
    Path staged = isolated.resolve("CatchStmPure.jar");
    Files.copy(jar, staged);
    String java = ProcessHandle.current().info().command().orElse("java");
    ProcessBuilder builder = new ProcessBuilder(
        java, "--enable-native-access=ALL-UNNAMED", "-jar", staged.toString());
    builder.directory(isolated.toFile());
    Files.write(isolated.resolve("empty-stdin"), new byte[0]);
    builder.redirectInput(isolated.resolve("empty-stdin").toFile());
    Process child = builder.start();
    byte[] out = child.getInputStream().readAllBytes();
    byte[] err = child.getErrorStream().readAllBytes();
    boolean finished = child.waitFor(120, TimeUnit.SECONDS);
    require(finished, "catch-stm jar did not finish within 120s: " + staged);
    require(child.exitValue() == 0,
        "catch-stm jar exit " + child.exitValue() + ": " + staged);
    byte[] want =
        "success 707\nhandler-discards 4200\nhandler-writes 4207\nretry-bypass 11\n"
            .getBytes(StandardCharsets.UTF_8);
    require(want.length == 70, "catch-stm want is not 70 bytes: " + want.length);
    require(Arrays.equals(out, want),
        "catch-stm jar stdout mismatch: " + Arrays.toString(out));
    require(err.length == 0,
        "catch-stm jar stderr is not empty: " + new String(err, StandardCharsets.UTF_8));
    checks++;
    System.out.println("ok catch-stm pure executable runs the four rows (70B, empty stderr)");
  }

  /**
   * Bound-corpus parked leg: verify {@code hs/main/Main.class},
   * pin the worker count ({@code 24 + 3 = 27}), then copy ONLY the
   * jar to a fresh isolated directory and run it with the live
   * {@code DATA-before-EOF} protocol: hold stdin open, wait for the
   * exact 10-byte {@code "Main: RDY\n"} readiness line on stderr,
   * assert the child is still alive with 0 stdout bytes at
   * {@code RDY}, write {@code "ping\n"} without closing stdin, read
   * {@code "wakeup:ok\n"} and wait for exit 0 within 60s before
   * closing stdin, then assert stderr is only {@code "Main: RDY\n"}.
   */
  private static void verifyParkedPureJar(Path dir) throws Throwable {
    Path jar = dir.resolve("ParkedPure.jar");
    require(Files.isRegularFile(jar), "missing parked pure jar: " + jar);
    try (JarFile jarFile = new JarFile(jar.toFile(), true)) {
      byte[] main = jarClassBytes(jarFile, "hs/main/Main.class");
      Files.createDirectories(dir.resolve("hs/main"));
      Files.write(dir.resolve("hs/main/Main.class"), main);
      verify("ParkedPure:Main", main);
      int mainMethods = ClassFile.of().parse(main).methods().size();
      require(mainMethods == 24 + 3,
          "Parked Main method count is " + mainMethods + ", want 27");
    }
    Path isolated = Files.createTempDirectory("ghc-jvm-parked-pure-verify");
    Path staged = isolated.resolve("Main.jar");
    Files.copy(jar, staged);
    String java = ProcessHandle.current().info().command().orElse("java");
    ProcessBuilder builder = new ProcessBuilder(
        java, "--enable-native-access=ALL-UNNAMED", "-jar", staged.toString());
    builder.directory(isolated.toFile());
    Process child = builder.start();
    OutputStream stdin = child.getOutputStream();
    InputStream stdout = child.getInputStream();
    InputStream stderr = child.getErrorStream();
    byte[] wantRdy = "Main: RDY\n".getBytes(StandardCharsets.UTF_8);
    require(wantRdy.length == 10, "RDY want is not 10 bytes");
    byte[] wantWakeup = "wakeup:ok\n".getBytes(StandardCharsets.UTF_8);
    require(wantWakeup.length == 10, "wakeup want is not 10 bytes");
    byte[] rdy = readUntil(stdout, stderr, false, wantRdy, 60000);
    require(Arrays.equals(rdy, wantRdy),
        "parked jar RDY mismatch: " + Arrays.toString(rdy));
    require(child.isAlive(), "parked jar exited before RDY");
    require(stdout.available() == 0, "parked jar stdout is not empty at RDY");
    byte[] ping = "ping\n".getBytes(StandardCharsets.UTF_8);
    require(ping.length == 5, "ping is not 5 bytes");
    stdin.write(ping);
    stdin.flush();
    byte[] wakeup = readUntil(stdout, stderr, true, wantWakeup, 60000);
    require(Arrays.equals(wakeup, wantWakeup),
        "parked jar wakeup mismatch: " + Arrays.toString(wakeup));
    boolean finished = child.waitFor(60, TimeUnit.SECONDS);
    require(finished, "parked jar did not finish within 60s: " + staged);
    require(child.exitValue() == 0,
        "parked jar exit " + child.exitValue() + ": " + staged);
    stdin.close();
    byte[] errRest = stderr.readAllBytes();
    byte[] outRest = stdout.readAllBytes();
    require(errRest.length == 0,
        "parked jar stderr has trailing bytes: " + Arrays.toString(errRest));
    require(outRest.length == 0,
        "parked jar stdout has trailing bytes: " + Arrays.toString(outRest));
    checks++;
    System.out.println("ok parked pure executable runs the RDY/wakeup protocol (10B/10B)");
  }

  private static byte[] readUntil(
      InputStream stdout, InputStream stderr, boolean wantStdout, byte[] want, long timeoutMs)
      throws Throwable {
    long deadline = System.currentTimeMillis() + timeoutMs;
    byte[] buf = new byte[0];
    while (System.currentTimeMillis() < deadline) {
      InputStream in = wantStdout ? stdout : stderr;
      int avail = in.available();
      if (avail > 0) {
        byte[] chunk = in.readNBytes(avail);
        byte[] next = Arrays.copyOf(buf, buf.length + chunk.length);
        System.arraycopy(chunk, 0, next, buf.length, chunk.length);
        buf = next;
        if (buf.length >= want.length) {
          byte[] head = Arrays.copyOf(buf, want.length);
          if (Arrays.equals(head, want)) {
            require(buf.length == want.length,
                "parked jar produced trailing bytes early: " + Arrays.toString(buf));
            return head;
          }
          throw new AssertionError(
              "NativeClassFileWriterJvmCheck failed: parked jar bytes mismatch: "
                  + Arrays.toString(buf));
        }
      }
      if (!wantStdout && stdout.available() > 0) {
        throw new AssertionError(
            "NativeClassFileWriterJvmCheck failed: parked jar stdout is not empty before RDY");
      }
      Thread.sleep(10);
    }
    throw new AssertionError(
        "NativeClassFileWriterJvmCheck failed: parked jar timed out waiting for "
            + new String(want, StandardCharsets.UTF_8));
  }

  /**
   * Bound-corpus cgrun001 leg: verify the compiled {@code hs/main/Main}
   * class of {@code Cgrun001Pure.jar} (built by the CLI with {@code
   * -O0}), then copy ONLY the jar to a fresh isolated directory and
   * run {@code java -jar} there, requiring exit 0, empty stderr and
   * the exact 4-byte stdout {@code "-42\n"}.
   */
  private static void verifyCgrun001PureJar(Path dir) throws Throwable {
    Path jar = dir.resolve("Cgrun001Pure.jar");
    require(Files.isRegularFile(jar), "missing cgrun001 pure jar: " + jar);
    try (JarFile jarFile = new JarFile(jar.toFile(), true)) {
      // The single user class this leg compiled (the boot classes under
      // hs/ghc-internal/ are pinned dependencies, not verifier inputs:
      // their hyphenated path segments are not resolvable binary names,
      // and the other pure legs likewise verify the hs/main/ classes
      // they compiled).
      byte[] main = jarClassBytes(jarFile, "hs/main/Main.class");
      verify("Cgrun001Pure:hs/main/Main", main);
    }
    Path isolated = Files.createTempDirectory("ghc-jvm-cgrun001-pure-verify");
    Path staged = isolated.resolve("Cgrun001Pure.jar");
    Files.copy(jar, staged);
    String java = ProcessHandle.current().info().command().orElse("java");
    ProcessBuilder builder = new ProcessBuilder(
        java, "--enable-native-access=ALL-UNNAMED", "-jar", staged.toString());
    builder.directory(isolated.toFile());
    Files.write(isolated.resolve("empty-stdin"), new byte[0]);
    builder.redirectInput(isolated.resolve("empty-stdin").toFile());
    Process child = builder.start();
    byte[] out = child.getInputStream().readAllBytes();
    byte[] err = child.getErrorStream().readAllBytes();
    boolean finished = child.waitFor(120, TimeUnit.SECONDS);
    require(finished, "cgrun001 jar did not finish within 120s: " + staged);
    require(child.exitValue() == 0,
        "cgrun001 jar exit " + child.exitValue() + ": " + staged);
    byte[] want = "-42\n".getBytes(StandardCharsets.UTF_8);
    require(want.length == 4, "cgrun001 want is not 4 bytes: " + want.length);
    require(Arrays.equals(out, want),
        "cgrun001 jar stdout mismatch: " + Arrays.toString(out));
    require(err.length == 0,
        "cgrun001 jar stderr is not empty: " + new String(err, StandardCharsets.UTF_8));
    checks++;
    System.out.println("ok cgrun001 pure executable runs -42 (4B, empty stderr)");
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
    checkHelloPureJar(dir);
    checkPureMultiModuleJar(dir);
    verifyStandalonePureExecutableJar(dir);
    verifySourceBuiltPureExecutableJar(dir, "HelloFromSourcePure.jar", "Hello JVM!\n");
    verifySourceBuiltPureExecutableJar(dir, "HelloChangedFromSourcePure.jar", "Hello Pure Haskell JVM!\n");
    verifySourceBuiltPureExecutableJar(dir, "HelloCliPure.jar", "Hello JVM!\n");
    verifySourceBuiltPureExecutableJar(dir, "HelloChangedCliPure.jar", "Hello Pure Haskell JVM!\n");
    verifySourceBuiltPureExecutableJar(dir, "HelloPrunedPure.jar", "Hello JVM!\n");
    verifyCatchStmPureJar(dir);
    verifyParkedPureJar(dir);
    verifyCgrun001PureJar(dir);
    System.out.println(
        "NativeClassFileWriterJvmCheck: JVM verify-and-execute passed (" + checks + " checks)");
  }
}
