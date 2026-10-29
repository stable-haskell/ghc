// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Loader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.HexFormat;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.zip.ZipFile;

/**
 * Exercises the production envelope builder and RTS Loader on pinned original
 * T7689 producer output. This checks JVM verification and class definition; it
 * does not execute Main or claim the Haskell program's stdout.
 *
 * <p>Run the positive path with the actual native-produced envelope and the
 * committed upstream source:
 * {@code NativeLexicalLoaderExecutionCheck ENVELOPE.json T7689.hs}
 *
 * <p>The optional old-artifact path checks a previously emitted JAR class with
 * the production Loader and requires its direct {@code java/util/Arrays}
 * reference to be rejected:
 * {@code NativeLexicalLoaderExecutionCheck --old-module-jar OLD.jar T7689.hs}
 */
public final class NativeLexicalLoaderExecutionCheck {
  private static final String SOURCE_SHA256 =
      "cc07739aba6202cb797398c249fa5f092c41c456d9b85e98ce06cbc3cfe54c5e";
  private static final String JSTG_SHA256 =
      "947936e97c4be60c90c4cde5bd53b2730753ba39052667ddd962e58f3567bf42";
  private static final String ENTRY_CLASS = "hs/main/Main";
  private static final String MODULE_PREFIX = ENTRY_CLASS;

  private NativeLexicalLoaderExecutionCheck() {}

  public static void main(String[] args) throws Exception {
    if (args.length == 3 && args[0].equals("--old-module-jar")) {
      expectOldModuleRejected(Path.of(args[1]), Path.of(args[2]));
      return;
    }
    if (args.length != 2) {
      throw new IllegalArgumentException(
          "usage: NativeLexicalLoaderExecutionCheck ENVELOPE.json T7689.hs\n"
              + "   or: NativeLexicalLoaderExecutionCheck --old-module-jar OLD.jar T7689.hs");
    }
    Path envelopePath = Path.of(args[0]);
    Path sourcePath = Path.of(args[1]);
    require(Files.isRegularFile(envelopePath), "native envelope is not a regular file");
    require(Files.size(envelopePath) <= 16L * 1024 * 1024,
        "native envelope exceeds 16 MiB check bound");
    byte[] envelopeBytes = Files.readAllBytes(envelopePath);
    byte[] sourceBytes = Files.readAllBytes(sourcePath);
    require(SOURCE_SHA256.equals(sha256(sourceBytes)),
        "pinned T7689 source hash changed");

    Map<String, Object> envelope = ModuleEnvelopeMain.EnvelopeJson.obj(
        ModuleEnvelopeMain.EnvelopeJson.parse(new String(envelopeBytes, StandardCharsets.UTF_8)),
        "envelope");
    require("main".equals(ModuleEnvelopeMain.EnvelopeJson.str(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "unit", "envelope"), "envelope.unit")),
        "producer envelope unit differs");
    require("Main".equals(ModuleEnvelopeMain.EnvelopeJson.str(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "module", "envelope"), "envelope.module")),
        "producer envelope module differs");
    require(ENTRY_CLASS.equals(ModuleEnvelopeMain.EnvelopeJson.str(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "class", "envelope"), "envelope.class")),
        "producer envelope class differs");
    require(SOURCE_SHA256.equals(ModuleEnvelopeMain.EnvelopeJson.str(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "source_sha256", "envelope"),
        "envelope.source_sha256")), "envelope is not bound to pinned T7689 source");
    require(JSTG_SHA256.equals(ModuleEnvelopeMain.EnvelopeJson.str(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "doc_sha256", "envelope"),
        "envelope.doc_sha256")), "envelope is not bound to pinned T7689 JSTG");

    require(ModuleEnvelopeMain.EnvelopeJson.arr(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "methods", "envelope"),
        "envelope.methods").size() == 142,
        "producer method count differs from the pinned capture");
    require(ModuleEnvelopeMain.EnvelopeJson.arr(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "lexical_infos", "envelope"),
        "envelope.lexical_infos").size() == 140,
        "producer lexical-info count differs from the pinned capture");
    require(ModuleEnvelopeMain.EnvelopeJson.arr(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "body_literals", "envelope"),
        "envelope.body_literals").size() == 4,
        "producer body-literal count differs from the pinned capture");
    require(ModuleEnvelopeMain.EnvelopeJson.arr(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "statics", "envelope"),
        "envelope.statics").size() == 33,
        "producer static count differs from the pinned capture");
    require(ModuleEnvelopeMain.EnvelopeJson.num(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "entry_label", "envelope"),
        "envelope.entry_label") == 141,
        "entry label differs from the compiler-recorded label");
    Map<String, Object> entry = ModuleEnvelopeMain.EnvelopeJson.obj(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "entry", "envelope"), "envelope.entry");
    require("Main".equals(ModuleEnvelopeMain.EnvelopeJson.str(
        ModuleEnvelopeMain.EnvelopeJson.req(entry, "declaring_module", "envelope.entry"),
        "envelope.entry.declaring_module")), "entry declaring module differs");
    Map<String, Object> entryId = ModuleEnvelopeMain.EnvelopeJson.obj(
        ModuleEnvelopeMain.EnvelopeJson.req(entry, "id", "envelope.entry"), "envelope.entry.id");
    require("binding".equals(entryId.get("entity"))
            && "main".equals(entryId.get("unit"))
            && ":Main".equals(entryId.get("module"))
            && "main".equals(entryId.get("name"))
            && "v".equals(entryId.get("ns")),
        "entry root differs from the compiler-recorded Main.main identity");

    Map<String, byte[]> built = ModuleEnvelopeMain.buildEntries(envelopeBytes);
    require(built.keySet().equals(Set.of(ENTRY_CLASS + ".class", ENTRY_CLASS + ".link.json",
        ModuleEnvelopeMain.ENTRY_RESOURCE)), "production envelope builder emitted unexpected entries");
    Map<String, byte[]> generatedClasses = new TreeMap<>();
    for (Map.Entry<String, byte[]> resource : built.entrySet()) {
      if (resource.getKey().endsWith(".class")) {
        String internalName = resource.getKey().substring(0, resource.getKey().length() - 6);
        require(generatedClasses.put(internalName, resource.getValue()) == null,
            "production builder emitted a duplicate class resource");
      }
    }
    require(generatedClasses.keySet().equals(Set.of(ENTRY_CLASS)),
        "production builder class map differs from the native module envelope");
    Map<String, byte[]> immutableClassBytes = Map.copyOf(generatedClasses);
    Loader loader = new Loader(immutableClassBytes);
    loader.verify(ENTRY_CLASS, MODULE_PREFIX);
    System.out.println("NativeLexicalLoaderExecutionCheck: production Loader.verify passed");

    Class<?> loaded = loader.load(ENTRY_CLASS, MODULE_PREFIX);
    require("hs.main.Main".equals(loaded.getName()),
        "production Loader defined a class with the wrong binary name");
    require(loaded.getClassLoader() == loader,
        "generated class was not defined by the production Loader instance");
    System.out.println("NativeLexicalLoaderExecutionCheck: production Loader.load passed");
    System.out.println("NativeLexicalLoaderExecutionCheck: class verification/definition passed; guest Main not executed");
  }

  private static void expectOldModuleRejected(Path jarPath, Path sourcePath) throws Exception {
    require(Files.isRegularFile(jarPath), "old module JAR is not a regular file");
    require(Files.size(jarPath) <= 64L * 1024 * 1024,
        "old module JAR exceeds 64 MiB check bound");
    require(SOURCE_SHA256.equals(sha256(Files.readAllBytes(sourcePath))),
        "pinned T7689 source hash changed");
    byte[] classBytes;
    try (ZipFile jar = new ZipFile(jarPath.toFile())) {
      var entry = jar.getEntry(ENTRY_CLASS + ".class");
      require(entry != null && entry.getSize() >= 0 && entry.getSize() <= 16L * 1024 * 1024,
          "old module JAR lacks a bounded Main.class");
      try (var input = jar.getInputStream(entry)) {
        classBytes = input.readAllBytes();
      }
    }
    Loader loader = new Loader(Map.of(ENTRY_CLASS, classBytes));
    try {
      loader.verify(ENTRY_CLASS, MODULE_PREFIX);
    } catch (Loader.Rejected expected) {
      require(expected.getMessage().contains("references java/util/Arrays"),
          "old generated class refused for a different reason: " + expected.getMessage());
      System.out.println("NativeLexicalLoaderExecutionCheck: production Loader rejected old class's direct java/util/Arrays reference");
      return;
    }
    throw new IllegalStateException("old generated class unexpectedly passed production Loader.verify");
  }

  private static String sha256(byte[] bytes) throws Exception {
    return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static void require(boolean ok, String message) {
    if (!ok) {
      throw new IllegalStateException(message);
    }
  }
}
