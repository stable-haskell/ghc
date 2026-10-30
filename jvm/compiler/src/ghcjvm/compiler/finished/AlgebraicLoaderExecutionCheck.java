// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.compiler.finished;

import ghcjvm.rts.Loader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.HexFormat;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;

/** Production envelope builder and Loader probe for the pinned cgrun007 algebraic profile. */
public final class AlgebraicLoaderExecutionCheck {
  private static final String SOURCE_SHA256 =
      "99229ba801a294e7d60b05f07480219f4f7859e57f9ff7bbfd89a2f8a492aeb6";
  private static final String JSTG_SHA256 =
      "6fdc9b819d573cbbddadf614a1ea2a857d746c3db3a91163dd570412c6986c5e";
  private static final String OWNER = "hs/main/Main";
  private AlgebraicLoaderExecutionCheck() {}

  public static void main(String[] args) throws Exception {
    if (args.length != 1) throw new IllegalArgumentException("usage: AlgebraicLoaderExecutionCheck ENVELOPE.json");
    checkSignedStaticWords();
    Path envelopePath = Path.of(args[0]);
    require(Files.isRegularFile(envelopePath), "actual native envelope is not a regular file");
    require(Files.size(envelopePath) <= 16L * 1024 * 1024, "native envelope exceeds 16 MiB");
    require(SOURCE_SHA256.equals(sha256(Files.readAllBytes(
        Path.of("tests/e2e/fixtures/upstream-cgrun007/cgrun007.hs")))),
        "pinned cgrun007 source changed");
    require(JSTG_SHA256.equals(sha256(Files.readAllBytes(
        Path.of("tests/e2e/fixtures/upstream-cgrun007/Main.jstg.json")))),
        "pinned cgrun007 JSTG changed");
    byte[] bytes = Files.readAllBytes(envelopePath);
    Map<String, Object> envelope = ModuleEnvelopeMain.EnvelopeJson.obj(
        ModuleEnvelopeMain.EnvelopeJson.parse(new String(bytes, StandardCharsets.UTF_8)), "envelope");
    require(SOURCE_SHA256.equals(ModuleEnvelopeMain.EnvelopeJson.str(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "source_sha256", "envelope"),
        "envelope.source_sha256")), "envelope source binding differs");
    require(JSTG_SHA256.equals(ModuleEnvelopeMain.EnvelopeJson.str(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "doc_sha256", "envelope"),
        "envelope.doc_sha256")), "envelope JSTG binding differs");
    require(OWNER.equals(ModuleEnvelopeMain.EnvelopeJson.str(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "owner", "envelope"),
        "envelope.owner")), "envelope owner differs");
    require(ModuleEnvelopeMain.EnvelopeJson.arr(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "methods", "envelope"),
        "envelope.methods").size() == 10, "whole cgrun007 module method inventory differs");
    List<AlgebraicInfoContext> contexts = AlgebraicInfoContext.parse(
        ModuleEnvelopeMain.EnvelopeJson.req(envelope, "algebraic_infos", "envelope"));
    FinishedModuleReplay.Binding function = contexts.getFirst().owner();
    int entry = contexts.getFirst().role() instanceof AlgebraicInfoContext.Resume resume
        ? resume.entryLabel() : -1;
    require(contexts.size() == 4 && entry >= 0
        && contexts.stream().allMatch(context -> context.owner().equals(function))
        && contexts.stream().map(AlgebraicInfoContext::label).toList().equals(
            List.of(entry + 1, entry + 2, entry + 3, entry + 4)),
        "envelope algebraic rows differ from the source-projected function case");

    Map<String, byte[]> entries = ModuleEnvelopeMain.buildEntries(bytes);
    require(entries.keySet().equals(Set.of(OWNER + ".class", OWNER + ".link.json",
        ModuleEnvelopeMain.ENTRY_RESOURCE)), "production envelope builder emitted unexpected resources");
    Map<String, byte[]> classes = new TreeMap<>();
    for (Map.Entry<String, byte[]> item : entries.entrySet()) {
      if (item.getKey().endsWith(".class")) {
        String internal = item.getKey().substring(0, item.getKey().length() - 6);
        require(classes.put(internal, item.getValue()) == null, "duplicate generated class resource");
      }
    }
    require(classes.keySet().equals(Set.of(OWNER)), "production builder emitted unexpected classes");
    Loader loader = new Loader(Map.copyOf(classes));
    loader.verify(OWNER, OWNER);
    Class<?> loaded = loader.load(OWNER, OWNER);
    require("hs.main.Main".equals(loaded.getName()) && loaded.getClassLoader() == loader,
        "production Loader did not define the generated Main class");
    System.out.println("PASS production cgrun007 envelope builder and Loader verification/definition; guest Main not run");
  }

  private static void checkSignedStaticWords() {
    for (String word : List.of("0", "1", "-1", "9223372036854775807", "-9223372036854775808")) {
      require(word.equals(ModuleEnvelopeMain.staticWord(word, "word-test")),
          "canonical signed long word was rejected or changed: " + word);
    }
    for (String word : List.of("", "+1", "-0", "00", "-01", "9223372036854775808",
        "-9223372036854775809")) {
      try {
        ModuleEnvelopeMain.staticWord(word, "word-test");
        throw new IllegalStateException("noncanonical/out-of-range static word was accepted: " + word);
      } catch (FinishedModuleReplay.FinishedRefused expected) {
        // Expected: only canonical signed decimal long bit patterns are representable.
      }
    }
  }

  private static String sha256(byte[] bytes) throws Exception {
    return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
  }

  private static void require(boolean condition, String message) {
    if (!condition) throw new IllegalStateException(message);
  }
}
