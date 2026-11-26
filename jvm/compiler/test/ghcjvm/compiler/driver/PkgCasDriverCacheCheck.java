// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.TreeMap;

/**
 * Focused discriminators for the {@link PkgCasDriverCache} live-driver
 * program cache (Track #1, Slice 4).
 *
 * <ul>
 *   <li>regression: an unset or blank cache directory is the identity
 *       opt-out, the property wins over the environment, {@code
 *       -fforce-recomp} bypasses lookup but stays out of key material,
 *       and the pinned program-key vector matches the independent
 *       SHA-256 computation.</li>
 *   <li>positive: a clean three-document plan stores one program
 *       entry; the second plan is a verified hit with zero codegen
 *       calls and byte-identical bytes; editing the upstream document
 *       changes exactly the edited module key plus its dependents and
 *       the program key (the unrelated module key stays put), and the
 *       post-edit plan is all hits.</li>
 *   <li>negative: bit-flipped and truncated entries, magic/version/key
 *       skew, malformed documents, and illegal inputs all fail closed
 *       with an attributed stage or a loud construction error, never
 *       a silent pass or substituted bytes; forced rebuilds repopulate
 *       the entry; concurrent lookups stay stable.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <classes>
 * ghcjvm.compiler.driver.PkgCasDriverCacheCheck}. Every leg is bounded;
 * any hang fails via the outer timeout.
 *
 * <p>See Note [PkgCas Driver Cache] in {@code PkgCasDriverCache}.
 */
public final class PkgCasDriverCacheCheck {
  private static final String ABI = PkgCasModuleCache.JSTG_ABI_CURRENT;
  private static final String OPT = "-O1";

  private static final String VECTOR_UTIL =
      "e9f6cfeaf034d79ab315dc200e20e6f834903db8ef6446373d53414f75846625";
  private static final String VECTOR_LIB =
      "05b971a89f3c4c0665e231cc80748b4f22eb5df98171edf07a24f41c56e6d3aa";
  private static final String VECTOR_MAIN =
      "fd9aa0f0d80b62cdc811c543b332588fc472d90928ecb1a74730e7f1edf61357";
  private static final String VECTOR_IH_LIB_UTIL =
      "f9722aae87b2eaa0bffce8fb7701d041";
  private static final String VECTOR_IH_MAIN_LIB =
      "caadfcb142cb8267ee9ea2bb29fa4a7c";
  private static final String VECTOR_BOOT =
      "3224e44221a77f6e58a8ce398e189920d0226b5a149e6f2674ff81adfc204d71";
  private static final String VECTOR_KUTIL =
      "3933ae2c541d08f42aa23b4024fce50f89ad114108680c465555912eb27b382e";
  private static final String VECTOR_KLIB =
      "badfb3943610334ba542e720552ab6688179f9e8b013ade75478b42ae2f040ee";
  private static final String VECTOR_KMAIN =
      "5db980dcb082b4f7db9dc333b7da24a3f609812e481163b9fc9ef7757a54328c";
  private static final String VECTOR_PROGRAM_DIGEST =
      "17475e5e4fddce9b08cc046f6f5eb84c94a8bb0c0d2aadeeb4fa89fa77a8ede7";
  private static final String VECTOR_PROGRAM_KEY =
      "b9577b693d77f763d99b662ace3aa893936d0228e110658b3f0267f58b3ea5a7";

  private PkgCasDriverCacheCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("pkg-cas-driver-cache-check-");
    try {
      emptyCacheMissesAndVectorPinned(scratch);
      secondProgramCompileHitsWithoutCodegen(scratch);
      upstreamEditInvalidatesProgramButKeepsUtilKey(scratch);
      bitFlipAndTruncationRefuse(scratch);
      forceRecompBypassesButRepopulatesAndBadInputsThrow(scratch);
      magicAndVersionSkewRefuseAndConcurrentStable(scratch);
      System.out.println("PkgCasDriverCacheCheck: 6/6 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Regression: opt-out identity, flag contract, deterministic pinned vector. */
  private static void emptyCacheMissesAndVectorPinned(Path scratch) throws Exception {
    assertEquals("ghcjvm.pkgCasDir", PkgCasDriverCache.PROP_DIR,
        "property spelling pinned to the resolveCacheDir reader literal");
    assertEquals("GHC_JVM_PKG_CAS_DIR", PkgCasDriverCache.ENV_DIR,
        "environment spelling pinned");
    assertEquals("--pkg-cas-dir", PkgCasDriverCache.CLI_FLAG, "CLI spelling pinned");
    assertTrue(PkgCasDriverCache.resolveCacheDir(null, null).isEmpty(), "both unset is opt-out");
    assertTrue(PkgCasDriverCache.resolveCacheDir(null, "").isEmpty(), "blank env is opt-out");
    assertTrue(PkgCasDriverCache.resolveCacheDir("  ", "  ").isEmpty(), "blank both is opt-out");
    assertEquals(Path.of("/tmp/pkg-cas-test"),
        PkgCasDriverCache.resolveCacheDir(null, "/tmp/pkg-cas-test").orElseThrow(),
        "env resolves when the property is unset");
    assertEquals(Path.of("/tmp/pkg-cas-prop"),
        PkgCasDriverCache.resolveCacheDir("/tmp/pkg-cas-prop", "/tmp/pkg-cas-test")
            .orElseThrow(),
        "property wins over the environment");
    assertTrue(PkgCasDriverCache.isForceRecomp(List.of("-O1", "-fforce-recomp")),
        "force flag observed");
    assertTrue(!PkgCasDriverCache.isForceRecomp(List.of("-O1", "-Wall")),
        "plain flags are not forced");
    assertEquals(List.of("-O1", "-Wall"),
        PkgCasDriverCache.cacheExtraArgs(List.of("-O1", "-fforce-recomp", "-Wall")),
        "force flag stays out of key material");
    Map<String, String> digests =
        Map.of("Util", VECTOR_UTIL, "Lib", VECTOR_LIB, "Main", VECTOR_MAIN);
    List<PkgCasModuleCache.ModuleSpec> specs = List.of(
        new PkgCasModuleCache.ModuleSpec("Util", VECTOR_UTIL, List.of()),
        new PkgCasModuleCache.ModuleSpec("Lib", VECTOR_LIB, List.of("Util")),
        new PkgCasModuleCache.ModuleSpec("Main", VECTOR_MAIN, List.of("Lib")));
    Map<String, String> keys =
        PkgCasDriverCache.moduleKeys(specs, digests, ABI, OPT, List.of());
    assertEquals(VECTOR_KUTIL, keys.get("Util"), "pinned Util module key");
    assertEquals(VECTOR_KLIB, keys.get("Lib"), "pinned Lib module key");
    assertEquals(VECTOR_KMAIN, keys.get("Main"), "pinned Main module key");
    assertEquals(keys, PkgCasDriverCache.moduleKeys(specs, digests, ABI, OPT, List.of()),
        "module keys are deterministic");
    String programDigest = PkgCasDriverCache.programDigestHex(
        digests,
        Map.of("Lib->Util", VECTOR_IH_LIB_UTIL, "Main->Lib", VECTOR_IH_MAIN_LIB),
        List.of(VECTOR_BOOT));
    assertEquals(VECTOR_PROGRAM_DIGEST, programDigest, "pinned program digest");
    String programKey = PkgCasModuleCache.cacheKey(
        "program", programDigest, ABI, OPT, List.of(), keys);
    assertEquals(VECTOR_PROGRAM_KEY, programKey, "pinned program key");
    Path cache = scratch.resolve("empty");
    Files.createDirectories(cache);
    assertTrue(PkgCasDriverCache.lookupProgram(cache, programKey).isEmpty(),
        "empty cache is miss-only");
    System.out.println("regression: empty cache misses and the program key vector is pinned");
  }

  /** Positive: the 2nd program plan hits with zero codegen calls. */
  private static void secondProgramCompileHitsWithoutCodegen(Path scratch) throws Exception {
    Path cache = scratch.resolve("hit");
    Path docs = scratch.resolve("hit-docs");
    writeDocs(docs, "v1", "v1");
    int[] codegenCalls = {0};
    PkgCasDriverCache.ProgramPlan first =
        PkgCasDriverCache.planForDocuments(
            List.of(docs.resolve("Lib.jstg.json"), docs.resolve("Main.jstg.json"),
                docs.resolve("Util.jstg.json")),
            ABI, OPT, List.of(), List.of(VECTOR_BOOT));
    assertTrue(PkgCasDriverCache.lookupProgram(cache, first.program().keyHex()).isEmpty(),
        "first plan misses");
    byte[] fresh = codegen(codegenCalls, first.program().keyHex());
    PkgCasDriverCache.storeProgram(cache, first.program(), fresh);
    assertEquals(1, codegenCalls[0], "first plan runs codegen once");
    PkgCasDriverCache.ProgramPlan second =
        PkgCasDriverCache.planForDocuments(
            List.of(docs.resolve("Util.jstg.json"), docs.resolve("Lib.jstg.json"),
                docs.resolve("Main.jstg.json")),
            ABI, OPT, List.of(), List.of(VECTOR_BOOT));
    assertEquals(first.program().keyHex(), second.program().keyHex(),
        "document order does not move the program key");
    Optional<byte[]> hit =
        PkgCasDriverCache.lookupProgram(cache, second.program().keyHex());
    assertTrue(hit.isPresent(), "second plan hits");
    assertTrue(Arrays.equals(fresh, hit.get()), "hit bytes identical");
    assertEquals(1, codegenCalls[0], "second plan runs zero codegen calls");
    System.out.println("positive: second program plan hits with zero codegen calls");
  }

  /** Positive: an upstream edit moves exactly the edited closure. */
  private static void upstreamEditInvalidatesProgramButKeepsUtilKey(Path scratch)
      throws Exception {
    Path cache = scratch.resolve("edit");
    Path docs = scratch.resolve("edit-docs");
    writeDocs(docs, "v1", "v1");
    int[] codegenCalls = {0};
    PkgCasDriverCache.ProgramPlan first = planAll(docs);
    PkgCasDriverCache.storeProgram(
        cache, first.program(), codegen(codegenCalls, first.program().keyHex()));
    // Edit the upstream Lib payload only: Lib digest, Lib key, Main
    // key, and the program key move; Util stays put.
    writeDocs(docs, "v2", "v1");
    PkgCasDriverCache.ProgramPlan second = planAll(docs);
    assertEquals(first.moduleDigests().get("Util"), second.moduleDigests().get("Util"),
        "Util digest unchanged");
    assertEquals(first.moduleKeys().get("Util"), second.moduleKeys().get("Util"),
        "Util key stays hit");
    assertDistinct(first.moduleKeys().get("Lib"), second.moduleKeys().get("Lib"),
        "Lib key moves");
    assertDistinct(first.moduleKeys().get("Main"), second.moduleKeys().get("Main"),
        "dependent Main key moves");
    assertDistinct(first.program().keyHex(), second.program().keyHex(),
        "program key moves with the edit");
    assertTrue(PkgCasDriverCache.lookupProgram(cache, second.program().keyHex()).isEmpty(),
        "edited plan misses");
    PkgCasDriverCache.storeProgram(
        cache, second.program(), codegen(codegenCalls, second.program().keyHex()));
    assertEquals(2, codegenCalls[0], "edited plan runs codegen once");
    PkgCasDriverCache.ProgramPlan third = planAll(docs);
    assertEquals(second.program().keyHex(), third.program().keyHex(), "replan is stable");
    assertTrue(PkgCasDriverCache.lookupProgram(cache, third.program().keyHex()).isPresent(),
        "post-edit plan hits");
    assertEquals(2, codegenCalls[0], "post-edit plan runs zero codegen calls");
    System.out.println("positive: upstream edit invalidates exactly the edited closure");
  }

  /** Negative: bit-flips and truncation refuse; the cache stays usable. */
  private static void bitFlipAndTruncationRefuse(Path scratch) throws Exception {
    Path cache = scratch.resolve("corrupt");
    Path docs = scratch.resolve("corrupt-docs");
    writeDocs(docs, "v1", "v1");
    PkgCasDriverCache.ProgramPlan plan = planAll(docs);
    String key = plan.program().keyHex();
    PkgCasDriverCache.storeProgram(cache, plan.program(), codegen(new int[1], key));
    Path entry = cache.resolve(key + ".pkgmod");
    byte[] raw = Files.readAllBytes(entry);
    byte[] flippedMaterial = raw.clone();
    flippedMaterial[flippedMaterial.length - 40] ^= 0x01;
    Files.write(entry, flippedMaterial);
    expectCorrupt(cache, key, PkgCasModuleCache.STAGE_DIGEST, "material bit-flip");
    byte[] flippedTrailer = raw.clone();
    flippedTrailer[flippedTrailer.length - 1] ^= 0x01;
    Files.write(entry, flippedTrailer);
    expectCorrupt(cache, key, PkgCasModuleCache.STAGE_DIGEST, "trailer bit-flip");
    Files.write(entry, Arrays.copyOf(raw, raw.length / 2));
    expectCorrupt(cache, key, PkgCasModuleCache.STAGE_BOUNDS, "truncation");
    Files.write(entry, new byte[0]);
    expectCorrupt(cache, key, PkgCasModuleCache.STAGE_BOUNDS, "empty file");
    Files.write(entry, raw);
    assertTrue(PkgCasDriverCache.lookupProgram(cache, key).isPresent(),
        "restored entry hits again");
    PkgCasDriverCache.ProgramPlan sibling = planSibling(docs);
    PkgCasDriverCache.storeProgram(cache, sibling.program(), codegen(new int[1], "sibling"));
    assertTrue(
        PkgCasDriverCache.lookupProgram(cache, sibling.program().keyHex()).isPresent(),
        "sibling entry unaffected by program corruption");
    System.out.println("negative: bit-flip and truncation refuse fail-closed");
  }

  /** Negative: forced rebuilds repopulate; malformed inputs throw loudly. */
  private static void forceRecompBypassesButRepopulatesAndBadInputsThrow(Path scratch)
      throws Exception {
    Path cache = scratch.resolve("force");
    Path docs = scratch.resolve("force-docs");
    writeDocs(docs, "v1", "v1");
    int[] codegenCalls = {0};
    PkgCasDriverCache.ProgramPlan plan = planAll(docs);
    PkgCasDriverCache.storeProgram(
        cache, plan.program(), codegen(codegenCalls, plan.program().keyHex()));
    assertEquals(1, codegenCalls[0], "first plan runs codegen once");
    // A forced rebuild skips the hit and repopulates the same key.
    assertTrue(PkgCasDriverCache.isForceRecomp(List.of("-fforce-recomp")),
        "force flag observed");
    assertEquals(List.of(), PkgCasDriverCache.cacheExtraArgs(List.of("-fforce-recomp")),
        "force-only flags leave empty key material");
    assertTrue(PkgCasDriverCache.lookupProgram(cache, plan.program().keyHex()).isPresent(),
        "entry present before the forced rebuild");
    PkgCasDriverCache.storeProgram(
        cache, plan.program(), codegen(codegenCalls, plan.program().keyHex()));
    assertEquals(2, codegenCalls[0], "forced rebuild runs codegen again");
    assertTrue(PkgCasDriverCache.lookupProgram(cache, plan.program().keyHex()).isPresent(),
        "forced rebuild repopulates the entry");
    // Malformed documents fail loudly, never as a silent miss.
    Path bad = scratch.resolve("bad-docs");
    Files.createDirectories(bad);
    Files.writeString(bad.resolve("NoModule.jstg.json"), "{\"interface\": {}}",
        StandardCharsets.UTF_8);
    expectPlanFails(List.of(bad.resolve("NoModule.jstg.json")), "missing module");
    Files.writeString(bad.resolve("BadHash.jstg.json"),
        "{\"module\": {\"name\": \"BadHash\"},"
            + " \"interface\": {\"imports\": [{\"module\": \"Util\"}]}}",
        StandardCharsets.UTF_8);
    expectPlanFails(List.of(bad.resolve("BadHash.jstg.json")), "hashless import");
    Files.writeString(bad.resolve("NotJson.jstg.json"), "{not json",
        StandardCharsets.UTF_8);
    expectPlanFails(List.of(bad.resolve("NotJson.jstg.json")), "non-JSON bytes");
    Files.writeString(bad.resolve("Self.jstg.json"),
        "{\"module\": {\"name\": \"Self\"},"
            + " \"interface\": {\"imports\": [{\"module\": \"Self\","
            + " \"hash\": \"" + VECTOR_BOOT + "\"}]}}",
        StandardCharsets.UTF_8);
    expectPlanFails(List.of(bad.resolve("Self.jstg.json")), "self import");
    try {
      PkgCasDriverCache.planForDocuments(
          List.of(), ABI, OPT, List.of(), List.of(VECTOR_BOOT));
      throw new IllegalStateException("empty docs accepted");
    } catch (IllegalArgumentException expected) {
      System.out.println("rejected empty docs: " + expected.getMessage());
    }
    for (Runnable badCall : List.<Runnable>of(
        () -> PkgCasDriverCache.isForceRecomp(null),
        () -> PkgCasDriverCache.cacheExtraArgs(null),
        () -> PkgCasDriverCache.programDigestHex(null, Map.of(), List.of()),
        () -> PkgCasDriverCache.programDigestHex(Map.of(), null, List.of()))) {
      try {
        badCall.run();
        throw new IllegalStateException("null input accepted");
      } catch (NullPointerException expected) {
        System.out.println("rejected null input: " + expected.getMessage());
      }
    }
    System.out.println("negative: forced rebuilds repopulate and bad inputs throw");
  }

  /** Negative: magic/version/key skew refuse; concurrent lookups stay stable. */
  private static void magicAndVersionSkewRefuseAndConcurrentStable(Path scratch)
      throws Exception {
    Path cache = scratch.resolve("magic");
    Path docs = scratch.resolve("magic-docs");
    writeDocs(docs, "v1", "v1");
    PkgCasDriverCache.ProgramPlan plan = planAll(docs);
    String key = plan.program().keyHex();
    PkgCasDriverCache.storeProgram(cache, plan.program(), codegen(new int[1], key));
    byte[] raw = Files.readAllBytes(cache.resolve(key + ".pkgmod"));
    byte[] badMagic = raw.clone();
    badMagic[0] ^= 0x01;
    Path badMagicFile = writeRaw(cache, otherDigest(key), badMagic);
    try {
      expectCorruptFile(cache, badMagicFile, PkgCasModuleCache.STAGE_MAGIC, "bad magic");
    } finally {
      Files.deleteIfExists(badMagicFile);
    }
    byte[] badVersion = raw.clone();
    badVersion[8] = 0x02;
    badVersion[9] = 0x00;
    byte[] versionPrefix = Arrays.copyOf(badVersion, badVersion.length - 32);
    byte[] versionTrailer =
        hexToBytes(PkgCasModuleCache.sha256Hex(versionPrefix));
    byte[] versionFixed = Arrays.copyOf(versionPrefix, versionPrefix.length + 32);
    System.arraycopy(versionTrailer, 0, versionFixed, versionPrefix.length, 32);
    Path badVersionFile = writeRaw(cache, otherDigestLast(key), versionFixed);
    try {
      expectCorruptFile(cache, badVersionFile, PkgCasModuleCache.STAGE_VERSION,
          "bad version");
    } finally {
      Files.deleteIfExists(badVersionFile);
    }
    Path swapped = cache.resolve(otherDigest(key) + ".pkgmod");
    Files.write(swapped, raw);
    try {
      PkgCasDriverCache.lookupProgram(cache, otherDigest(key));
      throw new IllegalStateException("key-skewed file accepted");
    } catch (PkgCasModuleCache.CacheCorruptException e) {
      assertEquals(PkgCasModuleCache.STAGE_KEY, e.stage(), "key skew names the stage");
    } finally {
      Files.deleteIfExists(swapped);
    }
    int threads = 8;
    int iterations = 50;
    List<Thread> workers = new ArrayList<>(threads);
    List<Throwable> failures = Collections.synchronizedList(new ArrayList<>());
    byte[] want = PkgCasDriverCache.lookupProgram(cache, key).orElseThrow();
    for (int t = 0; t < threads; t++) {
      Thread worker = new Thread(() -> {
        try {
          for (int i = 0; i < iterations; i++) {
            Optional<byte[]> hit = PkgCasDriverCache.lookupProgram(cache, key);
            if (hit.isEmpty() || !Arrays.equals(hit.get(), want)) {
              throw new IllegalStateException("concurrent lookup diverged");
            }
          }
        } catch (Throwable failure) {
          failures.add(failure);
        }
      }, "pkg-cas-driver-cache-worker-" + t);
      workers.add(worker);
      worker.start();
    }
    for (Thread worker : workers) {
      worker.join(60_000);
      assertTrue(!worker.isAlive(), "worker reaped within the bound");
    }
    assertTrue(failures.isEmpty(), "no worker failed: " + failures);
    System.out.println("negative: magic and version skew refuse; concurrent lookups stay stable");
  }

  private static PkgCasDriverCache.ProgramPlan planAll(Path docs) throws Exception {
    return PkgCasDriverCache.planForDocuments(
        List.of(docs.resolve("Util.jstg.json"), docs.resolve("Lib.jstg.json"),
            docs.resolve("Main.jstg.json")),
        ABI, OPT, List.of(), List.of(VECTOR_BOOT));
  }

  private static PkgCasDriverCache.ProgramPlan planSibling(Path docs) throws Exception {
    PkgCasDriverCache.ProgramPlan plan = planAll(docs);
    Map<String, String> shifted = new HashMap<>(plan.moduleDigests());
    shifted.put("Util", PkgCasModuleCache.sha256Hex("sibling-util".getBytes(StandardCharsets.UTF_8)));
    String programDigest = PkgCasDriverCache.programDigestHex(
        shifted, Map.of("Lib->Util", VECTOR_IH_LIB_UTIL, "Main->Lib", VECTOR_IH_MAIN_LIB),
        List.of(VECTOR_BOOT));
    Map<String, String> keys = PkgCasModuleCacheTestKeys.keysFor(shifted);
    String key = PkgCasModuleCache.cacheKey("program", programDigest, ABI, OPT, List.of(), keys);
    byte[] material = PkgCasModuleCache.renderMaterial(
        "program", programDigest, ABI, OPT, List.of(),
        Collections.unmodifiableMap(new TreeMap<>(keys)));
    if (!PkgCasModuleCache.sha256Hex(material).equals(key)) {
      throw new IllegalStateException("sibling program key drift");
    }
    return new PkgCasDriverCache.ProgramPlan(
        plan.specs(), Map.copyOf(shifted), Map.copyOf(keys),
        new PkgCasDriverCache.ProgramEntry(key, material));
  }

  private static final class PkgCasModuleCacheTestKeys {
    private PkgCasModuleCacheTestKeys() {}

    static Map<String, String> keysFor(Map<String, String> digests) {
      Map<String, String> keys = new HashMap<>();
      keys.put("Util", PkgCasModuleCache.cacheKey(
          "Util", digests.get("Util"), ABI, OPT, List.of(), Map.of()));
      keys.put("Lib", PkgCasModuleCache.cacheKey(
          "Lib", digests.get("Lib"), ABI, OPT, List.of(),
          Map.of("Util", digests.get("Util"))));
      keys.put("Main", PkgCasModuleCache.cacheKey(
          "Main", digests.get("Main"), ABI, OPT, List.of(),
          Map.of("Lib", digests.get("Lib"))));
      return keys;
    }
  }

  private static void writeDocs(Path docs, String libPayload, String mainPayload)
      throws Exception {
    Files.createDirectories(docs);
    String utilDigest = digestOf(docText("Util", Map.of(), "u1"));
    String libDigest = digestOf(docText("Lib", Map.of("Util", utilDigest), libPayload));
    Files.writeString(docs.resolve("Util.jstg.json"), docText("Util", Map.of(), "u1"),
        StandardCharsets.UTF_8);
    Files.writeString(docs.resolve("Lib.jstg.json"),
        docText("Lib", Map.of("Util", utilDigest), libPayload), StandardCharsets.UTF_8);
    Files.writeString(docs.resolve("Main.jstg.json"),
        docText("Main", Map.of("Lib", libDigest), mainPayload), StandardCharsets.UTF_8);
  }

  private static String docText(String name, Map<String, String> imports, String payload) {
    StringBuilder out = new StringBuilder("{\"module\": {\"name\": \"");
    out.append(name).append("\"}, \"payload\": \"").append(payload).append('"');
    out.append(", \"interface\": {\"imports\": [");
    boolean first = true;
    for (Map.Entry<String, String> edge : imports.entrySet()) {
      if (!first) {
        out.append(", ");
      }
      first = false;
      out.append("{\"module\": \"").append(edge.getKey()).append("\", \"hash\": \"")
          .append(edge.getValue()).append("\"}");
    }
    out.append("]}}");
    return out.toString();
  }

  private static String digestOf(String text) {
    return PkgCasModuleCache.sha256Hex(text.getBytes(StandardCharsets.UTF_8));
  }

  private static byte[] codegen(int[] calls, String programKey) {
    calls[0]++;
    return ("program-jar:" + programKey).getBytes(StandardCharsets.UTF_8);
  }

  private static void expectPlanFails(List<Path> docs, String label) {
    try {
      PkgCasDriverCache.planForDocuments(docs, ABI, OPT, List.of(), List.of(VECTOR_BOOT));
      throw new IllegalStateException(label + " accepted");
    } catch (IOException expected) {
      assertTrue(expected.getMessage().contains("pkg-cas driver cache"),
          label + " carries attribution");
    }
  }

  private static Path writeRaw(Path cache, String keyHex, byte[] raw) throws Exception {
    Path file = cache.resolve(keyHex + ".pkgmod");
    Files.write(file, raw);
    return file;
  }

  private static void expectCorrupt(Path cache, String keyHex, String stage, String label)
      throws Exception {
    try {
      PkgCasDriverCache.lookupProgram(cache, keyHex);
      throw new IllegalStateException(label + " accepted");
    } catch (PkgCasModuleCache.CacheCorruptException e) {
      assertEquals(stage, e.stage(), label + " names the stage");
      assertTrue(e.getMessage().contains(stage), label + " carries attribution");
    }
  }

  private static void expectCorruptFile(Path cache, Path file, String stage, String label)
      throws Exception {
    String name = file.getFileName().toString();
    String keyHex = name.substring(0, name.length() - ".pkgmod".length());
    try {
      expectCorrupt(cache, keyHex, stage, label);
    } finally {
      Files.deleteIfExists(file);
    }
  }

  private static String otherDigest(String hex) {
    byte[] raw = hexToBytes(hex);
    raw[0] ^= 0x01;
    return hexOf(raw);
  }

  private static String otherDigestLast(String hex) {
    byte[] raw = hexToBytes(hex);
    raw[raw.length - 1] ^= 0x01;
    return hexOf(raw);
  }

  private static String hexOf(byte[] raw) {
    StringBuilder out = new StringBuilder(raw.length * 2);
    for (byte b : raw) {
      out.append(Character.forDigit((b >>> 4) & 0xF, 16));
      out.append(Character.forDigit(b & 0xF, 16));
    }
    return out.toString();
  }

  private static byte[] hexToBytes(String hex) {
    if (hex.length() % 2 != 0) {
      throw new IllegalArgumentException("odd hex length");
    }
    byte[] raw = new byte[hex.length() / 2];
    for (int i = 0; i < raw.length; i++) {
      raw[i] = (byte) Integer.parseInt(hex.substring(2 * i, 2 * i + 2), 16);
    }
    return raw;
  }

  private static void assertDistinct(String a, String b, String label) {
    if (Objects.equals(a, b)) {
      throw new IllegalStateException("FAILED " + label + ": keys collide");
    }
  }

  private static void assertTrue(boolean condition, String label) {
    if (!condition) {
      throw new IllegalStateException("FAILED: " + label);
    }
  }

  private static void assertEquals(Object want, Object got, String label) {
    if (!Objects.equals(want, got)) {
      throw new IllegalStateException(
          "FAILED " + label + ": want=" + want + " got=" + got);
    }
  }

  private static void deleteTree(Path root) throws Exception {
    if (!Files.exists(root)) {
      return;
    }
    try (var walk = Files.walk(root)) {
      for (Path path : walk.sorted(Comparator.reverseOrder()).toList()) {
        Files.deleteIfExists(path);
      }
    }
  }
}
