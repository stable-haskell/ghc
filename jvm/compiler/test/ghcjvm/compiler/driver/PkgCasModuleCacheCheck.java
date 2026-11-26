// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.TreeMap;

/**
 * Focused discriminators for the {@link PkgCasModuleCache} multi-module
 * content-addressed build cache (Track #1, Slice 3).
 *
 * <ul>
 *   <li>regression: an empty cache directory is miss-only, the key
 *       derivation is deterministic, and a pinned key vector matches the
 *       independent SHA-256 computation.</li>
 *   <li>positive: a clean three-module compile stores three entries; the
 *       second compile is three verified hits with zero codegen calls and
 *       a byte-identical assembled jar; an upstream digest edit misses
 *       exactly the edited module plus its transitive dependents while an
 *       unrelated module stays hit.</li>
 *   <li>negative: bit-flipped and truncated entries, magic/version skew,
 *       embedded-key skew, dependency-digest mismatch, ABI/opt skew, and
 *       null/blank/illegal inputs all fail closed with an attributed
 *       stage or a loud construction error, never a silent pass or
 *       substituted bytes; concurrent lookups stay stable.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <classes>
 * ghcjvm.compiler.driver.PkgCasModuleCacheCheck}. Every leg is bounded;
 * any hang fails via the outer timeout.
 *
 * <p>See Note [PkgCas Module Cache] in {@code PkgCasModuleCache}.
 */
public final class PkgCasModuleCacheCheck {
  private static final String ABI = PkgCasModuleCache.JSTG_ABI_CURRENT;
  private static final String OPT = "-O1";

  private static final String VECTOR_MSTG =
      "cdada289aca11c2ae57433a02e19b1e30be78deda0397367fcf6144a224c0c95";
  private static final String VECTOR_DEP =
      "efefa05485201be6e073d39933c8b66c6463c2da7a05fb4abb8546e72703ba82";
  private static final String VECTOR_KEY =
      "8307e38c5cdcdfba412a895a48e339b799b105032e79b306a035c551cc7ced73";

  private PkgCasModuleCacheCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("pkg-cas-module-cache-check-");
    try {
      emptyCacheIsMissOnlyAndKeyDeterministic(scratch);
      secondCompileHitsWithoutCodegen(scratch);
      upstreamEditMissesAndUpdatesDependents(scratch);
      bitFlipAndTruncationRefuse(scratch);
      depDigestMismatchAndSkewMissNeverHit(scratch);
      corruptMagicVersionAndConcurrentStable(scratch);
      System.out.println("PkgCasModuleCacheCheck: 6/6 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Regression: empty cache misses, keys deterministic, vector pinned. */
  private static void emptyCacheIsMissOnlyAndKeyDeterministic(Path scratch) throws Exception {
    Path cache = scratch.resolve("empty");
    Files.createDirectories(cache);
    String key = PkgCasModuleCache.cacheKey(
        "Main", VECTOR_MSTG, ABI, OPT, List.of("-DNAME=1"), Map.of("Util", VECTOR_DEP));
    assertEquals(VECTOR_KEY, key, "pinned key vector matches the independent digest");
    assertEquals(key,
        PkgCasModuleCache.cacheKey(
            "Main", VECTOR_MSTG, ABI, OPT, List.of("-DNAME=1"), Map.of("Util", VECTOR_DEP)),
        "key derivation is deterministic");
    assertTrue(PkgCasModuleCache.lookup(cache, key).isEmpty(), "empty cache is miss-only");
    assertTrue(PkgCasModuleCache.lookup(cache, otherDigest(key)).isEmpty(),
        "unknown key is miss-only");
    // Every covered input moves the key: skew can only miss, never false-hit.
    String flipped = flipHex(VECTOR_MSTG);
    assertDistinct(key,
        PkgCasModuleCache.cacheKey(
            "Main", flipped, ABI, OPT, List.of("-DNAME=1"), Map.of("Util", VECTOR_DEP)),
        "mstg flip moves the key");
    assertDistinct(key,
        PkgCasModuleCache.cacheKey(
            "Main", VECTOR_MSTG, "jstg-2.2-draft", OPT, List.of("-DNAME=1"),
            Map.of("Util", VECTOR_DEP)),
        "ABI skew moves the key");
    assertDistinct(key,
        PkgCasModuleCache.cacheKey(
            "Main", VECTOR_MSTG, ABI, "-O0", List.of("-DNAME=1"), Map.of("Util", VECTOR_DEP)),
        "opt skew moves the key");
    assertDistinct(key,
        PkgCasModuleCache.cacheKey(
            "Main", VECTOR_MSTG, ABI, OPT, List.of(), Map.of("Util", VECTOR_DEP)),
        "arg skew moves the key");
    assertDistinct(key,
        PkgCasModuleCache.cacheKey(
            "Main", VECTOR_MSTG, ABI, OPT, List.of("-DNAME=1"),
            Map.of("Util", otherDigest(VECTOR_DEP))),
        "dep digest skew moves the key");
    // Extra-arg order is canonicalized: permutation is the same build.
    String twoArgs = PkgCasModuleCache.cacheKey(
        "Main", VECTOR_MSTG, ABI, OPT, List.of("-Wall", "-DNAME=1"), Map.of("Util", VECTOR_DEP));
    assertEquals(twoArgs,
        PkgCasModuleCache.cacheKey(
            "Main", VECTOR_MSTG, ABI, OPT, List.of("-DNAME=1", "-Wall"),
            Map.of("Util", VECTOR_DEP)),
        "arg order is canonical");
    System.out.println("regression: empty cache misses and keys are deterministic");
  }

  /** Positive: the 2nd multi-module compile hits with zero codegen calls. */
  private static void secondCompileHitsWithoutCodegen(Path scratch) throws Exception {
    Path cache = scratch.resolve("hit");
    List<PkgCasModuleCache.ModuleSpec> modules = threeModules(digest("util-1"), digest("lib-1"));
    int[] codegenCalls = {0};
    Map<String, String> digests = moduleDigests(digest("util-1"), digest("lib-1"));
    PkgCasModuleCache.ModuleCodegen codegen = codegenWith(codegenCalls, digests, threeEdges());
    PkgCasModuleCache.CompileResult first = PkgCasModuleCache.compileModules(
        cache, ABI, OPT, List.of(), modules, codegen);
    assertEquals(0, first.hits(), "first compile has no hits");
    assertEquals(3, first.misses(), "first compile builds three modules");
    assertEquals(3, codegenCalls[0], "first compile runs codegen three times");
    byte[] firstJar = PkgCasModuleCache.assembleJar(first.artifacts());
    String firstSha = PkgCasModuleCache.sha256Hex(firstJar);
    PkgCasModuleCache.CompileResult second = PkgCasModuleCache.compileModules(
        cache, ABI, OPT, List.of(), modules, codegen);
    assertEquals(3, second.hits(), "second compile hits every module");
    assertEquals(0, second.misses(), "second compile builds nothing");
    assertEquals(3, codegenCalls[0], "second compile runs zero codegen calls");
    assertEquals(first.artifacts().keySet(), second.artifacts().keySet(), "same module set");
    for (String name : first.artifacts().keySet()) {
      assertTrue(Arrays.equals(first.artifacts().get(name), second.artifacts().get(name)),
          "hit bytes identical for " + name);
    }
    byte[] secondJar = PkgCasModuleCache.assembleJar(second.artifacts());
    assertEquals(firstSha, PkgCasModuleCache.sha256Hex(secondJar),
        "assembled jar is byte-identical across the hit");
    assertTrue(Arrays.equals(firstJar, secondJar), "jar bytes identical, not just the digest");
    System.out.println("positive: second compile hits with zero codegen and byte-identical jar");
  }

  /** Positive: an upstream edit misses exactly the edited closure. */
  private static void upstreamEditMissesAndUpdatesDependents(Path scratch) throws Exception {
    Path cache = scratch.resolve("edit");
    List<PkgCasModuleCache.ModuleSpec> before =
        threeModules(digest("util-1"), digest("lib-1"));
    int[] codegenCalls = {0};
    Map<String, String> digests = moduleDigests(digest("util-1"), digest("lib-1"));
    PkgCasModuleCache.ModuleCodegen codegen = codegenWith(codegenCalls, digests, threeEdges());
    PkgCasModuleCache.CompileResult first = PkgCasModuleCache.compileModules(
        cache, ABI, OPT, List.of(), before, codegen);
    byte[] firstJar = PkgCasModuleCache.assembleJar(first.artifacts());
    // Edit the upstream Lib only: Lib and Main must rebuild, Util stays hit.
    digests.put("Lib", digest("lib-2"));
    List<PkgCasModuleCache.ModuleSpec> after =
        threeModules(digest("util-1"), digest("lib-2"));
    PkgCasModuleCache.CompileResult second = PkgCasModuleCache.compileModules(
        cache, ABI, OPT, List.of(), after, codegen);
    assertEquals(1, second.hits(), "unrelated Util stays hit");
    assertEquals(2, second.misses(), "Lib plus dependent Main rebuild");
    assertEquals(5, codegenCalls[0], "exactly two further codegen calls");
    assertTrue(Arrays.equals(
        first.artifacts().get("Util"), second.artifacts().get("Util")),
        "Util bytes unchanged");
    assertTrue(!Arrays.equals(
        first.artifacts().get("Lib"), second.artifacts().get("Lib")),
        "Lib bytes updated");
    assertTrue(!Arrays.equals(
        first.artifacts().get("Main"), second.artifacts().get("Main")),
        "dependent Main bytes updated");
    byte[] secondJar = PkgCasModuleCache.assembleJar(second.artifacts());
    assertTrue(!Arrays.equals(firstJar, secondJar), "jar changes with the edit");
    PkgCasModuleCache.CompileResult third = PkgCasModuleCache.compileModules(
        cache, ABI, OPT, List.of(), after, codegen);
    assertEquals(3, third.hits(), "post-edit compile is all hits");
    assertEquals(5, codegenCalls[0], "post-edit compile runs zero codegen calls");
    System.out.println("positive: upstream edit misses and updates dependents");
  }

  /** Negative: bit-flips and truncation refuse; the cache stays usable. */
  private static void bitFlipAndTruncationRefuse(Path scratch) throws Exception {
    Path cache = scratch.resolve("corrupt");
    List<PkgCasModuleCache.ModuleSpec> modules = threeModules(digest("util-1"), digest("lib-1"));
    PkgCasModuleCache.compileModules(cache, ABI, OPT, List.of(), modules, codegenWith(new int[1], moduleDigests(digest("util-1"), digest("lib-1")), threeEdges()));
    PkgCasModuleCache.CompileResult probe = PkgCasModuleCache.compileModules(
        cache, ABI, OPT, List.of(), modules, codegenWith(new int[1], moduleDigests(digest("util-1"), digest("lib-1")), threeEdges()));
    String libKey = probe.keys().get("Lib");
    Path entry = cache.resolve(libKey + ".pkgmod");
    byte[] raw = Files.readAllBytes(entry);
    // Flip a material byte: the trailer digest must refuse.
    byte[] flippedMaterial = raw.clone();
    flippedMaterial[flippedMaterial.length - 40] ^= 0x01;
    Files.write(entry, flippedMaterial);
    expectCorrupt(cache, libKey, PkgCasModuleCache.STAGE_DIGEST, "material bit-flip");
    // Flip a trailer byte: the digest comparison must refuse.
    byte[] flippedTrailer = raw.clone();
    flippedTrailer[flippedTrailer.length - 1] ^= 0x01;
    Files.write(entry, flippedTrailer);
    expectCorrupt(cache, libKey, PkgCasModuleCache.STAGE_DIGEST, "trailer bit-flip");
    // Truncate: the bounds check must refuse before slicing.
    Files.write(entry, Arrays.copyOf(raw, raw.length / 2));
    expectCorrupt(cache, libKey, PkgCasModuleCache.STAGE_BOUNDS, "truncation");
    // A hand-written empty file refuses as truncated, never as a hit.
    Files.write(entry, new byte[0]);
    expectCorrupt(cache, libKey, PkgCasModuleCache.STAGE_BOUNDS, "empty file");
    // Restore the entry: the module hits again and siblings never noticed.
    Files.write(entry, raw);
    Optional<byte[]> restored = PkgCasModuleCache.lookup(cache, libKey);
    assertTrue(restored.isPresent(), "restored entry hits again");
    Optional<byte[]> sibling =
        PkgCasModuleCache.lookup(cache, probe.keys().get("Main"));
    assertTrue(sibling.isPresent(), "sibling entry unaffected by Lib corruption");
    System.out.println("negative: bit-flip and truncation refuse fail-closed");
  }

  /** Negative: dependency digest mismatch can only miss, never false-hit. */
  private static void depDigestMismatchAndSkewMissNeverHit(Path scratch) throws Exception {
    Path cache = scratch.resolve("dep");
    List<PkgCasModuleCache.ModuleSpec> modules = threeModules(digest("util-1"), digest("lib-1"));
    PkgCasModuleCache.CompileResult first = PkgCasModuleCache.compileModules(
        cache, ABI, OPT, List.of(), modules, codegenWith(new int[1], moduleDigests(digest("util-1"), digest("lib-1")), threeEdges()));
    String mainKey = first.keys().get("Main");
    byte[] mainBytes = first.artifacts().get("Main");
    // A caller presenting a skewed upstream digest derives another key:
    // lookup misses instead of returning the pinned bytes.
    String skewedUtil = otherDigest(digest("util-1"));
    String skewedLibKey = PkgCasModuleCache.cacheKey(
        "Lib", digest("lib-1"), ABI, OPT, List.of(), Map.of("Util", skewedUtil));
    String skewedMainKey = PkgCasModuleCache.cacheKey(
        "Main", digest("main-1"), ABI, OPT, List.of(), Map.of("Lib", skewedLibKey));
    assertTrue(!skewedMainKey.equals(mainKey), "skewed dep chain yields another key");
    assertTrue(PkgCasModuleCache.lookup(cache, skewedMainKey).isEmpty(),
        "skewed dep digest misses instead of false-hitting");
    // ABI and opt skew behave the same: independent keys, no cross-talk.
    String abiSkew = PkgCasModuleCache.cacheKey(
        "Util", digest("util-1"), "jstg-2.2-draft", OPT, List.of(), Map.of());
    String optSkew = PkgCasModuleCache.cacheKey(
        "Util", digest("util-1"), ABI, "-O0", List.of(), Map.of());
    assertTrue(!abiSkew.equals(first.keys().get("Util")), "ABI skew moves the key");
    assertTrue(!optSkew.equals(first.keys().get("Util")), "opt skew moves the key");
    assertTrue(PkgCasModuleCache.lookup(cache, abiSkew).isEmpty(), "ABI-skewed key misses");
    assertTrue(PkgCasModuleCache.lookup(cache, optSkew).isEmpty(), "opt-skewed key misses");
    // A store whose material re-derives another key is refused loudly and
    // writes nothing: dependency skew cannot be persisted under a lie.
    byte[] foreignMaterial = PkgCasModuleCache.renderMaterial(
        "Lib", digest("lib-1"), ABI, OPT, List.of(),
        Collections.unmodifiableMap(new TreeMap<>(Map.of("Util", skewedUtil))));
    Path foreignFile = cache.resolve(skewedLibKey + ".pkgmod");
    try {
      PkgCasModuleCache.store(cache, first.keys().get("Lib"), foreignMaterial, mainBytes);
      throw new IllegalStateException("skewed store accepted");
    } catch (IllegalArgumentException expected) {
      assertTrue(expected.getMessage().contains("dependency digest skew"),
          "skewed store names the cause");
    }
    assertTrue(!Files.exists(foreignFile), "refused store writes no file");
    System.out.println("negative: dependency digest mismatch never hits");
  }

  /** Negative: magic/version/key skew refuse; concurrent lookups stay stable. */
  private static void corruptMagicVersionAndConcurrentStable(Path scratch) throws Exception {
    Path cache = scratch.resolve("magic");
    List<PkgCasModuleCache.ModuleSpec> modules = threeModules(digest("util-1"), digest("lib-1"));
    PkgCasModuleCache.CompileResult first = PkgCasModuleCache.compileModules(
        cache, ABI, OPT, List.of(), modules, codegenWith(new int[1], moduleDigests(digest("util-1"), digest("lib-1")), threeEdges()));
    String utilKey = first.keys().get("Util");
    byte[] raw = Files.readAllBytes(cache.resolve(utilKey + ".pkgmod"));
    // Bad magic refuses with attribution.
    byte[] badMagic = raw.clone();
    badMagic[0] ^= 0x01;
    Path badMagicFile = writeRaw(cache, otherDigest(utilKey), badMagic);
    expectCorruptFile(cache, badMagicFile, PkgCasModuleCache.STAGE_MAGIC, "bad magic");
    // Bad version refuses with attribution. The trailer is recomputed
    // over the version-skewed prefix so only the version check fires.
    byte[] badVersion = raw.clone();
    badVersion[8] = 0x02;
    badVersion[9] = 0x00;
    byte[] versionPrefix = Arrays.copyOf(badVersion, badVersion.length - 32);
    byte[] versionTrailer = hexToBytes(PkgCasModuleCache.sha256Hex(versionPrefix));
    byte[] versionFixed = Arrays.copyOf(versionPrefix, versionPrefix.length + 32);
    System.arraycopy(versionTrailer, 0, versionFixed, versionPrefix.length, 32);
    Path badVersionFile =
        writeRaw(cache, otherDigestLast(utilKey), versionFixed);
    expectCorruptFile(cache, badVersionFile, PkgCasModuleCache.STAGE_VERSION, "bad version");
    // Embedded-key skew (a swapped file name) refuses: the file bytes name
    // another module than the lookup key.
    Path swapped = cache.resolve(otherDigest(utilKey) + ".pkgmod");
    Files.write(swapped, raw);
    try {
      PkgCasModuleCache.lookup(cache, otherDigest(utilKey));
      throw new IllegalStateException("key-skewed file accepted");
    } catch (PkgCasModuleCache.CacheCorruptException e) {
      assertEquals(PkgCasModuleCache.STAGE_KEY, e.stage(), "key skew names the stage");
    } finally {
      Files.deleteIfExists(swapped);
    }
    // Null, blank, and malformed inputs throw loudly; nothing is a miss.
    for (Runnable bad : List.<Runnable>of(
        () -> PkgCasModuleCache.cacheKey(null, digest("x"), ABI, OPT, List.of(), Map.of()),
        () -> PkgCasModuleCache.cacheKey("", digest("x"), ABI, OPT, List.of(), Map.of()),
        () -> PkgCasModuleCache.cacheKey("M", "not-hex", ABI, OPT, List.of(), Map.of()),
        () -> PkgCasModuleCache.cacheKey("M\nx", digest("x"), ABI, OPT, List.of(), Map.of()),
        () -> new PkgCasModuleCache.ModuleSpec("Self", digest("x"), List.of("Self")))) {
      try {
        bad.run();
        throw new IllegalStateException("illegal input accepted");
      } catch (NullPointerException | IllegalArgumentException expected) {
        System.out.println("rejected illegal input: " + expected.getMessage());
      }
    }
    try {
      PkgCasModuleCache.compileModules(cache, ABI, OPT, List.of(),
          List.of(new PkgCasModuleCache.ModuleSpec("Late", digest("x"), List.of("Ghost"))),
          codegenWith(new int[1], moduleDigests(digest("util-1"), digest("lib-1")), threeEdges()));
      throw new IllegalStateException("out-of-order schedule accepted");
    } catch (IllegalArgumentException expected) {
      assertTrue(expected.getMessage().contains("topological"),
          "out-of-order schedule names the contract");
    }
    // Concurrent lookups of one hit key stay stable.
    int threads = 8;
    int iterations = 50;
    List<Thread> workers = new ArrayList<>(threads);
    List<Throwable> failures = Collections.synchronizedList(new ArrayList<>());
    for (int t = 0; t < threads; t++) {
      Thread worker = new Thread(() -> {
        try {
          for (int i = 0; i < iterations; i++) {
            Optional<byte[]> hit = PkgCasModuleCache.lookup(cache, utilKey);
            if (hit.isEmpty() || !Arrays.equals(hit.get(), first.artifacts().get("Util"))) {
              throw new IllegalStateException("concurrent lookup diverged");
            }
          }
        } catch (Throwable failure) {
          failures.add(failure);
        }
      }, "pkg-cas-cache-worker-" + t);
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

  private static List<PkgCasModuleCache.ModuleSpec> threeModules(String utilDigest, String libDigest) {
    return List.of(
        new PkgCasModuleCache.ModuleSpec("Util", utilDigest, List.of()),
        new PkgCasModuleCache.ModuleSpec("Lib", libDigest, List.of("Util")),
        new PkgCasModuleCache.ModuleSpec("Main", digest("main-1"), List.of("Lib")));
  }

  private static String digest(String label) {
    return PkgCasModuleCache.sha256Hex(label.getBytes(StandardCharsets.UTF_8));
  }

  /**
   * Backend stub: deterministic class bytes embedding the module's own
   * digest plus its direct upstream digests, exactly like a real
   * backend whose output carries upstream interface hashes. An upstream
   * edit therefore changes the dependent's bytes, not just its key.
   */
  private static Map<String, String> moduleDigests(String utilDigest, String libDigest) {
    Map<String, String> digests = new java.util.HashMap<>();
    digests.put("Util", utilDigest);
    digests.put("Lib", libDigest);
    digests.put("Main", digest("main-1"));
    return digests;
  }

  private static PkgCasModuleCache.ModuleCodegen codegenWith(
      int[] calls, Map<String, String> digests, Map<String, List<String>> edges) {
    return spec -> {
      calls[0]++;
      StringBuilder out = new StringBuilder("class:")
          .append(spec.name()).append(':').append(digests.get(spec.name()));
      for (String dep : edges.getOrDefault(spec.name(), List.of())) {
        out.append(':').append(digests.get(dep));
      }
      return out.toString().getBytes(StandardCharsets.UTF_8);
    };
  }

  private static Map<String, List<String>> threeEdges() {
    return Map.of("Util", List.of(), "Lib", List.of("Util"), "Main", List.of("Lib"));
  }

  private static String flipHex(String hex) {
    char last = hex.charAt(hex.length() - 1);
    return hex.substring(0, hex.length() - 1) + (last == '0' ? '1' : '0');
  }

  private static String otherDigest(String hex) {
    try {
      byte[] raw = hexToBytes(hex);
      raw[0] ^= 0x01;
      StringBuilder out = new StringBuilder(64);
      for (byte b : raw) {
        out.append(Character.forDigit((b >>> 4) & 0xF, 16));
        out.append(Character.forDigit(b & 0xF, 16));
      }
      return out.toString();
    } catch (IllegalArgumentException e) {
      throw new IllegalStateException("test vector is not hex", e);
    }
  }

  /** Flips the last digest byte: disjoint from {@link #otherDigest}. */
  private static String otherDigestLast(String hex) {
    byte[] raw = hexToBytes(hex);
    raw[raw.length - 1] ^= 0x01;
    StringBuilder out = new StringBuilder(64);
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

  private static Path writeRaw(Path cache, String keyHex, byte[] raw) throws Exception {
    Path file = cache.resolve(keyHex + ".pkgmod");
    Files.write(file, raw);
    return file;
  }

  private static void expectCorrupt(Path cache, String keyHex, String stage, String label)
      throws Exception {
    try {
      PkgCasModuleCache.lookup(cache, keyHex);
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
