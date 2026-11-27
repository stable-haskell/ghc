// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.driver.PkgCasIncCache.SnapshotCache;
import ghcjvm.compiler.driver.PkgCasIncCache.WriterGate;
import ghcjvm.compiler.driver.PkgCasIncCache.WriterGate.StoreOutcome;
import ghcjvm.compiler.driver.PkgCasIncCache.WriterGate.StoreResult;
import ghcjvm.compiler.driver.PkgCasModuleCache.CacheCorruptException;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.lang.classfile.ClassFile;
import java.lang.constant.ClassDesc;
import java.lang.constant.ConstantDescs;
import java.lang.constant.MethodTypeDesc;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Random;
import java.util.Set;
import java.util.TreeMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

/**
 * Focused discriminators for the {@code .pkg-cas} Slice 8
 * cross-package collector (Track #1, Slice 8: multi-root
 * cross-package/incremental closure pruning, bounded-retry lock-free
 * writer contention coordination, and strict schema/version header
 * evolution checks).
 *
 * <ul>
 *   <li>regression: the epoch document, flag fingerprint, boot closure,
 *       epoch-bound incremental keys, and program keys match the pinned
 *       SHA-256 vectors; the schema gate accepts the current epoch/unit
 *       and refuses downgrades, unknown domains, and epoch/unit skew
 *       without touching a live entry; the cross-package collector
 *       retains the union closure across two cache directories and
 *       reclaims exactly the strays, while a corrupt live entry in any
 *       directory aborts the whole sweep with nothing deleted
 *       anywhere.</li>
 *   <li>positive: writer threads hammering the same keys through the
 *       bounded-retry gate converge onto identical bytes (stored or
 *       hit-identical, zero failures) while readers observe zero torn
 *       snapshots; the orphan sweep preserves mislisted live epoch
 *       roots; every materialized artifact and every assembled-JAR
 *       entry parses under {@link ClassFile} and links under an
 *       isolated {@link ClassLoader} with the expected answer.</li>
 *   <li>negative: a seeded stream of bit-flip, truncation,
 *       magic/version skew, length-prefix forgery, epoch/unit-line
 *       forgery, schema-downgrade, and path-traversal mutations refuses
 *       fail-closed with an attributed stage and leaves every live
 *       entry verifying; zero mutations escape as uncaught throwables
 *       and none hangs.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 300 java -cp <classes>
 * ghcjvm.compiler.driver.PkgCasSlice8Check}. Every leg is bounded;
 * any hang fails via the outer timeout. Three probe modes serve
 * driver-level tests: {@code ... PkgCasSlice8Check store <cacheDir>
 * <keyHex> <materialFile> <artifactFile> [maxAttempts]} publishes one
 * entry, {@code ... PkgCasSlice8Check sweep <cacheDir> <maxAttempts>
 * <liveCsv|-> <orphanCsv|->} sweeps orphans minus live epoch roots,
 * and {@code ... PkgCasSlice8Check gate <materialFile> <epochHex>
 * <unitHex>} enforces the schema gate.
 *
 * <p>See Note [PkgCas Cross-Package GC] in {@code PkgCasGc}.
 * See Note [PkgCas Slice 8 Contention] in {@code PkgCasIncCache}.
 */
public final class PkgCasSlice8Check {
  private static final String ABI = PkgCasModuleCache.JSTG_ABI_CURRENT;
  private static final String OPT = "-O1";
  private static final List<String> ARGS = List.of("-DNAME=8", "-XCPP");

  /** Pinned SHA-256 of {@code slice8-boot-a}. */
  private static final String BOOT8 =
      "15267a514dc8f166192a8e6ad2bd841712e4887abf8588ecdc07f4cbd157d688";

  /** Pinned flag fingerprint over the sorted Slice 8 frontend flags. */
  private static final String FP8 =
      "45235b148686f42b4dc871b56569a59935e200808be224f2124e1cb097e40c21";

  /** Pinned boot-closure key over the Slice 8 boot snapshot. */
  private static final String BC8 =
      "de94c800c9a76205cdc40cfae6d704630eb624124cbfce9d87daa3db9603a5d6";

  /** Pinned epoch digest over the {@code slice8-epoch} document. */
  private static final String EPOCH8 =
      "53fc31745d946251c34dd8389464abcbe42d4e466d38baa5d11f2697a1b62ca1";

  /** Pinned unit digest for the Slice 8 epoch. */
  private static final String UNIT8 =
      "f74cc08f511f612f1afe0744cc5b91b130dd2255067a17753757987186dc4a4f";

  private static final String DIGEST_A8 =
      "6a03622b7b77dd439bb8472d2a1205efb0dc076c3a4b2fb9925767ba6085ebcd";
  private static final String DIGEST_B8 =
      "3ebeaec67667aeaa77e78c5867b1eace26ee8a076447b5e215d4b832f895896e";
  private static final String INC8_A =
      "4e2b2ed2e72082cfb18c458ca6dc9cc77d6cd06ee4b6c5c77b4e839753622f07";
  private static final String INC8_B =
      "94e0a48832ea8037c07eeca5b5d734e02061ba5c719d121a69e522fed7f137f1";
  private static final String PROG8 =
      "f7833061f70f9f825dea89fb5856514a0287ca280c32e40a57eed3b5800f867a";
  private static final String ORPHAN_PROG8 =
      "6197fdd0a7afd8ab27ef660fbdebf38a88a64496c45deb612bd7c056786ee9bf";
  private static final String STRAY8 =
      "804120f877bff445ef6422d837eee107f5f94685ce247d6db73c5356300d3145";
  private static final String OLD_A8 =
      "aa5599fbf46526c690dfc342eae97f6238c6d10d26bd79469b633c443959ae5f";

  /** Seeded mutation count for the negative leg. */
  private static final int MUTATIONS = 560;

  /** Deterministic seed: the batch date, fixed forever. */
  private static final long FUZZ_SEED = 20261127L;

  private PkgCasSlice8Check() {}

  /** One bounded-retry publication probe: stored, converged, or refused. */
  private static void runStore(List<String> rest) throws Exception {
    if (rest.size() < 4 || rest.size() > 5) {
      System.err.println("usage: PkgCasSlice8Check store "
          + "<cacheDir> <keyHex> <materialFile> <artifactFile> [maxAttempts]");
      System.exit(2);
      return;
    }
    Path cacheDir = Path.of(rest.get(0));
    String keyHex = rest.get(1);
    int maxAttempts = rest.size() == 5 ? Integer.parseInt(rest.get(4)) : WriterGate.MAX_ATTEMPTS;
    try {
      byte[] material = Files.readAllBytes(Path.of(rest.get(2)));
      byte[] artifact = Files.readAllBytes(Path.of(rest.get(3)));
      StoreResult result =
          WriterGate.storeOnce(cacheDir, keyHex, material, artifact, maxAttempts);
      System.out.println("pkg-cas store: " + result.outcome() + " "
          + PkgCasModuleCache.sha256Hex(result.bytes()));
    } catch (CacheCorruptException | IOException | IllegalArgumentException e) {
      System.err.println("pkg-cas store refused: " + e.getMessage());
      System.exit(1);
    }
  }

  /** One orphan-sweep probe: sweeps orphans minus live epoch roots. */
  private static void runSweep(List<String> rest) throws Exception {
    if (rest.size() != 4) {
      System.err.println("usage: PkgCasSlice8Check sweep "
          + "<cacheDir> <maxAttempts> <liveCsv|-> <orphanCsv|->");
      System.exit(2);
      return;
    }
    Path cacheDir = Path.of(rest.get(0));
    int maxAttempts = Integer.parseInt(rest.get(1));
    try {
      int swept = WriterGate.sweepOrphans(
          cacheDir, parseCsv(rest.get(3)), Set.copyOf(parseCsv(rest.get(2))), maxAttempts);
      System.out.println("pkg-cas sweep: " + swept);
    } catch (IOException | IllegalArgumentException e) {
      System.err.println("pkg-cas sweep refused: " + e.getMessage());
      System.exit(1);
    }
  }

  /** One schema-gate probe: the material matches the epoch/unit or refuses. */
  private static void runGate(List<String> rest) throws Exception {
    if (rest.size() != 3) {
      System.err.println("usage: PkgCasSlice8Check gate <materialFile> <epochHex> <unitHex>");
      System.exit(2);
      return;
    }
    try {
      byte[] material = Files.readAllBytes(Path.of(rest.get(0)));
      PkgCasIncCache.checkSchema(material, rest.get(1), rest.get(2));
      System.out.println("pkg-cas schema ok");
    } catch (CacheCorruptException | IllegalArgumentException e) {
      System.err.println("pkg-cas schema refused: " + e.getMessage());
      System.exit(1);
    }
  }

  /** Parses a {@code ,}-separated digest list; {@code -} is empty. */
  private static List<String> parseCsv(String raw) {
    if ("-".equals(raw)) {
      return List.of();
    }
    List<String> out = new ArrayList<>();
    for (String part : raw.split(",", -1)) {
      out.add(part);
    }
    return List.copyOf(out);
  }

  public static void main(String[] args) throws Exception {
    if (args.length >= 1 && "store".equals(args[0])) {
      runStore(Arrays.asList(args).subList(1, args.length));
      return;
    }
    if (args.length >= 1 && "sweep".equals(args[0])) {
      runSweep(Arrays.asList(args).subList(1, args.length));
      return;
    }
    if (args.length >= 1 && "gate".equals(args[0])) {
      runGate(Arrays.asList(args).subList(1, args.length));
      return;
    }
    if (args.length != 0) {
      System.err.println("usage: PkgCasSlice8Check [store|sweep|gate ...]");
      System.exit(2);
      return;
    }
    Path scratch = Files.createTempDirectory("pkg-cas-slice8-");
    try {
      regressionEpochAcrossGcSchema(scratch);
      positiveContentionAndLoaderClean(scratch);
      negativeSeededFuzzRefusesClosed(scratch);
      System.out.println("PkgCasSlice8Check: 3/3 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Regression: epoch keying, schema gate, and cross-package collection. */
  private static void regressionEpochAcrossGcSchema(Path scratch) throws Exception {
    assertEquals(BOOT8, PkgCasModuleCache.sha256Hex(bytes("slice8-boot-a")),
        "boot token is the pinned SHA-256");
    assertEquals(FP8, PkgCasIncCache.flagFingerprint(ARGS), "pinned flag fingerprint");
    assertEquals(FP8, PkgCasIncCache.flagFingerprint(List.of("-XCPP", "-DNAME=8")),
        "flag order is irrelevant");
    if (PkgCasIncCache.flagFingerprint(List.of("-XCPP")).equals(FP8)) {
      throw new IllegalStateException("FAILED a dropped flag must move the fingerprint");
    }
    assertEquals(BC8, PkgCasIncCache.bootClosureKey(List.of(BOOT8)), "pinned boot closure");
    assertEquals(EPOCH8, PkgCasModuleCache.sha256Hex(PkgCasIncCache.epochDocument("slice8-epoch")),
        "pinned epoch digest");
    assertEquals(UNIT8, PkgCasModuleCache.sha256Hex(bytes("slice8-unit-a")),
        "pinned unit digest");
    Path cacheA = scratch.resolve("pkg-a");
    Path cacheB = scratch.resolve("pkg-b");
    Files.createDirectories(cacheA);
    Files.createDirectories(cacheB);
    Map<String, String> digests = readDigests(writeForkDocs(scratch.resolve("fork-docs"), "v1"));
    assertEquals(DIGEST_A8, digests.get("A"), "pinned document digest A");
    assertEquals(DIGEST_B8, digests.get("B"), "pinned document digest B");
    Map<String, String> keys = epochKeys(digests);
    assertEquals(INC8_A, keys.get("A"), "pinned epoch-bound key A");
    assertEquals(INC8_B, keys.get("B"), "pinned epoch-bound key B");
    byte[] materialA = epochMaterial("A", digests.get("A"), Map.of());
    assertEquals(INC8_A, PkgCasModuleCache.sha256Hex(materialA), "key A renders its material");
    PkgCasIncCache.checkSchema(materialA, EPOCH8, UNIT8);
    Map<String, String> oldDigests =
        readDigests(writeForkDocs(scratch.resolve("fork-docs-v0"), "v0"));
    Map<String, String> oldKeys = epochKeys(oldDigests);
    assertEquals(OLD_A8, oldKeys.get("A"), "pinned superseded key A");
    String programDigest = PkgCasDriverCache.programDigestHex(
        digests, forkEdges(), List.of(BOOT8));
    byte[] programMaterial = PkgCasModuleCache.renderMaterial(
        PkgCasDriverCache.PROGRAM_MODULE, programDigest, ABI, OPT, ARGS,
        new TreeMap<>(keys));
    assertEquals(PROG8, PkgCasModuleCache.sha256Hex(programMaterial),
        "pinned program key over the epoch-bound closure");
    byte[] programBytes = minimalClass(classNameFor(PROG8));
    PkgCasDriverCache.storeProgram(cacheA,
        new PkgCasDriverCache.ProgramEntry(PROG8, programMaterial), programBytes);
    PkgCasModuleCache.store(cacheA, INC8_A, materialA, minimalClass(classNameFor(INC8_A)));
    byte[] materialB = epochMaterial("B", digests.get("B"), Map.of("A", INC8_A));
    PkgCasModuleCache.store(cacheA, INC8_B, materialB, minimalClass(classNameFor(INC8_B)));
    PkgCasDriverCache.storeProgram(cacheB,
        new PkgCasDriverCache.ProgramEntry(PROG8, programMaterial), programBytes);
    byte[] strayMaterial = epochMaterial("Stray",
        PkgCasModuleCache.sha256Hex(bytes("slice8-stray")), Map.of());
    assertEquals(STRAY8, PkgCasModuleCache.sha256Hex(strayMaterial), "pinned stray key");
    PkgCasModuleCache.store(cacheA, STRAY8, strayMaterial, minimalClass(classNameFor(STRAY8)));
    PkgCasModuleCache.store(cacheB, STRAY8, strayMaterial, minimalClass(classNameFor(STRAY8)));
    Map<Path, List<String>> roots = new LinkedHashMap<>();
    roots.put(cacheA, List.of(PROG8));
    roots.put(cacheB, List.of(PROG8));
    PkgCasGc.GcAcrossPlan across = PkgCasGc.planAcross(roots);
    assertEquals(2, across.perDir().size(), "both shards plan");
    assertEquals(List.of(STRAY8), across.perDir().get(cacheA).orphans(), "shard A strays");
    assertEquals(List.of(STRAY8), across.perDir().get(cacheB).orphans(), "shard B strays");
    assertEquals(Set.of(PROG8, INC8_A, INC8_B),
        across.perDir().get(cacheA).reachable(), "shard A retains the epoch closure");
    PkgCasGc.GcAcrossReport swept = PkgCasGc.collectAcross(roots);
    assertEquals(4, swept.retainedEntries(), "live entries retained across shards");
    assertEquals(List.of(STRAY8), swept.perDir().get(cacheA).reclaimed(), "shard A reclaims");
    assertEquals(List.of(STRAY8), swept.perDir().get(cacheB).reclaimed(), "shard B reclaims");
    assertTrue(Arrays.equals(programBytes,
        PkgCasDriverCache.lookupProgram(cacheA, PROG8).orElseThrow()),
        "program bytes identical after the cross-package sweep");
    String orphanDigest = PkgCasDriverCache.programDigestHex(
        oldDigests, forkEdges(), List.of(BOOT8));
    byte[] orphanMaterial = PkgCasModuleCache.renderMaterial(
        PkgCasDriverCache.PROGRAM_MODULE, orphanDigest, ABI, OPT, ARGS,
        new TreeMap<>(oldKeys));
    assertEquals(ORPHAN_PROG8, PkgCasModuleCache.sha256Hex(orphanMaterial),
        "pinned superseded program key");
    PkgCasDriverCache.storeProgram(cacheA,
        new PkgCasDriverCache.ProgramEntry(ORPHAN_PROG8, orphanMaterial),
        minimalClass(classNameFor(ORPHAN_PROG8)));
    byte[] oldMaterialA = epochMaterial("A", oldDigests.get("A"), Map.of());
    PkgCasModuleCache.store(cacheA, OLD_A8, oldMaterialA, minimalClass(classNameFor(OLD_A8)));
    PkgCasGc.GcReport union =
        PkgCasGc.collectUnion(cacheA, List.of(List.of(PROG8), List.of(ORPHAN_PROG8)));
    assertTrue(union.reclaimed().isEmpty(), "the epoch union keeps every live program");
    assertTrue(Files.exists(cacheA.resolve(ORPHAN_PROG8 + ".pkgmod")),
        "the second epoch root survives the union");
    assertTrue(Files.exists(cacheA.resolve(OLD_A8 + ".pkgmod")),
        "superseded module reachable from the second epoch survives");
    Path moduleFile = cacheA.resolve(INC8_A + ".pkgmod");
    byte[] pristineModule = Files.readAllBytes(moduleFile);
    try {
      PkgCasIncCache.checkSchema(downgraded(materialA), EPOCH8, UNIT8);
      throw new IllegalStateException("downgraded domain accepted");
    } catch (CacheCorruptException e) {
      assertEquals(PkgCasModuleCache.STAGE_VERSION, e.stage(), "downgrade names the version stage");
    }
    try {
      PkgCasIncCache.checkSchema(skewedEpoch(materialA), EPOCH8, UNIT8);
      throw new IllegalStateException("epoch skew accepted");
    } catch (CacheCorruptException e) {
      assertEquals(PkgCasModuleCache.STAGE_KEY, e.stage(), "epoch skew names the key stage");
    }
    try {
      PkgCasIncCache.checkSchema(skewedUnit(materialA), EPOCH8, UNIT8);
      throw new IllegalStateException("unit skew accepted");
    } catch (CacheCorruptException e) {
      assertEquals(PkgCasModuleCache.STAGE_KEY, e.stage(), "unit skew names the key stage");
    }
    assertTrue(Arrays.equals(pristineModule, Files.readAllBytes(moduleFile)),
        "refused gates leave the live entry byte-identical");
    Files.write(moduleFile, bitFlipped(pristineModule, pristineModule.length / 2));
    try {
      PkgCasGc.collectAcross(roots);
      throw new IllegalStateException("corrupt-root sweep proceeded");
    } catch (CacheCorruptException e) {
      assertTrue(e.getMessage().contains(e.stage()), "corrupt root carries attribution");
    }
    assertTrue(Files.exists(cacheB.resolve(PROG8 + ".pkgmod")),
        "a corrupt shard aborts the sweep with the healthy shard untouched");
    Files.write(moduleFile, pristineModule);
    System.out.println(
        "slice8 regression: epoch keying pins the closure; the schema gate "
            + "refuses downgrades and skew; the cross-package sweep retains "
            + "the union and reclaims exactly the strays");
  }

  /** Positive: writer contention beside readers, sweep isolation, Loader-clean artifacts. */
  private static void positiveContentionAndLoaderClean(Path scratch) throws Exception {
    Path cache = scratch.resolve("contend");
    Files.createDirectories(cache);
    Map<String, String> digests = readDigests(writeForkDocs(scratch.resolve("race-docs"), "v1"));
    Map<String, String> keys = epochKeys(digests);
    Map<String, byte[]> artifacts = new LinkedHashMap<>();
    Map<String, byte[]> materials = new LinkedHashMap<>();
    for (String name : List.of("A", "B")) {
      byte[] material = epochMaterial(name, digests.get(name),
          name.equals("A") ? Map.of() : Map.of("A", keys.get("A")));
      PkgCasModuleCache.store(cache, keys.get(name), material,
          minimalClass(classNameFor(keys.get(name))));
      artifacts.put(keys.get(name), minimalClass(classNameFor(keys.get(name))));
      materials.put(keys.get(name), material);
    }
    String programDigest =
        PkgCasDriverCache.programDigestHex(digests, forkEdges(), List.of(BOOT8));
    byte[] programMaterial = PkgCasModuleCache.renderMaterial(
        PkgCasDriverCache.PROGRAM_MODULE, programDigest, ABI, OPT, ARGS,
        new TreeMap<>(keys));
    byte[] programBytes = minimalClass(classNameFor(PROG8));
    PkgCasDriverCache.storeProgram(cache,
        new PkgCasDriverCache.ProgramEntry(PROG8, programMaterial), programBytes);
    artifacts.put(PROG8, programBytes);
    materials.put(PROG8, programMaterial);
    List<String> live = new ArrayList<>(artifacts.keySet());
    SnapshotCache snapshots = new SnapshotCache();
    for (String key : live) {
      assertTrue(Arrays.equals(artifacts.get(key),
          snapshots.lookup(cache, key).orElseThrow()), "live snapshot installs");
      if (!key.equals(PROG8)) {
        PkgCasIncCache.checkSchema(materials.get(key), EPOCH8, UNIT8);
      }
    }
    Files.deleteIfExists(cache.resolve(INC8_B + ".pkgmod"));
    int writers = 8;
    int iterations = 60;
    AtomicInteger stored = new AtomicInteger();
    AtomicInteger converged = new AtomicInteger();
    ExecutorService pool = Executors.newFixedThreadPool(writers + 2);
    try {
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(writers);
      AtomicReference<Throwable> failure = new AtomicReference<>();
      for (int w = 0; w < writers; w++) {
        pool.submit(() -> {
          try {
            start.await();
            for (int i = 0; i < iterations; i++) {
              for (String key : live) {
                StoreResult result = WriterGate.storeOnce(
                    cache, key, materials.get(key), artifacts.get(key),
                    WriterGate.MAX_ATTEMPTS);
                if (!Arrays.equals(artifacts.get(key), result.bytes())) {
                  throw new IllegalStateException(
                      "writer observed divergent bytes for " + key);
                }
                if (result.outcome() == StoreOutcome.STORED) {
                  stored.incrementAndGet();
                } else {
                  converged.incrementAndGet();
                }
                Optional<byte[]> seen = snapshots.lookup(cache, key);
                if (seen.isEmpty() || !Arrays.equals(artifacts.get(key), seen.get())) {
                  throw new IllegalStateException("torn snapshot for " + key);
                }
              }
            }
          } catch (Throwable t) {
            failure.compareAndSet(null, t);
          } finally {
            done.countDown();
          }
          return null;
        });
      }
      start.countDown();
      assertTrue(done.await(180, TimeUnit.SECONDS), "writers converge beside readers");
      if (failure.get() != null) {
        throw new IllegalStateException(
            "writer contention failed: " + failure.get(), failure.get());
      }
    } finally {
      pool.shutdownNow();
    }
    assertTrue(stored.get() > 0, "a missing entry stores through the gate");
    assertTrue(converged.get() > 0, "the fast path converges repeat stores");
    System.out.println("slice8 contention: " + writers + " writers converge ("
        + stored.get() + " stored, " + converged.get() + " hit-identical), 0 failures");
    for (String key : live) {
      assertTrue(Arrays.equals(artifacts.get(key),
          PkgCasModuleCache.lookup(cache, key).orElseThrow()),
          "live entry byte-identical after contention");
    }
    byte[] strayMaterial = epochMaterial("Stray",
        PkgCasModuleCache.sha256Hex(bytes("slice8-race-stray")), Map.of());
    String strayKey = PkgCasModuleCache.sha256Hex(strayMaterial);
    byte[] strayArtifact = minimalClass(classNameFor(strayKey));
    PkgCasModuleCache.store(cache, strayKey, strayMaterial, strayArtifact);
    List<String> orphans = new ArrayList<>(List.of(strayKey));
    orphans.add(INC8_B);
    int swept = WriterGate.sweepOrphans(
        cache, orphans, Set.copyOf(live), WriterGate.MAX_ATTEMPTS);
    assertEquals(1, swept, "the sweep removes the stray and keeps the mislisted live root");
    assertTrue(Files.exists(cache.resolve(INC8_B + ".pkgmod")),
        "a mislisted live epoch root survives the sweep");
    assertTrue(Files.notExists(cache.resolve(strayKey + ".pkgmod")), "the stray is swept");
    Map<String, byte[]> jarInputs = new LinkedHashMap<>();
    jarInputs.put(classNameFor(INC8_A), artifacts.get(INC8_A));
    jarInputs.put(classNameFor(INC8_B), artifacts.get(INC8_B));
    byte[] jar = PkgCasModuleCache.assembleJar(jarInputs);
    byte[] jarAgain = PkgCasModuleCache.assembleJar(new TreeMap<>(jarInputs));
    assertTrue(Arrays.equals(jar, jarAgain), "jar assembly is byte-identical across workers");
    verifyJar(jar);
    for (String key : live) {
      verifyArtifact(key, artifacts.get(key));
    }
    System.out.println(
        "slice8 positive: contention converges beside readers with zero torn "
            + "snapshots; the sweep preserves live epoch roots; ClassFile parses "
            + "and the Loader links every live artifact clean");
  }

  /** Negative: seeded corruption refuses with attribution and spares live entries. */
  private static void negativeSeededFuzzRefusesClosed(Path scratch) throws Exception {
    Path cache = scratch.resolve("fuzz");
    Files.createDirectories(cache);
    Map<String, String> digests = readDigests(writeForkDocs(scratch.resolve("fuzz-docs"), "v1"));
    byte[] materialA = epochMaterial("A", digests.get("A"), Map.of());
    byte[] artifactA = minimalClass(classNameFor(INC8_A));
    PkgCasModuleCache.store(cache, INC8_A, materialA, artifactA);
    Path moduleFile = cache.resolve(INC8_A + ".pkgmod");
    byte[] pristine = Files.readAllBytes(moduleFile);
    SnapshotCache snapshots = new SnapshotCache();
    Random random = new Random(FUZZ_SEED);
    Map<String, Integer> stages = new TreeMap<>();
    int pathRefusals = 0;
    int gateRefusals = 0;
    int uncaught = 0;
    int effective = 0;
    int guard = 0;
    while (effective < MUTATIONS && guard++ < MUTATIONS * 50) {
      int pick = random.nextInt(100);
      if (pick < 55) {
        byte[] mutated = mutate(random, pristine);
        if (mutated == null || Arrays.equals(pristine, mutated)) {
          continue;
        }
        Files.write(moduleFile, mutated);
        String label = "entry mutation #" + effective;
        try {
          PkgCasModuleCache.lookup(cache, INC8_A);
          throw new IllegalStateException(label + " accepted");
        } catch (CacheCorruptException e) {
          if (!isKnownStage(e.stage())) {
            throw new IllegalStateException(label + " unattributed stage: " + e.stage());
          }
          if (!e.getMessage().contains(e.stage())) {
            throw new IllegalStateException(label + " carries no attribution");
          }
          stages.merge(e.stage(), 1, Integer::sum);
        } catch (Throwable t) {
          uncaught++;
          throw new IllegalStateException(label + " escaped as " + t, t);
        }
        Files.write(moduleFile, pristine);
        assertTrue(Arrays.equals(artifactA,
            PkgCasModuleCache.lookup(cache, INC8_A).orElseThrow()),
            label + " leaves the live entry verifying");
        effective++;
      } else if (pick < 75) {
        byte[] mutatedMaterial = mutateMaterial(random, materialA);
        if (mutatedMaterial == null || Arrays.equals(materialA, mutatedMaterial)) {
          continue;
        }
        String label = "schema mutation #" + effective;
        try {
          PkgCasIncCache.checkSchema(mutatedMaterial, EPOCH8, UNIT8);
          throw new IllegalStateException(label + " accepted");
        } catch (CacheCorruptException e) {
          if (!isKnownStage(e.stage())) {
            throw new IllegalStateException(label + " unattributed stage: " + e.stage());
          }
          stages.merge(e.stage(), 1, Integer::sum);
        } catch (Throwable t) {
          uncaught++;
          throw new IllegalStateException(label + " escaped as " + t, t);
        }
        assertTrue(Arrays.equals(pristine, Files.readAllBytes(moduleFile)),
            label + " touches no live entry");
        effective++;
      } else if (pick < 90) {
        String badKey = mutateKey(random);
        String label = "key mutation #" + effective;
        try {
          WriterGate.storeOnce(cache, badKey, materialA, artifactA, WriterGate.MAX_ATTEMPTS);
          throw new IllegalStateException(label + " accepted");
        } catch (IllegalArgumentException expected) {
          if (!expected.getMessage().contains("64-hex")) {
            throw new IllegalStateException(label + " unattributed: " + expected.getMessage());
          }
          pathRefusals++;
        }
        try {
          WriterGate.sweepOrphans(cache, List.of(badKey), Set.of(), WriterGate.MAX_ATTEMPTS);
          throw new IllegalStateException(label + " sweep accepted");
        } catch (IllegalArgumentException expected) {
          if (!expected.getMessage().contains("64-hex")) {
            throw new IllegalStateException(label + " sweep unattributed");
          }
        }
        assertTrue(Arrays.equals(pristine, Files.readAllBytes(moduleFile)),
            label + " touches no live entry");
        effective++;
      } else {
        String label = "bound mutation #" + effective;
        switch (random.nextInt(4)) {
          case 0 -> {
            try {
              WriterGate.storeOnce(cache, INC8_A, materialA, artifactA, 0);
              throw new IllegalStateException(label + " accepted attempts=0");
            } catch (IllegalArgumentException expected) {
              assertTrue(expected.getMessage().contains("maxAttempts"), "attempts attributed");
              gateRefusals++;
            }
          }
          case 1 -> {
            try {
              WriterGate.sweepOrphans(
                  cache, List.of("not-a-digest"), Set.of(), WriterGate.MAX_ATTEMPTS);
              throw new IllegalStateException(label + " sweep accepted a malformed orphan");
            } catch (IllegalArgumentException expected) {
              assertTrue(expected.getMessage().contains("64-hex"), "orphan attributed");
              gateRefusals++;
            }
          }
          case 2 -> {
            try {
              PkgCasIncCache.checkSchema(materialA, "not-a-digest", UNIT8);
              throw new IllegalStateException(label + " gate accepted a malformed want");
            } catch (IllegalArgumentException expected) {
              assertTrue(expected.getMessage().contains("64-hex"), "want attributed");
              gateRefusals++;
            }
          }
          default -> {
            byte[] divergent = minimalClass(classNameFor(OLD_A8));
            try {
              WriterGate.storeOnce(cache, INC8_A, materialA, divergent, WriterGate.MAX_ATTEMPTS);
              throw new IllegalStateException(label + " stored divergent bytes");
            } catch (CacheCorruptException e) {
              assertEquals(PkgCasModuleCache.STAGE_KEY, e.stage(), "divergence names the key");
              stages.merge(e.stage(), 1, Integer::sum);
              gateRefusals++;
            }
          }
        }
        assertTrue(Arrays.equals(pristine, Files.readAllBytes(moduleFile)),
            label + " touches no live entry");
        effective++;
      }
    }
    assertEquals(MUTATIONS, effective, "every seeded mutation is effective");
    assertTrue(stages.size() >= 5, "fuzz covers five refusal stages, got " + stages);
    assertEquals(0, uncaught, "zero mutations escape as uncaught throwables");
    assertTrue(pathRefusals > 0, "path-traversal keys refuse");
    assertTrue(gateRefusals > 0, "bound mutations refuse");
    assertTrue(Arrays.equals(artifactA,
        PkgCasModuleCache.lookup(cache, INC8_A).orElseThrow()),
        "live entry byte-identical after fuzz");
    assertTrue(Arrays.equals(artifactA,
        snapshots.lookup(cache, INC8_A).orElseThrow()), "snapshot serves the live entry");
    System.out.println("slice8 negative: " + MUTATIONS
        + " seeded mutations refuse fail-closed with zero live-entry impact, "
        + "0 uncaught, 0 hangs");
    System.out.println("slice8 fuzz stages: " + stages);
  }

  /**
   * One seeded mutation over entry bytes: bit-flip, truncation,
   * magic/version skew, embedded-key skew, or length-prefix forgery.
   * Returns the mutated copy, or null (the caller redraws) when the
   * draw is a no-op or the entry is too small for the drawn class.
   */
  private static byte[] mutate(Random random, byte[] pristine) {
    if (pristine.length < 124) {
      return null;
    }
    byte[] raw = pristine.clone();
    long materialLen = u32le(raw, 80) & 0xFFFF_FFFFL;
    long artifactAt = 84 + materialLen + 8;
    switch (random.nextInt(7)) {
      case 0 -> {
        raw[random.nextInt(raw.length)] ^= (byte) (1 << random.nextInt(8));
        return raw;
      }
      case 1 -> {
        int minEntry = (int) Math.min(pristine.length, 124L);
        int[] choices = {0, 8, minEntry - 1, pristine.length / 2, pristine.length - 1,
            pristine.length - 32, random.nextInt(pristine.length)};
        int keep = choices[random.nextInt(choices.length)];
        if (keep < 0 || keep >= pristine.length) {
          return null;
        }
        return Arrays.copyOf(pristine, keep);
      }
      case 2 -> {
        raw[random.nextInt(8)] ^= (byte) (1 << random.nextInt(8));
        return raw;
      }
      case 3 -> {
        int version = random.nextInt(65536);
        if (version == u16le(raw, 8)) {
          return null;
        }
        putU16le(raw, 8, version);
        return raw;
      }
      case 4 -> {
        long[] choices = {0L, materialLen == 0 ? 1L : materialLen - 1, materialLen + 1,
            63L, 65L, 0xFFFF_FFFFL, (long) random.nextInt()};
        long forged = choices[random.nextInt(choices.length)] & 0xFFFF_FFFFL;
        if (forged == materialLen) {
          return null;
        }
        putU32le(raw, 80, forged);
        return raw;
      }
      case 5 -> {
        raw[16 + random.nextInt(64)] ^= (byte) (1 << random.nextInt(8));
        return raw;
      }
      default -> {
        if (artifactAt < 0 || artifactAt + 8 > raw.length) {
          return null;
        }
        int at = (int) artifactAt;
        long artifactLen = u64le(raw, at);
        long[] choices = {0L, 1L, artifactLen + 1, Long.MAX_VALUE, random.nextLong()};
        long forged = choices[random.nextInt(choices.length)];
        if (forged == artifactLen) {
          return null;
        }
        putU64le(raw, at, forged);
        return raw;
      }
    }
  }

  /**
   * One same-length surgery over an epoch-bound material: domain
   * downgrade, unknown domain, epoch/unit hex flip or skew, or a
   * dropped epoch/unit line. The layout is preserved, so the gate —
   * not the envelope parser — is the refusing step.
   */
  private static byte[] mutateMaterial(Random random, byte[] pristine) {
    String text = new String(pristine, StandardCharsets.UTF_8);
    int domainAt = text.indexOf("pkg-cas-inc-cache/v");
    int epochAt = text.indexOf("epoch=");
    int unitAt = text.indexOf("unit=");
    if (domainAt < 0 || epochAt < 0 || unitAt < 0) {
      return null;
    }
    switch (random.nextInt(8)) {
      case 0 -> {
        return patched(text, domainAt + "pkg-cas-inc-cache/v".length(), "0");
      }
      case 1 -> {
        return patched(text, text.indexOf("inc-cache"), "xxx-cache");
      }
      case 2 -> {
        return flippedHex(text, epochAt + "epoch=".length());
      }
      case 3 -> {
        return flippedHex(text, unitAt + "unit=".length());
      }
      case 4 -> {
        return patched(text, unitAt, "xxxx=");
      }
      case 5 -> {
        return patched(text, epochAt, "xxxx=");
      }
      case 6 -> {
        String epochHex = text.substring(epochAt + "epoch=".length(), epochAt + "epoch=".length() + 64);
        return patched(text, unitAt + "unit=".length(), epochHex);
      }
      default -> {
        return patched(text, epochAt + "epoch=".length(), "Z");
      }
    }
  }

  /** One malformed key: traversal, blank, skew-case, or bad length. */
  private static String mutateKey(Random random) {
    String[] bad = {
        "../evil",
        "..",
        "/abs",
        "a/b",
        "",
        " ",
        ".",
        INC8_A.toUpperCase(),
        INC8_A.substring(0, 63),
        INC8_A + "00",
        "g".repeat(64),
        INC8_A.substring(0, 32) + "\n" + INC8_A.substring(33),
        "../" + INC8_A,
        "pkgcas-" + INC8_A,
    };
    return bad[random.nextInt(bad.length)];
  }

  /** Overwrites {@code text} at {@code at} with {@code patch}, same length. */
  private static byte[] patched(String text, int at, String patch) {
    String out = text.substring(0, at) + patch + text.substring(at + patch.length());
    return out.getBytes(StandardCharsets.UTF_8);
  }

  /** Flips the hex digit at {@code hexAt} between {@code 0} and {@code 1}. */
  private static byte[] flippedHex(String text, int hexAt) {
    char c = text.charAt(hexAt);
    return patched(text, hexAt, c == '0' ? "1" : "0");
  }

  /** The domain-downgraded copy of one epoch-bound material. */
  private static byte[] downgraded(byte[] material) {
    String text = new String(material, StandardCharsets.UTF_8);
    return patched(text,
        text.indexOf("pkg-cas-inc-cache/v") + "pkg-cas-inc-cache/v".length(), "0");
  }

  /** The epoch-skewed copy of one epoch-bound material. */
  private static byte[] skewedEpoch(byte[] material) {
    String text = new String(material, StandardCharsets.UTF_8);
    return flippedHex(text, text.indexOf("epoch=") + "epoch=".length());
  }

  /** The unit-skewed copy of one epoch-bound material. */
  private static byte[] skewedUnit(byte[] material) {
    String text = new String(material, StandardCharsets.UTF_8);
    return flippedHex(text, text.indexOf("unit=") + "unit=".length());
  }

  /** The deterministic class name materialized for one entry key. */
  private static String classNameFor(String keyHex) {
    return "pkgcas.slice8.K" + keyHex.substring(0, 12);
  }

  /**
   * Builds the minimal valid class for one binary name: a public final
   * class with a default constructor and a static {@code answer()}
   * returning 42. Deterministic per name, so concurrent writers of the
   * same key converge instead of diverging.
   */
  private static byte[] minimalClass(String binaryName) {
    ClassDesc self = ClassDesc.of(binaryName);
    return ClassFile.of().build(self, clb -> {
      clb.withFlags(ClassFile.ACC_PUBLIC | ClassFile.ACC_FINAL | ClassFile.ACC_SUPER);
      clb.withSuperclass(ConstantDescs.CD_Object);
      clb.withMethod("<init>", ConstantDescs.MTD_void, ClassFile.ACC_PUBLIC,
          mb -> mb.withCode(cob -> cob.aload(0)
              .invokespecial(ConstantDescs.CD_Object, "<init>", ConstantDescs.MTD_void)
              .return_()));
      clb.withMethod("answer", MethodTypeDesc.of(ConstantDescs.CD_int),
          ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
          mb -> mb.withCode(cob -> cob.bipush(42).ireturn()));
    });
  }

  /**
   * Proves one materialized artifact is ClassFile-clean and
   * Loader-clean: structural parse, then define plus link in an
   * isolated loader (the HotSpot verifier runs at link time), then
   * invoke the expected answer.
   */
  private static void verifyArtifact(String keyHex, byte[] artifact) throws Exception {
    ClassFile.of().parse(artifact);
    String binaryName = classNameFor(keyHex);
    ClassLoader loader = new ClassLoader(
        PkgCasSlice8Check.class.getClassLoader()) {
      @Override protected Class<?> findClass(String name) {
        if (name.equals(binaryName)) {
          return defineClass(binaryName, artifact, 0, artifact.length);
        }
        throw new IllegalArgumentException("unexpected class: " + name);
      }
    };
    Class<?> loaded = Class.forName(binaryName, true, loader);
    Object answer = loaded.getMethod("answer").invoke(null);
    assertEquals(42, answer, "materialized artifact executes (Loader-check clean)");
  }

  /**
   * Proves one assembled program jar is ClassFile-clean and
   * Loader-clean: every entry parses, every entry defines plus links
   * in one isolated loader, and every entry answers as expected.
   */
  private static void verifyJar(byte[] jar) throws Exception {
    Map<String, byte[]> entries = new LinkedHashMap<>();
    try (ZipInputStream zip = new ZipInputStream(new java.io.ByteArrayInputStream(jar))) {
      ZipEntry entry;
      while ((entry = zip.getNextEntry()) != null) {
        ByteArrayOutputStream buffer = new ByteArrayOutputStream();
        byte[] chunk = new byte[4096];
        int read;
        while ((read = zip.read(chunk)) >= 0) {
          buffer.write(chunk, 0, read);
        }
        entries.put(entry.getName(), buffer.toByteArray());
        zip.closeEntry();
      }
    }
    if (entries.isEmpty()) {
      throw new IllegalStateException("FAILED assembled jar holds no entries");
    }
    Map<String, byte[]> byClass = new HashMap<>();
    for (Map.Entry<String, byte[]> entry : entries.entrySet()) {
      ClassFile.of().parse(entry.getValue());
      if (!entry.getKey().endsWith(".class")) {
        throw new IllegalStateException("FAILED unexpected jar entry: " + entry.getKey());
      }
      byClass.put(entry.getKey().substring(0, entry.getKey().length() - ".class".length())
          .replace('/', '.'), entry.getValue());
    }
    ClassLoader loader = new ClassLoader(
        PkgCasSlice8Check.class.getClassLoader()) {
      @Override protected Class<?> findClass(String name) {
        byte[] bytes = byClass.get(name);
        if (bytes != null) {
          return defineClass(name, bytes, 0, bytes.length);
        }
        throw new IllegalArgumentException("unexpected class: " + name);
      }
    };
    for (String name : byClass.keySet()) {
      Class<?> loaded = Class.forName(name, true, loader);
      Object answer = loaded.getMethod("answer").invoke(null);
      assertEquals(42, answer, "jar entry executes (Loader-check clean)");
    }
  }

  /** The transitive epoch-bound keys for the two-module fork documents. */
  private static Map<String, String> epochKeys(Map<String, String> digests) {
    String keyA = PkgCasModuleCache.sha256Hex(
        epochMaterial("A", digests.get("A"), Map.of()));
    String keyB = PkgCasModuleCache.sha256Hex(
        epochMaterial("B", digests.get("B"), Map.of("A", keyA)));
    Map<String, String> keys = new LinkedHashMap<>();
    keys.put("A", keyA);
    keys.put("B", keyB);
    return Map.copyOf(keys);
  }

  /** The epoch-bound material for one fork module. */
  private static byte[] epochMaterial(String name, String digest, Map<String, String> deps) {
    return PkgCasIncCache.renderEpochMaterial(
        name, digest, ABI, OPT, FP8, BC8, new TreeMap<>(deps), EPOCH8, UNIT8);
  }

  private static Map<String, String> readDigests(Path docs) throws Exception {
    Map<String, String> digests = new LinkedHashMap<>();
    for (String name : List.of("A", "B")) {
      byte[] raw = Files.readAllBytes(docs.resolve(name + ".jstg.json"));
      digests.put(name, PkgCasModuleCache.sha256Hex(raw));
    }
    return Map.copyOf(digests);
  }

  private static Map<String, String> forkEdges() {
    Map<String, String> edges = new LinkedHashMap<>();
    edges.put("B->A", "slice8-ih-b");
    return Map.copyOf(edges);
  }

  private static byte[] bitFlipped(byte[] raw, int at) {
    byte[] copy = raw.clone();
    copy[at] ^= 0x01;
    return copy;
  }

  private static byte[] bytes(String text) {
    return text.getBytes(StandardCharsets.UTF_8);
  }

  private static boolean isKnownStage(String stage) {
    return stage.equals(PkgCasModuleCache.STAGE_MAGIC)
        || stage.equals(PkgCasModuleCache.STAGE_VERSION)
        || stage.equals(PkgCasModuleCache.STAGE_KEY)
        || stage.equals(PkgCasModuleCache.STAGE_DIGEST)
        || stage.equals(PkgCasModuleCache.STAGE_BOUNDS);
  }

  private static int u16le(byte[] raw, int at) {
    return (raw[at] & 0xFF) | ((raw[at + 1] & 0xFF) << 8);
  }

  private static long u32le(byte[] raw, int at) {
    return (raw[at] & 0xFFL)
        | ((raw[at + 1] & 0xFFL) << 8)
        | ((raw[at + 2] & 0xFFL) << 16)
        | ((raw[at + 3] & 0xFFL) << 24);
  }

  private static long u64le(byte[] raw, int at) {
    return u32le(raw, at) | (u32le(raw, at + 4) << 32);
  }

  private static void putU16le(byte[] raw, int at, int value) {
    raw[at] = (byte) value;
    raw[at + 1] = (byte) (value >>> 8);
  }

  private static void putU32le(byte[] raw, int at, long value) {
    raw[at] = (byte) value;
    raw[at + 1] = (byte) (value >>> 8);
    raw[at + 2] = (byte) (value >>> 16);
    raw[at + 3] = (byte) (value >>> 24);
  }

  private static void putU64le(byte[] raw, int at, long value) {
    putU32le(raw, at, value);
    putU32le(raw, at + 4, value >>> 32);
  }

  private static Path writeForkDocs(Path docs, String version) throws Exception {
    Files.createDirectories(docs);
    Files.writeString(docs.resolve("A.jstg.json"),
        docText("A", Map.of(), "slice8-fork-a-" + version), StandardCharsets.UTF_8);
    Files.writeString(docs.resolve("B.jstg.json"),
        docText("B", Map.of("A", "slice8-ih-b"), "slice8-fork-b-" + version),
        StandardCharsets.UTF_8);
    return docs;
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
      List<Path> paths = walk.sorted(Comparator.reverseOrder()).toList();
      for (Path path : paths) {
        Files.deleteIfExists(path);
      }
    }
  }
}
