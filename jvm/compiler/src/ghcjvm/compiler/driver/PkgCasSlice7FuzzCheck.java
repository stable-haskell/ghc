// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.driver.PkgCasIncCache.Codegen;
import ghcjvm.compiler.driver.PkgCasIncCache.IncDiff;
import ghcjvm.compiler.driver.PkgCasIncCache.Outcome;
import ghcjvm.compiler.driver.PkgCasIncCache.Recovery;
import ghcjvm.compiler.driver.PkgCasIncCache.SnapshotCache;
import ghcjvm.compiler.driver.PkgCasModuleCache.CacheCorruptException;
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

/**
 * Focused discriminators for the {@code .pkg-cas} Slice 7 incremental
 * cache (Track #1, Slice 7: transitive boot-closure/flag-fingerprint
 * keying, lock-free atomic CAS snapshot verification, and
 * quarantine-on-corrupt-entry recovery).
 *
 * <ul>
 *   <li>regression: the flag fingerprint, boot-closure key, and
 *       transitive incremental keys match the pinned SHA-256 vectors;
 *       the incremental diff reports exactly the edited branch; the
 *       snapshot cache serves byte-identical verified bytes with zero
 *       new codegen; a corrupt non-live entry quarantines and repairs
 *       to identical bytes while a corrupt live-listed entry refuses
 *       with the file kept.</li>
 *   <li>positive: reader threads hammering live snapshots beside
 *       repairs observe zero torn reads (verified bytes, a clean miss
 *       window, or a refusal — never substituted bytes); every
 *       materialized artifact parses under {@link ClassFile} and links
 *       under an isolated {@link ClassLoader} with the expected
 *       answer.</li>
 *   <li>negative: a seeded stream of bit-flip, truncation,
 *       length-prefix forgery, and dependency-cycle mutations refuses
 *       fail-closed with an attributed stage and then repairs to
 *       identical bytes with a deterministic quarantine specimen; zero
 *       mutations escape as uncaught throwables and none hangs.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 300 java -cp <classes>
 * ghcjvm.compiler.driver.PkgCasSlice7FuzzCheck}. Every leg is bounded;
 * any hang fails via the outer timeout. Two probe modes serve
 * driver-level tests: {@code ... PkgCasSlice7FuzzCheck snapshot
 * <cacheDir> <keyHex>} prints the snapshot verdict, and {@code ...
 * PkgCasSlice7FuzzCheck repair <cacheDir> <keyHex> <materialFile>
 * <artifactFile> [liveRootHex...]} repairs a corrupt non-live entry.
 *
 * <p>See Note [PkgCas Incremental Cache] in {@code PkgCasIncCache}.
 */
public final class PkgCasSlice7FuzzCheck {
  private static final String ABI = PkgCasModuleCache.JSTG_ABI_CURRENT;
  private static final String OPT = "-O1";
  private static final List<String> ARGS = List.of("-DNAME=1", "-XCPP");
  private static final String BOOT7 =
      "f032778d41ca9c17eec60438a0a4a2ef3d0ef5b3d616806deee39d1fdf960120";

  /** Pinned flag fingerprint over the sorted Slice 7 frontend flags. */
  private static final String FP7 =
      "a4c714da477b3b14916682a054377d1bb6f6f1d4258cfc8d5c4be015ba94e8c6";

  /** Pinned boot-closure key over the Slice 7 boot snapshot. */
  private static final String BC7 =
      "a2479e41c0f5891c5daa6a7d170c3d0f04018fe19075514c3cb1689bb348b3bf";

  private static final String DIGEST_A =
      "479f5e2ac731511a278d42ba43ea06d976226063f813023d7e4e01eb1c5f8920";
  private static final String DIGEST_B =
      "b96e2bfbc5b4d812d071affe85b80a16359c142c00e7e8d83445d537c4299fa2";
  private static final String DIGEST_C =
      "e74a1b4403f66f3af8f5dda1bb9e20e514e06b3c6f796497fe6dc7aaebf331ea";
  private static final String INC_A =
      "d15a809ca2934abde3e73294475a057b8418591026f6458f93a73e65a7c5d41b";
  private static final String INC_B =
      "c5dae8f1369190045f9c31bae1f33857815926030a35e98bb9c7e6d248cc88e3";
  private static final String INC_C =
      "bf707e3bfbda952d6c3f183a331adc13c9264d96cb93ffe5d00ae0dc33717f48";
  private static final String FORK_PROGRAM_KEY =
      "2470e00d819b5cce7d16b9012011c1b32c7d4115efa17728109b795294b89238";
  private static final String ORPHAN_PROGRAM_KEY =
      "f7a029e00357ba183f1e81402ceb160e2c357adab589cda1de3ee109e15f3e33";
  private static final String STRAY_KEY =
      "217b69fe984025c0b0c97ee5e5f906dc5c0045eda531b84ddfb41d36ed94b0da";
  private static final String OLD_KEY_A =
      "c68a945a9e9f71be03211300cf63aa442c2d734d5942b5472e046f5bb9cf8bb7";

  /** Seeded mutation count for the negative leg. */
  private static final int MUTATIONS = 512;

  /** Deterministic seed: the batch date, fixed forever. */
  private static final long FUZZ_SEED = 20261128L;

  private PkgCasSlice7FuzzCheck() {}

  public static void main(String[] args) throws Exception {
    if (args.length >= 1 && "snapshot".equals(args[0])) {
      runSnapshot(Arrays.asList(args).subList(1, args.length));
      return;
    }
    if (args.length >= 1 && "repair".equals(args[0])) {
      runRepair(Arrays.asList(args).subList(1, args.length));
      return;
    }
    if (args.length != 0) {
      System.err.println("usage: PkgCasSlice7FuzzCheck [snapshot|repair ...]");
      System.exit(2);
      return;
    }
    Path scratch = Files.createTempDirectory("pkg-cas-slice7-");
    try {
      regressionIncKeyingSnapshotRepair(scratch);
      positiveStressAndLoaderClean(scratch);
      negativeSeededFuzzRepairsClosed(scratch);
      System.out.println("PkgCasSlice7FuzzCheck: 3/3 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /** One live snapshot probe: hit bytes, a clean miss, or a refusal. */
  private static void runSnapshot(List<String> rest) throws Exception {
    if (rest.size() != 2) {
      System.err.println("usage: PkgCasSlice7FuzzCheck snapshot <cacheDir> <keyHex>");
      System.exit(2);
      return;
    }
    Path cacheDir = Path.of(rest.get(0));
    String keyHex = rest.get(1);
    try {
      Optional<byte[]> hit = new SnapshotCache().lookup(cacheDir, keyHex);
      if (hit.isPresent()) {
        System.out.println("hit " + PkgCasModuleCache.sha256Hex(hit.get()));
      } else {
        System.out.println("miss");
      }
    } catch (CacheCorruptException | IOException | IllegalArgumentException e) {
      System.err.println("pkg-cas snapshot refused: " + e.getMessage());
      System.exit(1);
    }
  }

  /** One live repair probe: hit, stored, repaired, or a live refusal. */
  private static void runRepair(List<String> rest) throws Exception {
    if (rest.size() < 4) {
      System.err.println("usage: PkgCasSlice7FuzzCheck repair "
          + "<cacheDir> <keyHex> <materialFile> <artifactFile> [liveRootHex...]");
      System.exit(2);
      return;
    }
    Path cacheDir = Path.of(rest.get(0));
    String keyHex = rest.get(1);
    Path materialFile = Path.of(rest.get(2));
    Path artifactFile = Path.of(rest.get(3));
    List<String> liveRoots = rest.subList(4, rest.size());
    try {
      byte[] material = Files.readAllBytes(materialFile);
      byte[] artifact = Files.readAllBytes(artifactFile);
      Codegen codegen = key -> artifact.clone();
      Recovery recovery = PkgCasIncCache.recover(
          cacheDir, new SnapshotCache(), keyHex, material, codegen, liveRoots);
      String line = recovery.outcome() + " "
          + PkgCasModuleCache.sha256Hex(recovery.bytes());
      if (recovery.quarantined() != null) {
        line += " quarantined " + recovery.quarantined();
      }
      System.out.println("pkg-cas repair: " + line);
    } catch (CacheCorruptException | IOException | IllegalArgumentException e) {
      System.err.println("pkg-cas repair refused: " + e.getMessage());
      System.exit(1);
    }
  }

  /** Regression: pinned keying, diff, snapshots, GC retention, repair. */
  private static void regressionIncKeyingSnapshotRepair(Path scratch) throws Exception {
    assertEquals(BOOT7, PkgCasModuleCache.sha256Hex(bytes("slice7-boot-a")),
        "boot token is the pinned SHA-256");
    assertEquals(FP7, PkgCasIncCache.flagFingerprint(ARGS), "pinned flag fingerprint");
    assertEquals(FP7, PkgCasIncCache.flagFingerprint(List.of("-XCPP", "-DNAME=1")),
        "flag order is irrelevant");
    if (PkgCasIncCache.flagFingerprint(List.of("-XCPP")).equals(FP7)) {
      throw new IllegalStateException("FAILED a dropped flag must move the fingerprint");
    }
    assertEquals(BC7, PkgCasIncCache.bootClosureKey(List.of(BOOT7)), "pinned boot closure");
    String bootB = PkgCasModuleCache.sha256Hex(bytes("slice7-boot-b"));
    assertEquals(PkgCasIncCache.bootClosureKey(List.of(BOOT7, bootB)),
        PkgCasIncCache.bootClosureKey(List.of(bootB, BOOT7)), "boot order is irrelevant");
    if (PkgCasIncCache.bootClosureKey(List.of(BOOT7, bootB)).equals(BC7)) {
      throw new IllegalStateException("FAILED a changed boot snapshot must move the closure");
    }
    Path cache = scratch.resolve("reg");
    Files.createDirectories(cache);
    Path docs = scratch.resolve("fork-docs");
    writeForkDocs(docs, "v1");
    Map<String, String> digests = readDigests(docs);
    assertEquals(DIGEST_A, digests.get("A"), "pinned document digest A");
    assertEquals(DIGEST_B, digests.get("B"), "pinned document digest B");
    assertEquals(DIGEST_C, digests.get("C"), "pinned document digest C");
    Map<String, String> keys = incKeys(digests);
    assertEquals(INC_A, keys.get("A"), "pinned incremental key A");
    assertEquals(INC_B, keys.get("B"), "pinned incremental key B");
    assertEquals(INC_C, keys.get("C"), "pinned incremental key C");
    assertEquals(INC_A, PkgCasModuleCache.sha256Hex(
        PkgCasIncCache.renderIncMaterial(
            "A", digests.get("A"), ABI, OPT, FP7, BC7, Map.of())),
        "incremental key renders its material");
    if (PkgCasIncCache.incKey(
        "B", digests.get("B"), ABI, OPT, ARGS, Map.of("A", INC_A), List.of(BOOT7, BOOT7))
        .equals(INC_B)) {
      throw new IllegalStateException("FAILED a doubled boot closure must move the key");
    }
    Path oldDocs = scratch.resolve("fork-docs-v0");
    writeForkDocs(oldDocs, "v0");
    Map<String, String> oldKeys = incKeys(readDigests(oldDocs));
    assertEquals(OLD_KEY_A, oldKeys.get("A"), "pinned superseded key A");
    IncDiff edit = PkgCasIncCache.incrementalChanged(oldKeys, keys);
    assertEquals(List.of("A", "B", "C"), edit.changed(), "the edit moves the whole branch");
    assertEquals(List.of(), edit.removed(), "nothing vanishes on a payload edit");
    Map<String, String> dropped = new TreeMap<>(keys);
    dropped.remove("C");
    IncDiff cut = PkgCasIncCache.incrementalChanged(keys, dropped);
    assertEquals(List.of(), cut.changed(), "dropping a leaf moves no survivor");
    assertEquals(List.of("C"), cut.removed(), "the dropped leaf is reported");
    IncDiff empty = PkgCasIncCache.incrementalChanged(null, null);
    assertEquals(List.of(), empty.changed(), "empty diff is empty");
    assertEquals(List.of(), empty.removed(), "empty diff removes nothing");
    SnapshotCache snapshots = new SnapshotCache();
    Map<String, byte[]> artifacts = new LinkedHashMap<>();
    Map<String, byte[]> materials = new LinkedHashMap<>();
    for (String name : List.of("A", "B", "C")) {
      Map<String, String> bound = name.equals("A")
          ? Map.of() : Map.of("A", keys.get("A"));
      byte[] material = PkgCasIncCache.renderIncMaterial(
          name, digests.get(name), ABI, OPT, FP7, BC7, new TreeMap<>(bound));
      String key = keys.get(name);
      assertEquals(key, PkgCasModuleCache.sha256Hex(material), "material renders the key");
      byte[] artifact = minimalClass(classNameFor(key));
      PkgCasModuleCache.store(cache, key, material, artifact);
      artifacts.put(key, artifact);
      materials.put(key, material);
    }
    int[] codegenCalls = {0};
    Codegen codegen = key -> {
      codegenCalls[0]++;
      byte[] known = artifacts.get(key);
      if (known == null) {
        throw new IOException("unknown key " + key);
      }
      return known.clone();
    };
    if (snapshots.lookup(cache, INC_A).isEmpty()) {
      throw new IllegalStateException("FAILED stored module must snapshot-hit");
    }
    assertEquals(1, snapshots.size(), "one snapshot installed");
    Recovery hit = PkgCasIncCache.recover(
        cache, snapshots, INC_A, materials.get(INC_A), codegen, List.of());
    assertEquals(Outcome.HIT, hit.outcome(), "stored entry recovers as a hit");
    assertEquals(null, hit.quarantined(), "a hit names no specimen");
    assertTrue(Arrays.equals(artifacts.get(INC_A), hit.bytes()), "hit bytes identical");
    assertEquals(0, codegenCalls[0], "a hit runs zero codegen calls");
    assertTrue(Arrays.equals(artifacts.get(INC_A),
        snapshots.lookup(cache, INC_A).orElseThrow()), "snapshot repeats identical bytes");
    byte[] strayMaterial = PkgCasIncCache.renderIncMaterial("Stray",
        PkgCasModuleCache.sha256Hex(bytes("slice7-stray")), ABI, OPT, FP7, BC7, Map.of());
    assertEquals(STRAY_KEY, PkgCasModuleCache.sha256Hex(strayMaterial), "pinned stray key");
    byte[] strayArtifact = minimalClass(classNameFor(STRAY_KEY));
    Recovery stored = PkgCasIncCache.recover(
        cache, snapshots, STRAY_KEY, strayMaterial,
        key -> strayArtifact.clone(), List.of());
    assertEquals(Outcome.MISS_STORED, stored.outcome(), "absent entry stores");
    assertTrue(Arrays.equals(strayArtifact, stored.bytes()), "stored bytes identical");
    Recovery storedAgain = PkgCasIncCache.recover(
        cache, snapshots, STRAY_KEY, strayMaterial,
        key -> { throw new IOException("must not run"); }, List.of());
    assertEquals(Outcome.HIT, storedAgain.outcome(), "stored entry hits with no codegen");
    snapshots.invalidate(STRAY_KEY);
    assertTrue(Arrays.equals(strayArtifact,
        snapshots.lookup(cache, STRAY_KEY).orElseThrow()), "invalidated snapshot reloads");
    String programDigest = PkgCasDriverCache.programDigestHex(
        digests, forkEdges(), List.of(BOOT7));
    byte[] programMaterial = PkgCasModuleCache.renderMaterial(
        PkgCasDriverCache.PROGRAM_MODULE, programDigest, ABI, OPT, ARGS,
        new TreeMap<>(keys));
    assertEquals(FORK_PROGRAM_KEY, PkgCasModuleCache.sha256Hex(programMaterial),
        "pinned inc-bound program key");
    byte[] programBytes = minimalClass(classNameFor(FORK_PROGRAM_KEY));
    PkgCasDriverCache.storeProgram(cache,
        new PkgCasDriverCache.ProgramEntry(FORK_PROGRAM_KEY, programMaterial), programBytes);
    artifacts.put(FORK_PROGRAM_KEY, programBytes);
    materials.put(FORK_PROGRAM_KEY, programMaterial);
    PkgCasGc.GcPlan gcPlan = PkgCasGc.plan(cache, List.of(FORK_PROGRAM_KEY));
    assertEquals(Set.of(FORK_PROGRAM_KEY, INC_A, INC_B, INC_C),
        gcPlan.reachable(), "reachable is exactly the incremental closure");
    PkgCasGc.GcReport report = PkgCasGc.collect(cache, List.of(FORK_PROGRAM_KEY));
    assertEquals(4, report.retainedEntries(), "four live entries retained");
    assertEquals(List.of(STRAY_KEY), report.reclaimed(), "the stray entry reclaims");
    assertTrue(Arrays.equals(programBytes,
        PkgCasDriverCache.lookupProgram(cache, FORK_PROGRAM_KEY).orElseThrow()),
        "program bytes identical after collection");
    Path moduleB = cache.resolve(INC_B + ".pkgmod");
    byte[] pristineB = Files.readAllBytes(moduleB);
    Files.write(moduleB, bitFlipped(pristineB, pristineB.length / 2));
    Recovery repaired = PkgCasIncCache.recover(
        cache, snapshots, INC_B, materials.get(INC_B), codegen, List.of(FORK_PROGRAM_KEY));
    assertEquals(Outcome.REPAIRED, repaired.outcome(), "corrupt non-live entry repairs");
    assertTrue(Arrays.equals(artifacts.get(INC_B), repaired.bytes()), "repaired bytes identical");
    assertEquals(INC_B + ".bad", repaired.quarantined().getFileName().toString(),
        "the specimen keeps the deterministic name");
    assertEquals(List.of(INC_B + ".bad"), PkgCasIncCache.quarantineNames(cache),
        "exactly one specimen quarantined");
    assertTrue(Arrays.equals(artifacts.get(INC_B),
        PkgCasModuleCache.lookup(cache, INC_B).orElseThrow()), "entry verifies after repair");
    assertTrue(Arrays.equals(artifacts.get(INC_B),
        snapshots.lookup(cache, INC_B).orElseThrow()), "snapshot serves repaired bytes");
    Path programFile = cache.resolve(FORK_PROGRAM_KEY + ".pkgmod");
    byte[] pristineProgram = Files.readAllBytes(programFile);
    Files.write(programFile, bitFlipped(pristineProgram, pristineProgram.length / 2));
    try {
      PkgCasIncCache.recover(
          cache, snapshots, FORK_PROGRAM_KEY, materials.get(FORK_PROGRAM_KEY),
          codegen, List.of(FORK_PROGRAM_KEY));
      throw new IllegalStateException("live-listed corrupt entry repaired");
    } catch (CacheCorruptException e) {
      assertTrue(e.getMessage().contains(e.stage()), "live refusal carries attribution");
      assertTrue(e.getMessage().contains("live entry corrupt"), "live refusal names the rule");
    }
    assertTrue(Files.exists(programFile), "refused live entry is kept for repair");
    assertEquals(List.of(INC_B + ".bad"), PkgCasIncCache.quarantineNames(cache),
        "a refused repair quarantines nothing");
    Files.write(programFile, pristineProgram);
    try {
      PkgCasIncCache.recover(cache, snapshots, "not-a-digest", materials.get(INC_A),
          codegen, List.of());
      throw new IllegalStateException("malformed key accepted");
    } catch (IllegalArgumentException expected) {
      assertTrue(expected.getMessage().contains("64-hex"), "malformed key attributed");
    }
    try {
      PkgCasIncCache.recover(cache, snapshots, STRAY_KEY, materials.get(INC_A),
          key -> artifacts.get(INC_B).clone(), List.of());
      throw new IllegalStateException("skew material stored");
    } catch (IllegalArgumentException expected) {
      assertTrue(expected.getMessage().contains("another key"), "key skew attributed");
    }
    if (Files.exists(cache.resolve(STRAY_KEY + ".pkgmod"))) {
      throw new IllegalStateException("FAILED a skew store must write nothing");
    }
    try {
      PkgCasIncCache.recover(cache, snapshots, OLD_KEY_A, materials.get(INC_A),
          key -> new byte[0], List.of());
      throw new IllegalStateException("empty codegen stored");
    } catch (IOException expected) {
      assertTrue(expected.getMessage().contains("no bytes"), "empty codegen attributed");
    }
    System.out.println(
        "slice7 regression: transitive keying pins the closure; "
            + "snapshots hit with zero codegen; quarantine repairs non-live entries");
    System.out.println(
        "slice7 recovered: " + repaired.quarantined().getFileName());
  }

  /** Positive: reader stress beside repairs, with ClassFile/Loader-clean artifacts. */
  private static void positiveStressAndLoaderClean(Path scratch) throws Exception {
    Path cache = scratch.resolve("race");
    Files.createDirectories(cache);
    Path docs = scratch.resolve("race-docs");
    writeForkDocs(docs, "v1");
    Map<String, String> digests = readDigests(docs);
    Map<String, String> keys = incKeys(digests);
    Map<String, byte[]> artifacts = new LinkedHashMap<>();
    Map<String, byte[]> materials = new LinkedHashMap<>();
    SnapshotCache snapshots = new SnapshotCache();
    List<String> live = new ArrayList<>();
    for (String name : List.of("A", "B", "C")) {
      Map<String, String> bound = name.equals("A")
          ? Map.of() : Map.of("A", keys.get("A"));
      byte[] material = PkgCasIncCache.renderIncMaterial(
          name, digests.get(name), ABI, OPT, FP7, BC7, new TreeMap<>(bound));
      PkgCasModuleCache.store(cache, keys.get(name), material, minimalClass(classNameFor(keys.get(name))));
      artifacts.put(keys.get(name), minimalClass(classNameFor(keys.get(name))));
      materials.put(keys.get(name), material);
      live.add(keys.get(name));
    }
    String programDigest = PkgCasDriverCache.programDigestHex(
        digests, forkEdges(), List.of(BOOT7));
    byte[] programMaterial = PkgCasModuleCache.renderMaterial(
        PkgCasDriverCache.PROGRAM_MODULE, programDigest, ABI, OPT, ARGS,
        new TreeMap<>(keys));
    PkgCasDriverCache.storeProgram(cache,
        new PkgCasDriverCache.ProgramEntry(FORK_PROGRAM_KEY, programMaterial),
        minimalClass(classNameFor(FORK_PROGRAM_KEY)));
    artifacts.put(FORK_PROGRAM_KEY, minimalClass(classNameFor(FORK_PROGRAM_KEY)));
    materials.put(FORK_PROGRAM_KEY, programMaterial);
    live.add(FORK_PROGRAM_KEY);
    for (String key : live) {
      assertTrue(Arrays.equals(artifacts.get(key),
          snapshots.lookup(cache, key).orElseThrow()), "live snapshot installs");
    }
    Codegen codegen = key -> {
      byte[] known = artifacts.get(key);
      if (known == null) {
        throw new IOException("unknown key " + key);
      }
      return known.clone();
    };
    int readers = 8;
    int iterations = 300;
    ExecutorService pool = Executors.newFixedThreadPool(readers + 2);
    try {
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(readers);
      AtomicReference<Throwable> failure = new AtomicReference<>();
      for (int r = 0; r < readers; r++) {
        final int slot = r;
        pool.submit(() -> {
          try {
            start.await();
            for (int i = 0; i < iterations; i++) {
              String key = live.get((i + slot) % live.size());
              Optional<byte[]> got = snapshots.lookup(cache, key);
              if (got.isEmpty()) {
                throw new IllegalStateException("live key missed under repair: " + key);
              }
              if (!Arrays.equals(artifacts.get(key), got.get())) {
                throw new IllegalStateException("live bytes changed under repair: " + key);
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
      for (int round = 0; round < 5; round++) {
        for (String key : live) {
          Recovery again = PkgCasIncCache.recover(
              cache, snapshots, key, materials.get(key), codegen, List.of());
          assertEquals(Outcome.HIT, again.outcome(), "live entry stays a hit");
        }
      }
      assertTrue(done.await(120, TimeUnit.SECONDS), "readers finish beside repairs");
      if (failure.get() != null) {
        throw new IllegalStateException(
            "reader observed corruption: " + failure.get(), failure.get());
      }
    } finally {
      pool.shutdownNow();
    }
    System.out.println("slice7 stress: 8 readers observed zero torn snapshots");
    Path tornCache = scratch.resolve("torn");
    Files.createDirectories(tornCache);
    SnapshotCache tornSnapshots = new SnapshotCache();
    String tornKey = PkgCasModuleCache.sha256Hex(PkgCasIncCache.renderIncMaterial(
        "Torn", PkgCasModuleCache.sha256Hex(bytes("slice7-torn-doc")),
        ABI, OPT, FP7, BC7, Map.of()));
    byte[] tornMaterial = PkgCasIncCache.renderIncMaterial(
        "Torn", PkgCasModuleCache.sha256Hex(bytes("slice7-torn-doc")),
        ABI, OPT, FP7, BC7, Map.of());
    byte[] tornArtifact = minimalClass(classNameFor(tornKey));
    PkgCasModuleCache.store(tornCache, tornKey, tornMaterial, tornArtifact);
    Path tornFile = tornCache.resolve(tornKey + ".pkgmod");
    byte[] pristineTorn = Files.readAllBytes(tornFile);
    Codegen tornCodegen = key -> tornArtifact.clone();
    int rounds = 200;
    AtomicInteger tornHits = new AtomicInteger();
    AtomicInteger tornMisses = new AtomicInteger();
    AtomicInteger tornRefusals = new AtomicInteger();
    AtomicInteger wrongBytes = new AtomicInteger();
    ExecutorService tornPool = Executors.newFixedThreadPool(5);
    try {
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(4);
      AtomicReference<Throwable> failure = new AtomicReference<>();
      for (int r = 0; r < 4; r++) {
        tornPool.submit(() -> {
          try {
            start.await();
            for (int i = 0; i < rounds; i++) {
              try {
                Optional<byte[]> got = tornSnapshots.lookup(tornCache, tornKey);
                if (got.isEmpty()) {
                  tornMisses.incrementAndGet();
                } else if (Arrays.equals(tornArtifact, got.get())) {
                  tornHits.incrementAndGet();
                } else {
                  wrongBytes.incrementAndGet();
                }
              } catch (CacheCorruptException e) {
                tornRefusals.incrementAndGet();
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
      for (int i = 0; i < rounds; i++) {
        if (i % 2 == 0) {
          byte[] corrupt = pristineTorn.clone();
          corrupt[pristineTorn.length / 2] ^= 0x01;
          Files.write(tornFile, corrupt);
        } else {
          Files.write(tornFile, pristineTorn);
        }
        Recovery outcome = PkgCasIncCache.recover(
            tornCache, tornSnapshots, tornKey, tornMaterial, tornCodegen, List.of());
        if (outcome.outcome() != Outcome.REPAIRED && outcome.outcome() != Outcome.HIT) {
          throw new IllegalStateException("FAILED torn repair must settle, got " + outcome);
        }
        assertTrue(Arrays.equals(tornArtifact, outcome.bytes()), "torn repair bytes identical");
      }
      assertTrue(done.await(120, TimeUnit.SECONDS), "torn readers finish");
      if (failure.get() != null) {
        throw new IllegalStateException(
            "torn reader failed: " + failure.get(), failure.get());
      }
    } finally {
      tornPool.shutdownNow();
    }
    assertEquals(0, wrongBytes.get(), "no torn read ever substitutes bytes");
    assertTrue(tornHits.get() + tornMisses.get() + tornRefusals.get() == 4 * rounds,
        "every torn read is classified");
    System.out.println("slice7 torn: " + tornHits.get() + " hits, " + tornMisses.get()
        + " clean misses, " + tornRefusals.get() + " refusals, 0 substituted");
    Path raceCache = scratch.resolve("repair-race");
    Files.createDirectories(raceCache);
    SnapshotCache raceSnapshots = new SnapshotCache();
    Map<String, byte[]> raceArtifacts = new LinkedHashMap<>();
    Map<String, byte[]> raceMaterials = new LinkedHashMap<>();
    List<String> raceKeys = new ArrayList<>();
    for (int i = 0; i < 8; i++) {
      String digest = PkgCasModuleCache.sha256Hex(bytes("slice7-race-doc-" + i));
      byte[] material = PkgCasIncCache.renderIncMaterial(
          "Race" + i, digest, ABI, OPT, FP7, BC7, Map.of());
      String key = PkgCasModuleCache.sha256Hex(material);
      PkgCasModuleCache.store(raceCache, key, material, minimalClass(classNameFor(key)));
      raceArtifacts.put(key, minimalClass(classNameFor(key)));
      raceMaterials.put(key, material);
      raceKeys.add(key);
    }
    ExecutorService racePool = Executors.newFixedThreadPool(4);
    try {
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(4);
      AtomicReference<Throwable> failure = new AtomicReference<>();
      for (int r = 0; r < 4; r++) {
        final int slot = r;
        racePool.submit(() -> {
          try {
            start.await();
            for (int i = 0; i < 40; i++) {
              for (int k = slot; k < raceKeys.size(); k += 4) {
                String key = raceKeys.get(k);
                Path file = raceCache.resolve(key + ".pkgmod");
                byte[] raw = Files.readAllBytes(file);
                raw[raw.length / 2] ^= (byte) (1 << (i % 8));
                Files.write(file, raw);
                Recovery outcome = PkgCasIncCache.recover(
                    raceCache, raceSnapshots, key, raceMaterials.get(key),
                    q -> raceArtifacts.get(q).clone(), List.of());
                if (outcome.outcome() != Outcome.REPAIRED
                    && outcome.outcome() != Outcome.HIT) {
                  throw new IllegalStateException("FAILED race repair must settle for " + key);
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
      assertTrue(done.await(180, TimeUnit.SECONDS), "race repairs finish");
      if (failure.get() != null) {
        throw new IllegalStateException(
            "race repair failed: " + failure.get(), failure.get());
      }
    } finally {
      racePool.shutdownNow();
    }
    for (String key : raceKeys) {
      assertTrue(Arrays.equals(raceArtifacts.get(key),
          PkgCasModuleCache.lookup(raceCache, key).orElseThrow()),
          "race entry verifies after concurrent repairs");
    }
    assertTrue(PkgCasIncCache.quarantineNames(raceCache).size() >= 8,
        "every raced key leaves a specimen");
    for (String key : live) {
      verifyArtifact(key, PkgCasModuleCache.lookup(cache, key).orElseThrow());
    }
    System.out.println(
        "slice7 positive: concurrent repair beside readers leaves zero torn snapshots; "
            + "ClassFile parses and the Loader links every live artifact clean");
  }

  /** Negative: seeded corruption refuses with attribution, then repairs byte-identical. */
  private static void negativeSeededFuzzRepairsClosed(Path scratch) throws Exception {
    Path cache = scratch.resolve("fuzz");
    Files.createDirectories(cache);
    Path docs = scratch.resolve("fuzz-docs");
    writeForkDocs(docs, "v1");
    Map<String, String> digests = readDigests(docs);
    Map<String, String> keys = incKeys(digests);
    SnapshotCache snapshots = new SnapshotCache();
    Map<String, byte[]> artifacts = new LinkedHashMap<>();
    Map<String, byte[]> materials = new LinkedHashMap<>();
    byte[] materialA = PkgCasIncCache.renderIncMaterial(
        "A", digests.get("A"), ABI, OPT, FP7, BC7, Map.of());
    artifacts.put(INC_A, minimalClass(classNameFor(INC_A)));
    materials.put(INC_A, materialA);
    String programDigest = PkgCasDriverCache.programDigestHex(
        digests, forkEdges(), List.of(BOOT7));
    byte[] programMaterial = PkgCasModuleCache.renderMaterial(
        PkgCasDriverCache.PROGRAM_MODULE, programDigest, ABI, OPT, ARGS,
        new TreeMap<>(keys));
    assertEquals(FORK_PROGRAM_KEY, PkgCasModuleCache.sha256Hex(programMaterial),
        "fuzz program key is the pinned vector");
    artifacts.put(FORK_PROGRAM_KEY, minimalClass(classNameFor(FORK_PROGRAM_KEY)));
    materials.put(FORK_PROGRAM_KEY, programMaterial);
    PkgCasModuleCache.store(cache, INC_A, materialA, artifacts.get(INC_A));
    PkgCasDriverCache.storeProgram(cache,
        new PkgCasDriverCache.ProgramEntry(FORK_PROGRAM_KEY, programMaterial),
        artifacts.get(FORK_PROGRAM_KEY));
    Codegen codegen = key -> {
      byte[] known = artifacts.get(key);
      if (known == null) {
        throw new IOException("unknown key " + key);
      }
      return known.clone();
    };
    Path programFile = cache.resolve(FORK_PROGRAM_KEY + ".pkgmod");
    Path moduleFile = cache.resolve(INC_A + ".pkgmod");
    byte[] pristineProgram = Files.readAllBytes(programFile);
    byte[] pristineModule = Files.readAllBytes(moduleFile);
    Random random = new Random(FUZZ_SEED);
    Map<String, Integer> stages = new TreeMap<>();
    int effective = 0;
    int guard = 0;
    int repaired = 0;
    while (effective < MUTATIONS && guard++ < MUTATIONS * 50) {
      boolean program = random.nextBoolean();
      String key = program ? FORK_PROGRAM_KEY : INC_A;
      byte[] pristine = program ? pristineProgram : pristineModule;
      byte[] mutated = mutate(random, pristine);
      if (mutated == null || Arrays.equals(pristine, mutated)) {
        continue;
      }
      Path file = program ? programFile : moduleFile;
      Files.write(file, mutated);
      String label = (program ? "program" : "module") + " mutation #" + effective;
      try {
        PkgCasModuleCache.lookup(cache, key);
        throw new IllegalStateException(label + " accepted");
      } catch (CacheCorruptException e) {
        String stage = e.stage();
        if (!isKnownStage(stage)) {
          throw new IllegalStateException(label + " unattributed stage: " + stage);
        }
        if (!e.getMessage().contains(stage)) {
          throw new IllegalStateException(label + " carries no attribution");
        }
        stages.merge(stage, 1, Integer::sum);
      }
      String liveRoot = program ? INC_A : FORK_PROGRAM_KEY;
      Recovery outcome = PkgCasIncCache.recover(
          cache, snapshots, key, materials.get(key), codegen, List.of(liveRoot));
      assertEquals(Outcome.REPAIRED, outcome.outcome(), label + " must repair");
      assertTrue(Arrays.equals(artifacts.get(key), outcome.bytes()), label + " bytes identical");
      verifyArtifact(key, outcome.bytes());
      repaired++;
      effective++;
    }
    assertEquals(MUTATIONS, effective, "every seeded mutation is effective");
    assertTrue(stages.size() >= 3, "fuzz covers at least three refusal stages, got " + stages);
    assertEquals(MUTATIONS, repaired, "every refused mutation repairs");
    assertEquals(MUTATIONS, PkgCasIncCache.quarantineNames(cache).size(),
        "every repair leaves exactly one specimen");
    Files.write(programFile, pristineProgram);
    Files.write(moduleFile, pristineModule);
    int cycleRefusals = 0;
    for (int i = 0; i < 32; i++) {
      String digestA = PkgCasModuleCache.sha256Hex(bytes("slice7-cyc-a-" + i));
      String digestB = PkgCasModuleCache.sha256Hex(bytes("slice7-cyc-b-" + i));
      PkgCasModuleCache.ModuleSpec specA =
          new PkgCasModuleCache.ModuleSpec("CycA" + i, digestA, List.of("CycB" + i));
      PkgCasModuleCache.ModuleSpec specB =
          new PkgCasModuleCache.ModuleSpec("CycB" + i, digestB, List.of("CycA" + i));
      for (List<PkgCasModuleCache.ModuleSpec> order : List.of(
          List.of(specA, specB), List.of(specB, specA))) {
        try {
          PkgCasModuleCache.compileModules(cache, ABI, OPT, List.of(), order,
              spec -> bytes("slice7-cyc-" + spec.name()));
          throw new IllegalStateException("cyclic schedule accepted");
        } catch (IllegalArgumentException e) {
          assertTrue(e.getMessage().contains("unknown dependency"),
              "cycle names the missing order: " + e.getMessage());
          cycleRefusals++;
        }
      }
      try {
        new PkgCasModuleCache.ModuleSpec("Self" + i, digestA, List.of("Self" + i));
        throw new IllegalStateException("self edge accepted");
      } catch (IllegalArgumentException e) {
        assertTrue(e.getMessage().contains("must not depend on itself"),
            "self edge attributed: " + e.getMessage());
        cycleRefusals++;
      }
    }
    assertEquals(32 * 3, cycleRefusals, "every cycle mutation refuses");
    Path cycleDocs = scratch.resolve("cycle-docs");
    writeCycleDocs(cycleDocs, "a-1", "b-1");
    PkgCasDriverCache.ProgramPlan first = planCycle(cycleDocs);
    PkgCasDriverCache.ProgramPlan cycleAgain = planCycle(cycleDocs);
    assertEquals(first.program().keyHex(), cycleAgain.program().keyHex(),
        "document cycle replans deterministically");
    try {
      PkgCasGc.plan(cache, List.of("not-a-digest"));
      throw new IllegalStateException("malformed root accepted");
    } catch (IllegalArgumentException expected) {
      assertTrue(expected.getMessage().contains("64-hex"), "malformed root attributed");
    }
    String missing = PkgCasModuleCache.sha256Hex(bytes("slice7-never-stored"));
    try {
      PkgCasGc.plan(cache, List.of(missing));
      throw new IllegalStateException("missing root accepted");
    } catch (IOException expected) {
      assertTrue(expected.getMessage().contains("missing"), "missing root attributed");
    }
    Files.write(programFile, bitFlipped(pristineProgram, pristineProgram.length / 2));
    try {
      PkgCasGc.collect(cache, List.of(FORK_PROGRAM_KEY));
      throw new IllegalStateException("corrupt-root collection proceeded");
    } catch (CacheCorruptException e) {
      assertTrue(e.getMessage().contains(e.stage()), "corrupt root attributed");
    }
    assertTrue(Files.exists(programFile), "corrupt root entry kept for repair");
    Files.write(programFile, pristineProgram);
    assertTrue(Arrays.equals(artifacts.get(FORK_PROGRAM_KEY),
        PkgCasDriverCache.lookupProgram(cache, FORK_PROGRAM_KEY).orElseThrow()),
        "program entry byte-identical after fuzz");
    assertTrue(Arrays.equals(artifacts.get(INC_A),
        PkgCasModuleCache.lookup(cache, INC_A).orElseThrow()),
        "sibling module entry unaffected by fuzz");
    System.out.println("slice7 negative: " + MUTATIONS
        + " seeded mutations refuse fail-closed and repair byte-identical, "
        + "0 uncaught, 0 hangs");
    System.out.println("slice7 fuzz stages: " + stages);
  }

  /**
   * One seeded mutation over entry bytes: bit-flip, truncation,
   * magic/version skew, or length-prefix forgery. Returns the mutated
   * copy, or null (the caller redraws) when the draw is a no-op or
   * the entry is too small for the drawn class.
   */
  private static byte[] mutate(Random random, byte[] pristine) {
    if (pristine.length < 124) {
      return null;
    }
    byte[] raw = pristine.clone();
    long materialLen = u32le(raw, 80) & 0xFFFF_FFFFL;
    long artifactAt = 84 + materialLen + 8;
    switch (random.nextInt(6)) {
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

  /** The deterministic class name materialized for one entry key. */
  private static String classNameFor(String keyHex) {
    return "pkgcas.slice7.K" + keyHex.substring(0, 12);
  }

  /**
   * Builds the minimal valid class for one binary name: a public final
   * class with a default constructor and a static {@code answer()}
   * returning 42. Deterministic per name, so concurrent repairs of the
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
        PkgCasSlice7FuzzCheck.class.getClassLoader()) {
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

  /** The transitive incremental keys for the three-module fork documents. */
  private static Map<String, String> incKeys(Map<String, String> digests) {
    String keyA = PkgCasIncCache.incKey(
        "A", digests.get("A"), ABI, OPT, ARGS, Map.of(), List.of(BOOT7));
    Map<String, String> bound = new TreeMap<>();
    bound.put("A", keyA);
    String keyB = PkgCasIncCache.incKey(
        "B", digests.get("B"), ABI, OPT, ARGS, bound, List.of(BOOT7));
    String keyC = PkgCasIncCache.incKey(
        "C", digests.get("C"), ABI, OPT, ARGS, bound, List.of(BOOT7));
    Map<String, String> keys = new LinkedHashMap<>();
    keys.put("A", keyA);
    keys.put("B", keyB);
    keys.put("C", keyC);
    return Map.copyOf(keys);
  }

  private static Map<String, String> readDigests(Path docs) throws Exception {
    Map<String, String> digests = new LinkedHashMap<>();
    for (String name : List.of("A", "B", "C")) {
      byte[] raw = Files.readAllBytes(docs.resolve(name + ".jstg.json"));
      digests.put(name, PkgCasModuleCache.sha256Hex(raw));
    }
    return Map.copyOf(digests);
  }

  private static Map<String, String> forkEdges() {
    Map<String, String> edges = new LinkedHashMap<>();
    edges.put("B->A", "slice7-ih-b");
    edges.put("C->A", "slice7-ih-c");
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

  private static void writeForkDocs(Path docs, String version) throws Exception {
    Files.createDirectories(docs);
    Files.writeString(docs.resolve("A.jstg.json"),
        docText("A", Map.of(), "slice7-fork-a-" + version), StandardCharsets.UTF_8);
    Files.writeString(docs.resolve("B.jstg.json"),
        docText("B", Map.of("A", "slice7-ih-b"), "slice7-fork-b-" + version),
        StandardCharsets.UTF_8);
    Files.writeString(docs.resolve("C.jstg.json"),
        docText("C", Map.of("A", "slice7-ih-c"), "slice7-fork-c-" + version),
        StandardCharsets.UTF_8);
  }

  private static void writeCycleDocs(Path docs, String aVersion, String bVersion)
      throws Exception {
    Files.createDirectories(docs);
    Files.writeString(docs.resolve("A.jstg.json"),
        docText("A", Map.of("B", "slice7-ih-cycle-a"), "slice7-cycle-a-" + aVersion),
        StandardCharsets.UTF_8);
    Files.writeString(docs.resolve("B.jstg.json"),
        docText("B", Map.of("A", "slice7-ih-cycle-b"), "slice7-cycle-b-" + bVersion),
        StandardCharsets.UTF_8);
  }

  private static PkgCasDriverCache.ProgramPlan planCycle(Path docs) throws Exception {
    return PkgCasDriverCache.planForDocuments(
        List.of(docs.resolve("A.jstg.json"), docs.resolve("B.jstg.json")),
        ABI, OPT, List.of(), List.of(BOOT7));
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
