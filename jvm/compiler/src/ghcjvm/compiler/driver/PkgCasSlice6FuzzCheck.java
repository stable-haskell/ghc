// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.driver.PkgCasModuleCache.CacheCorruptException;
import java.io.IOException;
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
import java.util.concurrent.atomic.AtomicReference;

/**
 * Focused discriminators for the {@code .pkg-cas} Slice 6 collector
 * (Track #1, Slice 6: deterministic root-preserving pruning, warm-worker
 * reuse, and corrupt-entry fuzzing).
 *
 * <ul>
 *   <li>regression: the collector retains exactly the reachable
 *       transitive closure (live program root plus its module keys)
 *       and reclaims every orphan byte; an empty root set is the
 *       documented deterministic wipe; the pinned three-module fork
 *       vector matches the independent SHA-256 computation; a
 *       same-JVM replan (the warm worker's second request) hits with
 *       zero codegen calls.</li>
 *   <li>positive: reader threads hammering live keys while the
 *       collector plans and deletes beside them observe zero live
 *       corruption — every live lookup hits with byte-identical bytes
 *       and the reclaimed set is exactly the orphans.</li>
 *   <li>negative: a seeded stream of bit-flip, truncation,
 *       length-prefix forgery, and dependency-cycle mutations refuses
 *       fail-closed with an attributed stage; zero mutations escape as
 *       uncaught throwables and none hangs. A corrupt live root aborts
 *       a collection before anything is deleted.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <classes>
 * ghcjvm.compiler.driver.PkgCasSlice6FuzzCheck}. Every leg is bounded;
 * any hang fails via the outer timeout. A second mode runs one live
 * collection for driver-level tests: {@code ... PkgCasSlice6FuzzCheck
 * gc <cacheDir> <rootKeyHex>...} prints the reclaimed report (exit 0)
 * or the refusal attribution (exit 1).
 *
 * <p>See Note [PkgCas GC] in {@code PkgCasGc}.
 */
public final class PkgCasSlice6FuzzCheck {
  private static final String ABI = PkgCasModuleCache.JSTG_ABI_CURRENT;
  private static final String OPT = "-O1";
  private static final String BOOT6 =
      "e7eaa9d73e88ac10434251fbff399a4d0aead39740d7fb898643320d158c52c5";

  /** Pinned three-module fork vector (see the Python triad oracle). */
  private static final String FORK_PROGRAM_DIGEST =
      "e1060fda7b053eda29407c5ae3620130bd4638628903950919ab4110f197aa3d";
  private static final String FORK_PROGRAM_KEY =
      "dc3d4db099b68275126916201c008e8a077d99ff4318ae6086ac80cabb099467";
  private static final String FORK_KEY_A =
      "d2072247eb7b71d81fa3927178feb6b6337279d420225608bba125431b613ade";
  private static final String FORK_KEY_B =
      "80cfbb6a3883387fd494bab3e8d3e788ba82365d306617ed09c5759cc9c01ee0";
  private static final String FORK_KEY_C =
      "25a7a12203b00f1e72c2c3257b2c32ecd2e5f8a3da82513e27a79abd1a05338b";
  private static final String ORPHAN_PROGRAM_KEY =
      "706536f9afdbc1137f8a68783e2f2ac6ed6ff595ea3972017301f05acea9603a";
  private static final String STRAY_KEY =
      "b4cba92881b406a60c1c73b6c33ae2639d99a5c4881bb1a61039e1c2aa4fb8bb";

  /** Seeded mutation count for the negative leg. */
  private static final int MUTATIONS = 512;

  /** Deterministic seed: the batch date, fixed forever. */
  private static final long FUZZ_SEED = 20261127L;

  private PkgCasSlice6FuzzCheck() {}

  public static void main(String[] args) throws Exception {
    if (args.length >= 1 && "gc".equals(args[0])) {
      runGc(Arrays.asList(args).subList(1, args.length));
      return;
    }
    if (args.length != 0) {
      System.err.println("usage: PkgCasSlice6FuzzCheck [gc <cacheDir> <rootKeyHex>...]");
      System.exit(2);
      return;
    }
    Path scratch = Files.createTempDirectory("pkg-cas-slice6-");
    try {
      regressionGcRetainsClosureAndWarmReuse(scratch);
      positiveConcurrentReadsDuringGc(scratch);
      negativeSeededFuzzRefuses(scratch);
      System.out.println("PkgCasSlice6FuzzCheck: 3/3 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /** One live collection for driver-level tests: report on stdout, refusal on stderr. */
  private static void runGc(List<String> rest) throws Exception {
    if (rest.size() < 2) {
      System.err.println("usage: PkgCasSlice6FuzzCheck gc <cacheDir> <rootKeyHex>...");
      System.exit(2);
      return;
    }
    Path cacheDir = Path.of(rest.get(0));
    List<String> roots = rest.subList(1, rest.size());
    try {
      PkgCasGc.GcReport report = PkgCasGc.collect(cacheDir, roots);
      System.out.println("pkg-cas gc: retained=" + report.retainedEntries()
          + " reclaimed=" + report.reclaimedEntries() + " bytes=" + report.reclaimedBytes());
      for (String key : report.reclaimed()) {
        System.out.println("reclaimed " + key);
      }
    } catch (CacheCorruptException | IOException | IllegalArgumentException e) {
      System.err.println("pkg-cas gc refused: " + e.getMessage());
      System.exit(1);
    }
  }

  /** Regression: closure retained, orphans reclaimed, wipe pinned, warm reuse hits. */
  private static void regressionGcRetainsClosureAndWarmReuse(Path scratch) throws Exception {
    assertEquals(BOOT6, PkgCasModuleCache.sha256Hex(bytes("slice6-boot-a")),
        "boot token is the pinned SHA-256");
    Path cache = scratch.resolve("gc");
    Files.createDirectories(cache);
    Path docs = scratch.resolve("fork-docs");
    writeForkDocs(docs, "v1");
    PkgCasDriverCache.ProgramPlan plan =
        PkgCasDriverCache.planForDocuments(forkPaths(docs), ABI, OPT, List.of(), List.of(BOOT6));
    assertEquals(FORK_PROGRAM_DIGEST,
        PkgCasDriverCache.programDigestHex(plan.moduleDigests(), forkEdges(), List.of(BOOT6)),
        "pinned fork program digest");
    assertEquals(FORK_PROGRAM_KEY, plan.program().keyHex(), "pinned fork program key");
    assertEquals(FORK_KEY_A, plan.moduleKeys().get("A"), "pinned module key A");
    assertEquals(FORK_KEY_B, plan.moduleKeys().get("B"), "pinned module key B");
    assertEquals(FORK_KEY_C, plan.moduleKeys().get("C"), "pinned module key C");

    // The live closure: one program entry plus module entries stored
    // under the exact driver module keys (digest-bound materials, so
    // the collector's walk recovers them as reachable).
    int[] codegenCalls = {0};
    PkgCasDriverCache.storeProgram(cache, plan.program(), codegen(codegenCalls, plan, "p1"));
    storeModuleEntry(cache, "A", plan.moduleDigests().get("A"), Map.of());
    storeModuleEntry(cache, "B", plan.moduleDigests().get("B"),
        Map.of("A", plan.moduleDigests().get("A")));
    storeModuleEntry(cache, "C", plan.moduleDigests().get("C"),
        Map.of("A", plan.moduleDigests().get("A")));
    assertEquals(1, codegenCalls[0], "first plan runs codegen once");

    // Orphans: a superseded program entry (same graph, older payloads)
    // and a self-consistent but unreachable stray module entry.
    Path oldDocs = scratch.resolve("fork-docs-v0");
    writeForkDocs(oldDocs, "v0");
    PkgCasDriverCache.ProgramPlan oldPlan =
        PkgCasDriverCache.planForDocuments(forkPaths(oldDocs), ABI, OPT, List.of(), List.of(BOOT6));
    assertEquals(ORPHAN_PROGRAM_KEY, oldPlan.program().keyHex(), "pinned orphan program key");
    PkgCasDriverCache.storeProgram(cache, oldPlan.program(), codegen(codegenCalls, oldPlan, "p0"));
    byte[] strayMaterial = PkgCasModuleCache.renderMaterial("Stray",
        PkgCasModuleCache.sha256Hex(bytes("slice6-stray")), ABI, OPT, List.of(), Map.of());
    assertEquals(STRAY_KEY, PkgCasModuleCache.sha256Hex(strayMaterial), "pinned stray key");
    PkgCasModuleCache.store(cache, STRAY_KEY, strayMaterial, bytes("slice6-stray-bytes"));

    // Warm reuse: the same JVM replans (shuffled document order, as a
    // second worker request would) and hits with zero new codegen.
    List<Path> shuffled = new ArrayList<>(forkPaths(docs));
    java.util.Collections.reverse(shuffled);
    PkgCasDriverCache.ProgramPlan again =
        PkgCasDriverCache.planForDocuments(shuffled, ABI, OPT, List.of(), List.of(BOOT6));
    assertEquals(plan.program().keyHex(), again.program().keyHex(), "warm replan stable");
    Optional<byte[]> hit = PkgCasDriverCache.lookupProgram(cache, again.program().keyHex());
    assertTrue(hit.isPresent(), "warm second request hits");
    assertTrue(Arrays.equals(
        PkgCasDriverCache.lookupProgram(cache, plan.program().keyHex()).orElseThrow(), hit.get()),
        "warm hit bytes identical");
    assertEquals(2, codegenCalls[0], "warm replan runs zero new codegen calls");

    // Collection with the live root: exactly the orphans go.
    PkgCasGc.GcPlan gcPlan = PkgCasGc.plan(cache, List.of(FORK_PROGRAM_KEY));
    assertEquals(Set.of(FORK_PROGRAM_KEY, FORK_KEY_A, FORK_KEY_B, FORK_KEY_C),
        gcPlan.reachable(), "reachable is exactly the live closure");
    List<String> orphans = new ArrayList<>(List.of(ORPHAN_PROGRAM_KEY, STRAY_KEY));
    orphans.sort(String::compareTo);
    assertEquals(orphans, gcPlan.orphans(), "orphans are exactly the stale entries");
    long expectBytes = Files.size(cache.resolve(ORPHAN_PROGRAM_KEY + ".pkgmod"))
        + Files.size(cache.resolve(STRAY_KEY + ".pkgmod"));
    assertEquals(expectBytes, gcPlan.orphanBytes(), "orphan bytes summed up front");
    PkgCasGc.GcReport report = PkgCasGc.collect(cache, List.of(FORK_PROGRAM_KEY));
    assertEquals(4, report.retainedEntries(), "four live entries retained");
    assertEquals(orphans, report.reclaimed(), "reclaimed in sorted deletion order");
    assertEquals(expectBytes, report.reclaimedBytes(), "reclaimed bytes exact");
    assertTrue(PkgCasDriverCache.lookupProgram(cache, FORK_PROGRAM_KEY).isPresent(),
        "live root survives its own collection");
    assertTrue(Arrays.equals(codegen(codegenCalls, plan, "p1"),
        PkgCasDriverCache.lookupProgram(cache, FORK_PROGRAM_KEY).orElseThrow()),
        "live bytes identical after collection");

    // Empty roots are the documented deterministic wipe, on a fresh dir.
    Path wipe = scratch.resolve("wipe");
    Files.createDirectories(wipe);
    PkgCasModuleCache.store(wipe, STRAY_KEY, strayMaterial, bytes("slice6-stray-bytes"));
    PkgCasGc.GcPlan wipePlan = PkgCasGc.plan(wipe, List.of());
    assertEquals(List.of(STRAY_KEY), wipePlan.orphans(), "empty roots orphan everything");
    PkgCasGc.GcReport wipeReport = PkgCasGc.collect(wipe, List.of());
    assertEquals(0, wipeReport.retainedEntries(), "wipe retains nothing");
    assertEquals(List.of(STRAY_KEY), wipeReport.reclaimed(), "wipe reclaims the entry");
    System.out.println(
        "slice6 regression: GC retains the reachable closure; warm reuse hits with zero codegen");
  }

  /** Positive: live lookups beside a collection observe zero corruption. */
  private static void positiveConcurrentReadsDuringGc(Path scratch) throws Exception {
    Path cache = scratch.resolve("race");
    Files.createDirectories(cache);
    Path docs = scratch.resolve("race-docs");
    writeForkDocs(docs, "v1");
    PkgCasDriverCache.ProgramPlan plan =
        PkgCasDriverCache.planForDocuments(forkPaths(docs), ABI, OPT, List.of(), List.of(BOOT6));
    byte[] programBytes = codegen(new int[1], plan, "race-p1");
    PkgCasDriverCache.storeProgram(cache, plan.program(), programBytes);
    storeModuleEntry(cache, "A", plan.moduleDigests().get("A"), Map.of());
    storeModuleEntry(cache, "B", plan.moduleDigests().get("B"),
        Map.of("A", plan.moduleDigests().get("A")));
    storeModuleEntry(cache, "C", plan.moduleDigests().get("C"),
        Map.of("A", plan.moduleDigests().get("A")));
    Map<String, byte[]> live = new LinkedHashMap<>();
    live.put(FORK_PROGRAM_KEY, programBytes);
    for (String name : List.of("A", "B", "C")) {
      String key = plan.moduleKeys().get(name);
      live.put(key, PkgCasModuleCache.lookup(cache, key).orElseThrow());
    }
    // Thirty-two stale entries for the collector to delete mid-read.
    writeForkDocs(scratch.resolve("race-docs-v0"), "v0");
    List<String> strayKeys = new ArrayList<>();
    strayKeys.add(ORPHAN_PROGRAM_KEY);
    PkgCasDriverCache.ProgramPlan raceOld =
        PkgCasDriverCache.planForDocuments(forkPaths(scratch.resolve("race-docs-v0")),
            ABI, OPT, List.of(), List.of(BOOT6));
    assertEquals(ORPHAN_PROGRAM_KEY, raceOld.program().keyHex(), "race orphan program key");
    PkgCasDriverCache.storeProgram(cache, raceOld.program(), bytes("slice6-race-orphan"));
    for (int i = 0; i < 31; i++) {
      byte[] material = PkgCasModuleCache.renderMaterial("RaceStray" + i,
          PkgCasModuleCache.sha256Hex(bytes("slice6-race-stray-" + i)),
          ABI, OPT, List.of(), Map.of());
      String key = PkgCasModuleCache.sha256Hex(material);
      PkgCasModuleCache.store(cache, key, material, bytes("slice6-race-stray-bytes-" + i));
      strayKeys.add(key);
    }
    strayKeys.sort(String::compareTo);

    int readers = 8;
    int iterations = 250;
    ExecutorService pool = Executors.newFixedThreadPool(readers);
    try {
      CountDownLatch start = new CountDownLatch(1);
      CountDownLatch done = new CountDownLatch(readers);
      AtomicReference<Throwable> failure = new AtomicReference<>();
      List<String> liveKeys = new ArrayList<>(live.keySet());
      for (int r = 0; r < readers; r++) {
        final int slot = r;
        pool.submit(() -> {
          try {
            start.await();
            for (int i = 0; i < iterations; i++) {
              String key = liveKeys.get((i + slot) % liveKeys.size());
              Optional<byte[]> got = PkgCasModuleCache.lookup(cache, key);
              if (got.isEmpty()) {
                throw new IllegalStateException("live key missed during GC: " + key);
              }
              if (!Arrays.equals(live.get(key), got.get())) {
                throw new IllegalStateException("live bytes changed during GC: " + key);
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
      for (int round = 0; round < 10; round++) {
        PkgCasGc.GcPlan probe = PkgCasGc.plan(cache, List.of(FORK_PROGRAM_KEY));
        assertEquals(strayKeys, probe.orphans(), "plan stable under concurrent reads");
      }
      PkgCasGc.GcReport report = PkgCasGc.collect(cache, List.of(FORK_PROGRAM_KEY));
      assertTrue(done.await(120, TimeUnit.SECONDS), "readers finish beside the collection");
      if (failure.get() != null) {
        throw new IllegalStateException(
            "reader observed corruption: " + failure.get(), failure.get());
      }
      assertEquals(strayKeys, report.reclaimed(), "collection reclaims exactly the orphans");
      assertEquals(4, report.retainedEntries(), "four live entries retained");
      for (Map.Entry<String, byte[]> entry : live.entrySet()) {
        assertTrue(Arrays.equals(entry.getValue(),
            PkgCasModuleCache.lookup(cache, entry.getKey()).orElseThrow()),
            "live bytes identical after concurrent collection");
      }
    } finally {
      pool.shutdownNow();
    }
    System.out.println("slice6 positive: concurrent reads see zero live corruption during GC");
  }

  /** Negative: seeded bit-flip / truncation / length-forgery / cycle fuzz refuses closed. */
  private static void negativeSeededFuzzRefuses(Path scratch) throws Exception {
    Path cache = scratch.resolve("fuzz");
    Files.createDirectories(cache);
    Path docs = scratch.resolve("fuzz-docs");
    writeForkDocs(docs, "v1");
    PkgCasDriverCache.ProgramPlan plan =
        PkgCasDriverCache.planForDocuments(forkPaths(docs), ABI, OPT, List.of(), List.of(BOOT6));
    String programKey = plan.program().keyHex();
    byte[] programBytes = codegen(new int[1], plan, "fuzz-p1");
    PkgCasDriverCache.storeProgram(cache, plan.program(), programBytes);
    storeModuleEntry(cache, "A", plan.moduleDigests().get("A"), Map.of());
    String moduleKey = plan.moduleKeys().get("A");
    byte[] moduleBytes = PkgCasModuleCache.lookup(cache, moduleKey).orElseThrow();
    Path programFile = cache.resolve(programKey + ".pkgmod");
    Path moduleFile = cache.resolve(moduleKey + ".pkgmod");
    byte[] pristineProgram = Files.readAllBytes(programFile);
    byte[] pristineModule = Files.readAllBytes(moduleFile);

    Random random = new Random(FUZZ_SEED);
    Map<String, Integer> stages = new TreeMap<>();
    int effective = 0;
    int guard = 0;
    while (effective < MUTATIONS && guard++ < MUTATIONS * 50) {
      boolean program = random.nextBoolean();
      byte[] pristine = program ? pristineProgram : pristineModule;
      byte[] mutated = mutate(random, pristine);
      if (mutated == null || Arrays.equals(pristine, mutated)) {
        continue;
      }
      Path file = program ? programFile : moduleFile;
      Files.write(file, mutated);
      String label = (program ? "program" : "module") + " mutation #" + effective;
      try {
        if (program) {
          PkgCasDriverCache.lookupProgram(cache, programKey);
        } else {
          PkgCasModuleCache.lookup(cache, moduleKey);
        }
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
      effective++;
    }
    assertEquals(MUTATIONS, effective, "every seeded mutation is effective");
    assertTrue(stages.size() >= 3, "fuzz covers at least three refusal stages, got " + stages);
    Files.write(programFile, pristineProgram);
    Files.write(moduleFile, pristineModule);

    // Dependency cycles: a cyclic module schedule refuses (unknown
    // dependency, no topological order exists), self-edges refuse at
    // construction, and the driver still plans its document cycles
    // deterministically instead of deadlocking the key closure.
    int cycleRefusals = 0;
    for (int i = 0; i < 64; i++) {
      String digestA = PkgCasModuleCache.sha256Hex(bytes("slice6-cyc-a-" + i));
      String digestB = PkgCasModuleCache.sha256Hex(bytes("slice6-cyc-b-" + i));
      PkgCasModuleCache.ModuleSpec specA =
          new PkgCasModuleCache.ModuleSpec("CycA" + i, digestA, List.of("CycB" + i));
      PkgCasModuleCache.ModuleSpec specB =
          new PkgCasModuleCache.ModuleSpec("CycB" + i, digestB, List.of("CycA" + i));
      for (List<PkgCasModuleCache.ModuleSpec> order : List.of(
          List.of(specA, specB), List.of(specB, specA))) {
        try {
          PkgCasModuleCache.compileModules(cache, ABI, OPT, List.of(), order,
              spec -> bytes("slice6-cyc-" + spec.name()));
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
    assertEquals(64 * 3, cycleRefusals, "every cycle mutation refuses");
    Path cycleDocs = scratch.resolve("cycle-docs");
    writeCycleDocs(cycleDocs, "a-1", "b-1");
    PkgCasDriverCache.ProgramPlan first = planCycle(cycleDocs);
    PkgCasDriverCache.ProgramPlan cycleAgain = planCycle(cycleDocs);
    assertEquals(first.program().keyHex(), cycleAgain.program().keyHex(),
        "document cycle replans deterministically");

    // Malformed roots refuse before anything is deleted.
    try {
      PkgCasGc.plan(cache, List.of("not-a-digest"));
      throw new IllegalStateException("malformed root accepted");
    } catch (IllegalArgumentException expected) {
      assertTrue(expected.getMessage().contains("64-hex"), "malformed root attributed");
    }
    String missing = PkgCasModuleCache.sha256Hex(bytes("slice6-never-stored"));
    try {
      PkgCasGc.plan(cache, List.of(missing));
      throw new IllegalStateException("missing root accepted");
    } catch (IOException expected) {
      assertTrue(expected.getMessage().contains("missing"), "missing root attributed");
    }
    Files.write(programFile, bitFlipped(pristineProgram, pristineProgram.length / 2));
    try {
      PkgCasGc.collect(cache, List.of(programKey));
      throw new IllegalStateException("corrupt-root collection proceeded");
    } catch (CacheCorruptException e) {
      assertTrue(e.getMessage().contains(e.stage()), "corrupt root attributed");
    }
    assertTrue(Files.exists(programFile), "corrupt root entry kept for repair");
    Files.write(programFile, pristineProgram);

    // Zero live corruption of neighbors: the sibling entries verify.
    assertTrue(Arrays.equals(programBytes,
        PkgCasDriverCache.lookupProgram(cache, programKey).orElseThrow()),
        "program entry byte-identical after fuzz");
    assertTrue(Arrays.equals(moduleBytes,
        PkgCasModuleCache.lookup(cache, moduleKey).orElseThrow()),
        "sibling module entry unaffected by fuzz");
    System.out.println("slice6 negative: " + MUTATIONS
        + " seeded mutations refuse fail-closed, 0 uncaught, 0 hangs");
    System.out.println("slice6 fuzz stages: " + stages);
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
        // Single-bit flip at a uniform offset: header, key, material,
        // artifact, and trailer are all covered.
        raw[random.nextInt(raw.length)] ^= (byte) (1 << random.nextInt(8));
        return raw;
      }
      case 1 -> {
        // Truncation, biased at the refusal boundaries: empty, magic
        // only, just below the minimum well-formed size, half, and
        // missing-trailer lengths.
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
        // Magic skew: flip one byte of the 8-byte magic.
        raw[random.nextInt(8)] ^= (byte) (1 << random.nextInt(8));
        return raw;
      }
      case 3 -> {
        // Version skew: a uniform 16-bit version at offset 8, redrawn
        // when it collides with the live version.
        int version = random.nextInt(65536);
        if (version == u16le(raw, 8)) {
          return null;
        }
        putU16le(raw, 8, version);
        return raw;
      }
      case 4 -> {
        // Material-length forgery at offset 80: zero, off-by-one both
        // ways, the 64/65 key-length confusion range, and saturating
        // values that must trip the bounds gate, never the allocator.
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
        // Artifact-length forgery past the material: zero, off-by-one,
        // and saturating 64-bit values. Redraw when the offset falls
        // outside this entry (small materials).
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

  private static byte[] bitFlipped(byte[] raw, int at) {
    byte[] copy = raw.clone();
    copy[at] ^= 0x01;
    return copy;
  }

  private static void storeModuleEntry(
      Path cache, String name, String digest, Map<String, String> bound) throws Exception {
    List<String> args = List.of();
    Map<String, String> sorted = new TreeMap<>(bound);
    byte[] material = PkgCasModuleCache.renderMaterial(name, digest, ABI, OPT, args, sorted);
    String key = PkgCasModuleCache.cacheKey(name, digest, ABI, OPT, args, bound);
    assertEquals(key, PkgCasModuleCache.sha256Hex(material), "module key renders its material");
    PkgCasModuleCache.store(cache, key, material, bytes("slice6-mod-" + name));
  }

  private static byte[] codegen(int[] calls, PkgCasDriverCache.ProgramPlan plan, String tag) {
    calls[0]++;
    return ("slice6-program-jar:" + plan.program().keyHex() + ":" + tag)
        .getBytes(StandardCharsets.UTF_8);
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

  private static int u32le(byte[] raw, int at) {
    return (raw[at] & 0xFF)
        | ((raw[at + 1] & 0xFF) << 8)
        | ((raw[at + 2] & 0xFF) << 16)
        | ((raw[at + 3] & 0xFF) << 24);
  }

  private static int u16le(byte[] raw, int at) {
    return (raw[at] & 0xFF) | ((raw[at + 1] & 0xFF) << 8);
  }

  private static long u64le(byte[] raw, int at) {
    return (u32le(raw, at) & 0xFFFF_FFFFL) | ((u32le(raw, at + 4) & 0xFFFF_FFFFL) << 32);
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

  private static Map<String, String> forkEdges() {
    Map<String, String> edges = new LinkedHashMap<>();
    edges.put("B->A", "slice6-ih-b");
    edges.put("C->A", "slice6-ih-c");
    return Map.copyOf(edges);
  }

  private static List<Path> forkPaths(Path docs) {
    return List.of(docs.resolve("A.jstg.json"), docs.resolve("B.jstg.json"),
        docs.resolve("C.jstg.json"));
  }

  private static void writeForkDocs(Path docs, String version) throws Exception {
    Files.createDirectories(docs);
    Files.writeString(docs.resolve("A.jstg.json"),
        docText("A", Map.of(), "slice6-fork-a-" + version), StandardCharsets.UTF_8);
    Files.writeString(docs.resolve("B.jstg.json"),
        docText("B", Map.of("A", "slice6-ih-b"), "slice6-fork-b-" + version),
        StandardCharsets.UTF_8);
    Files.writeString(docs.resolve("C.jstg.json"),
        docText("C", Map.of("A", "slice6-ih-c"), "slice6-fork-c-" + version),
        StandardCharsets.UTF_8);
  }

  private static void writeCycleDocs(Path docs, String aVersion, String bVersion)
      throws Exception {
    Files.createDirectories(docs);
    Files.writeString(docs.resolve("A.jstg.json"),
        docText("A", Map.of("B", "slice6-ih-cycle-a"), "slice6-cycle-a-" + aVersion),
        StandardCharsets.UTF_8);
    Files.writeString(docs.resolve("B.jstg.json"),
        docText("B", Map.of("A", "slice6-ih-cycle-b"), "slice6-cycle-b-" + bVersion),
        StandardCharsets.UTF_8);
  }

  private static PkgCasDriverCache.ProgramPlan planCycle(Path docs) throws Exception {
    return PkgCasDriverCache.planForDocuments(
        List.of(docs.resolve("A.jstg.json"), docs.resolve("B.jstg.json")),
        ABI, OPT, List.of(), List.of(BOOT6));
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
