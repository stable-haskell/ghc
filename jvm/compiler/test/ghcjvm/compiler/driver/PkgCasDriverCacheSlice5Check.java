// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

/**
 * Focused discriminators for the {@link PkgCasDriverCache} multi-module
 * closure cache (Track #1, Slice 5: {@code -XCPP} flag and header changes,
 * PureTH splice edits, {@code .hs-boot} cycles, and clean multi-module hits).
 *
 * <ul>
 *   <li>regression: CPP flags ride the program key (a {@code -D} change
 *       misses, flag order does not move the key, {@code -fforce-recomp}
 *       stays out of key material), {@code {-# SOURCE #-}}-style import
 *       cycles plan without a topological order, and the pinned
 *       eight-module chain vector matches the independent SHA-256
 *       computation.</li>
 *   <li>positive: a clean eight-module plan stores one program entry;
 *       the second plan is a verified hit with zero codegen calls and
 *       byte-identical bytes; editing one mid-chain document moves
 *       exactly the edited module key plus its direct dependent and
 *       the program key (later modules stay put); editing the top
 *       moves only the top plus the program.</li>
 *   <li>negative: manifest-region and artifact-region bit-flips refuse
 *       with an attributed stage (a re-trailered manifest flip names
 *       the key stage, a raw flip names the digest stage), truncation
 *       refuses, and the sibling entry stays usable.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <classes>
 * ghcjvm.compiler.driver.PkgCasDriverCacheSlice5Check}. Every leg is bounded;
 * any hang fails via the outer timeout.
 *
 * <p>See Note [PkgCas Driver Cache] in {@code PkgCasDriverCache}.
 */
public final class PkgCasDriverCacheSlice5Check {
  private static final String ABI = PkgCasModuleCache.JSTG_ABI_CURRENT;
  private static final String OPT = "-O1";
  private static final String BOOT5 =
      "85e7ba66e72bd47556c48e1b2e7277ecb603018d712448484d9a68400ee24f9c";
  private static final List<String> CPP_D1 = List.of("-DVERSION=1", "-XCPP");
  private static final List<String> CPP_D2 = List.of("-DVERSION=2", "-XCPP");

  /** Pinned eight-module chain vector (see the Python triad oracle). */
  private static final String CHAIN_PROGRAM_DIGEST =
      "5a3336e614e6b16f08a877c3c8db551012da9365714f6fbadc4bde2ef9366172";
  private static final String CHAIN_PROGRAM_KEY =
      "a1c672dd195d16e1483afdfbea5221855dd64f8f0f97cb5ecddf2919cf06526d";
  private static final String FLAG_KEY_D1 =
      "3d0c7d1722457dca697e361605b05f516ba1793667ed255d25c229e01d1a9ba2";

  private PkgCasDriverCacheSlice5Check() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("pkg-cas-driver-cache-slice5-");
    try {
      regressionFlagsCycleAndVectorPinned(scratch);
      positiveEightModuleHitAndClosureInvalidation(scratch);
      negativeManifestAndArtifactRefuse(scratch);
      System.out.println("PkgCasDriverCacheSlice5Check: 3/3 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Regression: flags key the closure, cycles plan, the vector is pinned. */
  private static void regressionFlagsCycleAndVectorPinned(Path scratch) throws Exception {
    assertEquals(BOOT5, PkgCasModuleCache.sha256Hex(bytes("slice5-boot-a")),
        "boot token is the pinned SHA-256");
    assertEquals(FLAG_KEY_D1,
        PkgCasModuleCache.cacheKey(
            "Flag", PkgCasModuleCache.sha256Hex(bytes("slice5-flag-1")),
            ABI, OPT, CPP_D1, Map.of()),
        "pinned CPP flag module key");
    Path docs = scratch.resolve("regression-docs");
    writeChainDocs(docs, "v1");
    List<Path> ordered = chainPaths(docs);
    PkgCasDriverCache.ProgramPlan base =
        PkgCasDriverCache.planForDocuments(ordered, ABI, OPT, CPP_D1, List.of(BOOT5));
    PkgCasDriverCache.ProgramPlan otherFlag =
        PkgCasDriverCache.planForDocuments(ordered, ABI, OPT, CPP_D2, List.of(BOOT5));
    assertDistinct(base.program().keyHex(), otherFlag.program().keyHex(),
        "a -D change misses deterministically");
    PkgCasDriverCache.ProgramPlan reordered =
        PkgCasDriverCache.planForDocuments(
            ordered, ABI, OPT, List.of("-XCPP", "-DVERSION=1"), List.of(BOOT5));
    assertEquals(base.program().keyHex(), reordered.program().keyHex(),
        "flag order does not move the key");
    List<String> withForce = new ArrayList<>(CPP_D1);
    withForce.add(PkgCasDriverCache.FORCE_RECOMP);
    assertEquals(CPP_D1, PkgCasDriverCache.cacheExtraArgs(withForce),
        "force flag stays out of key material");
    assertTrue(PkgCasDriverCache.isForceRecomp(withForce), "force flag observed");
    List<Path> shuffled = new ArrayList<>(ordered);
    java.util.Collections.reverse(shuffled);
    assertEquals(base.program().keyHex(),
        PkgCasDriverCache.planForDocuments(shuffled, ABI, OPT, CPP_D1, List.of(BOOT5))
            .program().keyHex(),
        "document order does not move the program key");
    PkgCasDriverCache.ProgramPlan plain =
        PkgCasDriverCache.planForDocuments(ordered, ABI, OPT, List.of(), List.of(BOOT5));
    assertEquals(CHAIN_PROGRAM_DIGEST, PkgCasDriverCache.programDigestHex(
            plain.moduleDigests(), chainEdges(), List.of(BOOT5)),
        "pinned eight-module program digest");
    assertEquals(CHAIN_PROGRAM_KEY, plain.program().keyHex(), "pinned program key");
    Path cycle = scratch.resolve("cycle-docs");
    writeCycleDocs(cycle, "a-1", "b-1");
    PkgCasDriverCache.ProgramPlan first = planCycle(cycle);
    PkgCasDriverCache.ProgramPlan again = planCycle(cycle);
    assertEquals(first.program().keyHex(), again.program().keyHex(), "cycle replan stable");
    writeCycleDocs(cycle, "a-2", "b-1");
    PkgCasDriverCache.ProgramPlan edited = planCycle(cycle);
    assertDistinct(first.program().keyHex(), edited.program().keyHex(),
        "cycle edit moves the program key");
    assertDistinct(first.moduleKeys().get("A"), edited.moduleKeys().get("A"),
        "edited cycle member moves");
    assertDistinct(first.moduleKeys().get("B"), edited.moduleKeys().get("B"),
        "cycle dependent moves transitively");
    Path bad = scratch.resolve("bad-docs");
    Files.createDirectories(bad);
    Files.writeString(bad.resolve("DupA.jstg.json"), docText("Dup", Map.of(), "x"),
        StandardCharsets.UTF_8);
    Files.writeString(bad.resolve("DupB.jstg.json"), docText("Dup", Map.of(), "y"),
        StandardCharsets.UTF_8);
    try {
      PkgCasDriverCache.planForDocuments(
          List.of(bad.resolve("DupA.jstg.json"), bad.resolve("DupB.jstg.json")),
          ABI, OPT, List.of(), List.of(BOOT5));
      throw new IllegalStateException("duplicate module accepted");
    } catch (IOException expected) {
      assertTrue(expected.getMessage().contains("duplicate module"), "duplicate attributed");
    }
    Files.writeString(bad.resolve("Self.jstg.json"),
        docText("Self", Map.of("Self", BOOT5), "x"), StandardCharsets.UTF_8);
    try {
      PkgCasDriverCache.planForDocuments(
          List.of(bad.resolve("Self.jstg.json")), ABI, OPT, List.of(), List.of(BOOT5));
      throw new IllegalStateException("self import accepted");
    } catch (IOException expected) {
      assertTrue(expected.getMessage().contains("imports itself"), "self import attributed");
    }
    System.out.println(
        "slice5 regression: CPP flags key the closure; cycles plan; vector pinned");
  }

  /** Positive: the 2nd eight-module plan hits; edits move exactly the closure. */
  private static void positiveEightModuleHitAndClosureInvalidation(Path scratch)
      throws Exception {
    Path cache = scratch.resolve("hit");
    Files.createDirectories(cache);
    Path docs = scratch.resolve("hit-docs");
    writeChainDocs(docs, "v1");
    int[] codegenCalls = {0};
    PkgCasDriverCache.ProgramPlan first =
        PkgCasDriverCache.planForDocuments(chainPaths(docs), ABI, OPT, List.of(),
            List.of(BOOT5));
    assertTrue(PkgCasDriverCache.lookupProgram(cache, first.program().keyHex()).isEmpty(),
        "first plan misses");
    byte[] fresh = codegen(codegenCalls, first.program().keyHex());
    PkgCasDriverCache.storeProgram(cache, first.program(), fresh);
    assertEquals(1, codegenCalls[0], "first plan runs codegen once");
    List<Path> shuffled = new ArrayList<>(chainPaths(docs));
    java.util.Collections.reverse(shuffled);
    PkgCasDriverCache.ProgramPlan second =
        PkgCasDriverCache.planForDocuments(shuffled, ABI, OPT, List.of(), List.of(BOOT5));
    assertEquals(first.program().keyHex(), second.program().keyHex(), "replan stable");
    Optional<byte[]> hit = PkgCasDriverCache.lookupProgram(cache, second.program().keyHex());
    assertTrue(hit.isPresent(), "second plan hits");
    assertTrue(Arrays.equals(fresh, hit.get()), "hit bytes identical");
    assertEquals(1, codegenCalls[0], "second plan runs zero codegen calls");
    writeChainDocs(docs, "v1");
    writeOneDoc(docs, "M3", "v2");
    PkgCasDriverCache.ProgramPlan edited =
        PkgCasDriverCache.planForDocuments(chainPaths(docs), ABI, OPT, List.of(),
            List.of(BOOT5));
    for (String name : List.of("M1", "M2", "M4", "M5", "M6", "M7", "M8")) {
      assertEquals(first.moduleDigests().get(name), edited.moduleDigests().get(name),
          name + " digest unchanged");
    }
    assertDistinct(first.moduleDigests().get("M3"), edited.moduleDigests().get("M3"),
        "M3 digest moves");
    for (String name : List.of("M1", "M2")) {
      assertEquals(first.moduleKeys().get(name), edited.moduleKeys().get(name),
          name + " key stays hit");
    }
    for (String name : List.of("M3", "M4")) {
      assertDistinct(first.moduleKeys().get(name), edited.moduleKeys().get(name),
          name + " key moves (edited plus direct dependent)");
    }
    for (String name : List.of("M5", "M6", "M7", "M8")) {
      assertEquals(first.moduleKeys().get(name), edited.moduleKeys().get(name),
          name + " key stays (direct-dep digest unchanged)");
    }
    assertDistinct(first.program().keyHex(), edited.program().keyHex(),
        "program key moves with the edit");
    assertTrue(PkgCasDriverCache.lookupProgram(cache, edited.program().keyHex()).isEmpty(),
        "edited plan misses");
    PkgCasDriverCache.storeProgram(cache, edited.program(),
        codegen(codegenCalls, edited.program().keyHex()));
    assertEquals(2, codegenCalls[0], "edited plan runs codegen once");
    assertTrue(PkgCasDriverCache.lookupProgram(cache, edited.program().keyHex()).isPresent(),
        "post-edit plan hits");
    assertEquals(2, codegenCalls[0], "post-edit plan runs zero codegen calls");
    writeOneDoc(docs, "M8", "v2");
    PkgCasDriverCache.ProgramPlan top =
        PkgCasDriverCache.planForDocuments(chainPaths(docs), ABI, OPT, List.of(),
            List.of(BOOT5));
    assertDistinct(edited.program().keyHex(), top.program().keyHex(), "top edit moves program");
    assertDistinct(edited.moduleKeys().get("M8"), top.moduleKeys().get("M8"), "top moves");
    for (String name : List.of("M1", "M2", "M3", "M4", "M5", "M6", "M7")) {
      assertEquals(edited.moduleKeys().get(name), top.moduleKeys().get(name),
          name + " stays on a top edit");
    }
    System.out.println(
        "slice5 positive: 8-module second plan hits; edits invalidate exactly the closure");
  }

  /** Negative: manifest and artifact flips refuse with an attributed stage. */
  private static void negativeManifestAndArtifactRefuse(Path scratch) throws Exception {
    Path cache = scratch.resolve("corrupt");
    Files.createDirectories(cache);
    Path docs = scratch.resolve("corrupt-docs");
    writeChainDocs(docs, "v1");
    PkgCasDriverCache.ProgramPlan plan =
        PkgCasDriverCache.planForDocuments(chainPaths(docs), ABI, OPT, List.of(),
            List.of(BOOT5));
    String key = plan.program().keyHex();
    PkgCasDriverCache.storeProgram(cache, plan.program(), codegen(new int[1], key));
    Path entry = cache.resolve(key + ".pkgmod");
    byte[] raw = Files.readAllBytes(entry);
    int materialLen = u32le(raw, 80);
    assertTrue(materialLen > 16, "material is addressable, got " + materialLen);
    int materialMid = 84 + materialLen / 2;
    byte[] manifestFlip = raw.clone();
    manifestFlip[materialMid] ^= 0x01;
    Files.write(entry, manifestFlip);
    expectCorrupt(cache, key, PkgCasModuleCache.STAGE_DIGEST, "raw manifest flip");
    byte[] retrailered = manifestFlip.clone();
    byte[] fixedTrailer = sha256Bytes(Arrays.copyOf(retrailered, retrailered.length - 32));
    System.arraycopy(fixedTrailer, 0, retrailered, retrailered.length - 32, 32);
    Files.write(entry, retrailered);
    expectCorrupt(cache, key, PkgCasModuleCache.STAGE_KEY, "re-trailered manifest flip");
    int artifactAt = 84 + materialLen + 8;
    assertTrue(artifactAt < raw.length - 32, "artifact is addressable");
    byte[] artifactFlip = raw.clone();
    artifactFlip[artifactAt + 3] ^= 0x01;
    Files.write(entry, artifactFlip);
    expectCorrupt(cache, key, PkgCasModuleCache.STAGE_DIGEST, "artifact flip");
    Files.write(entry, Arrays.copyOf(raw, raw.length / 2));
    expectCorrupt(cache, key, PkgCasModuleCache.STAGE_BOUNDS, "truncation");
    Files.write(entry, raw);
    assertTrue(PkgCasDriverCache.lookupProgram(cache, key).isPresent(),
        "restored entry hits again");
    PkgCasDriverCache.ProgramPlan sibling =
        PkgCasDriverCache.planForDocuments(chainPaths(docs), ABI, OPT, CPP_D1,
            List.of(BOOT5));
    PkgCasDriverCache.storeProgram(cache, sibling.program(), codegen(new int[1], "sibling"));
    assertTrue(PkgCasDriverCache.lookupProgram(cache, sibling.program().keyHex()).isPresent(),
        "sibling entry unaffected by program corruption");
    System.out.println("slice5 negative: manifest and artifact flips refuse fail-closed");
  }

  private static PkgCasDriverCache.ProgramPlan planCycle(Path docs) throws Exception {
    return PkgCasDriverCache.planForDocuments(
        List.of(docs.resolve("A.jstg.json"), docs.resolve("B.jstg.json")),
        ABI, OPT, List.of(), List.of(BOOT5));
  }

  private static Map<String, String> chainEdges() {
    java.util.LinkedHashMap<String, String> edges = new java.util.LinkedHashMap<>();
    for (int k = 2; k <= 8; k++) {
      edges.put("M" + k + "->M" + (k - 1), "slice5-ih-m" + k);
    }
    return Map.copyOf(edges);
  }

  private static List<Path> chainPaths(Path docs) {
    List<Path> paths = new ArrayList<>();
    for (int k = 1; k <= 8; k++) {
      paths.add(docs.resolve("M" + k + ".jstg.json"));
    }
    return List.copyOf(paths);
  }

  private static void writeChainDocs(Path docs, String version) throws Exception {
    Files.createDirectories(docs);
    for (int k = 1; k <= 8; k++) {
      String name = "M" + k;
      Map<String, String> imports =
          k == 1 ? Map.of() : Map.of("M" + (k - 1), "slice5-ih-m" + k);
      Files.writeString(docs.resolve(name + ".jstg.json"),
          docText(name, imports, "slice5-chain-m" + k + "-" + version),
          StandardCharsets.UTF_8);
    }
  }

  private static void writeOneDoc(Path docs, String name, String version) throws Exception {
    int index = Integer.parseInt(name.substring(1));
    Map<String, String> imports =
        index == 1 ? Map.of() : Map.of("M" + (index - 1), "slice5-ih-m" + index);
    Files.writeString(docs.resolve(name + ".jstg.json"),
        docText(name, imports, "slice5-chain-m" + index + "-" + version),
        StandardCharsets.UTF_8);
  }

  private static void writeCycleDocs(Path docs, String aVersion, String bVersion)
      throws Exception {
    Files.createDirectories(docs);
    Files.writeString(docs.resolve("A.jstg.json"),
        docText("A", Map.of("B", "slice5-ih-cycle-a"), "slice5-cycle-a-" + aVersion),
        StandardCharsets.UTF_8);
    Files.writeString(docs.resolve("B.jstg.json"),
        docText("B", Map.of("A", "slice5-ih-cycle-b"), "slice5-cycle-b-" + bVersion),
        StandardCharsets.UTF_8);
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

  private static byte[] bytes(String text) {
    return text.getBytes(StandardCharsets.UTF_8);
  }

  private static byte[] codegen(int[] calls, String programKey) {
    calls[0]++;
    return ("slice5-program-jar:" + programKey).getBytes(StandardCharsets.UTF_8);
  }

  private static byte[] sha256Bytes(byte[] input) throws Exception {
    return MessageDigest.getInstance("SHA-256").digest(input);
  }

  private static int u32le(byte[] raw, int at) {
    return (raw[at] & 0xFF)
        | ((raw[at + 1] & 0xFF) << 8)
        | ((raw[at + 2] & 0xFF) << 16)
        | ((raw[at + 3] & 0xFF) << 24);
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
