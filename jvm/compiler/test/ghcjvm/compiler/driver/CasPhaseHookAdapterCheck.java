// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.Writer;
import ghcjvm.compiler.cas.CasStore;
import ghcjvm.compiler.cas.Hash256;
import ghcjvm.compiler.cas.MstgSccHasher;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

/**
 * Focused discriminators for the {@link CasPhaseHookAdapter} gate.
 *
 * <ul>
 *   <li>regression: {@link CasPhaseHookAdapter#disabled} is the
 *       pass-through identity on every gate (no store touch, no
 *       observation), and a malformed document passes the enabled
 *       adapter through untouched for the real compile to refuse.</li>
 *   <li>positive: the first transform of a document misses once and
 *       stores every SCC; re-transforming unchanged bytes hits every
 *       SCC deterministically; a semantic edit misses only the changed
 *       SCC while the stale entry stays stored but unreferenced; the
 *       publish gate passes while the store verifies; concurrent
 *       transforms stay stable.</li>
 *   <li>negative: a corrupted store envelope refuses in {@code
 *       transformJstgJson} and in {@code beforePublishJar} with
 *       attributed stages, an unreadable document refuses, and null
 *       wiring fails loudly — never a silent pass.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.driver.CasPhaseHookAdapterCheck}. Every leg is bounded;
 * any hang fails via the outer timeout.
 */
public final class CasPhaseHookAdapterCheck {
  private CasPhaseHookAdapterCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("cas-phase-hook-check-");
    try {
      disabledIsIdentity(scratch);
      malformedDocumentPassesThrough(scratch);
      firstTransformMissesThenHits(scratch);
      semanticEditInvalidatesSelectively(scratch);
      publishGatePassesWhileStoreVerifies(scratch);
      corruptEnvelopeRefuses(scratch);
      corruptEntryRefusesAtPublish(scratch);
      nullWiringFailsLoudly();
      concurrentTransformsStayStable(scratch);
      System.out.println("CasPhaseHookAdapterCheck: 9/9 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  // ------------------------------------------------------------- fixtures

  private static Jstg.Ident top(String unit, String module, String name, int ord) {
    String key = unit + "\0" + module + "\0v\0" + name + "\0" + ord;
    return new Jstg.Ident(key, "binding", unit, module, "v", name, null, ord);
  }

  /** One single-SCC document: {@code <name> = <lit>}. */
  private static Jstg.Doc litDoc(String unit, String module, String name, String lit) {
    Jstg.Ident id = top(unit, module, name, 0);
    Jstg.Lit number = new Jstg.Lit("number", "Int", lit, null, null, null, null, null);
    Jstg.Closure clos = new Jstg.Closure(
        "reentrant", "ccs", List.of(), List.of(), new Jstg.LitE(number), null, false);
    Jstg.Bind bind = new Jstg.Bind(new Jstg.Binder(id, List.of(Jstg.Rep.LIFTED), false), clos);
    return new Jstg.Doc(unit, module, List.of(),
        List.of(new Jstg.BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(),
        new Jstg.Interface("00000000000000000000000000000000", Map.of()));
  }

  private static Path writeDoc(Path dir, String fileName, Jstg.Doc doc) throws Exception {
    Path path = dir.resolve(fileName);
    Files.write(path, Writer.write(doc).getBytes(StandardCharsets.UTF_8),
        StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING);
    return path;
  }

  private static DriverPhaseHooks.JstgStageContext stageContext(Path dir, Path document) {
    return new DriverPhaseHooks.JstgStageContext(dir, List.of(document));
  }

  private static String soleSccHex(Jstg.Doc doc) {
    MstgSccHasher.Result hashed = MstgSccHasher.hashDoc(doc);
    assertEquals(1, hashed.canonicalSccBytes().size(), "fixture doc has one SCC");
    return hashed.canonicalSccBytes().keySet().iterator().next().toHex();
  }

  // ------------------------------------------------------------- regression

  /** Regression: the disabled adapter is the identity on every gate. */
  private static void disabledIsIdentity(Path scratch) throws Exception {
    CasStore store = CasStore.inMemory();
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.disabled();
    assertTrue(!hook.enabled(), "disabled adapter reports disabled");
    Jstg.Doc doc = litDoc("test", "M", "x", "42");
    Path document = writeDoc(scratch, "M.jstg.json", doc);
    byte[] before = Files.readAllBytes(document);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "disabled transform passes");
    assertTrue(
        java.util.Arrays.equals(before, Files.readAllBytes(document)),
        "disabled transform leaves document bytes identical");
    assertTrue(hook.beforePublishJar(document,
        new DriverPhaseHooks.PublishStageContext(document,
            DriverPhaseHooksCheckRequests.fast(scratch, "out.jar"))).isEmpty(),
        "disabled publish passes");
    assertEquals(0L, hook.hits(), "disabled adapter records no hits");
    assertEquals(0L, hook.misses(), "disabled adapter records no misses");
    assertTrue(hook.observedDocuments().isEmpty(), "disabled adapter observes nothing");
    assertEquals(0, store.memoryEntryCount(), "disabled adapter touches no store");
    System.out.println("disabled adapter is the identity on every gate");
  }

  /** Regression: a malformed document passes through for the real compile. */
  private static void malformedDocumentPassesThrough(Path scratch) throws Exception {
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(CasStore.inMemory());
    Path document = scratch.resolve("Broken.jstg.json");
    Files.write(document, "{\"not\":\"a jstg document\"}".getBytes(StandardCharsets.UTF_8));
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "malformed document passes through");
    assertEquals(0L, hook.hits(), "malformed document records no hit");
    assertEquals(0L, hook.misses(), "malformed document records no miss");
    assertTrue(hook.observedDocuments().isEmpty(), "malformed document is no cache event");
    System.out.println("malformed document passes through untouched");
  }

  // ------------------------------------------------------------- positive

  /** Positive: first transform misses and stores; the repeat hits. */
  private static void firstTransformMissesThenHits(Path scratch) throws Exception {
    CasStore store = CasStore.inMemory();
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc doc = litDoc("test", "Hit", "x", "42");
    Path document = writeDoc(scratch, "Hit.jstg.json", doc);
    String hMstg = soleSccHex(doc);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "first transform passes");
    assertEquals(0L, hook.hits(), "first transform records no hit");
    assertEquals(1L, hook.misses(), "first transform records one miss");
    assertTrue(store.contains(Hash256.ofHex(hMstg)), "miss stores the SCC");
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "second transform passes");
    assertEquals(1L, hook.hits(), "unchanged bytes hit deterministically");
    assertEquals(1L, hook.misses(), "repeat records no further miss");
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "third transform passes");
    assertEquals(2L, hook.hits(), "hits are deterministic across repeats");
    assertEquals(List.of(hMstg), hook.observedDocuments().get("Hit.jstg.json"),
        "ledger records the observed SCC");
    System.out.println("first transform misses, unchanged repeats hit: " + hMstg);
  }

  /** Positive: a semantic edit misses anew; the stale entry is orphaned, not reused. */
  private static void semanticEditInvalidatesSelectively(Path scratch) throws Exception {
    CasStore store = CasStore.inMemory();
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc before = litDoc("test", "Edit", "x", "42");
    Jstg.Doc after = litDoc("test", "Edit", "x", "43");
    Path document = writeDoc(scratch, "Edit.jstg.json", before);
    String hBefore = soleSccHex(before);
    String hAfter = soleSccHex(after);
    assertTrue(!hBefore.equals(hAfter), "semantic edit changes the SCC address");
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "original transform passes");
    assertEquals(1L, hook.misses(), "original transform misses once");
    writeDoc(scratch, "Edit.jstg.json", after);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "edited transform passes");
    assertEquals(0L, hook.hits(), "edited SCC does not hit");
    assertEquals(2L, hook.misses(), "edited SCC misses anew");
    assertTrue(store.contains(Hash256.ofHex(hBefore)), "stale entry stays stored");
    assertTrue(store.contains(Hash256.ofHex(hAfter)), "edited entry is stored");
    assertEquals(List.of(hAfter), hook.observedDocuments().get("Edit.jstg.json"),
        "ledger tracks the edited SCC, not the stale one");
    System.out.println("semantic edit misses anew: " + hBefore + " -> " + hAfter);
  }

  /** Positive: the publish gate passes while every observed entry verifies. */
  private static void publishGatePassesWhileStoreVerifies(Path scratch) throws Exception {
    CasStore store = CasStore.inMemory();
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc doc = litDoc("test", "Pub", "x", "7");
    Path document = writeDoc(scratch, "Pub.jstg.json", doc);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "transform passes");
    Optional<DriverPhaseHooks.HookRefusal> verdict = hook.beforePublishJar(document,
        new DriverPhaseHooks.PublishStageContext(document,
            DriverPhaseHooksCheckRequests.fast(scratch, "out.jar")));
    assertTrue(verdict.isEmpty(), "publish gate passes while the store verifies");
    assertEquals(Map.of("Pub.jstg.json", List.of(soleSccHex(doc))), hook.observedDocuments(),
        "ledger names exactly the observed document");
    System.out.println("publish gate passes while the store verifies");
  }

  // ------------------------------------------------------------- negative

  /** Negative: a corrupted store envelope refuses in transformJstgJson. */
  private static void corruptEnvelopeRefuses(Path scratch) throws Exception {
    Path casRoot = scratch.resolve("cas-corrupt-transform");
    CasStore store = CasStore.at(casRoot);
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc doc = litDoc("test", "Corrupt", "x", "9");
    Path document = writeDoc(scratch, "Corrupt.jstg.json", doc);
    String hMstg = soleSccHex(doc);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "clean transform passes");
    assertEquals(1L, hook.misses(), "clean transform misses once");
    Path envelope = casRoot.resolve("v1/mstg/" + hMstg.substring(0, 2) + "/" + hMstg + ".scc.json");
    assertTrue(Files.isRegularFile(envelope), "envelope exists before corruption");
    Files.write(envelope, "{\"v\":1,\"hash\":\"tampered\"}".getBytes(StandardCharsets.UTF_8),
        StandardOpenOption.TRUNCATE_EXISTING);
    Optional<DriverPhaseHooks.HookRefusal> verdict =
        hook.transformJstgJson(document, stageContext(scratch, document));
    assertTrue(verdict.isPresent(), "corrupt entry refuses");
    assertEquals(CasPhaseHookAdapter.TRANSFORM_STAGE, verdict.get().stage(),
        "transform refusal names the stage");
    assertTrue(verdict.get().reason().contains(hMstg), "transform refusal carries the address");
    System.out.println("corrupt envelope refuses in transform: " + verdict.get().reason());
  }

  /** Negative: corruption after observation refuses at publish, before anything publishes. */
  private static void corruptEntryRefusesAtPublish(Path scratch) throws Exception {
    Path casRoot = scratch.resolve("cas-corrupt-publish");
    CasStore store = CasStore.at(casRoot);
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc doc = litDoc("test", "PubCorrupt", "x", "11");
    Path document = writeDoc(scratch, "PubCorrupt.jstg.json", doc);
    String hMstg = soleSccHex(doc);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "clean transform passes");
    Path manifest = casRoot.resolve(
        "v1/mstg/" + hMstg.substring(0, 2) + "/" + hMstg + ".manifest.json");
    Files.write(manifest, "{\"v\":1,\"scc\":\"tampered\"}".getBytes(StandardCharsets.UTF_8),
        StandardOpenOption.TRUNCATE_EXISTING);
    Path candidate = scratch.resolve("candidate.jar");
    Files.write(candidate, new byte[] {1, 2, 3});
    Path output = scratch.resolve("never-created.jar");
    Optional<DriverPhaseHooks.HookRefusal> verdict = hook.beforePublishJar(candidate,
        new DriverPhaseHooks.PublishStageContext(candidate,
            DriverPhaseHooksCheckRequests.fastAt(scratch, output)));
    assertTrue(verdict.isPresent(), "corrupt entry refuses at publish");
    assertEquals(CasPhaseHookAdapter.PUBLISH_STAGE, verdict.get().stage(),
        "publish refusal names the stage");
    assertTrue(verdict.get().reason().contains(hMstg), "publish refusal carries the address");
    assertTrue(Files.notExists(output), "refused publish creates no output");
    // The unreadable-document gate refuses instead of silently passing
    // bytes the hook could not measure.
    Path gone = scratch.resolve("Gone.jstg.json");
    Optional<DriverPhaseHooks.HookRefusal> missing =
        hook.transformJstgJson(gone, stageContext(scratch, gone));
    assertTrue(missing.isPresent(), "unreadable document refuses");
    assertTrue(missing.get().reason().contains("Gone.jstg.json"),
        "unreadable refusal names the document");
    System.out.println("corrupt entry refuses at publish: " + verdict.get().reason());
  }

  /** Negative: null wiring fails loudly, never as a silent pass. */
  private static void nullWiringFailsLoudly() {
    try {
      CasPhaseHookAdapter.of(null);
      throw new IllegalStateException("null store accepted");
    } catch (NullPointerException expected) {
      System.out.println("null store rejected: " + expected.getMessage());
    }
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(CasStore.inMemory());
    for (String leg : List.of("transform-null-path", "transform-null-context",
        "publish-null-candidate", "publish-null-context", "doc-key-null")) {
      try {
        switch (leg) {
          case "transform-null-path" -> hook.transformJstgJson(null,
              new DriverPhaseHooks.JstgStageContext(Path.of("d"), List.of()));
          case "transform-null-context" -> hook.transformJstgJson(Path.of("d"), null);
          case "publish-null-candidate" -> hook.beforePublishJar(null,
              new DriverPhaseHooks.PublishStageContext(Path.of("c"),
                  DriverPhaseHooksCheckRequests.fast(Path.of("d"), "o.jar")));
          case "publish-null-context" -> hook.beforePublishJar(Path.of("c"), null);
          default -> CasPhaseHookAdapter.docKey(null);
        }
        throw new IllegalStateException("null accepted: " + leg);
      } catch (NullPointerException expected) {
        System.out.println("null rejected (" + leg + "): " + expected.getMessage());
      }
    }
    // A path without a file name has no document key.
    try {
      hook.transformJstgJson(Path.of("/"), hookStageForRoot());
      throw new IllegalStateException("root path accepted");
    } catch (IllegalArgumentException expected) {
      System.out.println("root path rejected: " + expected.getMessage());
    }
  }

  private static DriverPhaseHooks.JstgStageContext hookStageForRoot() {
    return new DriverPhaseHooks.JstgStageContext(Path.of("/"), List.of());
  }

  /** Positive: shared-hook transforms stay stable across threads. */
  private static void concurrentTransformsStayStable(Path scratch) throws Exception {
    CasStore store = CasStore.inMemory();
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc doc = litDoc("test", "Race", "x", "5");
    Path document = writeDoc(scratch, "Race.jstg.json", doc);
    DriverPhaseHooks.JstgStageContext context = stageContext(scratch, document);
    int threads = 8;
    int iterations = 25;
    List<Thread> workers = new ArrayList<>(threads);
    List<Throwable> failures = java.util.Collections.synchronizedList(new ArrayList<>());
    for (int t = 0; t < threads; t++) {
      Thread worker = new Thread(() -> {
        try {
          for (int i = 0; i < iterations; i++) {
            Optional<DriverPhaseHooks.HookRefusal> verdict = hook.transformJstgJson(document, context);
            if (verdict.isPresent()) {
              throw new IllegalStateException("unexpected refusal under concurrency: " + verdict);
            }
          }
        } catch (Throwable failure) {
          failures.add(failure);
        }
      }, "cas-hook-worker-" + t);
      workers.add(worker);
      worker.start();
    }
    for (Thread worker : workers) {
      worker.join(60_000);
      assertTrue(!worker.isAlive(), "worker reaped within the bound");
    }
    assertTrue(failures.isEmpty(), "no worker failed: " + failures);
    // Exactly one miss (the first store) and the rest hits: the total is
    // exact because every transform observes the same single SCC.
    assertEquals(1L, hook.misses(), "one miss across all threads");
    assertEquals((long) threads * iterations - 1, hook.hits(), "every repeat hits");
    System.out.println(
        "concurrent transforms stable: " + threads + " threads x " + iterations + " iterations");
  }

  // ------------------------------------------------------------- assertions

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

  /** Minimal request factory: the publish-gate legs never run the pipeline. */
  private static final class DriverPhaseHooksCheckRequests {
    private DriverPhaseHooksCheckRequests() {}

    static ghcjvm.compiler.SourceDriver.Request fast(Path scratch, String jarName) {
      return fastAt(scratch, scratch.resolve(jarName));
    }

    static ghcjvm.compiler.SourceDriver.Request fastAt(Path scratch, Path output) {
      return new ghcjvm.compiler.SourceDriver.Request(
          "Hello.hs",
          scratch.toAbsolutePath(),
          output.toAbsolutePath(),
          "-O1",
          java.time.Duration.ofSeconds(60),
          false,
          false,
          false,
          false,
          false,
          true,
          List.of(), List.of());
    }
  }
}
