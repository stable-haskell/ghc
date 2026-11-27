// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.Jstg;
import ghcjvm.compiler.Reader;
import ghcjvm.compiler.Writer;
import ghcjvm.compiler.cas.CasStore;
import ghcjvm.compiler.cas.Hash256;
import ghcjvm.compiler.cas.MstgSccHasher;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Focused discriminators for the intra-unit CAS driver wiring: the {@link
 * CasPhaseHookAdapter#classForOrEmit} class cache keyed by deterministic
 * {@code H_mstg} (see Note [Cas Driver Class Wiring] in {@link
 * CasPhaseHookAdapter}).
 *
 * <ul>
 *   <li>regression: {@link CasPhaseHookAdapter#disabled} always emits
 *       directly with no store touch and no counter movement, and
 *       &alpha;-renamed (plus source-tick-only) equivalents share one
 *       identical {@code H_mstg} key, so default compilation stays
 *       byte-identical and cosmetic edits never invalidate;</li>
 *   <li>positive: the first intra-unit resolution of an SCC misses once,
 *       emits once, and stores the class; a fresh adapter over the same
 *       store (the next build) serves a byte-identical hit with {@code
 *       cacheHits >= 1} and no second emission; a semantic edit misses
 *       anew while the stale entry stays stored but unreferenced;</li>
 *   <li>negative: a corrupted envelope and a truncated class blob both
 *       refuse with {@link CasStore.CorruptedException} without
 *       consulting the emitter — never serving, masking, or silently
 *       re-emitting suspect bytes — and an unobserved SCC plus null
 *       wiring fail loudly.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <classes>
 * ghcjvm.compiler.driver.CasDriverWiringCheck}. Every leg is bounded; any
 * hang fails via the outer timeout.
 */
public final class CasDriverWiringCheck {
  private CasDriverWiringCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("cas-driver-wiring-check-");
    try {
      disabledEmitsWithoutCaching(scratch);
      alphaRenamedModulesShareKey();
      repeatedCompilationHitsCache(scratch);
      semanticChangeMissesAndReemits(scratch);
      corruptEnvelopeRefuses(scratch);
      truncatedClassRefuses(scratch);
      nullWiringFailsLoudly(scratch);
      System.out.println("CasDriverWiringCheck: 7/7 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  // ------------------------------------------------------------- fixtures

  private static Jstg.Ident top(String unit, String module, String name, int ord) {
    String key = unit + "\0" + module + "\0v\0" + name + "\0" + ord;
    return new Jstg.Ident(key, "binding", unit, module, "v", name, null, ord);
  }

  private static Jstg.Ident local(String name, int ord) {
    return new Jstg.Ident("local:" + name + "#" + ord, "binding", null, null, "v", name, null, ord);
  }

  private static Jstg.Binder lifted(Jstg.Ident id) {
    return new Jstg.Binder(id, List.of(Jstg.Rep.LIFTED), false);
  }

  /** One single-SCC document: {@code <name> = <lit>}. */
  private static Jstg.Doc litDoc(String unit, String module, String name, String lit) {
    Jstg.Ident id = top(unit, module, name, 0);
    Jstg.Lit number = new Jstg.Lit("number", "Int", lit, null, null, null, null, null);
    Jstg.Closure clos = new Jstg.Closure(
        "reentrant", "ccs", List.of(), List.of(), new Jstg.LitE(number), null, false);
    Jstg.Bind bind = new Jstg.Bind(lifted(id), clos);
    return new Jstg.Doc(unit, module, List.of(),
        List.of(new Jstg.BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(),
        new Jstg.Interface("00000000000000000000000000000000", Map.of()));
  }

  /**
   * One single-SCC identity document: {@code <name> = \<arg> -> <arg>}.
   * The body references the bound argument, so renaming it exercises
   * the De Bruijn &alpha;-normalization (never the binder name).
   */
  private static Jstg.Doc idDoc(String unit, String module, String name, String arg, int ord) {
    Jstg.Ident id = top(unit, module, name, 0);
    Jstg.Ident param = local(arg, ord);
    Jstg.Expr body = new Jstg.App(param, List.of());
    Jstg.Closure clos = new Jstg.Closure(
        "reentrant", "ccs", List.of(), List.of(lifted(param)), body, null, false);
    Jstg.Bind bind = new Jstg.Bind(lifted(id), clos);
    return new Jstg.Doc(unit, module, List.of(),
        List.of(new Jstg.BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(),
        new Jstg.Interface("00000000000000000000000000000000", Map.of()));
  }

  /** Wraps {@code body} in a source tick, which the hasher strips (cosmetic). */
  private static Jstg.Expr sourced(Jstg.Expr body) {
    return new Jstg.TickE("source Main.hs:1:1:1:10", body);
  }

  private static Jstg.Doc sourcedLitDoc(String unit, String module, String name, String lit) {
    Jstg.Ident id = top(unit, module, name, 0);
    Jstg.Lit number = new Jstg.Lit("number", "Int", lit, null, null, null, null, null);
    Jstg.Closure clos = new Jstg.Closure(
        "reentrant", "ccs", List.of(), List.of(), sourced(new Jstg.LitE(number)), null, false);
    Jstg.Bind bind = new Jstg.Bind(lifted(id), clos);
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

  /** The single {@code H_mstg} of a one-SCC fixture document. */
  private static Hash256 soleScc(Jstg.Doc doc) {
    MstgSccHasher.Result hashed = MstgSccHasher.hashDoc(doc);
    assertEquals(1, hashed.canonicalSccBytes().size(), "fixture doc has one SCC");
    return hashed.canonicalSccBytes().keySet().iterator().next();
  }

  /** Deterministic class bytes for one document version (the test emitter). */
  private static byte[] classBytes(String tag) {
    return ("class-bytes:" + tag).getBytes(StandardCharsets.UTF_8);
  }

  private static final class CountingEmitter implements CasPhaseHookAdapter.ClassEmitter {
    private final AtomicInteger calls = new AtomicInteger();
    private final String tag;

    CountingEmitter(String tag) {
      this.tag = tag;
    }

    @Override
    public byte[] emit(Hash256 hMstg) {
      calls.incrementAndGet();
      return classBytes(tag + ":" + hMstg.toHex());
    }

    int calls() {
      return calls.get();
    }
  }

  // ------------------------------------------------------------- regression

  /**
   * Regression: the disabled adapter is the pass-through identity — every
   * resolution emits directly with no store touch and no counter
   * movement, so default compilation stays byte-identical.
   */
  private static void disabledEmitsWithoutCaching(Path scratch) throws Exception {
    CasStore store = CasStore.inMemory();
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.disabled();
    Jstg.Doc doc = litDoc("test", "M", "x", "42");
    Path document = writeDoc(scratch, "M.jstg.json", doc);
    byte[] before = Files.readAllBytes(document);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "disabled transform passes");
    assertTrue(Arrays.equals(before, Files.readAllBytes(document)),
        "disabled transform leaves document bytes identical");
    Hash256 h = soleScc(doc);
    CountingEmitter emitter = new CountingEmitter("disabled");
    byte[] first = hook.classForOrEmit(h, emitter);
    byte[] second = hook.classForOrEmit(h, emitter);
    assertTrue(Arrays.equals(first, second), "disabled emissions stay byte-identical");
    assertEquals(2, emitter.calls(), "disabled adapter caches nothing: every call emits");
    assertEquals(0L, hook.classHits(), "disabled adapter records no class hits");
    assertEquals(0L, hook.classMisses(), "disabled adapter records no class misses");
    assertEquals(0L, hook.hits(), "disabled adapter records no SCC hits");
    assertEquals(0L, hook.misses(), "disabled adapter records no SCC misses");
    assertEquals(0, store.memoryEntryCount(), "disabled adapter touches no store");
    System.out.println("disabled adapter emits directly with no caching: " + h.toHex());
  }

  /**
   * Regression: &alpha;-renamed equivalents (top-level binder, local
   * argument, and source-tick-only edits) share one identical {@code
   * H_mstg} key, so cosmetic edits never invalidate the class cache.
   */
  private static void alphaRenamedModulesShareKey() throws Exception {
    Hash256 plain = soleScc(litDoc("test", "Alpha", "x", "42"));
    Hash256 topRenamed = soleScc(litDoc("test", "Alpha", "y", "42"));
    assertEquals(plain, topRenamed, "top-level rename shares the key");
    Hash256 idA = soleScc(idDoc("test", "Alpha", "id", "a", 0));
    Hash256 idB = soleScc(idDoc("test", "Alpha", "id", "b", 7));
    assertEquals(idA, idB, "local argument rename shares the key");
    Hash256 ticked = soleScc(sourcedLitDoc("test", "Alpha", "x", "42"));
    assertEquals(plain, ticked, "source-tick-only edit shares the key");
    // The whitespace leg lives at the reader boundary: canonical JSON
    // refuses insignificant whitespace outright, so it can never reach
    // the hash — and equal documents hash equally through a re-read.
    Jstg.Doc reread = Reader.read(
        Writer.write(litDoc("test", "Alpha", "x", "42")).getBytes(StandardCharsets.UTF_8));
    assertEquals(plain, soleScc(reread), "re-read document hashes identically");
    System.out.println("alpha-renamed equivalents share one H_mstg: " + plain.toHex());
  }

  // ------------------------------------------------------------- positive

  /**
   * Positive: the first intra-unit resolution misses once, emits once,
   * and stores the class; a fresh adapter over the same store (the next
   * build) serves a byte-identical hit with {@code classHits >= 1} and
   * no second emission.
   */
  private static void repeatedCompilationHitsCache(Path scratch) throws Exception {
    CasStore store = CasStore.inMemory();
    Jstg.Doc doc = litDoc("test", "Hit", "x", "42");
    Path document = writeDoc(scratch, "Hit.jstg.json", doc);
    Hash256 h = soleScc(doc);
    CountingEmitter emitter = new CountingEmitter("hit");
    CasPhaseHookAdapter build1 = CasPhaseHookAdapter.of(store);
    assertTrue(build1.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "first build transform passes");
    byte[] first = build1.classForOrEmit(h, emitter);
    assertEquals(1, emitter.calls(), "first resolution emits exactly once");
    assertEquals(1L, build1.classMisses(), "first resolution records one class miss");
    assertEquals(0L, build1.classHits(), "first resolution records no class hit");
    // The next build binds a fresh adapter over the same store, exactly
    // like a long-lived daemon binds one hook instance per build.
    CasPhaseHookAdapter build2 = CasPhaseHookAdapter.of(store);
    assertTrue(build2.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "second build transform passes");
    byte[] second = build2.classForOrEmit(h, emitter);
    assertEquals(1, emitter.calls(), "cache hit re-emits nothing");
    assertTrue(Arrays.equals(first, second), "hit serves byte-identical class output");
    assertTrue(build2.classHits() >= 1, "hit is recorded");
    assertEquals(0L, build2.classMisses(), "repeat records no further class miss");
    System.out.println("repeated intra-unit compilation hits cache: " + h.toHex());
  }

  /**
   * Positive: a semantic edit hashes differently, misses anew, and emits
   * fresh bytes, while the stale entry stays stored but unreferenced
   * (selective invalidation: only the edited SCC misses).
   */
  private static void semanticChangeMissesAndReemits(Path scratch) throws Exception {
    CasStore store = CasStore.inMemory();
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc before = litDoc("test", "Edit", "x", "42");
    Jstg.Doc after = litDoc("test", "Edit", "x", "43");
    Path document = writeDoc(scratch, "Edit.jstg.json", before);
    Hash256 hBefore = soleScc(before);
    Hash256 hAfter = soleScc(after);
    assertTrue(!hBefore.equals(hAfter), "semantic edit changes the SCC address");
    CountingEmitter emitBefore = new CountingEmitter("before");
    CountingEmitter emitAfter = new CountingEmitter("after");
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "original transform passes");
    byte[] first = hook.classForOrEmit(hBefore, emitBefore);
    assertEquals(1L, hook.classMisses(), "original resolution misses once");
    writeDoc(scratch, "Edit.jstg.json", after);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "edited transform passes");
    byte[] second = hook.classForOrEmit(hAfter, emitAfter);
    assertEquals(2L, hook.classMisses(), "edited SCC misses anew");
    assertEquals(0L, hook.classHits(), "edited SCC does not hit");
    assertTrue(!Arrays.equals(first, second), "edited SCC emits fresh bytes");
    assertTrue(store.contains(hBefore), "stale entry stays stored");
    assertTrue(store.contains(hAfter), "edited entry is stored");
    // The stale entry is still servable by address but no longer
    // referenced by the edited document: invalidation is selective.
    assertEquals(List.of(hAfter.toHex()),
        hook.observedDocuments().get("Edit.jstg.json"),
        "ledger tracks the edited SCC, not the stale one");
    System.out.println("semantic edit misses anew: " + hBefore.toHex() + " -> " + hAfter.toHex());
  }

  // ------------------------------------------------------------- negative

  /**
   * Negative: a corrupted store envelope refuses in {@code
   * classForOrEmit} with the store's corruption verdict and without
   * consulting the emitter — never serving or masking suspect bytes.
   */
  private static void corruptEnvelopeRefuses(Path scratch) throws Exception {
    Path casRoot = scratch.resolve("cas-corrupt-envelope");
    CasStore store = CasStore.at(casRoot);
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc doc = litDoc("test", "Corrupt", "x", "9");
    Path document = writeDoc(scratch, "Corrupt.jstg.json", doc);
    Hash256 h = soleScc(doc);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "clean transform passes");
    CountingEmitter emitter = new CountingEmitter("corrupt");
    hook.classForOrEmit(h, emitter);
    assertEquals(1, emitter.calls(), "clean resolution emits once");
    Path envelope = casRoot.resolve("v1/mstg/" + h.toHex().substring(0, 2) + "/" + h.toHex() + ".scc.json");
    assertTrue(Files.isRegularFile(envelope), "envelope exists before corruption");
    Files.write(envelope, "{\"v\":1,\"hash\":\"tampered\"}".getBytes(StandardCharsets.UTF_8),
        StandardOpenOption.TRUNCATE_EXISTING);
    CountingEmitter retry = new CountingEmitter("corrupt-retry");
    try {
      hook.classForOrEmit(h, retry);
      throw new IllegalStateException("corrupt envelope served or masked");
    } catch (CasStore.CorruptedException expected) {
      assertTrue(expected.getMessage().contains(h.toHex())
          || expected.getMessage().contains("Corrupt"),
          "corruption verdict carries the address");
      System.out.println("corrupt envelope refuses: " + expected.getMessage());
    }
    assertEquals(0, retry.calls(), "corrupt entry never consults the emitter");
  }

  /**
   * Negative: a truncated class blob refuses with a hash-mismatch
   * verdict instead of serving shortened bytecode.
   */
  private static void truncatedClassRefuses(Path scratch) throws Exception {
    Path casRoot = scratch.resolve("cas-truncated-class");
    CasStore store = CasStore.at(casRoot);
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc doc = litDoc("test", "Trunc", "x", "11");
    Path document = writeDoc(scratch, "Trunc.jstg.json", doc);
    Hash256 h = soleScc(doc);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "clean transform passes");
    CountingEmitter emitter = new CountingEmitter("trunc");
    byte[] full = hook.classForOrEmit(h, emitter);
    assertTrue(full.length > 4, "fixture class bytes are truncatable");
    Path blob = casRoot.resolve("v1/mstg/" + h.toHex().substring(0, 2)
        + "/" + h.toHex() + "." + CasPhaseHookAdapter.CLASS_ARTIFACT_NAME + ".class");
    assertTrue(Files.isRegularFile(blob), "class blob exists before truncation");
    byte[] shortened = Arrays.copyOf(full, full.length / 2);
    Files.write(blob, shortened,
        StandardOpenOption.TRUNCATE_EXISTING);
    CountingEmitter retry = new CountingEmitter("trunc-retry");
    try {
      hook.classForOrEmit(h, retry);
      throw new IllegalStateException("truncated class blob served");
    } catch (CasStore.CorruptedException expected) {
      System.out.println("truncated class blob refuses: " + expected.getMessage());
    }
    assertEquals(0, retry.calls(), "truncated entry never consults the emitter");
  }

  /** Negative: null wiring and unobserved addresses fail loudly. */
  private static void nullWiringFailsLoudly(Path scratch) throws Exception {
    try {
      CasPhaseHookAdapter.of(null);
      throw new IllegalStateException("null store accepted");
    } catch (NullPointerException expected) {
      System.out.println("null store rejected: " + expected.getMessage());
    }
    CasStore store = CasStore.inMemory();
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    CountingEmitter emitter = new CountingEmitter("null");
    Hash256 h = soleScc(litDoc("test", "Null", "x", "1"));
    for (String leg : List.of("null-address", "null-emitter")) {
      try {
        if (leg.equals("null-address")) {
          hook.classForOrEmit(null, emitter);
        } else {
          hook.classForOrEmit(h, null);
        }
        throw new IllegalStateException("null accepted: " + leg);
      } catch (NullPointerException expected) {
        System.out.println("null rejected (" + leg + "): " + expected.getMessage());
      }
    }
    // An SCC the transform gate never observed refuses instead of
    // inventing an entry outside the gate — and the emitter stays silent.
    try {
      hook.classForOrEmit(h, emitter);
      throw new IllegalStateException("unobserved SCC served");
    } catch (CasStore.CorruptedException expected) {
      assertTrue(expected.getMessage().contains("transform gate"),
          "unobserved refusal names the gate");
      System.out.println("unobserved SCC refused: " + expected.getMessage());
    }
    assertEquals(0, emitter.calls(), "refused resolution never emits");
    assertEquals(0L, hook.classHits(), "refused resolution records no hit");
    assertEquals(0L, hook.classMisses(), "refused resolution records no miss");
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
}
