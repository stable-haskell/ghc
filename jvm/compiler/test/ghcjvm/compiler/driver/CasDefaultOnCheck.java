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
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Focused discriminators for the default-on intra-unit CAS hash cache:
 * {@link CasPhaseHookAdapter#defaultOn} with per-SCC class-hash pinning
 * (See Note [Cas Default-On Pinning] in {@link CasPhaseHookAdapter}).
 *
 * <ul>
 *   <li>regression: a {@code defaultOn} miss emits byte-for-byte what
 *       {@link CasPhaseHookAdapter#disabled} emits directly (zero
 *       observable behavior change on a miss), and the disabled adapter
 *       stays the pass-through identity with no store touch and no
 *       counter movement;</li>
 *   <li>positive (+): the first intra-unit resolution of an SCC misses
 *       once, emits once, and stores; the repeat within the same build
 *       is a hit serving byte-identical bytes with no second emission
 *       and clean {@code classHits}/{@code classMisses} telemetry; a
 *       semantic edit misses anew while the stale entry stays stored
 *       but unreferenced; a full default-on run leaves zero temp files
 *       and zero store files behind;</li>
 *   <li>negative (-): a store entry rewritten consistently enough to
 *       pass the store's own manifest check after the pin still refuses
 *       fail-closed via the pin without consulting the emitter, and
 *       null wiring plus unobserved addresses fail loudly — never a
 *       silent serve.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <classes>
 * ghcjvm.compiler.driver.CasDefaultOnCheck}. Every leg is bounded; any
 * hang fails via the outer timeout.
 */
public final class CasDefaultOnCheck {
  private CasDefaultOnCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("cas-default-on-check-");
    try {
      missMatchesDisabledByteForByte(scratch);
      disabledStaysIdentity(scratch);
      defaultOnHitsWithinBuild(scratch);
      semanticEditMissesAnew(scratch);
      defaultOnTouchesNoFiles(scratch);
      consistentTamperRefusesViaPin(scratch);
      nullWiringFailsLoudly();
      System.out.println("CasDefaultOnCheck: 7/7 legs green");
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
   * Regression: a default-on miss emits byte-for-byte what the disabled
   * adapter emits directly, so enabling the cache changes nothing
   * observable on a miss.
   */
  private static void missMatchesDisabledByteForByte(Path scratch) throws Exception {
    Jstg.Doc doc = litDoc("test", "Miss", "x", "42");
    Path document = writeDoc(scratch, "Miss.jstg.json", doc);
    Hash256 h = soleScc(doc);
    CountingEmitter off = new CountingEmitter("same");
    CountingEmitter on = new CountingEmitter("same");
    CasPhaseHookAdapter disabled = CasPhaseHookAdapter.disabled();
    assertTrue(disabled.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "disabled transform passes");
    byte[] direct = disabled.classForOrEmit(h, off);
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.defaultOn();
    assertTrue(hook.enabled(), "defaultOn adapter is enabled");
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "default-on transform passes");
    byte[] cached = hook.classForOrEmit(h, on);
    assertTrue(Arrays.equals(direct, cached), "miss emits byte-identical to disabled emission");
    assertEquals(1, off.calls(), "disabled emission runs once");
    assertEquals(1, on.calls(), "default-on miss emits exactly once");
    assertEquals(1L, hook.classMisses(), "default-on miss records one class miss");
    assertEquals(0L, hook.classHits(), "default-on miss records no class hit");
    assertEquals(0L, disabled.classHits(), "disabled adapter records no class hits");
    assertEquals(0L, disabled.classMisses(), "disabled adapter records no class misses");
    System.out.println("miss emits byte-identical to disabled direct emission: " + h.toHex());
  }

  /**
   * Regression: the disabled adapter stays the pass-through identity —
   * every resolution emits directly with no caching and no telemetry.
   */
  private static void disabledStaysIdentity(Path scratch) throws Exception {
    CasStore store = CasStore.inMemory();
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.disabled();
    Jstg.Doc doc = litDoc("test", "Off", "x", "7");
    Path document = writeDoc(scratch, "Off.jstg.json", doc);
    byte[] before = Files.readAllBytes(document);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "disabled transform passes");
    assertTrue(Arrays.equals(before, Files.readAllBytes(document)),
        "disabled transform leaves document bytes identical");
    Hash256 h = soleScc(doc);
    CountingEmitter emitter = new CountingEmitter("off");
    byte[] first = hook.classForOrEmit(h, emitter);
    byte[] second = hook.classForOrEmit(h, emitter);
    assertTrue(Arrays.equals(first, second), "disabled emissions stay byte-identical");
    assertEquals(2, emitter.calls(), "disabled adapter caches nothing: every call emits");
    assertEquals(0L, hook.classHits(), "disabled adapter records no class hits");
    assertEquals(0L, hook.classMisses(), "disabled adapter records no class misses");
    assertEquals(0, store.memoryEntryCount(), "disabled adapter touches no store");
    System.out.println("disabled adapter stays the pass-through identity: " + h.toHex());
  }

  // ------------------------------------------------------------- positive

  /**
   * Positive (+): the first default-on resolution misses once and
   * stores; the repeat within the same build hits byte-identical with
   * no second emission and clean hit/miss telemetry.
   */
  private static void defaultOnHitsWithinBuild(Path scratch) throws Exception {
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.defaultOn();
    Jstg.Doc doc = litDoc("test", "Hit", "x", "42");
    Path document = writeDoc(scratch, "DefHit.jstg.json", doc);
    Hash256 h = soleScc(doc);
    CountingEmitter emitter = new CountingEmitter("defhit");
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "first transform passes");
    assertEquals(1L, hook.misses(), "first transform records one miss");
    byte[] first = hook.classForOrEmit(h, emitter);
    assertEquals(1, emitter.calls(), "first resolution emits exactly once");
    assertEquals(1L, hook.classMisses(), "first resolution records one class miss");
    byte[] second = hook.classForOrEmit(h, emitter);
    assertEquals(1, emitter.calls(), "hit re-emits nothing");
    assertTrue(Arrays.equals(first, second), "hit serves byte-identical class output");
    assertEquals(1L, hook.classHits(), "hit is recorded");
    assertEquals(1L, hook.classMisses(), "repeat records no further class miss");
    System.out.println("default-on intra-unit repeat hits the cache: " + h.toHex());
  }

  /**
   * Positive (+): a semantic edit hashes differently and misses anew,
   * while the stale entry stays stored but unreferenced — invalidation
   * stays selective under the shared class-cache path.
   */
  private static void semanticEditMissesAnew(Path scratch) throws Exception {
    CasStore store = CasStore.inMemory();
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc before = litDoc("test", "Edit", "x", "42");
    Jstg.Doc after = litDoc("test", "Edit", "x", "43");
    Path document = writeDoc(scratch, "DefEdit.jstg.json", before);
    Hash256 hBefore = soleScc(before);
    Hash256 hAfter = soleScc(after);
    assertTrue(!hBefore.equals(hAfter), "semantic edit changes the SCC address");
    CountingEmitter emitBefore = new CountingEmitter("before");
    CountingEmitter emitAfter = new CountingEmitter("after");
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "original transform passes");
    byte[] first = hook.classForOrEmit(hBefore, emitBefore);
    assertEquals(1L, hook.classMisses(), "original resolution misses once");
    writeDoc(scratch, "DefEdit.jstg.json", after);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "edited transform passes");
    byte[] second = hook.classForOrEmit(hAfter, emitAfter);
    assertEquals(2L, hook.classMisses(), "edited SCC misses anew");
    assertEquals(0L, hook.classHits(), "edited SCC does not hit");
    assertTrue(!Arrays.equals(first, second), "edited SCC emits fresh bytes");
    assertTrue(store.contains(hBefore), "stale entry stays stored");
    assertTrue(store.contains(hAfter), "edited entry is stored");
    assertEquals(List.of(hAfter.toHex()),
        hook.observedDocuments().get("DefEdit.jstg.json"),
        "ledger tracks the edited SCC, not the stale one");
    System.out.println("semantic edit misses anew: " + hBefore.toHex() + " -> " + hAfter.toHex());
  }

  /**
   * Positive (+) boundary: a full default-on run — transform plus two
   * class resolutions — leaves zero temp files and zero store files
   * behind: the only files under the scratch root are the inputs.
   */
  private static void defaultOnTouchesNoFiles(Path scratch) throws Exception {
    Path run = scratch.resolve("no-files-run");
    Files.createDirectories(run);
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.defaultOn();
    Jstg.Doc doc = litDoc("test", "Clean", "x", "5");
    Path document = writeDoc(run, "Clean.jstg.json", doc);
    Hash256 h = soleScc(doc);
    CountingEmitter emitter = new CountingEmitter("clean");
    assertTrue(hook.transformJstgJson(document, stageContext(run, document)).isEmpty(),
        "transform passes");
    hook.classForOrEmit(h, emitter);
    hook.classForOrEmit(h, emitter);
    assertEquals(1, emitter.calls(), "repeat hits: one emission total");
    try (var walk = Files.walk(run)) {
      List<Path> strays = walk.filter(Files::isRegularFile)
          .filter(p -> !p.getFileName().toString().endsWith(".jstg.json"))
          .toList();
      assertTrue(strays.isEmpty(), "default-on run leaves no sidecar files: " + strays);
    }
    assertTrue(Files.notExists(run.resolve("v1")), "default-on run creates no CAS tree");
    System.out.println("default-on run touches no files beyond the input");
  }

  // ------------------------------------------------------------- negative

  /**
   * Negative (-): a store entry rewritten consistently enough to pass
   * the store's own manifest check after the pin still refuses
   * fail-closed via the SHA-256 pin — never serving the rewritten
   * bytecode and never consulting the emitter.
   */
  private static void consistentTamperRefusesViaPin(Path scratch) throws Exception {
    Path casRoot = scratch.resolve("cas-default-on-pin");
    CasStore store = CasStore.at(casRoot);
    CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
    Jstg.Doc doc = litDoc("test", "Pin", "x", "9");
    Path document = writeDoc(scratch, "Pin.jstg.json", doc);
    Hash256 h = soleScc(doc);
    assertTrue(hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
        "clean transform passes");
    CountingEmitter emitter = new CountingEmitter("pin");
    byte[] clean = hook.classForOrEmit(h, emitter);
    assertEquals(1, emitter.calls(), "clean resolution emits once");
    // Rewrite the class blob and patch the manifest's recorded class
    // hash to match, so the store's own checks pass on the rewrite.
    byte[] tampered = clean.clone();
    tampered[0] ^= 0x01;
    assertTrue(!Arrays.equals(clean, tampered), "tamper changes the bytecode");
    String blobName = h.toHex().substring(0, 2) + "/" + h.toHex()
        + "." + CasPhaseHookAdapter.CLASS_ARTIFACT_NAME + ".class";
    Path blob = casRoot.resolve("v1/mstg/" + blobName);
    assertTrue(Files.isRegularFile(blob), "class blob exists before tampering");
    Files.write(blob, tampered, StandardOpenOption.TRUNCATE_EXISTING);
    Path manifest = casRoot.resolve(
        "v1/mstg/" + h.toHex().substring(0, 2) + "/" + h.toHex() + ".manifest.json");
    String manifestText = Files.readString(manifest, StandardCharsets.UTF_8);
    String cleanHash = Hash256.hashRaw(clean).toHex();
    String tamperedHash = Hash256.hashRaw(tampered).toHex();
    String token = "\"cls\":\"" + cleanHash + "\"";
    assertTrue(manifestText.contains(token), "manifest records the clean class hash");
    Files.writeString(manifest, manifestText.replace(token, "\"cls\":\"" + tamperedHash + "\""),
        StandardCharsets.UTF_8, StandardOpenOption.TRUNCATE_EXISTING);
    long hitsBefore = hook.classHits();
    long missesBefore = hook.classMisses();
    CountingEmitter retry = new CountingEmitter("pin-retry");
    try {
      hook.classForOrEmit(h, retry);
      throw new IllegalStateException("consistently rewritten entry served");
    } catch (CasStore.CorruptedException expected) {
      assertTrue(expected.getMessage().contains(h.toHex()),
          "pin refusal carries the address");
      assertTrue(expected.getMessage().contains("pin mismatch"),
          "pin refusal names the pin check");
      System.out.println("consistently rewritten entry refuses via the pin: "
          + expected.getMessage());
    }
    assertEquals(0, retry.calls(), "pin refusal never consults the emitter");
    assertEquals(hitsBefore, hook.classHits(), "refused serve records no hit");
    assertEquals(missesBefore, hook.classMisses(), "refused serve records no miss");
  }

  /** Negative (-): null wiring and unobserved addresses fail loudly. */
  private static void nullWiringFailsLoudly() {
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
      } catch (Exception unexpected) {
        throw new IllegalStateException("wrong failure for " + leg + ": " + unexpected);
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
    } catch (Exception unexpected) {
      throw new IllegalStateException("wrong failure for unobserved SCC: " + unexpected);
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
