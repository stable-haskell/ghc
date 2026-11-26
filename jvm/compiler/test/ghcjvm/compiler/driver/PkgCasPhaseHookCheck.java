// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

/**
 * Focused discriminators for the {@link PkgCasPhaseHook} gate.
 *
 * <ul>
 *   <li>regression: the identity hook ({@link PkgCasPhaseHook#empty})
 *       leaves unpinned document bytes, flags, and verdicts
 *       untouched, and the SHA-256 helper matches the independent
 *       {@code abc} vector deterministically.</li>
 *   <li>positive: a pinned document whose bytes hash to the pinned
 *       {@code H_mstg} verifies, repeatedly and across threads, and
 *       the pin map is immutable under caller mutation.</li>
 *   <li>negative: tampered bytes, a wrong or non-canonical claimed
 *       hash, null inputs, malformed pins, an unreadable pinned
 *       document, and a version-skewed archive all fail closed with
 *       an attributed {@link DriverPhaseHooks.HookRefusal} or a loud
 *       construction error, never a silent pass. A returned refusal
 *       composes through {@code DriverPipeline} to
 *       {@code SourceDriver.Status.REFUSED} with no published
 *       artifact; that end-to-end composition is proven by
 *       {@code DriverPhaseHooksCheck}.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <classes>
 * ghcjvm.compiler.driver.PkgCasPhaseHookCheck}. Every leg is bounded;
 * any hang fails via the outer timeout. The check stays off the
 * {@code SourceDriver} closure on purpose: {@code beforeFrontend} is
 * a one-line delegation to the covered {@link
 * PkgCasPhaseHook#checkArchiveVersion}, asserted textually by the
 * triad test, so this check compiles against the driver seam alone.
 */
public final class PkgCasPhaseHookCheck {
  private PkgCasPhaseHookCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("pkg-cas-hook-check-");
    try {
      versionGateIsIdentity(scratch);
      knownVectorAndDeterminism();
      pinnedHitVerifies(scratch);
      tamperedBytesRefuse(scratch);
      corruptAndNullRefuse(scratch);
      versionMismatchRefusesAndConcurrentStable(scratch);
      System.out.println("PkgCasPhaseHookCheck: 6/6 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Regression: the empty hook is the identity on every gate. */
  private static void versionGateIsIdentity(Path scratch) throws Exception {
    PkgCasPhaseHook hook = PkgCasPhaseHook.empty();
    assertEquals(1, hook.archiveVersion(), "empty hook stamps archive version 1");
    assertTrue(hook.pinned().isEmpty(), "empty hook pins nothing");
    assertTrue(PkgCasPhaseHook.checkArchiveVersion(1).isEmpty(), "version 1 passes");
    Path document = scratch.resolve("M.jstg.json");
    byte[] before = "{\"module\":\"M\"}".getBytes(StandardCharsets.UTF_8);
    Files.write(document, before);
    assertTrue(
        hook.onMstgSccHash(PkgCasPhaseHook.sha256Hex(before), document).isEmpty(),
        "unpinned document passes");
    assertTrue(
        java.util.Arrays.equals(before, Files.readAllBytes(document)),
        "identity gate leaves document bytes identical");
    // The ambient composition still chains: empty chained with
    // empty stays a pass on every field.
    DriverPhaseHooks chained =
        DriverPhaseHooks.chain(PkgCasPhaseHook.empty(), PkgCasPhaseHook.empty());
    assertTrue(
        chained.onMstgSccHash(PkgCasPhaseHook.sha256Hex(before), document).isEmpty(),
        "chained identity passes");
    System.out.println("identity hook passes unpinned documents untouched");
  }

  /** Regression: the hasher matches the independent vector, stably. */
  private static void knownVectorAndDeterminism() {
    // SHA-256("abc") is the standard empty-context vector.
    List<String> first = List.of(PkgCasPhaseHook.sha256Hex(
        "abc".getBytes(StandardCharsets.UTF_8)));
    assertEquals(
        List.of("ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"),
        first,
        "hasher matches the independent abc vector");
    assertEquals(
        first.get(0),
        PkgCasPhaseHook.sha256Hex("abc".getBytes(StandardCharsets.UTF_8)),
        "hasher is deterministic");
    assertEquals("M.jstg.json",
        PkgCasPhaseHook.docKey(Path.of("/tmp/stage/M.jstg.json")), "doc key is the file name");
    System.out.println("hasher matches the abc vector deterministically");
  }

  /** Positive: a pinned document verifies, and pins are immutable. */
  private static void pinnedHitVerifies(Path scratch) throws Exception {
    Path document = scratch.resolve("HookMod.jstg.json");
    byte[] bytes = "{\"module\":\"HookMod\",\"mstg\":1}".getBytes(StandardCharsets.UTF_8);
    Files.write(document, bytes);
    String hMstg = PkgCasPhaseHook.sha256Hex(bytes);
    String hSem = PkgCasPhaseHook.sha256Hex("sem:HookMod".getBytes(StandardCharsets.UTF_8));
    Map<String, PkgCasPhaseHook.PinnedEntry> pins = new java.util.HashMap<>();
    pins.put("HookMod.jstg.json", new PkgCasPhaseHook.PinnedEntry(hSem, hMstg));
    PkgCasPhaseHook hook = PkgCasPhaseHook.of(1, pins);
    // Caller-side mutation after construction is not observed.
    pins.clear();
    assertEquals(1, hook.pinned().size(), "hook copied the pin map");
    Map<String, PkgCasPhaseHook.PinnedEntry> view = new HashMap<>(hook.pinned());
    view.clear();
    assertEquals(1, hook.pinned().size(), "pinned() returns a copy");
    Optional<DriverPhaseHooks.HookRefusal> first = hook.onMstgSccHash(hMstg, document);
    Optional<DriverPhaseHooks.HookRefusal> second = hook.onMstgSccHash(hMstg, document);
    assertTrue(first.isEmpty(), "pinned hit verifies");
    assertEquals(first, second, "verdict is deterministic across reads");
    assertTrue(
        PkgCasPhaseHook.verifyDocument(
                bytes, hMstg, new PkgCasPhaseHook.PinnedEntry(hSem, hMstg)).isEmpty(),
        "static verifier passes the pinned pair");
    System.out.println("pinned document verifies deterministically");
  }

  /** Negative: tampered bytes and hash-channel skew refuse. */
  private static void tamperedBytesRefuse(Path scratch) throws Exception {
    Path document = scratch.resolve("Tampered.jstg.json");
    byte[] bytes = "{\"module\":\"Tampered\"}".getBytes(StandardCharsets.UTF_8);
    Files.write(document, bytes);
    String hMstg = PkgCasPhaseHook.sha256Hex(bytes);
    String hSem = PkgCasPhaseHook.sha256Hex("sem:Tampered".getBytes(StandardCharsets.UTF_8));
    PkgCasPhaseHook hook = PkgCasPhaseHook.of(
        1, Map.of("Tampered.jstg.json", new PkgCasPhaseHook.PinnedEntry(hSem, hMstg)));
    byte[] flipped = bytes.clone();
    flipped[flipped.length - 2] ^= 0x01;
    Optional<DriverPhaseHooks.HookRefusal> tampered =
        PkgCasPhaseHook.verifyDocument(
            flipped, hMstg, new PkgCasPhaseHook.PinnedEntry(hSem, hMstg));
    assertTrue(tampered.isPresent(), "flipped bytes refuse");
    assertEquals("onMstgSccHash", tampered.get().stage(), "tamper refusal names the stage");
    assertTrue(tampered.get().reason().contains("tampered"), "tamper refusal carries the reason");
    // A wrong claimed hash refuses even when the bytes match the pin.
    Optional<DriverPhaseHooks.HookRefusal> skewed =
        PkgCasPhaseHook.verifyDocument(
            bytes, hSem, new PkgCasPhaseHook.PinnedEntry(hSem, hMstg));
    assertTrue(skewed.isPresent(), "hash-channel skew refuses");
    // Non-canonical (uppercase) digests refuse: the gate compares
    // canonical lowercase form only.
    Optional<DriverPhaseHooks.HookRefusal> upper =
        PkgCasPhaseHook.verifyDocument(
            bytes,
            hMstg.toUpperCase(java.util.Locale.ROOT),
            new PkgCasPhaseHook.PinnedEntry(hSem, hMstg));
    assertTrue(upper.isPresent(), "uppercase claimed hash refuses");
    // The live gate sees the same refusal through the file path.
    Files.write(document, flipped);
    Optional<DriverPhaseHooks.HookRefusal> live = hook.onMstgSccHash(hMstg, document);
    assertTrue(live.isPresent(), "tampered file refuses through onMstgSccHash");
    assertEquals("onMstgSccHash", live.get().stage(), "live refusal names the stage");
    System.out.println("tampered bytes and hash skew refuse with attribution");
  }

  /** Negative: corrupt, missing, and null inputs fail closed. */
  private static void corruptAndNullRefuse(Path scratch) throws Exception {
    PkgCasPhaseHook.PinnedEntry pin = new PkgCasPhaseHook.PinnedEntry(
        PkgCasPhaseHook.sha256Hex("sem:C".getBytes(StandardCharsets.UTF_8)),
        PkgCasPhaseHook.sha256Hex("mstg:C".getBytes(StandardCharsets.UTF_8)));
    byte[] bytes = "c".getBytes(StandardCharsets.UTF_8);
    assertTrue(
        PkgCasPhaseHook.verifyDocument(null, "x", pin).isPresent(), "null bytes refuse");
    assertTrue(
        PkgCasPhaseHook.verifyDocument(bytes, null, pin).isPresent(), "null hash refuses");
    assertTrue(
        PkgCasPhaseHook.verifyDocument(bytes, "x", null).isPresent(), "null pin refuses");
    assertTrue(
        PkgCasPhaseHook.verifyDocument(bytes, "not-hex", pin).isPresent(),
        "malformed claimed hash refuses");
    for (String bad : new String[] {"", "abc",
        "BA7816BF8F01CFEA414140DE5DAE2223B00361A396177A9CB410FF61F20015AD",
        "zz7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"}) {
      try {
        new PkgCasPhaseHook.PinnedEntry(bad,
            PkgCasPhaseHook.sha256Hex("m".getBytes(StandardCharsets.UTF_8)));
        throw new IllegalStateException("malformed hSem accepted: " + bad);
      } catch (IllegalArgumentException expected) {
        System.out.println("malformed pin rejected: " + expected.getMessage());
      }
    }
    try {
      PkgCasPhaseHook.of(1, null);
      throw new IllegalStateException("null pin map accepted");
    } catch (NullPointerException expected) {
      System.out.println("null pin map rejected: " + expected.getMessage());
    }
    // A pinned document that cannot be read refuses instead of
    // silently passing a document the gate never measured.
    PkgCasPhaseHook hook = PkgCasPhaseHook.of(
        1, Map.of("Gone.jstg.json", pin));
    Optional<DriverPhaseHooks.HookRefusal> missing =
        hook.onMstgSccHash(PkgCasPhaseHook.sha256Hex(bytes), scratch.resolve("Gone.jstg.json"));
    assertTrue(missing.isPresent(), "unreadable pinned document refuses");
    assertTrue(missing.get().reason().contains("Gone.jstg.json"), "refusal names the document");
    System.out.println("corrupt, missing, and null inputs fail closed");
  }

  /** Negative version skew plus positive concurrent stability. */
  private static void versionMismatchRefusesAndConcurrentStable(Path scratch) throws Exception {
    for (int bad : new int[] {0, 2, -1, 99}) {
      Optional<DriverPhaseHooks.HookRefusal> refused = PkgCasPhaseHook.checkArchiveVersion(bad);
      assertTrue(refused.isPresent(), "version " + bad + " refuses");
      assertEquals("pkgCasVersion", refused.get().stage(), "version refusal names the stage");
      assertTrue(refused.get().reason().contains(String.valueOf(bad)),
          "version refusal carries the archive stamp");
    }
    Path document = scratch.resolve("Race.jstg.json");
    byte[] bytes = "{\"module\":\"Race\"}".getBytes(StandardCharsets.UTF_8);
    Files.write(document, bytes);
    String hMstg = PkgCasPhaseHook.sha256Hex(bytes);
    String hSem = PkgCasPhaseHook.sha256Hex("sem:Race".getBytes(StandardCharsets.UTF_8));
    PkgCasPhaseHook hook = PkgCasPhaseHook.of(
        1, Map.of("Race.jstg.json", new PkgCasPhaseHook.PinnedEntry(hSem, hMstg)));
    int threads = 8;
    int iterations = 50;
    List<Thread> workers = new ArrayList<>(threads);
    List<Throwable> failures = Collections.synchronizedList(new ArrayList<>());
    for (int t = 0; t < threads; t++) {
      Thread worker = new Thread(() -> {
        try {
          for (int i = 0; i < iterations; i++) {
            if (hook.onMstgSccHash(hMstg, document).isPresent()) {
              throw new IllegalStateException("pinned hit refused under concurrency");
            }
          }
        } catch (Throwable failure) {
          failures.add(failure);
        }
      }, "pkg-cas-hook-worker-" + t);
      workers.add(worker);
      worker.start();
    }
    for (Thread worker : workers) {
      worker.join(60_000);
      assertTrue(!worker.isAlive(), "worker reaped within the bound");
    }
    assertTrue(failures.isEmpty(), "no worker failed: " + failures);
    System.out.println("version skew refuses; concurrent pins stay stable");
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
