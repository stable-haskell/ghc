// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/**
 * Focused discriminators for the {@link DriverPhaseHooks} seam.
 *
 * <ul>
 *   <li>regression / byte-identity: {@link DriverPhaseHooks#NOOP} leaves
 *       document bytes, frontend flags, and pipeline results identical
 *       to the default path.</li>
 *   <li>positive: chained {@code beforeFrontend} +
 *       {@code transformJstgJson} + {@code beforePublishJar} hooks run
 *       in exact deterministic order and can augment compilation
 *       cleanly across concurrent threads.</li>
 *   <li>negative: a hook returning a refusal, returning {@code null},
 *       or throwing an unchecked exception fails closed to {@code
 *       REFUSED}, never publishing a partial artifact.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.driver.DriverPhaseHooksCheck}. Every leg is bounded;
 * any hang fails via the outer timeout.
 */
public final class DriverPhaseHooksCheck {
  private DriverPhaseHooksCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("phase-hooks-check-");
    try {
      noopKeepsBytesAndArgv(scratch);
      chainedHooksRunInDeterministicOrder();
      publishGateRefusesWithoutWriting(scratch);
      refusalFailsClosedEndToEnd(scratch);
      throwingHookFailsClosedEndToEnd(scratch);
      concurrentChainsStayOrdered();
      System.out.println("DriverPhaseHooksCheck: 6/6 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /**
   * Probe hooks: records every invocation, then answers with a fixed
   * verdict, optionally exploding or appending bytes to the visited
   * document.
   */
  private static final class Probe implements DriverPhaseHooks {
    private final List<String> events;
    private final String tag;
    private final Optional<HookRefusal> verdict;
    private final boolean explode;
    private final List<String> injected;
    private final byte[] appendBytes;

    Probe(
        List<String> events,
        String tag,
        Optional<HookRefusal> verdict,
        boolean explode,
        List<String> injected,
        byte[] appendBytes) {
      this.events = events;
      this.tag = tag;
      this.verdict = verdict;
      this.explode = explode;
      this.injected = List.copyOf(injected);
      this.appendBytes = appendBytes == null ? null : appendBytes.clone();
    }

    private Optional<HookRefusal> note(String method) {
      events.add(Thread.currentThread().getName() + ":" + tag + ":" + method);
      if (explode) {
        throw new IllegalStateException("probe explosion at " + method);
      }
      return verdict;
    }

    @Override
    public Optional<HookRefusal> beforeFrontend(FrontendStageContext context) {
      return note("beforeFrontend");
    }

    @Override
    public List<String> extraFrontendArgs() {
      return injected;
    }

    @Override
    public Optional<HookRefusal> transformJstgJson(Path jstgPath, JstgStageContext context) {
      Optional<HookRefusal> outcome = note("transformJstgJson");
      if (outcome.isEmpty() && appendBytes != null) {
        try {
          Files.write(jstgPath, appendBytes, StandardOpenOption.APPEND);
        } catch (java.io.IOException e) {
          throw new IllegalStateException("probe cannot append to " + jstgPath, e);
        }
      }
      return outcome;
    }

    @Override
    public Optional<HookRefusal> onMstgSccHash(String sccHash, Path jstgPath) {
      return note("onMstgSccHash");
    }

    @Override
    public Optional<HookRefusal> beforePublishJar(Path candidateJar, PublishStageContext context) {
      return note("beforePublishJar");
    }
  }

  private static Probe passing(List<String> events, String tag) {
    return new Probe(events, tag, Optional.empty(), false, List.of(), null);
  }

  /** Regression: NOOP is the identity on bytes, flags, and results. */
  private static void noopKeepsBytesAndArgv(Path scratch) throws Exception {
    Path document = scratch.resolve("M.jstg.json");
    byte[] before = "{\"module\":\"M\"}".getBytes(java.nio.charset.StandardCharsets.UTF_8);
    Files.write(document, before);
    DriverPhaseHooks.JstgStageContext context =
        new DriverPhaseHooks.JstgStageContext(scratch, List.of(document));
    assertTrue(
        DriverPipeline.checkHook(
            "transformJstgJson",
            () -> DriverPhaseHooks.NOOP.transformJstgJson(document, context)).isEmpty(),
        "NOOP transform passes");
    assertTrue(
        DriverPipeline.checkHook(
            "onMstgSccHash",
            () -> DriverPhaseHooks.NOOP.onMstgSccHash("hash", document)).isEmpty(),
        "NOOP hash notification passes");
    assertTrue(
        java.util.Arrays.equals(before, Files.readAllBytes(document)),
        "NOOP transform leaves document bytes identical");
    // SHA-256("abc") is the standard empty-context vector: the hasher
    // the hash gate reports through must match it exactly.
    Path abc = scratch.resolve("abc.txt");
    Files.write(abc, "abc".getBytes(java.nio.charset.StandardCharsets.UTF_8));
    List<String> hashes = DriverPipeline.hashDocuments(List.of(abc));
    assertEquals(
        List.of("ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"),
        hashes,
        "document hash matches the independent vector");
    assertEquals(
        hashes, DriverPipeline.hashDocuments(List.of(abc)), "document hash is deterministic");
    SourceDriver.Request request = fastRequest(scratch, "out.jar");
    assertEquals(
        request.extraFrontendArgs(),
        DriverPipeline.combinedExtraFrontendArgs(request, DriverPhaseHooks.NOOP),
        "NOOP injects no frontend flags");
    // The overload delegates: default, explicit NOOP, and a chained
    // identity must agree field-for-field on the fast refusal path.
    SourceDriver.Result baseline = DriverPipeline.run(request);
    SourceDriver.Result explicit = DriverPipeline.run(request, DriverPhaseHooks.NOOP);
    List<String> events = Collections.synchronizedList(new ArrayList<>());
    SourceDriver.Result chained =
        DriverPipeline.run(request, DriverPhaseHooks.chain(DriverPhaseHooks.NOOP,
            passing(events, "noop")));
    assertEquals(baseline, explicit, "run(request) equals run(request, NOOP)");
    assertEquals(baseline, chained, "run(request) equals run(request, chain(NOOP, NOOP))");
    assertTrue(DriverPhaseHooks.boundOrNoop() == DriverPhaseHooks.NOOP,
        "unbound ambient hooks are NOOP");
    System.out.println("noop keeps bytes, flags, and results identical");
  }

  /** Positive: chained hooks run in exact deterministic order. */
  private static void chainedHooksRunInDeterministicOrder() throws Exception {
    Path scratch = Files.createTempDirectory("phase-hooks-order-");
    try {
      Path document = scratch.resolve("M.jstg.json");
      Files.write(document, "{}".getBytes(java.nio.charset.StandardCharsets.UTF_8));
      DriverPhaseHooks.JstgStageContext context =
          new DriverPhaseHooks.JstgStageContext(scratch, List.of(document));
      List<String> events = Collections.synchronizedList(new ArrayList<>());
      DriverPhaseHooks chained =
          DriverPhaseHooks.chain(passing(events, "first"), passing(events, "second"));
      SourceDriver.Request request = fastRequest(scratch, "out.jar");
      assertTrue(chained.beforeFrontend(
          new DriverPhaseHooks.FrontendStageContext(request)).isEmpty(), "chain passes");
      assertTrue(chained.transformJstgJson(document, context).isEmpty(), "chain transforms");
      assertTrue(chained.onMstgSccHash("hash", document).isEmpty(), "chain hashes");
      assertTrue(chained.beforePublishJar(document,
          new DriverPhaseHooks.PublishStageContext(document, request)).isEmpty(),
          "chain publishes");
      List<String> methods = events.stream().map(e -> e.substring(e.lastIndexOf(':') + 1)).toList();
      assertEquals(
          List.of("beforeFrontend", "beforeFrontend",
              "transformJstgJson", "transformJstgJson",
              "onMstgSccHash", "onMstgSccHash",
              "beforePublishJar", "beforePublishJar"),
          methods,
          "chained hooks run first-then-second per stage");
      for (String event : events) {
        String thread = event.substring(0, event.indexOf(':'));
        assertEquals(Thread.currentThread().getName(), thread, "same-thread order at " + event);
      }
      // First refusal wins and the second hook never runs.
      List<String> refused = Collections.synchronizedList(new ArrayList<>());
      DriverPhaseHooks.HookRefusal denial =
          new DriverPhaseHooks.HookRefusal("beforeFrontend", "cache hit");
      DriverPhaseHooks shorted = DriverPhaseHooks.chain(
          new Probe(refused, "first", Optional.of(denial), false, List.of(), null),
          passing(refused, "second"));
      Optional<DriverPhaseHooks.HookRefusal> outcome = shorted.beforeFrontend(
          new DriverPhaseHooks.FrontendStageContext(request));
      assertEquals(Optional.of(denial), outcome, "first refusal wins");
      assertEquals(1, refused.size(), "second hook never runs after refusal");
      // Injected flags concatenate in chain order.
      DriverPhaseHooks flags = DriverPhaseHooks.chain(
          new Probe(new ArrayList<>(), "f", Optional.empty(), false, List.of("-a"), null),
          new Probe(new ArrayList<>(), "s", Optional.empty(), false, List.of("-b"), null));
      assertEquals(List.of("-a", "-b"), flags.extraFrontendArgs(), "flags concatenate in order");
      // The ambient lease scopes and restores (explicit close: a
      // try-with-resources variable never referenced in its body
      // trips -Xlint:try under -Werror).
      DriverPhaseHooks.Binding lease = DriverPhaseHooks.bind(chained);
      try {
        assertTrue(DriverPhaseHooks.boundOrNoop() == chained, "bound hooks are visible");
      } finally {
        lease.close();
      }
      assertTrue(DriverPhaseHooks.boundOrNoop() == DriverPhaseHooks.NOOP,
          "lease close restores NOOP");
      System.out.println("chained hooks run first-then-second per stage");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Publish-gate units: refusal and throw write nothing. */
  private static void publishGateRefusesWithoutWriting(Path scratch) throws Exception {
    Path candidate = scratch.resolve("candidate.jar");
    Files.write(candidate, new byte[] {1, 2, 3});
    Path output = scratch.resolve("never-created.jar");
    SourceDriver.Request request = fastRequestAt(scratch, output);
    List<String> events = Collections.synchronizedList(new ArrayList<>());
    DriverPhaseHooks.HookRefusal denial =
        new DriverPhaseHooks.HookRefusal("beforePublishJar", "verifier says no");
    Optional<DriverPhaseHooks.HookRefusal> refused =
        DriverPipeline.checkPublish(
            new Probe(events, "deny", Optional.of(denial), false, List.of(), null),
            candidate, request);
    assertEquals(Optional.of(denial), refused, "publish refusal surfaces with stage");
    assertTrue(Files.notExists(output), "refused publish creates no output");
    Optional<DriverPhaseHooks.HookRefusal> thrown =
        DriverPipeline.checkPublish(
            new Probe(events, "boom", Optional.empty(), true, List.of(), null),
            candidate, request);
    assertTrue(thrown.isPresent(), "throwing publish hook refuses");
    assertTrue(thrown.get().stage().equals("beforePublishJar"), "throw refusal names the stage");
    assertTrue(Files.notExists(output), "thrown publish creates no output");
    System.out.println("publish gate refuses without writing");
  }

  /** Negative: a returned refusal fails the build closed end to end. */
  private static void refusalFailsClosedEndToEnd(Path scratch) throws Exception {
    Path output = scratch.resolve("refused-out.jar");
    SourceDriver.Request request = fastRequestAt(scratch, output);
    List<String> events = Collections.synchronizedList(new ArrayList<>());
    DriverPhaseHooks.HookRefusal denial =
        new DriverPhaseHooks.HookRefusal("beforeFrontend", "package cache hit");
    DriverPhaseHooks hooks =
        new Probe(events, "deny", Optional.of(denial), false, List.of(), null);
    SourceDriver.Result result = DriverPipeline.run(request, hooks);
    assertEquals(SourceDriver.Status.REFUSED, result.status(), "refusal status is REFUSED");
    assertEquals(3, result.exitCode(), "refusal exit code is 3");
    assertTrue(result.output() == null, "refused result carries no output");
    assertTrue(result.message().contains("[beforeFrontend]"), "refusal names the stage");
    assertTrue(result.message().contains("package cache hit"), "refusal carries the reason");
    assertTrue(Files.notExists(output), "refused build publishes no artifact");
    System.out.println("returned refusal fails closed: " + result.message());
  }

  /** Negative: throws and nulls fail closed end to end, never publishing. */
  private static void throwingHookFailsClosedEndToEnd(Path scratch) throws Exception {
    Path output = scratch.resolve("thrown-out.jar");
    SourceDriver.Request request = fastRequestAt(scratch, output);
    List<String> events = Collections.synchronizedList(new ArrayList<>());
    SourceDriver.Result thrown = DriverPipeline.run(request,
        new Probe(events, "boom", Optional.empty(), true, List.of(), null));
    assertEquals(SourceDriver.Status.REFUSED, thrown.status(), "throw status is REFUSED");
    assertEquals(3, thrown.exitCode(), "throw exit code is 3");
    assertTrue(thrown.message().contains("[beforeFrontend]"), "throw refusal names the stage");
    assertTrue(thrown.message().contains("IllegalStateException"), "throw refusal names the cause");
    assertTrue(Files.notExists(output), "thrown build publishes no artifact");
    DriverPhaseHooks silent = new DriverPhaseHooks() {
      @Override
      public Optional<HookRefusal> beforeFrontend(FrontendStageContext context) {
        return null;
      }
    };
    SourceDriver.Result nullResult = DriverPipeline.run(
        fastRequestAt(scratch, scratch.resolve("null-out.jar")), silent);
    assertEquals(SourceDriver.Status.REFUSED, nullResult.status(), "null hook refuses");
    assertTrue(nullResult.message().contains("returned null"), "null refusal is attributed");
    // Refusal attribution itself fails fast on blank fields.
    for (String[] blank : new String[][] {{"", "reason"}, {"stage", ""}}) {
      try {
        new DriverPhaseHooks.HookRefusal(blank[0], blank[1]);
        throw new IllegalStateException("blank refusal accepted: " + blank[0] + "/" + blank[1]);
      } catch (IllegalArgumentException expected) {
        System.out.println("blank refusal rejected: " + expected.getMessage());
      }
    }
    System.out.println("throwing and null hooks fail closed");
  }

  /** Positive: chained hooks stay ordered across concurrent threads. */
  private static void concurrentChainsStayOrdered() throws Exception {
    int threads = 8;
    int iterations = 50;
    List<String> events = Collections.synchronizedList(new ArrayList<>());
    DriverPhaseHooks chained = DriverPhaseHooks.chain(
        passing(events, "first"), passing(events, "second"));
    Path scratch = Files.createTempDirectory("phase-hooks-race-");
    try {
      SourceDriver.Request request = fastRequest(scratch, "out.jar");
      List<Thread> workers = new ArrayList<>(threads);
      List<Throwable> failures = Collections.synchronizedList(new ArrayList<>());
      for (int t = 0; t < threads; t++) {
        Thread worker = new Thread(() -> {
          try {
            DriverPhaseHooks.FrontendStageContext context =
                new DriverPhaseHooks.FrontendStageContext(request);
            for (int i = 0; i < iterations; i++) {
              if (chained.beforeFrontend(context).isPresent()) {
                throw new IllegalStateException("unexpected refusal under concurrency");
              }
            }
          } catch (Throwable failure) {
            failures.add(failure);
          }
        }, "phase-hooks-worker-" + t);
        workers.add(worker);
        worker.start();
      }
      for (Thread worker : workers) {
        worker.join(60_000);
        assertTrue(!worker.isAlive(), "worker reaped within the bound");
      }
      assertTrue(failures.isEmpty(), "no worker failed: " + failures);
      assertEquals(threads * iterations * 2, events.size(), "every hook ran every time");
      for (int t = 0; t < threads; t++) {
        String name = "phase-hooks-worker-" + t;
        List<String> mine = events.stream()
            .filter(e -> e.startsWith(name + ":"))
            .map(e -> e.substring((name + ":").length()))
            .toList();
        assertEquals(iterations * 2, mine.size(), "worker kept all its events: " + name);
        for (int i = 0; i < mine.size(); i += 2) {
          assertEquals("first:beforeFrontend", mine.get(i), "first runs first at " + i);
          assertEquals("second:beforeFrontend", mine.get(i + 1), "second runs second at " + i);
        }
      }
      System.out.println(
          "concurrent chains ordered: " + threads + " threads x " + iterations + " iterations");
    } finally {
      deleteTree(scratch);
    }
  }

  private static SourceDriver.Request fastRequest(Path scratch, String jarName) {
    return fastRequestAt(scratch, scratch.resolve(jarName));
  }

  private static SourceDriver.Request fastRequestAt(Path scratch, Path output) {
    return new SourceDriver.Request(
        "Hello.hs",
        scratch.toAbsolutePath(),
        output.toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        true,
        List.of(), List.of());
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
