// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/**
 * Focused discriminators for the {@link PureThPhaseHook} gate.
 *
 * <ul>
 *   <li>regression: marker-free sources (including IO-heavy plain
 *       modules) pass untouched, so non-TH builds stay byte-identical.</li>
 *   <li>positive: pure splice, quote, and blessed quasi-quote sources
 *       pass deterministically with no subprocess and no {@code iserv}.</li>
 *   <li>negative: every banned impurity token plus unknown
 *       quasi-quoters fail closed with an attributed {@code
 *       [beforeFrontend]} refusal, end to end without publishing.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.driver.PureThPhaseHookCheck}. Every leg is bounded;
 * any hang fails via the outer timeout.
 */
public final class PureThPhaseHookCheck {
  private PureThPhaseHookCheck() {}

  public static void main(String[] args) throws Exception {
    Path scratch = Files.createTempDirectory("pureth-hook-check-");
    try {
      plainAndIoHeavySourcesPass();
      pureSplicesPassDeterministically();
      everyBannedTokenRefusesWithMarker();
      blessedQuotersPassUnknownRefuses();
      boundariesAndChaining();
      refusesClosedEndToEnd(scratch);
      System.out.println("PureThPhaseHookCheck: 6/6 legs green");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Regression: marker-free sources pass, IO-heavy or not. */
  private static void plainAndIoHeavySourcesPass() {
    assertTrue(PureThPhaseHook.evaluateSource("M", "module M where\nx = 1\n").isEmpty(),
        "plain module passes");
    assertTrue(PureThPhaseHook.evaluateSource("M", "").isEmpty(), "empty source passes");
    String ioHeavy = "module M where\n"
        + "import System.IO\n"
        + "main = do\n"
        + "  entries <- getDirectoryContents \".\"\n"
        + "  contents <- readFile \"in.txt\"\n"
        + "  writeFile \"out.txt\" contents\n"
        + "  print entries\n";
    assertTrue(!PureThPhaseHook.hasSpliceMarkers(ioHeavy), "IO-heavy module has no markers");
    assertTrue(PureThPhaseHook.evaluateSource("M", ioHeavy).isEmpty(),
        "marker-free IO-heavy module passes: the gate only fires on splices");
    assertTrue(PureThPhaseHook.findImpurity(ioHeavy).isPresent(),
        "impurity scan still sees tokens; markers decide");
    System.out.println("marker-free sources pass untouched");
  }

  /** Positive: pure splice and quote forms pass, deterministically. */
  private static void pureSplicesPassDeterministically() {
    List<String> pureSources = List.of(
        "module M where\nx = $(1 + 2)\n",
        "module M where\nx = $$(f 41)\n",
        "module M where\nx = [| 1 + 2 |]\n",
        "module M where\nx = [e| f 41 |]\n",
        "module M where\nx = [d| f :: Int |]\n",
        "module M where\nx = [t| Int |]\n",
        "module M where\nx = [p| Just y |]\n",
        "module M where\nx = [|| f 41 ||]\n",
        "module M where\nx = [sql|select 1|]\n",
        "module M where\nx = [regex|a+b|]\n",
        "module M where\nx = [uri|https://x|]\n",
        "module M where\nx = [fmt|{x}|]\n");
    for (String source : pureSources) {
      assertTrue(PureThPhaseHook.hasSpliceMarkers(source), "marker seen: " + source);
      Optional<DriverPhaseHooks.HookRefusal> first =
          PureThPhaseHook.evaluateSource("M", source);
      Optional<DriverPhaseHooks.HookRefusal> second =
          PureThPhaseHook.evaluateSource("M", source);
      assertTrue(first.isEmpty(), "pure splice passes: " + source);
      assertEquals(first, second, "verdict is deterministic: " + source);
    }
    System.out.println("pure splices pass deterministically: " + pureSources.size() + " forms");
  }

  /** Negative: every banned token refuses once a splice marker is present. */
  private static void everyBannedTokenRefusesWithMarker() {
    List<String[]> rows = PureThPhaseHook.bannedTokensForCheck();
    assertTrue(rows.size() >= 25, "banned table covers the gate: " + rows.size());
    for (String[] row : rows) {
      String category = row[0];
      String token = row[1];
      String source = "module M where\nx = $(" + token + " y)\n";
      assertTrue(PureThPhaseHook.hasSpliceMarkers(source), "marker seen for " + token);
      Optional<DriverPhaseHooks.HookRefusal> refusal =
          PureThPhaseHook.evaluateSource("M", source);
      assertTrue(refusal.isPresent(), "banned token refuses: " + token);
      assertEquals("beforeFrontend", refusal.get().stage(), "refusal names the stage: " + token);
      assertTrue(refusal.get().reason().contains(category),
          "refusal names the category: " + token);
      assertTrue(refusal.get().reason().contains(token),
          "refusal names the symbol: " + token);
      assertTrue(refusal.get().reason().contains("no iserv"),
          "refusal records the hermetic boundary: " + token);
      // Deterministic: the same source refuses identically twice.
      assertEquals(refusal, PureThPhaseHook.evaluateSource("M", source),
          "refusal is deterministic: " + token);
    }
    System.out.println("every banned token refuses: " + rows.size() + " tokens");
  }

  /** Negative: unknown quoters refuse; blessed quoters pass. */
  private static void blessedQuotersPassUnknownRefuses() {
    for (String quoter : List.of("sql", "regex", "uri", "fmt")) {
      String source = "module M where\nx = [" + quoter + "|payload|]\n";
      assertTrue(PureThPhaseHook.evaluateSource("M", source).isEmpty(),
          "blessed quoter passes: " + quoter);
    }
    for (String quoter : List.of("evil", "shell", "pg", "json")) {
      String source = "module M where\nx = [" + quoter + "|payload|]\n";
      Optional<DriverPhaseHooks.HookRefusal> refusal =
          PureThPhaseHook.evaluateSource("M", source);
      assertTrue(refusal.isPresent(), "unknown quoter refuses: " + quoter);
      assertTrue(refusal.get().reason().contains("CatRunIO"),
          "unknown quoter names CatRunIO: " + quoter);
      assertTrue(refusal.get().reason().contains(quoter),
          "unknown quoter names the quoter: " + quoter);
    }
    System.out.println("blessed quoters pass, unknown quoters refuse");
  }

  /** Boundary: token edges never over-match; chaining preserves order. */
  private static void boundariesAndChaining() {
    assertTrue(PureThPhaseHook.findImpurity("spoke = 1\n").isEmpty(),
        "spoke does not match poke");
    assertTrue(PureThPhaseHook.findImpurity("socketed = 1\n").isEmpty(),
        "socketed does not match socket");
    assertTrue(PureThPhaseHook.findImpurity("socket x = 1\n").isPresent(),
        "bare socket still matches");
    assertTrue(PureThPhaseHook.evaluateSource("M", "module M where\nx = $(M.runIO y)\n")
        .isPresent(), "qualified runIO refuses");
    // Chained over NOOP: pure passes, impure refuses with first-refusal-wins.
    DriverPhaseHooks chained =
        DriverPhaseHooks.chain(DriverPhaseHooks.NOOP, PureThPhaseHook.hooks());
    SourceDriver.Request request = fastRequestAt(
        Path.of(System.getProperty("java.io.tmpdir")).toAbsolutePath(),
        Path.of(System.getProperty("java.io.tmpdir")).toAbsolutePath().resolve("o.jar"));
    assertTrue(chained.beforeFrontend(
        new DriverPhaseHooks.FrontendStageContext(request)).isEmpty(),
        "chained hook defers missing files to the frontend");
    System.out.println("boundaries hold and chaining preserves verdicts");
  }

  /**
   * Negative end to end: an impure source file fails the real
   * pipeline to {@code REFUSED} before resource discovery (exit 3,
   * no artifact); a pure source file passes the gate through the
   * file-reading path; a missing file defers to the frontend.
   */
  private static void refusesClosedEndToEnd(Path scratch) throws Exception {
    Path impure = scratch.resolve("Impure.hs");
    Files.write(impure,
        "module Impure where\nx = $(runIO getLine)\n".getBytes(StandardCharsets.UTF_8));
    Path output = scratch.resolve("impure-out.jar");
    SourceDriver.Request request = new SourceDriver.Request(
        "Impure.hs",
        scratch.toAbsolutePath(),
        output.toAbsolutePath(),
        "-O1",
        java.time.Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of(), List.of());
    SourceDriver.Result refused =
        DriverPipeline.run(request, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, refused.status(), "impure build is REFUSED");
    assertEquals(3, refused.exitCode(), "refusal exit code is 3");
    assertTrue(refused.output() == null, "refused result carries no output");
    assertTrue(refused.message().contains("[beforeFrontend]"), "refusal names the stage");
    assertTrue(refused.message().contains("CatRunIO"), "refusal names the category");
    assertTrue(Files.notExists(output), "refused build publishes no artifact");
    // The same impure source refuses through a NOOP chain too.
    SourceDriver.Result chainedRefused = DriverPipeline.run(request,
        DriverPhaseHooks.chain(DriverPhaseHooks.NOOP, PureThPhaseHook.hooks()));
    assertEquals(SourceDriver.Status.REFUSED, chainedRefused.status(),
        "chained impure build is REFUSED");
    assertTrue(Files.notExists(output), "chained refusal publishes no artifact");
    // A pure splice file passes the gate through the real file path.
    Path pure = scratch.resolve("Pure.hs");
    Files.write(pure,
        "module Pure where\nx = $(1 + 2)\n".getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request pureRequest = new SourceDriver.Request(
        "Pure.hs",
        scratch.toAbsolutePath(),
        scratch.resolve("pure-out.jar").toAbsolutePath(),
        "-O1",
        java.time.Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of(), List.of());
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(pureRequest))).isEmpty(),
        "pure source passes the file-reading gate");
    // A missing file defers to the frontend instead of masking it.
    SourceDriver.Request missing = new SourceDriver.Request(
        "Missing.hs",
        scratch.toAbsolutePath(),
        scratch.resolve("missing-out.jar").toAbsolutePath(),
        "-O1",
        java.time.Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of(), List.of());
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(missing))).isEmpty(),
        "missing file defers to the frontend diagnostic");
    System.out.println("impure build refused end to end: " + refused.message());
  }

  private static SourceDriver.Request fastRequestAt(Path scratch, Path output) {
    return new SourceDriver.Request(
        "Missing.hs",
        scratch.toAbsolutePath(),
        output.toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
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
