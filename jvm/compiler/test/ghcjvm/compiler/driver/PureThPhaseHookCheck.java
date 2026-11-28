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
      slice13RadixShortCircuitAndDeclSplices();
      slice14StringifyBluePaintAndPatSplices();
      System.out.println("PureThPhaseHookCheck: 8/8 legs green");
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
        true,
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
        true,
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
        true,
        List.of(), List.of());
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(missing))).isEmpty(),
        "missing file defers to the frontend diagnostic");
    System.out.println("impure build refused end to end: " + refused.message());
  }

  /**
   * Slice 13: radix and suffixed literals decide by value, strict
   * right-hand short-circuiting suppresses unevaluated div-zero and
   * unknowns, evaluated div-zero fails closed under {@code
   * CatCppError}, declaration splices with fresh names and sandboxed
   * dependencies pass, and the {@code addDependentFile} alias refuses
   * exactly like {@code qAddDependentFile}. See Note [PureTH Slice 13
   * radix literals, short-circuit, and decl splices] in {@code
   * GhcJvm.Frontend.PureThSplice}.
   */
  private static void slice13RadixShortCircuitAndDeclSplices() {
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "0x10 == 16"), "hex decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "010 == 8"), "octal decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "0b101 == 5"), "binary decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "1U == 1"), "U suffix decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "1L == 1"), "L suffix decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "1UL == 1"), "UL suffix decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "0xFFul == 255"), "hex suffix decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "~0 == -1"), "complement decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "(1 << 3) == 8"), "shift left decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "(8 >> 2) == 2"), "shift right decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "(0xF0 & 0x0F) == 0"), "and decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "(0xF0 | 0x0F) == 0xFF"), "or decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "(0xFF ^ 0x0F) == 0xF0"), "xor decides");
    assertEquals(Boolean.FALSE, PureThPhaseHook.evalGateIf(empty, "0 && (1/0)"),
        "short-circuit && suppresses div-zero");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "1 || (1/0)"),
        "short-circuit || suppresses div-zero");
    assertEquals(Boolean.FALSE, PureThPhaseHook.evalGateIf(empty, "0 && NOPE13X"),
        "short-circuit && suppresses unknowns");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "1 || NOPE13X"),
        "short-circuit || suppresses unknowns");
    assertTrue(PureThPhaseHook.evalGateIfError(empty, "1 && (1/0)") != null
        && PureThPhaseHook.evalGateIfError(empty, "1 && (1/0)").contains("division by zero"),
        "evaluated div-zero names the live CPP error");
    assertTrue(PureThPhaseHook.evalGateIfError(empty, "0 || (1 % 0)") != null
        && PureThPhaseHook.evalGateIfError(empty, "0 || (1 % 0)").contains("remainder by zero"),
        "evaluated remainder-by-zero names the live CPP error");
    assertTrue(PureThPhaseHook.evalGateIfError(empty, "0 && (1/0)") == null,
        "short-circuited div-zero raises nothing");
    assertTrue(PureThPhaseHook.evalGateIfError(empty, "NOPE13X + 1") == null,
        "unknowns raise no error");
    assertTrue(PureThPhaseHook.evaluateSource("M",
        "module M where\nimport Language.Haskell.TH\n#if 010 == 8\ngood13 = $(litE (integerL 1))\n#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n")
        .isEmpty(), "octal selects the pure branch");
    assertTrue(PureThPhaseHook.evaluateSource("M",
        "module M where\nimport Language.Haskell.TH\n#if 1 || (1/0)\ngood13 = $(litE (integerL 1))\n#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n")
        .isEmpty(), "short-circuit || selects the pure branch");
    Optional<DriverPhaseHooks.HookRefusal> divRefused = PureThPhaseHook.evaluateSource("M",
        "module M where\nimport Language.Haskell.TH\n#if 1 && (1/0)\ngood13 = $(litE (integerL 1))\n#else\ngood13b = $(litE (integerL 2))\n#endif\n");
    assertTrue(divRefused.isPresent(), "evaluated div-zero refuses");
    assertTrue(divRefused.get().reason().contains("CatCppError"), "div-zero names CatCppError");
    assertTrue(divRefused.get().reason().contains("no iserv"), "div-zero stays hermetic");
    assertTrue(PureThPhaseHook.evaluateSource("M",
        "module M where\nimport Language.Haskell.TH\n$(do { ds <- [d| thing13 :: Int\n thing13 = 40 + 2 |]; return ds })\n")
        .isEmpty(), "declaration splice passes");
    assertTrue(PureThPhaseHook.evaluateSource("M",
        "module M where\nimport Language.Haskell.TH\nval13 = $(do { n <- qNewName \"fresh13\"; m <- newName \"fresh13b\"; addDependentFile \"dep13.txt\"; litE (integerL 1) })\n")
        .isEmpty(), "fresh names with sandboxed alias pass");
    Optional<DriverPhaseHooks.HookRefusal> aliasRefused = PureThPhaseHook.evaluateSource("M",
        "module M where\nimport Language.Haskell.TH\nval13 = $(do { addDependentFile \"../evil.txt\"; litE (integerL 1) })\n");
    assertTrue(aliasRefused.isPresent(), "traversal alias refuses");
    assertTrue(aliasRefused.get().reason().contains("CatFileIO"), "traversal names CatFileIO");
    assertTrue(aliasRefused.get().reason().contains("addDependentFile"), "traversal names the alias");
    assertEquals(List.of("qNewName", "newName", "addDependentFile"),
        PureThPhaseHook.pureDeclSplicesForCheck(), "decl-splice vocabulary named");
    System.out.println("radix, short-circuit, and decl splices agree on both sides");
  }

  /**
   * Slice 14: normalized stringification, blue-paint self-reference
   * and mutual recursion, pattern splices, and Lift dictionaries.
   * See Note [PureTH Slice 14 stringification, blue paint, and
   * pattern splices] in {@code GhcJvm.Frontend.PureThSplice}.
   */
  private static void slice14StringifyBluePaintAndPatSplices() {
    assertEquals("\"hello world\"",
        PureThPhaseHook.stringifyGateArg("hello   world"), "blank runs collapse");
    assertEquals("\"spaced out\"",
        PureThPhaseHook.stringifyGateArg("  spaced   out  "), "blank edges strip");
    assertEquals("\"1, 2, 3\"",
        PureThPhaseHook.stringifyGateArg("1,  2,   3"), "va pack normalizes");
    assertEquals("\"\\\"a\\\\\\\"b\\\" c\"",
        PureThPhaseHook.stringifyGateArg("\"a\\\"b\"  c"), "quotes and backslashes escape");
    assertEquals("\"\"", PureThPhaseHook.stringifyGateArg(""), "empty stringifies");
    assertEquals("\"hello\"",
        PureThPhaseHook.stringifyGateArg("hello"), "plain arguments unchanged");
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    String blueSrc = "#define F14(x) F14(x)\n#define A14 B14\n#define B14 A14\n"
        + "#define F14a(x) G14a(x)\n#define G14a(x) F14a(x)\n"
        + "u14 = F14(1)\nv14 = A14\nw14 = F14a(1)\nval14 = $(litE (integerL 1))\n";
    String blueExpanded = PureThPhaseHook.expandCppForGate(empty, blueSrc);
    assertTrue(blueExpanded.contains("u14 = F14(1)"),
        "self-reference converges: " + blueExpanded);
    assertTrue(blueExpanded.contains("v14 = A14"),
        "mutual recursion returns the repeated state: " + blueExpanded);
    assertTrue(blueExpanded.contains("w14 = F14a(1)"),
        "mutual function-like recursion terminates: " + blueExpanded);
    assertTrue(PureThPhaseHook.cppErrorForCheck(empty, blueSrc).isEmpty(),
        "blue-paint shapes consume no budget");
    assertTrue(PureThPhaseHook.evaluateSource("M", blueSrc).isEmpty(),
        "blue-paint shapes pass");
    assertTrue(PureThPhaseHook.evaluateSource("M", blueSrc)
        .equals(PureThPhaseHook.evaluateSource("M", blueSrc)), "blue-paint verdicts deterministic");
    Optional<DriverPhaseHooks.HookRefusal> bombRefused = PureThPhaseHook.evaluateSource("M",
        "module M where\nimport Language.Haskell.TH\n"
            + "#define BOMB14 BOMB14 BOMB14\nval14 = $(BOMB14)\n");
    assertTrue(bombRefused.isPresent(), "fan-out still breaches the budget");
    assertTrue(bombRefused.get().reason().contains("CatCppError"), "bomb names CatCppError");
    assertTrue(PureThPhaseHook.hasPatSplice("f14 = $(lamE [[p| _ |]] [| 7 |])"),
        "closed [p|] recognized");
    assertTrue(!PureThPhaseHook.hasPatSplice("f14 = $(lamE [p| _ ])"),
        "unclosed [p|] is not a pattern splice");
    assertTrue(!PureThPhaseHook.hasPatSplice("x14 = $(1 + 2)"),
        "plain splice has no pattern quote");
    assertEquals(List.of("conP", "varP", "tupP", "listP", "wildP",
        "litP", "sigP", "viewP", "tildeP", "bangP"),
        PureThPhaseHook.purePatSplicesForCheck(), "pat-splice vocabulary named");
    assertEquals(List.of("Lift", "DeriveLift", "DerivingLift", "lift", "liftTyped"),
        PureThPhaseHook.pureLiftDictsForCheck(), "lift vocabulary named");
    assertTrue(PureThPhaseHook.evaluateSource("M",
        "module M where\nimport Language.Haskell.TH\nf14 = $(lamE [[p| _ |]] [| 7 |])\n")
        .isEmpty(), "pattern quote passes");
    assertTrue(PureThPhaseHook.evaluateSource("M",
        "module M where\nimport Language.Haskell.TH\n"
            + "{-# LANGUAGE DeriveLift #-}\ndata P14 = P14 Int Int deriving Lift\n"
            + "v14 = $(lift (P14 1 2))\nw14 = $$(liftTyped (P14 3 4))\n")
        .isEmpty(), "lift dictionaries pass");
    assertRefuses("runIO", "CatRunIO",
        "module M where\nimport Language.Haskell.TH\n"
            + "v14 = $(do { p <- [p| Just x14 |]; _ <- runIO (return 1); lift (1 :: Int) })\n");
    assertRefuses("qRunIO", "CatRunIO",
        "module M where\nimport Language.Haskell.TH\n"
            + "v14 = $(do { _ <- qRunIO getLine; lift (1 :: Int) })\n");
    assertRefuses("unsafePerformIO", "CatUnsafePerform",
        "module M where\nimport Language.Haskell.TH\nv14 = $(lift (unsafePerformIO (return 1)))\n");
    assertRefuses("qAddForeignFile", "CatFileIO",
        "module M where\nimport Language.Haskell.TH\n"
            + "setup14 = $(do { qAddForeignFile \"c14\" \"o14\"; litE (integerL 1) })\n");
    assertRefuses("qAddForeignFilePath", "CatFileIO",
        "module M where\nimport Language.Haskell.TH\n"
            + "setup14 = $(do { qAddForeignFilePath \"c14\" \"o14\"; litE (integerL 1) })\n");
    assertRefuses("qAddModFinalizer", "CatRunIO",
        "module M where\nimport Language.Haskell.TH\n"
            + "v14 = $(do { qAddModFinalizer (return ()); litE (integerL 1) })\n");
    assertRefuses("addDependentFile", "CatFileIO",
        "module M where\nimport Language.Haskell.TH\n"
            + "v14 = $(do { addDependentFile \"../evil14.txt\"; lift (1 :: Int) })\n");
    assertRefuses("runIO", "CatRunIO",
        "module M where\nimport Language.Haskell.TH\n"
            + "#define S14(x) #x\ns14 = S14(runIO  x)\nval14 = $(litE (integerL 1))\n");
    assertRefuses("runIO", "CatRunIO",
        "module M where\nimport Language.Haskell.TH\n"
            + "#define A14 B14\n#define B14 runIO\nv14 = $(A14)\n");
    System.out.println("stringify, blue paint, and pattern splices agree on both sides");
  }

  /** Fails closed with attribution and determinism, or throws. */
  private static void assertRefuses(String token, String category, String source) {
    Optional<DriverPhaseHooks.HookRefusal> first =
        PureThPhaseHook.evaluateSource("M", source);
    assertTrue(first.isPresent(), "Slice 14 refuses " + token);
    assertEquals("beforeFrontend", first.get().stage(), "refusal names the stage: " + token);
    assertTrue(first.get().reason().contains(category),
        "refusal names the category: " + token);
    assertTrue(first.get().reason().contains(token),
        "refusal names the symbol: " + token);
    assertTrue(first.get().reason().contains("no iserv"),
        "refusal records the hermetic boundary: " + token);
    assertEquals(first, PureThPhaseHook.evaluateSource("M", source),
        "refusal is deterministic: " + token);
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
