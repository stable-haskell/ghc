// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitE;
import ghcjvm.compiler.cas.CasStore;
import ghcjvm.compiler.cas.Hash256;
import ghcjvm.compiler.cas.MstgSccHasher;
import ghcjvm.compiler.driver.CasPhaseHookAdapter;
import ghcjvm.compiler.driver.CcsPhaseHookAdapter;
import ghcjvm.compiler.driver.CcsProfPhaseHook;
import ghcjvm.compiler.driver.Diagnostics;
import ghcjvm.compiler.driver.DriverPhaseHooks;
import ghcjvm.compiler.driver.PkgCasGc;
import ghcjvm.compiler.driver.PkgCasModuleCache;
import ghcjvm.compiler.driver.PkgCasPhaseHook;
import ghcjvm.compiler.driver.PruneSeam;
import ghcjvm.compiler.driver.Pruner;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.TreeMap;

/**
 * AB3 compiler-driver parity check ({@code perf-compiler-driver-a-b3}).
 *
 * <p>Pins the behavior of every file the single-pass optimization slice
 * touches — {@code Json}, {@code Diagnostics}, {@code DriverPhaseHooks},
 * {@code CasPhaseHookAdapter}, {@code CcsPhaseHookAdapter}, {@code
 * CcsProfPhaseHook}, {@code PkgCasGc}, {@code PkgCasPhaseHook}, and
 * {@code PruneSeam} ({@code Pruner} is an untouched frozen interface) —
 * across a {@code +} / {@code -} / regression triad with byte-identical
 * verdicts, diagnostics, messages, and emitted bytes.
 *
 * <p>Run: {@code java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.PerfCompilerDriverAB3Check}. Every leg is bounded;
 * any hang fails via the outer timeout.
 */
final class PerfCompilerDriverAB3Check {
  private PerfCompilerDriverAB3Check() {}

  private static int checks;

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void assertTrue(boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError(detail);
    }
  }

  private static void assertEquals(Object want, Object got, String detail) {
    if (want == null ? got != null : !want.equals(got)) {
      throw new AssertionError(detail + " want=" + want + " got=" + got);
    }
  }

  public static void main(String[] argv) throws Exception {
    regDisabledIdentity();
    regMalformedPassthrough();
    regHookDefaults();
    regDiagNoops();
    regGcEmptyDir();
    posJsonDoc();
    posJsonScalars();
    posJsonDeep();
    posDiagTimings();
    posDiagEmit();
    posChainOrder();
    posAmbientBind();
    posCasMissHit();
    posCasClassHit();
    posCcsParse();
    posCcsProfParse();
    posCcsValueFlags();
    posPkgCasVerify();
    posPkgCasGates();
    posGcClosure();
    posGcUnionAcross();
    posAttestLastWins();
    negJsonRefusals();
    negCasUnreadable();
    negCasCorruptPublish();
    negCasClassRefusals();
    negCcsInvalid();
    negCcsProfRtsPx();
    negPkgCasTamper();
    negGcRefusals();
    negPruneRefusal();
    negAttestIgnores();
    System.out.println("ok perf-compiler-driver-ab3-triad (" + checks + " checks)");
  }

  // ------------------------------------------------------------- fixtures

  private static Ident top(String unit, String module, String name, int ord) {
    String key = unit + "\0" + module + "\0v\0" + name + "\0" + ord;
    return new Ident(key, "binding", unit, module, "v", name, null, ord);
  }

  /** One single-SCC document: {@code <name> = <lit>}. */
  private static Doc litDoc(String unit, String module, String name, String lit) {
    Ident id = top(unit, module, name, 0);
    Lit number = new Lit("number", "Int", lit, null, null, null, null, null);
    Closure clos = new Closure(
        "reentrant", "ccs", List.of(), List.of(), new LitE(number), null, false);
    Bind bind = new Bind(new Binder(id, List.of(Jstg.Rep.LIFTED), false), clos);
    return new Doc(unit, module, List.of(),
        List.of(new BindGroup(false, List.of(bind))),
        Map.of(), Map.of(), Map.of(),
        new Interface("00000000000000000000000000000000", Map.of()));
  }

  private static Path writeDoc(Path dir, String fileName, Doc doc) throws Exception {
    Path path = dir.resolve(fileName);
    Files.write(path, Writer.write(doc).getBytes(StandardCharsets.UTF_8),
        StandardOpenOption.CREATE, StandardOpenOption.TRUNCATE_EXISTING);
    return path;
  }

  private static DriverPhaseHooks.JstgStageContext stageContext(Path dir, Path document) {
    return new DriverPhaseHooks.JstgStageContext(dir, List.of(document));
  }

  private static String soleSccHex(Doc doc) {
    MstgSccHasher.Result hashed = MstgSccHasher.hashDoc(doc);
    assertEquals(1, hashed.canonicalSccBytes().size(), "fixture doc has one SCC");
    return hashed.canonicalSccBytes().keySet().iterator().next().toHex();
  }

  private static SourceDriver.Request requestOf(List<String> extraArgs, Path scratch) {
    return new SourceDriver.Request(
        "Hello.hs",
        scratch.toAbsolutePath(),
        scratch.resolve("out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        true,
        List.copyOf(extraArgs), List.of());
  }

  private static DriverPhaseHooks.FrontendStageContext frontendContext(
      List<String> extraArgs, Path scratch) {
    return new DriverPhaseHooks.FrontendStageContext(requestOf(extraArgs, scratch));
  }

  /** Reflective handle to a package-private driver helper (white-box pin). */
  private static Method driverHelper(String className, String method, Class<?>... params)
      throws Exception {
    Method m = Class.forName(className).getDeclaredMethod(method, params);
    m.setAccessible(true);
    return m;
  }

  @SuppressWarnings("unchecked")
  private static Object jsonParse(String text) throws Exception {
    return driverHelper("ghcjvm.compiler.driver.Json", "parse", String.class)
        .invoke(null, text);
  }

  private static Object jsonParseDeep(String text, int maxDepth) throws Exception {
    return driverHelper("ghcjvm.compiler.driver.Json", "parse", String.class, int.class)
        .invoke(null, text, maxDepth);
  }

  private static int jsonMaxDocumentDepth() throws Exception {
    java.lang.reflect.Field field =
        Class.forName("ghcjvm.compiler.driver.Json").getDeclaredField("MAX_DOCUMENT_DEPTH");
    field.setAccessible(true);
    return field.getInt(null);
  }

  private static String attest(String output) throws Exception {
    return (String) driverHelper(
        "ghcjvm.compiler.driver.PruneSeam", "attestationSha", String.class)
        .invoke(null, output);
  }

  // ------------------------------------------------------------- regression

  /** Regression: the disabled adapter is the identity on every gate. */
  private static void regDisabledIdentity() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-reg-disabled-");
    try {
      CasStore store = CasStore.inMemory();
      CasPhaseHookAdapter hook = CasPhaseHookAdapter.disabled();
      check("ab3-reg-disabled-identity", !hook.enabled(), hook.enabled());
      Doc doc = litDoc("test", "M", "x", "42");
      Path document = writeDoc(scratch, "M.jstg.json", doc);
      byte[] before = Files.readAllBytes(document);
      check("ab3-reg-disabled-identity",
          hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
          "disabled transform passes");
      check("ab3-reg-disabled-identity",
          java.util.Arrays.equals(before, Files.readAllBytes(document)),
          "disabled transform leaves bytes identical");
      check("ab3-reg-disabled-identity",
          hook.beforePublishJar(document,
              new DriverPhaseHooks.PublishStageContext(document,
                  requestOf(List.of(), scratch))).isEmpty(),
          "disabled publish passes");
      check("ab3-reg-disabled-identity",
          hook.hits() == 0 && hook.misses() == 0 && hook.observedDocuments().isEmpty()
              && store.memoryEntryCount() == 0,
          "disabled adapter touches nothing");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Regression: a malformed document passes through for the real compile. */
  private static void regMalformedPassthrough() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-reg-malformed-");
    try {
      CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(CasStore.inMemory());
      Path document = scratch.resolve("Broken.jstg.json");
      Files.write(document, "{\"not\":\"a jstg document\"}".getBytes(StandardCharsets.UTF_8));
      check("ab3-reg-malformed-passthrough",
          hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
          "malformed document passes through");
      check("ab3-reg-malformed-passthrough",
          hook.hits() == 0 && hook.misses() == 0 && hook.observedDocuments().isEmpty(),
          "malformed document is no cache event");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Regression: every default seam passes with no flags injected. */
  private static void regHookDefaults() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-reg-defaults-");
    try {
      DriverPhaseHooks noop = DriverPhaseHooks.NOOP;
      check("ab3-reg-hook-defaults",
          noop.beforeFrontend(frontendContext(List.of(), scratch)).isEmpty()
              && noop.transformJstgJson(scratch.resolve("M.jstg.json"),
                  stageContext(scratch, scratch.resolve("M.jstg.json"))).isEmpty()
              && noop.onMstgSccHash("abc", scratch.resolve("M.jstg.json")).isEmpty()
              && noop.beforePublishJar(scratch.resolve("o.jar"),
                  new DriverPhaseHooks.PublishStageContext(
                      scratch.resolve("o.jar"), requestOf(List.of(), scratch))).isEmpty()
              && noop.extraFrontendArgs().isEmpty(),
          "NOOP passes every gate with no flags");
      DriverPhaseHooks chained =
          DriverPhaseHooks.chain(DriverPhaseHooks.NOOP, DriverPhaseHooks.NOOP);
      check("ab3-reg-hook-defaults",
          chained.beforeFrontend(frontendContext(List.of(), scratch)).isEmpty()
              && chained.extraFrontendArgs().isEmpty(),
          "chained NOOPs stay quiet");
      CcsPhaseHookAdapter ccs = CcsPhaseHookAdapter.disabled();
      check("ab3-reg-hook-defaults",
          !ccs.profilingArmed() && !ccs.xcArmed() && ccs.extraFrontendArgs().isEmpty()
              && ccs.runtimeJvmArgs().isEmpty() && ccs.compileJvmArgs().isEmpty()
              && ccs.compileJvmScopeArgs().isEmpty(),
          "disabled CCS adapter arms nothing");
      CcsProfPhaseHook prof = CcsProfPhaseHook.of(
          new CcsProfPhaseHook.CcsProfOptions(false, false, false,
              CcsProfPhaseHook.ProfAutoScope.NONE, null));
      check("ab3-reg-hook-defaults",
          prof.runtimeJvmArgs().isEmpty() && prof.compileJvmArgs().isEmpty(),
          "idle prof hook arms nothing");
      PkgCasPhaseHook hook = PkgCasPhaseHook.empty();
      check("ab3-reg-hook-defaults",
          hook.beforeFrontend(
              new DriverPhaseHooks.FrontendStageContext(requestOf(List.of(), scratch)))
              .isEmpty()
              && hook.onMstgSccHash(
                  "0".repeat(64), scratch.resolve("Unpinned.jstg.json")).isEmpty(),
          "empty pkg-cas hook passes");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Regression: diagnostics no-ops stay silent. */
  private static void regDiagNoops() throws Exception {
    Diagnostics diagnostics = new Diagnostics();
    diagnostics.done("never-marked", "detail");
    check("ab3-reg-diag-noops",
        diagnostics.events().isEmpty() && diagnostics.timings().isEmpty(),
        "done without mark is a silent no-op");
    ByteArrayOutputStream sink = new ByteArrayOutputStream();
    diagnostics.emit(true, new PrintStream(sink, true, StandardCharsets.UTF_8));
    check("ab3-reg-diag-noops", sink.size() == 0, "empty emit prints nothing");
    diagnostics.emit(false, new PrintStream(sink, true, StandardCharsets.UTF_8));
    check("ab3-reg-diag-noops", sink.size() == 0, "disabled emit prints nothing");
    diagnostics.note("phase", null);
    check("ab3-reg-diag-noops",
        diagnostics.events().equals(List.of(new Diagnostics.Event("phase", ""))),
        "null detail notes as empty");
  }

  /** Regression: an absent directory plans and collects to the empty wipe. */
  private static void regGcEmptyDir() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-reg-gc-");
    try {
      Path missing = scratch.resolve("no-such-dir");
      PkgCasGc.GcPlan plan = PkgCasGc.plan(missing, List.of());
      check("ab3-reg-gc-empty-dir",
          plan.reachable().isEmpty() && plan.orphans().isEmpty() && plan.orphanBytes() == 0,
          "missing dir plans empty");
      PkgCasGc.GcReport report = PkgCasGc.collect(missing, List.of());
      check("ab3-reg-gc-empty-dir",
          report.retainedEntries() == 0 && report.reclaimedEntries() == 0
              && report.reclaimedBytes() == 0 && report.reclaimed().isEmpty(),
          "missing dir collects empty");
    } finally {
      deleteTree(scratch);
    }
  }

  // ------------------------------------------------------------- positive

  /** Positive: the driver JSON reader parses a full mixed document. */
  @SuppressWarnings("unchecked")
  private static void posJsonDoc() throws Exception {
    Object parsed = jsonParse(
        "{\"a\":1,\"b\":[true,false,null,\"x\\u0041\"],\"c\":-2.5}");
    Map<String, Object> doc = (Map<String, Object>) parsed;
    check("ab3-pos-json-doc", Long.valueOf(1).equals(doc.get("a")), doc.get("a"));
    check("ab3-pos-json-doc",
        java.util.Arrays.asList(Boolean.TRUE, Boolean.FALSE, null, "xA").equals(doc.get("b")),
        doc.get("b"));
    check("ab3-pos-json-doc", Double.valueOf(-2.5).equals(doc.get("c")), doc.get("c"));
    Object nested = jsonParse("{\"o\":{\"k\":[]},\"s\":\"\\n\\t\\\\\\\"\\/\\b\\f\\r\"}");
    Map<String, Object> outer = (Map<String, Object>) nested;
    check("ab3-pos-json-doc",
        ((Map<String, Object>) outer.get("o")).get("k").equals(List.of())
            && "\n\t\\\"/\b\f\r".equals(outer.get("s")),
        outer.get("s"));
  }

  /** Positive: every scalar shape decodes to the exact legacy value. */
  private static void posJsonScalars() throws Exception {
    check("ab3-pos-json-scalars", Long.valueOf(42).equals(jsonParse("42")), "int");
    check("ab3-pos-json-scalars", Long.valueOf(-12).equals(jsonParse("-12")), "neg");
    check("ab3-pos-json-scalars",
        Double.valueOf(4.0).equals(jsonParse("4.0")), "double");
    check("ab3-pos-json-scalars",
        Double.valueOf(1e3).equals(jsonParse("1e3")), "exponent");
    check("ab3-pos-json-scalars", Boolean.TRUE.equals(jsonParse("true")), "true");
    check("ab3-pos-json-scalars", Boolean.FALSE.equals(jsonParse("false")), "false");
    check("ab3-pos-json-scalars", jsonParse("null") == null, "null");
    check("ab3-pos-json-scalars", "plain".equals(jsonParse("\"plain\"")), "string");
    check("ab3-pos-json-scalars",
        Long.MIN_VALUE == ((Long) jsonParse("-9223372036854775808")).longValue(), "min-long");
  }

  /** Positive: deep compiler documents parse under the document bound only. */
  private static void posJsonDeep() throws Exception {
    int bound = jsonMaxDocumentDepth();
    check("ab3-pos-json-deep", bound == 2048, bound);
    StringBuilder deep70 = new StringBuilder();
    for (int i = 0; i < 70; i++) {
      deep70.append('[');
    }
    for (int i = 0; i < 70; i++) {
      deep70.append(']');
    }
    Object parsed = jsonParseDeep(deep70.toString(), bound);
    check("ab3-pos-json-deep", parsed instanceof List<?>, "deep doc parses under bound");
    boolean refused = false;
    try {
      jsonParse(deep70.toString());
    } catch (java.lang.reflect.InvocationTargetException e) {
      refused = e.getCause() instanceof java.io.IOException
          && e.getCause().getMessage().contains("nests deeper than 64");
    }
    check("ab3-pos-json-deep", refused, "deep doc refused at install-record bound");
  }

  /** Positive: mark/done measures phases and records ordered events. */
  private static void posDiagTimings() throws Exception {
    Diagnostics diagnostics = new Diagnostics();
    diagnostics.note("stage-a", "first");
    diagnostics.mark("compile");
    diagnostics.done("compile", "compiled");
    diagnostics.note("stage-b", "second");
    check("ab3-pos-diag-timings",
        diagnostics.events().equals(List.of(
            new Diagnostics.Event("stage-a", "first"),
            new Diagnostics.Event("compile", "compiled"),
            new Diagnostics.Event("stage-b", "second"))),
        diagnostics.events());
    check("ab3-pos-diag-timings",
        diagnostics.timings().size() == 1 && diagnostics.timings().get("compile") != null
            && diagnostics.timings().get("compile") >= 0,
        diagnostics.timings());
  }

  /** Positive: emit spells the exact reference timing lines. */
  private static void posDiagEmit() throws Exception {
    Diagnostics diagnostics = new Diagnostics();
    diagnostics.mark("alpha");
    diagnostics.done("alpha", "did alpha");
    diagnostics.mark("beta");
    diagnostics.done("beta", "did beta");
    ByteArrayOutputStream sink = new ByteArrayOutputStream();
    diagnostics.emit(true, new PrintStream(sink, true, StandardCharsets.UTF_8));
    // timings() is an unordered copy while emit walks insertion
    // order, so the comparison is order-free; the per-line bytes are
    // still pinned exactly.
    java.util.List<String> wantLines = new java.util.ArrayList<>();
    for (Map.Entry<String, Long> timing : diagnostics.timings().entrySet()) {
      wantLines.add("timing: " + timing.getKey() + ' '
          + (timing.getValue() / 1_000_000_000.0) + 's');
    }
    java.util.List<String> gotLines = new java.util.ArrayList<>(java.util.Arrays.asList(
        sink.toString(StandardCharsets.UTF_8).split(System.lineSeparator())));
    wantLines.sort(null);
    gotLines.sort(null);
    check("ab3-pos-diag-emit", wantLines.equals(gotLines),
        sink.toString(StandardCharsets.UTF_8));
  }

  /** Positive: chained hooks run in order with first-refusal-wins. */
  private static void posChainOrder() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-pos-chain-");
    try {
      List<String> events = new ArrayList<>();
      DriverPhaseHooks first = recordingHook(events, "first", Optional.empty(), List.of("-a"));
      DriverPhaseHooks second = recordingHook(events, "second", Optional.empty(), List.of("-b"));
      DriverPhaseHooks chained = DriverPhaseHooks.chain(first, second);
      Path document = scratch.resolve("M.jstg.json");
      Files.write(document, new byte[] {1});
      DriverPhaseHooks.JstgStageContext stage = stageContext(scratch, document);
      check("ab3-pos-chain-order",
          chained.transformJstgJson(document, stage).isEmpty()
              && events.equals(List.of("first:transformJstgJson", "second:transformJstgJson")),
          events);
      check("ab3-pos-chain-order",
          chained.extraFrontendArgs().equals(List.of("-a", "-b")),
          chained.extraFrontendArgs());
      DriverPhaseHooks.HookRefusal stop =
          new DriverPhaseHooks.HookRefusal("halt", "first says no");
      List<String> gated = new ArrayList<>();
      DriverPhaseHooks refusing = DriverPhaseHooks.chain(
          recordingHook(gated, "first", Optional.of(stop), List.of()),
          recordingHook(gated, "second", Optional.empty(), List.of()));
      Optional<DriverPhaseHooks.HookRefusal> verdict =
          refusing.beforeFrontend(frontendContext(List.of(), scratch));
      check("ab3-pos-chain-order",
          verdict.isPresent() && verdict.get().equals(stop) && gated.equals(
              List.of("first:beforeFrontend")),
          verdict + " " + gated);
    } finally {
      deleteTree(scratch);
    }
  }

  private static DriverPhaseHooks recordingHook(
      List<String> events, String tag, Optional<DriverPhaseHooks.HookRefusal> verdict,
      List<String> injected) {
    return new DriverPhaseHooks() {
      @Override
      public Optional<DriverPhaseHooks.HookRefusal> beforeFrontend(
          FrontendStageContext context) {
        events.add(tag + ":beforeFrontend");
        return verdict;
      }

      @Override
      public Optional<DriverPhaseHooks.HookRefusal> transformJstgJson(
          Path jstgPath, JstgStageContext context) {
        events.add(tag + ":transformJstgJson");
        return verdict;
      }

      @Override
      public List<String> extraFrontendArgs() {
        return List.copyOf(injected);
      }
    };
  }

  /** Positive: ambient binding nests and restores exactly. */
  private static void posAmbientBind() throws Exception {
    check("ab3-pos-ambient-bind",
        DriverPhaseHooks.boundOrNoop() == DriverPhaseHooks.NOOP, "starts unbound");
    DriverPhaseHooks outer = CcsPhaseHookAdapter.disabled();
    DriverPhaseHooks inner = PkgCasPhaseHook.empty();
    // Manual leases, never try-with-resources variables: explicit
    // close is the behavior under test, and a resource variable never
    // referenced in its body trips -Xlint:try under -Werror. The
    // explicit-plus-finally closes keep the original double-close
    // coverage (close stays idempotent).
    DriverPhaseHooks.Binding keep = DriverPhaseHooks.bind(outer);
    try {
      check("ab3-pos-ambient-bind", DriverPhaseHooks.boundOrNoop() == outer, "outer binds");
      DriverPhaseHooks.Binding nest = DriverPhaseHooks.bind(inner);
      try {
        check("ab3-pos-ambient-bind", DriverPhaseHooks.boundOrNoop() == inner, "inner binds");
        nest.close();
        check("ab3-pos-ambient-bind",
            DriverPhaseHooks.boundOrNoop() == outer, "inner close restores outer");
      } finally {
        nest.close();
      }
      check("ab3-pos-ambient-bind", DriverPhaseHooks.boundOrNoop() == outer, "outer holds");
      keep.close();
    } finally {
      keep.close();
    }
    check("ab3-pos-ambient-bind",
        DriverPhaseHooks.boundOrNoop() == DriverPhaseHooks.NOOP, "outer close clears");
  }

  /** Positive: first transform misses and stores; the repeat hits. */
  private static void posCasMissHit() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-pos-cas-");
    try {
      CasStore store = CasStore.inMemory();
      CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
      check("ab3-pos-cas-miss-hit", hook.enabled(), "enabled adapter reports enabled");
      Doc doc = litDoc("test", "Hit", "x", "42");
      Path document = writeDoc(scratch, "Hit.jstg.json", doc);
      String hMstg = soleSccHex(doc);
      check("ab3-pos-cas-miss-hit",
          hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
          "first transform passes");
      check("ab3-pos-cas-miss-hit", hook.misses() == 1 && hook.hits() == 0,
          hook.misses() + "/" + hook.hits());
      check("ab3-pos-cas-miss-hit",
          hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
          "repeat transform passes");
      check("ab3-pos-cas-miss-hit", hook.misses() == 1 && hook.hits() == 1,
          hook.misses() + "/" + hook.hits());
      check("ab3-pos-cas-miss-hit",
          hook.observedDocuments().equals(Map.of("Hit.jstg.json", List.of(hMstg))),
          hook.observedDocuments());
      check("ab3-pos-cas-miss-hit",
          hook.beforePublishJar(document,
              new DriverPhaseHooks.PublishStageContext(document,
                  requestOf(List.of(), scratch))).isEmpty(),
          "publish gate passes while the store verifies");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Positive: the intra-unit class cache misses once, then hits. */
  private static void posCasClassHit() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-pos-class-");
    try {
      CasPhaseHookAdapter hook = CasPhaseHookAdapter.defaultOn();
      Doc doc = litDoc("test", "Cls", "x", "7");
      Path document = writeDoc(scratch, "Cls.jstg.json", doc);
      check("ab3-pos-cas-class-hit",
          hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
          "transform observes the SCC");
      Hash256 hMstg = Hash256.ofHex(soleSccHex(doc));
      int[] emissions = {0};
      byte[] first = hook.classForOrEmit(hMstg, h -> {
        emissions[0]++;
        return new byte[] {9, 8, 7};
      });
      check("ab3-pos-cas-class-hit",
          java.util.Arrays.equals(new byte[] {9, 8, 7}, first)
              && emissions[0] == 1 && hook.classMisses() == 1 && hook.classHits() == 0,
          "miss emits once and stores");
      byte[] second = hook.classForOrEmit(hMstg, h -> {
        emissions[0]++;
        return new byte[] {1};
      });
      check("ab3-pos-cas-class-hit",
          java.util.Arrays.equals(new byte[] {9, 8, 7}, second)
              && emissions[0] == 1 && hook.classMisses() == 1 && hook.classHits() == 1,
          "hit serves stored bytes without re-emitting");
      CasPhaseHookAdapter quiet = CasPhaseHookAdapter.disabled();
      byte[] direct = quiet.classForOrEmit(hMstg, h -> new byte[] {5});
      check("ab3-pos-cas-class-hit",
          java.util.Arrays.equals(new byte[] {5}, direct)
              && quiet.classHits() == 0 && quiet.classMisses() == 0,
          "disabled adapter emits directly with no counters");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Positive: the frontend adapter parses every profiling spelling. */
  private static void posCcsParse() throws Exception {
    CcsPhaseHookAdapter.CcsFrontendOptions opts =
        CcsPhaseHookAdapter.parse(List.of("-prof"));
    check("ab3-pos-ccs-parse",
        opts.prof() && !opts.xc() && !opts.fprofAuto()
            && opts.profAutoScope() == CcsPhaseHookAdapter.ProfAutoScope.NONE
            && opts.profOutput() == null,
        opts);
    check("ab3-pos-ccs-parse",
        CcsPhaseHookAdapter.runtimeJvmArgs(opts).equals(List.of("-Dghcjvm.rts.prof=true"))
            && CcsPhaseHookAdapter.compileJvmArgs(opts)
                .equals(List.of("-Dghcjvm.codegen.prof=true"))
            && CcsPhaseHookAdapter.compileJvmScopeArgs(opts)
                .equals(List.of("-Dghcjvm.codegen.profScope=none")),
        CcsPhaseHookAdapter.compileJvmScopeArgs(opts));
    CcsPhaseHookAdapter.CcsFrontendOptions auto = CcsPhaseHookAdapter.parse(
        List.of("-fprof-auto-top", "-po", "run.prof", "-prof", "-xc"));
    check("ab3-pos-ccs-parse",
        auto.prof() && auto.xc() && auto.fprofAuto()
            && auto.profAutoScope() == CcsPhaseHookAdapter.ProfAutoScope.TOP
            && "run.prof".equals(auto.profOutput()),
        auto);
    check("ab3-pos-ccs-parse",
        CcsPhaseHookAdapter.runtimeJvmArgs(auto).equals(List.of(
            "-Dghcjvm.rts.prof=true",
            "-Dghcjvm.rts.xc=true",
            "-Dghcjvm.rts.profOutput=run.prof"))
            && CcsPhaseHookAdapter.compileJvmScopeArgs(auto)
                .equals(List.of("-Dghcjvm.codegen.profScope=top")),
        CcsPhaseHookAdapter.runtimeJvmArgs(auto));
    CcsPhaseHookAdapter.CcsFrontendOptions px =
        CcsPhaseHookAdapter.parse(List.of("-px"));
    check("ab3-pos-ccs-parse", px.xc() && !px.prof(), px);
    CcsPhaseHookAdapter.CcsFrontendOptions xc =
        CcsPhaseHookAdapter.parse(List.of("-xc"));
    check("ab3-pos-ccs-parse", xc.xc() && !xc.prof(), xc);
    CcsPhaseHookAdapter.CcsFrontendOptions permissive =
        CcsPhaseHookAdapter.parse(List.of("-fprof-auto-mystery", "-prof"));
    check("ab3-pos-ccs-parse",
        permissive.fprofAuto()
            && permissive.profAutoScope() == CcsPhaseHookAdapter.ProfAutoScope.ALL,
        permissive);
    CcsPhaseHookAdapter.CcsFrontendOptions rts = CcsPhaseHookAdapter.parse(
        List.of("+RTS", "-p", "-xc", "-RTS", "-prof"));
    check("ab3-pos-ccs-parse", rts.prof() && rts.xc(), rts);
    Path scratch = Files.createTempDirectory("ab3-pos-ccs-");
    try {
      CcsPhaseHookAdapter hook =
          CcsPhaseHookAdapter.fromRequest(requestOf(List.of("-prof"), scratch));
      check("ab3-pos-ccs-parse",
          hook.profilingArmed() && !hook.xcArmed()
              && hook.beforeFrontend(frontendContext(List.of("-prof"), scratch)).isEmpty(),
          "fromRequest arms profiling and the gate passes");
      check("ab3-pos-ccs-parse",
          CcsPhaseHookAdapter.compileJvmArgsFor(List.of("-prof"))
              .equals(List.of("-Dghcjvm.codegen.prof=true"))
              && CcsPhaseHookAdapter.compileJvmScopeArgsFor(List.of("-fprof-auto-calls"))
                  .equals(List.of("-Dghcjvm.codegen.profScope=calls"))
              && CcsPhaseHookAdapter.compileJvmArgsFor(null).isEmpty(),
          "one-step argv mappings stay byte-identical");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Positive: the sibling prof hook parses its own spelling contract. */
  private static void posCcsProfParse() throws Exception {
    CcsProfPhaseHook.CcsProfOptions opts =
        CcsProfPhaseHook.parse(List.of("-prof", "-px"));
    check("ab3-pos-ccsprof-parse", opts.prof() && opts.xc(), opts);
    // The prof hook maps bare -px only: a bare -xc rides through
    // untouched for its owner, exactly as before the slice.
    CcsProfPhaseHook.CcsProfOptions bareXc = CcsProfPhaseHook.parse(List.of("-xc"));
    check("ab3-pos-ccsprof-parse", !bareXc.xc() && !bareXc.prof(), bareXc);
    CcsProfPhaseHook.CcsProfOptions auto = CcsProfPhaseHook.parse(
        List.of("-fprof-auto-exported"));
    check("ab3-pos-ccsprof-parse",
        auto.fprofAuto()
            && auto.profAutoScope() == CcsProfPhaseHook.ProfAutoScope.EXPORTED
            && CcsProfPhaseHook.compileJvmScopeArgs(auto)
                .equals(List.of("-Dghcjvm.codegen.profScope=exported")),
        auto);
    CcsProfPhaseHook.CcsProfOptions rts = CcsProfPhaseHook.parse(
        List.of("+RTS", "-prof", "-po", "rts.prof", "-RTS"));
    check("ab3-pos-ccsprof-parse",
        rts.prof() && "rts.prof".equals(rts.profOutput()), rts);
    check("ab3-pos-ccsprof-parse",
        CcsProfPhaseHook.runtimeJvmArgs(rts).equals(List.of(
            "-Dghcjvm.rts.prof=true", "-Dghcjvm.rts.profOutput=rts.prof")),
        CcsProfPhaseHook.runtimeJvmArgs(rts));
    // No -prof gate here: a -po with profiling never armed still
    // records its path, unlike the frontend adapter.
    CcsProfPhaseHook.CcsProfOptions loneOutput =
        CcsProfPhaseHook.parse(List.of("-po", "lone.prof"));
    check("ab3-pos-ccsprof-parse",
        !loneOutput.prof() && "lone.prof".equals(loneOutput.profOutput())
            && CcsProfPhaseHook.runtimeJvmArgs(loneOutput).isEmpty(),
        loneOutput);
  }

  /** Positive: value flags, -optc, = forms, and lone -RTS never parse. */
  private static void posCcsValueFlags() throws Exception {
    CcsPhaseHookAdapter.CcsFrontendOptions pkg =
        CcsPhaseHookAdapter.parse(List.of("-package", "-p"));
    check("ab3-pos-ccs-value-flags", !pkg.prof(), pkg);
    CcsPhaseHookAdapter.CcsFrontendOptions eq =
        CcsPhaseHookAdapter.parse(List.of("-package-db=foo", "-prof"));
    check("ab3-pos-ccs-value-flags", eq.prof(), eq);
    CcsPhaseHookAdapter.CcsFrontendOptions optc =
        CcsPhaseHookAdapter.parse(List.of("-optc", "-p"));
    check("ab3-pos-ccs-value-flags",
        !optc.prof() && !optc.xc() && !optc.fprofAuto(), optc);
    CcsPhaseHookAdapter.CcsFrontendOptions lone =
        CcsPhaseHookAdapter.parse(List.of("-RTS", "-prof"));
    check("ab3-pos-ccs-value-flags", lone.prof(), lone);
    CcsProfPhaseHook.CcsProfOptions hookPkg =
        CcsProfPhaseHook.parse(List.of("-package", "-p"));
    check("ab3-pos-ccs-value-flags", !hookPkg.prof(), hookPkg);
  }

  /** Positive: the pinned projection verifies byte-identical digests. */
  private static void posPkgCasVerify() throws Exception {
    check("ab3-pos-pkgcas-verify",
        "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
            .equals(PkgCasPhaseHook.sha256Hex("abc".getBytes(StandardCharsets.UTF_8))),
        "sha256 vector pins the codec");
    byte[] bytes = "ab3-document".getBytes(StandardCharsets.UTF_8);
    String claimed = PkgCasPhaseHook.sha256Hex(bytes);
    PkgCasPhaseHook.PinnedEntry pin = new PkgCasPhaseHook.PinnedEntry(
        PkgCasPhaseHook.sha256Hex("sem".getBytes(StandardCharsets.UTF_8)), claimed);
    check("ab3-pos-pkgcas-verify",
        PkgCasPhaseHook.verifyDocument(bytes, claimed, pin).isEmpty(),
        "matching document verifies");
    check("ab3-pos-pkgcas-verify",
        PkgCasPhaseHook.checkArchiveVersion(PkgCasPhaseHook.ARCHIVE_VERSION).isEmpty()
            && PkgCasPhaseHook.ARCHIVE_VERSION == 1
            && PkgCasPhaseHook.docKey(Path.of("some", "Dir", "M.jstg.json"))
                .equals("M.jstg.json"),
        "version gate and doc key pin the seam");
  }

  /** Positive: the pkg-cas gates pass unpinned and matching documents. */
  private static void posPkgCasGates() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-pos-pkgcas-");
    try {
      byte[] bytes = "ab3-live".getBytes(StandardCharsets.UTF_8);
      Path document = scratch.resolve("Live.jstg.json");
      Files.write(document, bytes);
      PkgCasPhaseHook hook = PkgCasPhaseHook.of(
          PkgCasPhaseHook.ARCHIVE_VERSION,
          Map.of("Live.jstg.json", new PkgCasPhaseHook.PinnedEntry(
              PkgCasPhaseHook.sha256Hex("sem".getBytes(StandardCharsets.UTF_8)),
              PkgCasPhaseHook.sha256Hex(bytes))));
      check("ab3-pos-pkgcas-gates",
          hook.beforeFrontend(
              new DriverPhaseHooks.FrontendStageContext(requestOf(List.of(), scratch)))
              .isEmpty(),
          "matching archive version passes");
      check("ab3-pos-pkgcas-gates",
          hook.onMstgSccHash(PkgCasPhaseHook.sha256Hex(bytes), document).isEmpty(),
          "pinned matching document passes");
      check("ab3-pos-pkgcas-gates",
          hook.onMstgSccHash(
              "f".repeat(64), scratch.resolve("Elsewhere.jstg.json")).isEmpty(),
          "unpinned documents pass through");
    } finally {
      deleteTree(scratch);
    }
  }

  private static final String GC_ABI = PkgCasModuleCache.JSTG_ABI_CURRENT;
  private static final String GC_OPT = "-O1";

  private static String gcStoreEntry(Path cache, String module, String payload,
      Map<String, String> deps) throws Exception {
    String digest = PkgCasModuleCache.sha256Hex(
        ("ab3-" + module + "-" + payload).getBytes(StandardCharsets.UTF_8));
    byte[] material = PkgCasModuleCache.renderMaterial(
        module, digest, GC_ABI, GC_OPT, List.of(), new TreeMap<>(deps));
    String key = PkgCasModuleCache.sha256Hex(material);
    PkgCasModuleCache.store(cache, key, material,
        ("artifact-" + module).getBytes(StandardCharsets.UTF_8));
    return key;
  }

  /** Positive: the reachable closure is retained; only orphans go. */
  private static void posGcClosure() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-pos-gc-");
    try {
      Path cache = scratch.resolve("cache");
      String keyA = gcStoreEntry(cache, "A", "v1", Map.of());
      String keyB = gcStoreEntry(cache, "B", "v1", Map.of("A", keyA));
      String keyP = gcStoreEntry(cache, "P", "v1", Map.of("B", keyB));
      String keyO = gcStoreEntry(cache, "O", "v1", Map.of());
      PkgCasGc.GcPlan plan = PkgCasGc.plan(cache, List.of(keyP));
      Path orphanFile = findEntry(cache, keyO);
      check("ab3-pos-gc-closure",
          plan.reachable().equals(java.util.Set.of(keyP, keyB, keyA))
              && plan.orphans().equals(List.of(keyO))
              && plan.orphanBytes() == Files.size(orphanFile),
          plan);
      PkgCasGc.GcReport report = PkgCasGc.collect(cache, List.of(keyP));
      check("ab3-pos-gc-closure",
          report.retainedEntries() == 3 && report.reclaimedEntries() == 1
              && report.reclaimed().equals(List.of(keyO))
              && report.reclaimedBytes() == plan.orphanBytes()
              && Files.exists(findEntry(cache, keyP))
              && Files.exists(findEntry(cache, keyB))
              && Files.exists(findEntry(cache, keyA))
              && Files.notExists(orphanFile),
          report);
    } finally {
      deleteTree(scratch);
    }
  }

  /** Positive: epoch unions and cross-package sweeps retain the union. */
  private static void posGcUnionAcross() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-pos-union-");
    try {
      Path cache = scratch.resolve("cache");
      String keyA = gcStoreEntry(cache, "A", "v1", Map.of());
      String keyB = gcStoreEntry(cache, "B", "v1", Map.of("A", keyA));
      String keyP = gcStoreEntry(cache, "P", "v1", Map.of("B", keyB));
      PkgCasGc.GcReport union =
          PkgCasGc.collectUnion(cache, List.of(List.of(keyP), List.of(keyP)));
      check("ab3-pos-gc-union-across",
          union.retainedEntries() == 3 && union.reclaimedEntries() == 0
              && union.reclaimed().isEmpty(),
          union);
      Path dirB = scratch.resolve("cacheB");
      String keyQ = gcStoreEntry(dirB, "Q", "v1", Map.of());
      Map<Path, List<String>> roots = new TreeMap<>(java.util.Comparator.comparing(
          Path::toString));
      roots.put(cache, List.of(keyP));
      roots.put(dirB, List.of(keyQ));
      PkgCasGc.GcAcrossPlan across = PkgCasGc.planAcross(roots);
      check("ab3-pos-gc-union-across",
          across.perDir().size() == 2
              && across.totalOrphanBytes() == across.perDir().get(cache).orphanBytes()
                  + across.perDir().get(dirB).orphanBytes(),
          across.totalOrphanBytes());
      PkgCasGc.GcAcrossReport swept = PkgCasGc.collectAcross(roots);
      check("ab3-pos-gc-union-across",
          swept.retainedEntries() == 4 && swept.reclaimedEntries() == 0
              && swept.reclaimedBytes() == 0,
          swept);
    } finally {
      deleteTree(scratch);
    }
  }

  private static Path findEntry(Path cache, String key) throws Exception {
    try (java.util.stream.Stream<Path> stream = Files.list(cache)) {
      return stream.filter(p -> p.getFileName().toString().startsWith(key))
          .findFirst()
          .orElseThrow(() -> new AssertionError("no entry file for " + key));
    }
  }

  /** Positive: the last well-formed attestation still wins. */
  private static void posAttestLastWins() throws Exception {
    String first = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
    String last = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
    String output = "starting validator\n"
        + "{\"validated\":true,\"jar\":\"a.jar\",\"sha256\":\"" + first + "\"}\n"
        + "noise line\n"
        + "  {\"validated\":true,\"jar\":\"b.jar\",\"sha256\":\"" + last + "\"}  \n";
    check("ab3-pos-attest-last-wins", last.equals(attest(output)), attest(output));
  }

  // ------------------------------------------------------------- negative

  /** Negative: malformed JSON refuses with the exact legacy messages. */
  private static void negJsonRefusals() throws Exception {
    expectJsonRefusal("ab3-neg-json-refusals",
        "{\"a\":1,\"a\":2}", "duplicate");
    expectJsonRefusal("ab3-neg-json-refusals", "1 2", "trailing content");
    expectJsonRefusal("ab3-neg-json-refusals", "tru", "bad JSON literal");
    expectJsonRefusal("ab3-neg-json-refusals", "\"abc", "unterminated JSON string");
    expectJsonRefusal("ab3-neg-json-refusals", "-", "bad JSON number");
    expectJsonRefusal("ab3-neg-json-refusals", "\"\\q\"", "bad JSON escape");
    expectJsonRefusal("ab3-neg-json-refusals", "\"\\u12\"", "truncated \\u escape");
    expectJsonRefusal("ab3-neg-json-refusals", "{\"a\"}", "expected ':'");
  }

  private static void expectJsonRefusal(String leg, String text, String fragment)
      throws Exception {
    try {
      jsonParse(text);
    } catch (java.lang.reflect.InvocationTargetException e) {
      check(leg,
          e.getCause() instanceof java.io.IOException
              && e.getCause().getMessage().contains(fragment),
          text + " -> " + e.getCause());
      return;
    }
    throw new AssertionError(leg + ": accepted " + text);
  }

  /** Negative: an unreadable document refuses with attribution. */
  private static void negCasUnreadable() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-neg-unreadable-");
    try {
      CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(CasStore.inMemory());
      Path gone = scratch.resolve("Gone.jstg.json");
      Optional<DriverPhaseHooks.HookRefusal> verdict =
          hook.transformJstgJson(gone, stageContext(scratch, gone));
      check("ab3-neg-cas-unreadable",
          verdict.isPresent()
              && verdict.get().stage().equals(CasPhaseHookAdapter.TRANSFORM_STAGE)
              && verdict.get().reason().contains("Gone.jstg.json"),
          verdict);
    } finally {
      deleteTree(scratch);
    }
  }

  /** Negative: a corrupt store entry refuses at publish with attribution. */
  private static void negCasCorruptPublish() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-neg-corrupt-");
    try {
      Path casRoot = scratch.resolve("cas-root");
      CasStore store = CasStore.at(casRoot);
      CasPhaseHookAdapter hook = CasPhaseHookAdapter.of(store);
      Doc doc = litDoc("test", "Corrupt", "x", "9");
      Path document = writeDoc(scratch, "Corrupt.jstg.json", doc);
      String hMstg = soleSccHex(doc);
      check("ab3-neg-cas-corrupt-publish",
          hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
          "clean transform passes");
      Path envelope = casRoot.resolve(
          "v1/mstg/" + hMstg.substring(0, 2) + "/" + hMstg + ".scc.json");
      check("ab3-neg-cas-corrupt-publish",
          Files.isRegularFile(envelope), "envelope exists before corruption");
      Files.write(envelope, "{\"v\":1,\"hash\":\"tampered\"}".getBytes(StandardCharsets.UTF_8),
          StandardOpenOption.TRUNCATE_EXISTING);
      Optional<DriverPhaseHooks.HookRefusal> verdict = hook.beforePublishJar(document,
          new DriverPhaseHooks.PublishStageContext(document, requestOf(List.of(), scratch)));
      check("ab3-neg-cas-corrupt-publish",
          verdict.isPresent()
              && verdict.get().stage().equals(CasPhaseHookAdapter.PUBLISH_STAGE)
              && verdict.get().reason().contains(hMstg),
          verdict);
    } finally {
      deleteTree(scratch);
    }
  }

  /** Negative: class-cache misuse fails closed with attributed errors. */
  private static void negCasClassRefusals() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-neg-class-");
    try {
      CasPhaseHookAdapter hook = CasPhaseHookAdapter.defaultOn();
      Hash256 unobserved = Hash256.hashRaw("ab3-unobserved".getBytes(StandardCharsets.UTF_8));
      try {
        hook.classForOrEmit(unobserved, h -> new byte[] {1});
        throw new AssertionError("unobserved address served");
      } catch (CasStore.CorruptedException e) {
        check("ab3-neg-cas-class-refusals",
            e.getMessage().contains("transform gate must observe"), e.getMessage());
      }
      Doc doc = litDoc("test", "Pin", "x", "3");
      Path document = writeDoc(scratch, "Pin.jstg.json", doc);
      check("ab3-neg-cas-class-refusals",
          hook.transformJstgJson(document, stageContext(scratch, document)).isEmpty(),
          "transform observes the SCC");
      Hash256 hMstg = Hash256.ofHex(soleSccHex(doc));
      byte[] pinned = hook.classForOrEmit(hMstg, h -> new byte[] {1, 2, 3});
      check("ab3-neg-cas-class-refusals",
          java.util.Arrays.equals(new byte[] {1, 2, 3}, pinned), "miss pins fresh bytes");
      MstgSccHasher.Result hashed = MstgSccHasher.hashDoc(doc);
      CasStore store = hookStore(hook);
      store.putScc(hMstg, hashed.canonicalBytes(hMstg), Map.of("cls", new byte[] {4, 5, 6}));
      try {
        hook.classForOrEmit(hMstg, h -> new byte[] {1, 2, 3});
        throw new AssertionError("rewritten entry served");
      } catch (CasStore.CorruptedException e) {
        check("ab3-neg-cas-class-refusals",
            e.getMessage().contains("pin mismatch"), e.getMessage());
      }
    } finally {
      deleteTree(scratch);
    }
  }

  private static CasStore hookStore(CasPhaseHookAdapter hook) throws Exception {
    java.lang.reflect.Field field =
        CasPhaseHookAdapter.class.getDeclaredField("store");
    field.setAccessible(true);
    return (CasStore) field.get(hook);
  }

  /** Negative: invalid profiling spellings refuse with exact messages. */
  private static void negCcsInvalid() throws Exception {
    expectCcsRefusal("ab3-neg-ccs-invalid",
        () -> CcsPhaseHookAdapter.parse(List.of("-pfoo")), "unknown profiling option: -pfoo");
    expectCcsRefusal("ab3-neg-ccs-invalid",
        () -> CcsPhaseHookAdapter.parse(List.of("-prof", "-po")), "-po needs a non-empty path");
    expectCcsRefusal("ab3-neg-ccs-invalid",
        () -> CcsPhaseHookAdapter.parse(List.of("+RTS", "-p")), "unterminated +RTS bracket");
    expectCcsRefusal("ab3-neg-ccs-invalid",
        () -> CcsPhaseHookAdapter.parse(List.of("-po", "lonely.prof")),
        "-po lonely.prof without -prof");
    expectCcsRefusal("ab3-neg-ccs-invalid",
        () -> CcsProfPhaseHook.parse(List.of("-pfoo")), "unknown profiling option: -pfoo");
    expectCcsRefusal("ab3-neg-ccs-invalid",
        () -> CcsProfPhaseHook.parse(List.of("+RTS", "-xc")), "unterminated +RTS bracket");
    Path scratch = Files.createTempDirectory("ab3-neg-ccs-");
    try {
      CcsPhaseHookAdapter hook = CcsPhaseHookAdapter.disabled();
      Optional<DriverPhaseHooks.HookRefusal> verdict =
          hook.beforeFrontend(frontendContext(List.of("-pfoo"), scratch));
      check("ab3-neg-ccs-invalid",
          verdict.isPresent() && verdict.get().stage().equals("beforeFrontend")
              && verdict.get().reason().contains("unknown profiling option: -pfoo"),
          verdict);
      check("ab3-neg-ccs-invalid",
          CcsPhaseHookAdapter.compileJvmArgsFor(List.of("-pfoo")).isEmpty()
              && CcsPhaseHookAdapter.compileJvmScopeArgsFor(List.of("-pfoo")).isEmpty(),
          "invalid spellings arm nothing");
    } finally {
      deleteTree(scratch);
    }
  }

  private interface ThrowingParse {
    Object run();
  }

  private static void expectCcsRefusal(String leg, ThrowingParse parse, String fragment) {
    try {
      parse.run();
    } catch (IllegalArgumentException e) {
      check(leg, e.getMessage() != null && e.getMessage().contains(fragment), e.getMessage());
      return;
    }
    throw new AssertionError(leg + ": accepted input refused nowhere");
  }

  /** Negative: +RTS -px is not a profiling token in either hook. */
  private static void negCcsProfRtsPx() throws Exception {
    expectCcsRefusal("ab3-neg-ccsprof-rts-px",
        () -> CcsPhaseHookAdapter.parse(List.of("+RTS", "-px", "-RTS")),
        "unknown profiling option: -px");
    expectCcsRefusal("ab3-neg-ccsprof-rts-px",
        () -> CcsProfPhaseHook.parse(List.of("+RTS", "-px", "-RTS")),
        "unknown profiling option: -px");
  }

  /** Negative: tampered, malformed, and unreadable pins refuse fail-closed. */
  private static void negPkgCasTamper() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-neg-pkgcas-");
    try {
      byte[] bytes = "ab3-tampered".getBytes(StandardCharsets.UTF_8);
      String actual = PkgCasPhaseHook.sha256Hex(bytes);
      String other = PkgCasPhaseHook.sha256Hex("other".getBytes(StandardCharsets.UTF_8));
      PkgCasPhaseHook.PinnedEntry pin = new PkgCasPhaseHook.PinnedEntry(other, other);
      check("ab3-neg-pkgcas-tamper",
          PkgCasPhaseHook.verifyDocument(bytes, actual, pin).stream()
              .anyMatch(r -> r.stage().equals(PkgCasPhaseHook.HASH_STAGE)
                  && r.reason().contains("H_mstg mismatch")),
          "pin mismatch refuses");
      check("ab3-neg-pkgcas-tamper",
          PkgCasPhaseHook.verifyDocument(bytes, other, pin).stream()
              .anyMatch(r -> r.stage().equals(PkgCasPhaseHook.HASH_STAGE)
                  && r.reason().contains("notified sccHash")),
          "tampered claim refuses");
      check("ab3-neg-pkgcas-tamper",
          PkgCasPhaseHook.verifyDocument(bytes, "not-hex", pin).stream()
              .anyMatch(r -> r.reason().contains("malformed claimed hash")),
          "malformed claim refuses");
      check("ab3-neg-pkgcas-tamper",
          PkgCasPhaseHook.verifyDocument(null, actual, pin).stream()
              .anyMatch(r -> r.reason().contains("null document"))
              && PkgCasPhaseHook.verifyDocument(bytes, null, pin).isPresent()
              && PkgCasPhaseHook.verifyDocument(bytes, actual, null).isPresent(),
          "null inputs refuse");
      Path document = scratch.resolve("Tampered.jstg.json");
      Files.write(document, bytes);
      // The absent document is pinned too: only a pinned document
      // reaches the cannot-read refusal; unpinned paths pass through.
      PkgCasPhaseHook hook = PkgCasPhaseHook.of(
          PkgCasPhaseHook.ARCHIVE_VERSION,
          Map.of("Tampered.jstg.json", pin, "Absent.jstg.json", pin));
      Optional<DriverPhaseHooks.HookRefusal> tampered =
          hook.onMstgSccHash(actual, document);
      check("ab3-neg-pkgcas-tamper",
          tampered.isPresent() && tampered.get().reason().contains("H_mstg mismatch"),
          tampered);
      Optional<DriverPhaseHooks.HookRefusal> missing =
          hook.onMstgSccHash(actual, scratch.resolve("Absent.jstg.json"));
      check("ab3-neg-pkgcas-tamper",
          missing.isPresent() && missing.get().reason().contains("cannot read pinned document"),
          missing);
      PkgCasPhaseHook skewed = PkgCasPhaseHook.of(2, Map.of());
      Optional<DriverPhaseHooks.HookRefusal> version = skewed.beforeFrontend(
          new DriverPhaseHooks.FrontendStageContext(requestOf(List.of(), scratch)));
      check("ab3-neg-pkgcas-tamper",
          version.isPresent()
              && version.get().stage().equals(PkgCasPhaseHook.VERSION_STAGE)
              && version.get().reason().contains("archive version mismatch")
              && version.get().reason().contains("want 1"),
          version);
    } finally {
      deleteTree(scratch);
    }
  }

  /** Negative: bad roots and corrupt entries fail closed with no deletion. */
  private static void negGcRefusals() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-neg-gc-");
    try {
      Path cache = scratch.resolve("cache");
      String keyA = gcStoreEntry(cache, "A", "v1", Map.of());
      String keyB = gcStoreEntry(cache, "B", "v1", Map.of("A", keyA));
      String keyP = gcStoreEntry(cache, "P", "v1", Map.of("B", keyB));
      String keyO = gcStoreEntry(cache, "O", "v1", Map.of());
      Path orphanFile = findEntry(cache, keyO);
      try {
        PkgCasGc.plan(cache, List.of("not-a-digest"));
        throw new AssertionError("bad digest planned");
      } catch (IllegalArgumentException e) {
        check("ab3-neg-gc-refusals",
            e.getMessage().contains("lowercase 64-hex SHA-256"), e.getMessage());
      }
      String missing = PkgCasPhaseHook.sha256Hex("missing".getBytes(StandardCharsets.UTF_8));
      try {
        PkgCasGc.plan(cache, List.of(missing));
        throw new AssertionError("missing root planned");
      } catch (java.io.IOException e) {
        check("ab3-neg-gc-refusals",
            e.getMessage().contains("pkg-cas entry missing"), e.getMessage());
      }
      Path entryB = findEntry(cache, keyB);
      byte[] raw = Files.readAllBytes(entryB);
      raw[raw.length / 2] ^= 0x40;
      Files.write(entryB, raw, StandardOpenOption.TRUNCATE_EXISTING);
      try {
        PkgCasGc.collect(cache, List.of(keyP));
        throw new AssertionError("corrupt entry collected");
      } catch (PkgCasModuleCache.CacheCorruptException e) {
        check("ab3-neg-gc-refusals", e.getMessage() != null, e.getMessage());
      }
      check("ab3-neg-gc-refusals",
          Files.exists(orphanFile) && Files.exists(entryB),
          "a corrupt live entry deletes nothing");
    } finally {
      deleteTree(scratch);
    }
  }

  /** Negative: an unvalidated sha refuses before any staged output exists. */
  private static void negPruneRefusal() throws Exception {
    Path scratch = Files.createTempDirectory("ab3-neg-prune-");
    try {
      Path assembled = scratch.resolve("program.jar");
      Files.write(assembled, "ab3-not-a-jar".getBytes(StandardCharsets.UTF_8));
      Path staged = scratch.resolve("staged.jar");
      try {
        PruneSeam.pruneToStage(assembled, "not-hex", staged, new Diagnostics());
        throw new AssertionError("bad sha pruned");
      } catch (Pruner.RefusedException e) {
        check("ab3-neg-prune-refusal",
            "metadata-prune".equals(e.refusalCode())
                && e.getMessage().contains(
                    "validated_sha256 must be 64 lowercase hexadecimal characters")
                && Files.notExists(staged),
            e.getMessage());
      }
    } finally {
      deleteTree(scratch);
    }
  }

  /** Negative: attestations with bad shapes are ignored, never selected. */
  private static void negAttestIgnores() throws Exception {
    String good = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
    String output = "junk\n"
        + "{\"validated\":false,\"jar\":\"a.jar\",\"sha256\":\"" + good + "\"}\n"
        + "{\"validated\":true,\"jar\":\"a.jar\",\"sha256\":\"not-hex\"}\n"
        + "{\"validated\":true,\"sha256\":\"" + good + "\"}\n"
        + "{\"validated\":true,\"jar\":\"b.jar\",\"sha256\":\"" + good + "\"}\n";
    check("ab3-neg-attest-ignores", good.equals(attest(output)), attest(output));
    check("ab3-neg-attest-ignores",
        attest("nothing here\n{\"other\":1}\n") == null, "no attestation selects null");
  }

  private static void deleteTree(Path root) throws Exception {
    if (!Files.exists(root)) {
      return;
    }
    try (java.util.stream.Stream<Path> stream = Files.walk(root)) {
      List<Path> paths = stream.sorted(java.util.Comparator.reverseOrder()).toList();
      for (Path path : paths) {
        Files.deleteIfExists(path);
      }
    }
  }
}
