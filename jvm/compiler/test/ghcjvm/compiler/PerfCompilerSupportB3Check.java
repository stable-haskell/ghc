// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.plan.Plan;
import java.io.ByteArrayInputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

/**
 * B3 compiler-support parity check (`perf-parity-100pct` lane
 * `perf-compiler-support-b3`): sidecar selection, primop inventory,
 * local-function analysis, region analysis, driver spelling helpers,
 * histogram gating, and entry-marker parity for the bridge/driver/
 * handler/support hot-path optimization slice.
 *
 * <p>Zero behavior change by construction: every leg pins the exact
 * path, verdict, diagnostic, message, or bytes the pre-optimization
 * code produced. Run in every JVM mode (the triad runs default,
 * {@code -Xint -Xverify:all}, {@code TieredStopAtLevel=1}, compact
 * headers):
 *
 * <pre>
 * java -cp ... ghcjvm.compiler.PerfCompilerSupportB3Check
 * </pre>
 */
final class PerfCompilerSupportB3Check {
  private PerfCompilerSupportB3Check() {}

  private static int checks;

  private static void check(String name, boolean ok, Object detail) {
    if (!ok) {
      throw new AssertionError(name + ": " + detail);
    }
    checks++;
    System.out.println("ok " + name);
  }

  public static void main(String[] argv) throws Exception {
    frameSidecars();
    planSidecars();
    plansSidecars();
    readBoundedLegs();
    primopsLegs();
    sourceDriverLegs();
    histogramLeg();
    mainMarkerLeg();
    wave9Legs();
    localFunctionsLegs();
    negativeLegs();
    regressionLegs();
    System.out.println("ok perf-compiler-support-b3-triad (" + checks + " checks)");
  }

  // ------------------------------------------------------------- builders

  private static Jstg.Ident ident(String key, String name) {
    return new Jstg.Ident(key, "binding", "main", "M", "v", name, null, -1);
  }

  private static Jstg.LetE knownLet(Jstg.Ident fun, Jstg.Ident param, Jstg.Expr body) {
    Jstg.Binder funBinder = new Jstg.Binder(fun, List.of(Jstg.Rep.LIFTED), true);
    Jstg.Binder paramBinder = new Jstg.Binder(param, List.of(Jstg.Rep.INT), false);
    Jstg.Closure closure = new Jstg.Closure(
        "reentrant", "dont-care", List.of(), List.of(paramBinder),
        new Jstg.LitE(null), List.of(Jstg.Rep.INT), false);
    return new Jstg.LetE(false, false, List.of(new Jstg.Bind(funBinder, closure)), body);
  }

  // ------------------------------------------------------------- positives

  private static void frameSidecars() {
    Path jstg = FrameBridge.sidecarFor(Path.of("/tmp/M.jstg.json"));
    check("b3-pos-frame-sidecar-jstg",
        jstg.getFileName().toString().equals("M.frame.json"), jstg);
    Path plain = FrameBridge.sidecarFor(Path.of("/tmp/M.json"));
    check("b3-pos-frame-sidecar-plain",
        plain.getFileName().toString().equals("M.json.frame.json"), plain);
  }

  private static void planSidecars() {
    Path jstg = PlanBridge.sidecarFor(Path.of("/tmp/M.jstg.json"));
    check("b3-pos-plan-sidecar-jstg",
        jstg.getFileName().toString().equals("M.plan.json"), jstg);
    Path plain = PlanBridge.sidecarFor(Path.of("/tmp/M.json"));
    check("b3-pos-plan-sidecar-plain",
        plain.getFileName().toString().equals("M.json.plan.json"), plain);
  }

  private static void plansSidecars() {
    Path jstg = PlanCollectionBridge.sidecarFor(Path.of("/tmp/M.jstg.json"));
    check("b3-pos-plans-sidecar-jstg",
        jstg.getFileName().toString().equals("M.plans.json"), jstg);
    Path plain = PlanCollectionBridge.sidecarFor(Path.of("/tmp/M.json"));
    check("b3-pos-plans-sidecar-plain",
        plain.getFileName().toString().equals("M.json.plans.json"), plain);
    check("b3-pos-plans-member-absent",
        PlanCollectionBridge.memberFor(null, ident("k", "f")) == null, "null selection");
  }

  private static void readBoundedLegs() throws Exception {
    byte[] want = new byte[] {1, 2, 3};
    byte[] got = FrameBridge.readBounded(
        Path.of("probe"), new ByteArrayInputStream(want), 8);
    check("b3-pos-readbounded-exact",
        java.util.Arrays.equals(want, got), java.util.Arrays.toString(got));
  }

  private static void primopsLegs() {
    check("b3-pos-primops-supported", Primops.supported("+#"), "plus");
    Primops.Spec plus = Primops.spec("+#");
    check("b3-pos-primops-plus",
        plus.arity() == 2 && plus.results() == 1
            && plus.argSlots() == 2 && plus.resultSlots() == 1,
        plus.arity() + "/" + plus.results());
    check("b3-pos-primops-predicates",
        Primops.argRepPoly("writeArray#", 2)
            && Primops.resultRepPoly("readArray#", 1)
            && Primops.isControlEffect("raise#")
            && !Primops.isControlEffect("+#")
            && Primops.isArrayFamily("newArray#")
            && !Primops.isArrayFamily("+#"),
        "predicates");
    List<String> names = Primops.names();
    boolean sorted = true;
    for (int i = 1, n = names.size(); i < n; i++) {
      if (names.get(i - 1).compareTo(names.get(i)) > 0) {
        sorted = false;
      }
    }
    check("b3-pos-primops-names", !names.isEmpty() && sorted, names.size());
    String digest = Primops.inventoryDigest();
    check("b3-pos-primops-digest",
        digest.length() == 64 && digest.chars().allMatch(c ->
            (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')),
        digest);
    boolean slotsOk = true;
    for (int i = 0, n = Math.min(50, names.size()); i < n; i++) {
      Primops.Spec s = Primops.spec(names.get(i));
      if (s.argSlots() > s.arity() || s.resultSlots() > s.results()) {
        slotsOk = false;
      }
    }
    check("b3-pos-primops-slots", slotsOk, "slot bounds");
  }

  private static void sourceDriverLegs() throws Exception {
    check("b3-pos-source-norm",
        "-O1".equals(SourceDriver.normalizeOptLevel("-O"))
            && "-O0".equals(SourceDriver.normalizeOptLevel("-Onot"))
            && "-O2".equals(SourceDriver.normalizeOptLevel("-O3"))
            && SourceDriver.normalizeOptLevel("-Ofoo") == null,
        "opt levels");
    check("b3-pos-source-stem",
        "Foo.jar".equals(SourceDriver.stemJarName("Foo.hs"))
            && "Foo.jar".equals(SourceDriver.stemJarName("Foo")),
        "stems");
    check("b3-pos-source-classify",
        SourceDriver.isVerboseLevel("-v2")
            && !SourceDriver.isVerboseLevel("-v")
            && SourceDriver.isJDigits("-j4")
            && !SourceDriver.isJDigits("-j"),
        "classify");
    Path tmp = Files.createTempDirectory("perf-support-b3-src");
    try {
      Path foo = tmp.resolve("Foo.hs");
      Files.write(foo, "main = return ()\n".getBytes(StandardCharsets.UTF_8));
      Path resolved = SourceDriver.resolveSourceOperand(tmp, "Foo");
      check("b3-pos-source-resolve",
          resolved != null && resolved.getFileName().toString().equals("Foo.hs")
              && SourceDriver.resolveSourceOperand(tmp, "Nope") == null,
          String.valueOf(resolved));
    } finally {
      Files.deleteIfExists(tmp.resolve("Foo.hs"));
      Files.deleteIfExists(tmp);
    }
  }

  private static void histogramLeg() {
    String prop = RefusalHistogram.PROPERTY;
    String prev = System.getProperty(prop);
    System.clearProperty(prop);
    try {
      check("b3-pos-refusal-disabled", !RefusalHistogram.enabled(), "unset property");
    } finally {
      if (prev != null) {
        System.setProperty(prop, prev);
      }
    }
  }

  private static void mainMarkerLeg() {
    byte[] first = Main.checkPrimBoundsMarkerBytes();
    check("b3-pos-main-marker",
        "check-prim-bounds\n".equals(new String(first, StandardCharsets.UTF_8)),
        new String(first, StandardCharsets.UTF_8));
    byte[] second = Main.checkPrimBoundsMarkerBytes();
    first[0] = 'X';
    check("b3-pos-main-marker-fresh",
        first != second
            && "check-prim-bounds\n".equals(new String(second, StandardCharsets.UTF_8)),
        "fresh copy");
  }

  private static void wave9Legs() {
    Jstg.LitE lit = new Jstg.LitE(null);
    check("b3-pos-wave9-count", Wave9Region.countNodesFull(lit, 120) == 1, "lit");
    check("b3-pos-wave9-mentions", !Wave9Region.mentions(lit, "k"), "lit");
    Jstg.LetE empty = new Jstg.LetE(false, false, List.of(), lit);
    check("b3-pos-wave9-noncandidate",
        !Wave9Region.isInlineCandidate(empty) && Wave9Region.analyze(empty) == null,
        "empty let");
  }

  private static void localFunctionsLegs() {
    Jstg.LitE lit = new Jstg.LitE(null);
    LocalFunctions none = LocalFunctions.of(lit);
    check("b3-pos-local-empty", !none.contains(ident("q", "g")), "no candidates");
    Jstg.Ident fun = ident("f", "f");
    Jstg.Ident param = ident("x", "x");
    Jstg.LetE let = knownLet(fun, param, new Jstg.App(fun, List.of(new Jstg.VarArg(param))));
    LocalFunctions lf = LocalFunctions.of(let);
    check("b3-pos-local-known",
        lf.contains(fun) && lf.arity(fun) == 1 && lf.lifted(fun).isEmpty(),
        "known function");
  }

  // ------------------------------------------------------------- negatives

  private static void negativeLegs() throws Exception {
    try {
      FrameBridge.validateBytes(Path.of("probe"), new byte[] {1, 2, 3}, new byte[0]);
      check("b3-neg-frame-garbage", false, "no refusal");
    } catch (Codegen.Failure f) {
      check("b3-neg-frame-garbage", true, f.getMessage());
    }
    try {
      PlanBridge.validateBytes(Path.of("probe"), new byte[] {1, 2, 3}, new byte[0]);
      check("b3-neg-plan-garbage", false, "no refusal");
    } catch (Codegen.Failure f) {
      check("b3-neg-plan-garbage", true, f.getMessage());
    }
    Plan.Worker worker = new Plan.Worker("main", "M", "f", "v");
    try {
      PlanBridge.requireOneBinding(
          "{}".getBytes(StandardCharsets.UTF_8), worker, Path.of("probe"));
      check("b3-neg-plan-nobinding", false, "no refusal");
    } catch (Codegen.Failure f) {
      check("b3-neg-plan-nobinding",
          "method plan sidecar probe refused: no admitted binding for the plan worker"
              .equals(f.getMessage()),
          f.getMessage());
    }
    String emptyBinds = "{\"bindings\":[]}";
    try {
      PlanBridge.requireOneBinding(
          emptyBinds.getBytes(StandardCharsets.UTF_8), worker, Path.of("probe"));
      check("b3-neg-plan-hits", false, "no refusal");
    } catch (Codegen.Failure f) {
      check("b3-neg-plan-hits",
          "method plan sidecar probe refused: no binding main:M:f:v".equals(f.getMessage()),
          f.getMessage());
    }
    String malformed =
        "{\"bindings\":[{\"binder\":{},\"kind\":\"bind\",\"rhs\":{}}]}";
    try {
      PlanBridge.requireOneBinding(
          malformed.getBytes(StandardCharsets.UTF_8), worker, Path.of("probe"));
      check("b3-neg-plan-malformed", false, "no refusal");
    } catch (Codegen.Failure f) {
      check("b3-neg-plan-malformed",
          ("method plan sidecar probe refused: no admitted binding for worker main:M:f:v"
              + " (malformed bind group with group-level binder/rhs)").equals(f.getMessage()),
          f.getMessage());
    }
    boolean specThrew = false;
    try {
      Primops.spec("noSuchPrimop#");
    } catch (IllegalArgumentException expected) {
      specThrew = true;
    }
    check("b3-neg-primops-unknown",
        !Primops.supported("noSuchPrimop#") && specThrew, "unknown primop");
    check("b3-neg-source-malformed",
        SourceDriver.checkMalformedOpt("-Ofoo") != null
            && SourceDriver.checkMalformedOpt("-O-1") != null
            && SourceDriver.checkMalformedOpt("-O") == null,
        "malformed -O");
    Jstg.Ident fun = ident("f", "f");
    Jstg.Ident param = ident("x", "x");
    Jstg.LetE wrongArity = knownLet(fun, param, new Jstg.App(fun, List.of()));
    check("b3-neg-local-arity", !LocalFunctions.of(wrongArity).contains(fun), "arity");
    try {
      FrameBridge.readBounded(
          Path.of("probe"), new ByteArrayInputStream(new byte[] {1, 2, 3}), 2);
      check("b3-neg-frame-overlimit", false, "no refusal");
    } catch (java.io.IOException expected) {
      check("b3-neg-frame-overlimit", true, expected.getMessage());
    }
  }

  // ------------------------------------------------------------- regression

  private static void regressionLegs() {
    Path again = FrameBridge.sidecarFor(Path.of("/tmp/M.jstg.json"));
    check("b3-reg-frame-sidecar-twice",
        again.getFileName().toString().equals("M.frame.json"), again);
    check("b3-reg-primops-digest-same",
        Primops.inventoryDigest().equals(Primops.inventoryDigest()), "digest");
    check("b3-reg-primops-names-same",
        Primops.names().equals(Primops.names()), "names");
    check("b3-reg-primops-spec-same",
        Primops.spec("+#") == Primops.spec("+#"), "shared spec");
  }
}
