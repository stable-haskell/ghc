// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Optional;

/**
 * Focused discriminators for the {@link CcsPhaseHookAdapter} frontend wire.
 *
 * <ul>
 *   <li>regression / byte-identity: the default (non-{@code -prof}) path
 *       maps to empty runtime/compile argv and injects no frontend flags,
 *       so compilation stays byte-identical at zero overhead.</li>
 *   <li>positive: {@code -prof} arms {@code .prof} attribution, {@code
 *       -fprof-auto*} arms codegen metadata plus its scope, {@code -xc}
 *       arms exception traces, and {@code -po} routes the report path.</li>
 *   <li>negative: invalid spellings (unknown {@code -p...}, empty or
 *       missing {@code -po}, unterminated {@code +RTS}) and conflicting
 *       combinations ({@code -po} with profiling never armed) fail closed
 *       loudly, and the {@code beforeFrontend} gate refuses them.</li>
 * </ul>
 *
 * <p>Run: {@code timeout 120 java -cp <rts>:<compiler>:<compiler-test>
 * ghcjvm.compiler.driver.CcsFrontendWireCheck}. Every leg is bounded; any
 * hang fails via the outer timeout.
 */
public final class CcsFrontendWireCheck {
  private CcsFrontendWireCheck() {}

  private static int checks;
  private static int failures;

  public static void main(String[] args) {
    // Regression (-off): the default path arms nothing.
    offMapsToNothing();
    offInjectsNoFrontendFlags();
    disabledAdapterPassesGate();
    // Positive (+): each standard spelling arms its seam.
    profArmsProfReport();
    fprofAutoArmsCodegenWithScope();
    xcSpellingsArmTraces();
    poRoutesReportPath();
    fromRequestWires();
    invalidSpellingsThrow();
    conflictingPoWithoutProfThrows();
    gateRefusesInvalidAndPassesValid();
    chainedAdapterKeepsOrder();
    System.out.println("CcsFrontendWireCheck: " + checks + "/" + checks + " legs green");
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }

  private static void check(String why, boolean ok) {
    checks++;
    if (ok) {
      System.out.println("ok " + why);
    } else {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  private static void expectThrow(String why, List<String> argv) {
    boolean threw = false;
    try {
      CcsPhaseHookAdapter.parse(argv);
    } catch (IllegalArgumentException e) {
      threw = true;
    }
    check(why, threw);
  }

  private static SourceDriver.Request req(List<String> extra) {
    Path dir = Path.of(System.getProperty("java.io.tmpdir")).toAbsolutePath();
    return new SourceDriver.Request(
        "Hello.hs", dir, dir.resolve("out.jar"), "-O1",
        Duration.ofSeconds(60), false, false, false, false, false, extra);
  }

  private static void offMapsToNothing() {
    var opts = CcsPhaseHookAdapter.parse(List.of("-O2"));
    check("off parses cold", !opts.prof() && !opts.xc() && !opts.fprofAuto()
        && opts.profAutoScope() == CcsPhaseHookAdapter.ProfAutoScope.NONE
        && opts.profOutput() == null);
    check("off runtime empty", CcsPhaseHookAdapter.runtimeJvmArgs(opts).isEmpty());
    check("off compile empty", CcsPhaseHookAdapter.compileJvmArgs(opts).isEmpty());
    check("off scope empty", CcsPhaseHookAdapter.compileJvmScopeArgs(opts).isEmpty());
  }

  private static void offInjectsNoFrontendFlags() {
    var cold = CcsPhaseHookAdapter.disabled();
    var hot = CcsPhaseHookAdapter.of(
        CcsPhaseHookAdapter.parse(List.of("-prof", "+RTS", "-xc", "-RTS")));
    check("cold injects nothing", cold.extraFrontendArgs().isEmpty());
    check("hot injects nothing", hot.extraFrontendArgs().isEmpty());
  }

  private static void disabledAdapterPassesGate() {
    var hook = CcsPhaseHookAdapter.disabled();
    Optional<DriverPhaseHooks.HookRefusal> verdict =
        hook.beforeFrontend(new DriverPhaseHooks.FrontendStageContext(req(List.of("-O2"))));
    check("disabled gate passes", verdict.isEmpty());
    check("disabled arms nothing",
        hook.runtimeJvmArgs().isEmpty() && hook.compileJvmArgs().isEmpty());
  }

  private static void profArmsProfReport() {
    var opts = CcsPhaseHookAdapter.parse(List.of("-prof"));
    check("prof parses", opts.prof() && !opts.xc());
    check("prof maps to runtime",
        CcsPhaseHookAdapter.runtimeJvmArgs(opts).equals(List.of("-Dghcjvm.rts.prof=true")));
    check("prof arms compile",
        CcsPhaseHookAdapter.compileJvmArgs(opts).equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("prof scope none",
        CcsPhaseHookAdapter.compileJvmScopeArgs(opts)
            .equals(List.of("-Dghcjvm.codegen.profScope=none")));
    var rts = CcsPhaseHookAdapter.parse(List.of("+RTS", "-p", "-RTS"));
    check("rts -p parses", rts.prof() && !rts.xc());
  }

  private static void fprofAutoArmsCodegenWithScope() {
    var opts = CcsPhaseHookAdapter.parse(List.of("-fprof-auto-top"));
    check("fprof-auto parses", opts.fprofAuto()
        && opts.profAutoScope() == CcsPhaseHookAdapter.ProfAutoScope.TOP);
    check("fprof-auto arms compile",
        CcsPhaseHookAdapter.compileJvmArgs(opts).equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("fprof-auto scope top",
        CcsPhaseHookAdapter.compileJvmScopeArgs(opts)
            .equals(List.of("-Dghcjvm.codegen.profScope=top")));
    var exported = CcsPhaseHookAdapter.parse(List.of("-fprof-auto-exported"));
    check("exported scope",
        exported.profAutoScope() == CcsPhaseHookAdapter.ProfAutoScope.EXPORTED);
    var calls = CcsPhaseHookAdapter.parse(List.of("-fprof-auto-calls"));
    check("calls scope", calls.profAutoScope() == CcsPhaseHookAdapter.ProfAutoScope.CALLS);
    var disarmed = CcsPhaseHookAdapter.parse(List.of("-prof", "-fno-prof"));
    check("fno-prof disarms last-wins", !disarmed.prof() && !disarmed.fprofAuto());
    var rearmed = CcsPhaseHookAdapter.parse(List.of("-fno-prof", "-prof"));
    check("prof re-arms last-wins", rearmed.prof());
  }

  private static void xcSpellingsArmTraces() {
    var bare = CcsPhaseHookAdapter.parse(List.of("-xc"));
    check("bare -xc parses", bare.xc() && !bare.prof());
    var alias = CcsPhaseHookAdapter.parse(List.of("-px"));
    check("-px parses", alias.xc() && !alias.prof());
    var rts = CcsPhaseHookAdapter.parse(List.of("+RTS", "-xc", "-RTS"));
    check("rts -xc parses", rts.xc() && !rts.prof());
    check("xc maps to runtime",
        CcsPhaseHookAdapter.runtimeJvmArgs(bare).equals(List.of("-Dghcjvm.rts.xc=true")));
    var both = CcsPhaseHookAdapter.parse(List.of("-prof", "-xc"));
    check("both map to both",
        CcsPhaseHookAdapter.runtimeJvmArgs(both)
            .equals(List.of("-Dghcjvm.rts.prof=true", "-Dghcjvm.rts.xc=true")));
    var dashLed = CcsPhaseHookAdapter.parse(List.of("-package", "-xc", "-prof"));
    check("dash-led value skipped", dashLed.prof() && !dashLed.xc());
  }

  private static void poRoutesReportPath() {
    var opts = CcsPhaseHookAdapter.parse(List.of("-prof", "-po", "custom.prof"));
    check("po parses", opts.prof() && "custom.prof".equals(opts.profOutput()));
    check("po maps to runtime",
        CcsPhaseHookAdapter.runtimeJvmArgs(opts).equals(List.of(
            "-Dghcjvm.rts.prof=true", "-Dghcjvm.rts.profOutput=custom.prof")));
    var glued = CcsPhaseHookAdapter.parse(List.of("-prof", "-pocustom.prof"));
    check("glued po parses", "custom.prof".equals(glued.profOutput()));
    var rts = CcsPhaseHookAdapter.parse(List.of("+RTS", "-p", "-po", "custom.prof", "-RTS"));
    check("rts po parses", rts.prof() && "custom.prof".equals(rts.profOutput()));
  }

  private static void fromRequestWires() {
    var hook = CcsPhaseHookAdapter.fromRequest(req(List.of("-prof", "-fprof-auto-top")));
    check("fromRequest arms", hook.profilingArmed() && !hook.xcArmed());
    check("fromRequest scope",
        hook.compileJvmScopeArgs().equals(List.of("-Dghcjvm.codegen.profScope=top")));
  }

  private static void invalidSpellingsThrow() {
    expectThrow("bare -p refused", List.of("-p"));
    expectThrow("unknown -pzzt refused", List.of("-pzzt"));
    expectThrow("bare -po refused", List.of("-po"));
    expectThrow("empty -po refused", List.of("-prof", "-po", ""));
    expectThrow("missing rts -po refused", List.of("+RTS", "-p", "-po", "-RTS"));
    expectThrow("unterminated +RTS refused", List.of("+RTS", "-p"));
    expectThrow("bad rts -p refused", List.of("+RTS", "-pzzt", "-RTS"));
    expectThrow("null refused", null);
  }

  private static void conflictingPoWithoutProfThrows() {
    expectThrow("bare -po without -prof refused", List.of("-po", "custom.prof"));
    expectThrow("glued -po without -prof refused", List.of("-pocustom.prof"));
    expectThrow("rts -po without -p refused", List.of("+RTS", "-po", "custom.prof", "-RTS"));
    expectThrow("orphaned -po refused", List.of("-prof", "-po", "custom.prof", "-fno-prof"));
  }

  private static void gateRefusesInvalidAndPassesValid() {
    var hook = CcsPhaseHookAdapter.disabled();
    Optional<DriverPhaseHooks.HookRefusal> bad =
        hook.beforeFrontend(new DriverPhaseHooks.FrontendStageContext(
            req(List.of("+RTS", "-pzzt", "-RTS"))));
    check("gate refuses invalid flags", bad.isPresent());
    check("refusal names stage", bad.isPresent() && bad.get().stage().equals("beforeFrontend"));
    Optional<DriverPhaseHooks.HookRefusal> conflict =
        hook.beforeFrontend(new DriverPhaseHooks.FrontendStageContext(
            req(List.of("-po", "custom.prof"))));
    check("gate refuses conflicting flags", conflict.isPresent());
    Optional<DriverPhaseHooks.HookRefusal> good =
        hook.beforeFrontend(new DriverPhaseHooks.FrontendStageContext(
            req(List.of("-prof", "-fprof-auto-top", "+RTS", "-xc", "-RTS"))));
    check("gate passes valid flags", good.isEmpty());
  }

  private static void chainedAdapterKeepsOrder() {
    var profiling = CcsPhaseHookAdapter.fromRequest(req(List.of("-prof")));
    DriverPhaseHooks chained = DriverPhaseHooks.chain(profiling, DriverPhaseHooks.NOOP);
    Optional<DriverPhaseHooks.HookRefusal> good =
        chained.beforeFrontend(new DriverPhaseHooks.FrontendStageContext(req(List.of("-prof"))));
    check("chained gate passes", good.isEmpty());
    check("chained injects nothing", chained.extraFrontendArgs().isEmpty());
  }
}
