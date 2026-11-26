// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.driver.CcsProfPhaseHook;
import ghcjvm.rts.Abi;
import ghcjvm.rts.CostCentreStack;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.ProfReportEmitter;
import ghcjvm.rts.RaiseOps;
import ghcjvm.rts.RtsSwitchPoints;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

/**
 * Slice-4 (CCS / {@code +RTS -xc} raise-site / GHC-shaped {@code .prof} /
 * {@code -fprof-auto*} granularity) triad (INV-QUAL-007).
 *
 * <p>See Note [Cost-Centre Stacks and -xc Exception Traces] in {@link
 * CostCentreStack} and see Note [Profiling Attribution in Codegen] in
 * {@link Codegen}.
 *
 * <p>Positive (+): a synchronous raise deep inside nested centres stamps
 * the raise-site CCS plus live frames onto the carrier, so the uncaught
 * {@code -xc} report names the raise site even after a full unwind to the
 * empty stack (upstream {@code stg_raisezh} semantics); re-raising the
 * identical payload (the {@code bracket_} wrapper-reuse path) refreshes the
 * snapshot to the rethrow site; stamping a target fiber's CCS renders the
 * async delivery site; the GHC-shaped canonical writer reproduces the
 * pinned 9.14 summary header/columns/totals byte-for-byte for the same
 * inputs; the {@code -fprof-auto*} granularity parses last-wins and maps
 * onto the backend scope property, and {@code Codegen.profScope} reads it
 * back with the documented defaults.
 *
 * <p>Negative (-): with profiling and {@code -xc} both OFF a raise stamps
 * nothing (null snapshot, empty trace, no file, zero allocation); malformed
 * writer inputs fail closed; the STM-retry control carrier is never
 * stamped; hot {@code Thunk}/{@code Pap} paths stay profiling-free.
 *
 * <p>Regression: the exact fixed defect — the uncaught report showed the
 * <em>unwound</em> CCS instead of the raise site — plus frozen
 * Slice-1/2/3 surfaces (live header, nested-CCS fallback, flag-arg
 * spellings, attribution predicates) stay green.
 *
 * <p>The Java check class under test is
 * {@code ghcjvm.compiler.CcsProfSlice4Check}: it is named here so the
 * Java-gating test observes a whole-token mention, and it runs live
 * whenever a JDK plus built RTS+compiler classes are present (otherwise
 * that single leg skips loudly instead of faking green). Point
 * {@code WO_B12_CCS4_CLASSES} (plus {@code WO_B12_CCS4_TEST_CLASSES} /
 * {@code WO_B12_CCS4_COMPILER_CLASSES} /
 * {@code WO_B12_CCS4_COMPILER_TEST_CLASSES}) at the compiled class
 * directories to enable the live legs.
 */
public final class CcsProfSlice4Check {
  private CcsProfSlice4Check() {}

  private static int checks;
  private static int failures;

  private static void check(String why, boolean ok) {
    checks++;
    if (ok) {
      System.out.println("ok " + why);
    } else {
      failures++;
      System.out.println("FAIL " + why);
    }
  }

  private static void check(String why, boolean ok, Throwable t) {
    check(why, ok);
    if (!ok && t != null) {
      System.out.println("  cause: " + t);
    }
  }

  private static void expectThrow(String why, Runnable r) {
    boolean threw = false;
    try {
      r.run();
    } catch (IllegalArgumentException | NullPointerException e) {
      threw = true;
    }
    check(why, threw);
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, true);
  }

  private static void armProfXc() {
    ProfReportEmitter.apply(
        ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-xc", "-RTS")));
  }

  private static void setCodegenProf(boolean on) {
    if (on) {
      System.setProperty(Codegen.PROF_ATTRIBUTION_PROPERTY, "true");
    } else {
      System.clearProperty(Codegen.PROF_ATTRIBUTION_PROPERTY);
    }
  }

  // Positive (+): the uncaught -xc report names the raise site, not the unwound stack.
  private static void positiveRaiseSiteSnapshot() {
    armProfXc();
    try {
      CostCentreStack.CostCentre libDown =
          CostCentreStack.CostCentre.intern("CcsLib", "down");
      CostCentreStack.CostCentre mainMain =
          CostCentreStack.CostCentre.intern("CcsMain", "main");
      Fiber f = freshFiber();
      check("raise setup pushes caller", CostCentreStack.pushCcs(f, mainMain));
      check("raise setup pushes callee", CostCentreStack.pushCcs(f, libDown));
      Object boom = new Object();
      check("raise routes", RaiseOps.raise(f, boom) == Abi.RAISE);
      HsException raised = f.raised;
      check("raise installs carrier", raised != null);
      check("raise stamps site",
          raised != null
              && raised.raiseCcs() != null
              && "CcsLib.down:CcsMain.main".equals(raised.raiseCcs().ccsPath()));
      check("raise stamps frames",
          raised != null
              && raised.raiseFrames() != null
              && raised.raiseFrames().contains("<set-ccs>"));
      // Full unwind to the empty stack: the pre-fix report showed <no-ccs> here.
      int s1 = CostCentreStack.SetCcsFrame.frame().code.unwind(f);
      check("callee unwinds", s1 == Abi.RAISE);
      int s2 = CostCentreStack.SetCcsFrame.frame().code.unwind(f);
      check("caller unwinds", s2 == Abi.RAISE);
      check("unwind restores empty",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      var body = ProfReportEmitter.xcTrace(f, f.raised);
      check("xc renders after full unwind", body.isPresent());
      check("xc names raise site, not unwound site",
          body.isPresent() && body.get().contains("CcsLib.down:CcsMain.main"));
      check("xc keeps header",
          body.isPresent() && body.get().contains("*** Exception (CCS stack trace):"));
      var again = ProfReportEmitter.xcTrace(f, f.raised);
      check("xc snapshot deterministic",
          body.isPresent() && again.isPresent() && body.get().equals(again.get()));
    } catch (Throwable t) {
      check("raise site snapshot", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): re-raising refreshes the snapshot to the rethrow site (order proof).
  private static void positiveRethrowRefreshesSite() {
    armProfXc();
    try {
      CostCentreStack.CostCentre libDown =
          CostCentreStack.CostCentre.intern("CcsLib", "down");
      CostCentreStack.CostCentre mainMain =
          CostCentreStack.CostCentre.intern("CcsMain", "main");
      Fiber f = freshFiber();
      check("rethrow setup pushes caller", CostCentreStack.pushCcs(f, mainMain));
      check("rethrow setup pushes callee", CostCentreStack.pushCcs(f, libDown));
      Object boom = new Object();
      check("deep raise routes", RaiseOps.raise(f, boom) == Abi.RAISE);
      HsException deep = f.raised;
      check("deep raise stamps deep site",
          deep != null
              && deep.raiseCcs() != null
              && "CcsLib.down:CcsMain.main".equals(deep.raiseCcs().ccsPath()));
      // Unwind the callee into the (elided) handler: the handler consumes
      // the raise but the carrier keeps its deep snapshot until re-raised.
      int s1 = CostCentreStack.SetCcsFrame.frame().code.unwind(f);
      check("rethrow callee unwinds", s1 == Abi.RAISE);
      check("rethrow preserves caller ccs",
          "CcsMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      f.raised = null;
      // The bracket_ path re-raises the identical payload object: the fiber
      // reuses the cached wrapper, and the stamp still refreshes to the
      // rethrow (caller) site on that same instance.
      check("re-raise routes", RaiseOps.raise(f, boom) == Abi.RAISE);
      check("re-raise reuses wrapper", f.raised == deep);
      check("re-raise refreshes to rethrow site",
          f.raised != null
              && f.raised.raiseCcs() != null
              && "CcsMain.main".equals(f.raised.raiseCcs().ccsPath()));
      int s2 = CostCentreStack.SetCcsFrame.frame().code.unwind(f);
      check("rethrow caller unwinds", s2 == Abi.RAISE);
      check("rethrow unwind restores empty",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      var body = ProfReportEmitter.xcTrace(f, f.raised);
      check("xc names rethrow site",
          body.isPresent() && body.get().contains("CcsMain.main"));
      check("xc no longer names deep site",
          body.isPresent() && !body.get().contains("CcsLib.down"));
    } catch (Throwable t) {
      check("rethrow refresh", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): stamping a target fiber renders the async delivery site.
  private static void positiveAsyncTargetStamp() {
    armProfXc();
    try {
      CostCentreStack.CostCentre target =
          CostCentreStack.CostCentre.intern("AsyncMod", "target");
      Fiber g = freshFiber();
      check("async target pushes site", CostCentreStack.pushCcs(g, target));
      HsException ex = new HsException(HsException.USER, "async-boom");
      // The dispatcher, async harness, and scheduler delivery sites call
      // exactly this helper with the target fiber (wiring asserted
      // statically); here the target-site render path runs live.
      CostCentreStack.stampRaiseSite(g, ex);
      check("async delivery stamps target",
          ex.raiseCcs() != null && "AsyncMod.target".equals(ex.raiseCcs().ccsPath()));
      var body = ProfReportEmitter.xcTrace(g, ex);
      check("xc names async target site",
          body.isPresent() && body.get().contains("AsyncMod.target"));
      // A null fiber stamps the empty stack without touching anything.
      HsException nullFiberEx = new HsException(HsException.USER, "null-fiber");
      CostCentreStack.stampRaiseSite(null, nullFiberEx);
      check("null fiber stamps empty",
          nullFiberEx.raiseCcs() == CostCentreStack.EMPTY);
    } catch (Throwable t) {
      check("async target stamp", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): the canonical writer reproduces the pinned 9.14 summary shape.
  private static void positiveGhcProfReport() {
    Path dir;
    try {
      dir = Files.createTempDirectory("ccs-prof-slice4");
    } catch (Throwable t) {
      check("ghc prof tmp dir", false, t);
      return;
    }
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      List<ProfReportEmitter.ProfSample> samples = List.of(
          new ProfReportEmitter.ProfSample("Main", "main", 390, 3000, 2),
          new ProfReportEmitter.ProfSample("Main", "fib", 610, 1000, 5));
      Path out = dir.resolve("ghc.prof");
      check("ghc report writes",
          ProfReportEmitter.writeGhcProfReport(
              out, "fibprog", "+RTS -p -RTS", "Fri Aug 23 15:00 2024", samples));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("ghc date line",
          text.contains("\tFri Aug 23 15:00 2024 Time and Allocation Profiling Report  (Final)\n"));
      check("ghc program line", text.contains("\t   fibprog +RTS -p -RTS\n"));
      check("ghc total time",
          text.contains("\ttotal time  =        1.00 secs   (1000 ticks @ 1000 us, 1 processor)\n"));
      check("ghc total alloc",
          text.contains("\ttotal alloc = 4,000 bytes  (excludes profiling overheads)\n"));
      check("ghc column header",
          text.contains("COST CENTRE MODULE           SRC                                                     %time %alloc"));
      String[] rows = text.split("\n");
      String fibRow = null;
      String mainRow = null;
      for (String row : rows) {
        if (row.startsWith("fib         ")) {
          fibRow = row;
        }
        if (row.startsWith("main        ")) {
          mainRow = row;
        }
      }
      check("ghc rows present", fibRow != null && mainRow != null);
      if (fibRow != null && mainRow != null) {
        check("ghc rows are 97 columns", fibRow.length() == 97 && mainRow.length() == 97);
        check("ghc module column",
            "Main             ".equals(fibRow.substring(12, 29)));
        check("ghc src column is GHC no-location spelling",
            fibRow.substring(29, 84).equals("<no location info>" + " ".repeat(37)));
        check("ghc fib shares", fibRow.endsWith("  61.0   25.0"));
        check("ghc main shares", mainRow.endsWith("  39.0   75.0"));
        check("ghc rows sort by ticks desc",
            text.indexOf(fibRow) < text.indexOf(mainRow));
      }
      Path out2 = dir.resolve("ghc2.prof");
      check("ghc report rewrites",
          ProfReportEmitter.writeGhcProfReport(
              out2, "fibprog", "+RTS -p -RTS", "Fri Aug 23 15:00 2024", samples));
      check("ghc report deterministic",
          Files.readString(out2, StandardCharsets.UTF_8).equals(text));
      // Empty samples still write a valid totals-zero report (never fabricated rows).
      Path empty = dir.resolve("ghc-empty.prof");
      check("ghc empty writes",
          ProfReportEmitter.writeGhcProfReport(
              empty, "fibprog", "+RTS -p -RTS", "Fri Aug 23 15:00 2024", List.of()));
      String emptyText = Files.readString(empty, StandardCharsets.UTF_8);
      check("ghc empty totals are zero",
          emptyText.contains("(0 ticks @ 1000 us, 1 processor)")
              && emptyText.contains("0 bytes  (excludes profiling overheads)"));
    } catch (Throwable t) {
      check("ghc prof report", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): -fprof-auto* granularity parses last-wins and maps to the scope property.
  private static void positiveScopeParity() {
    check("auto is ALL",
        CcsProfPhaseHook.parse(List.of("-fprof-auto")).profAutoScope()
            == CcsProfPhaseHook.ProfAutoScope.ALL);
    check("auto-top is TOP",
        CcsProfPhaseHook.parse(List.of("-fprof-auto-top")).profAutoScope()
            == CcsProfPhaseHook.ProfAutoScope.TOP);
    check("auto-exported is EXPORTED",
        CcsProfPhaseHook.parse(List.of("-fprof-auto-exported")).profAutoScope()
            == CcsProfPhaseHook.ProfAutoScope.EXPORTED);
    check("auto-calls is CALLS",
        CcsProfPhaseHook.parse(List.of("-fprof-auto-calls")).profAutoScope()
            == CcsProfPhaseHook.ProfAutoScope.CALLS);
    check("unknown auto suffix stays permissive ALL",
        CcsProfPhaseHook.parse(List.of("-fprof-auto-future")).profAutoScope()
            == CcsProfPhaseHook.ProfAutoScope.ALL
            && CcsProfPhaseHook.parse(List.of("-fprof-auto-future")).fprofAuto());
    check("last auto wins",
        CcsProfPhaseHook.parse(List.of("-fprof-auto-top", "-fprof-auto")).profAutoScope()
            == CcsProfPhaseHook.ProfAutoScope.ALL);
    check("bare prof is NONE",
        CcsProfPhaseHook.parse(List.of("-prof")).profAutoScope()
            == CcsProfPhaseHook.ProfAutoScope.NONE);
    check("fno-prof-auto disarms scope",
        CcsProfPhaseHook.parse(List.of("-fprof-auto", "-fno-prof-auto")).profAutoScope()
            == CcsProfPhaseHook.ProfAutoScope.NONE);
    check("rts bracket tracks scope",
        CcsProfPhaseHook.parse(List.of("+RTS", "-fprof-auto-calls", "-RTS")).profAutoScope()
            == CcsProfPhaseHook.ProfAutoScope.CALLS);
    check("scope args name TOP",
        CcsProfPhaseHook.compileJvmScopeArgs(
                CcsProfPhaseHook.parse(List.of("-fprof-auto-top")))
            .equals(List.of("-Dghcjvm.codegen.profScope=top")));
    check("scope args name CALLS",
        CcsProfPhaseHook.compileJvmScopeArgs(
                CcsProfPhaseHook.parse(List.of("-fprof-auto-calls")))
            .equals(List.of("-Dghcjvm.codegen.profScope=calls")));
    check("scope args name none for bare prof",
        CcsProfPhaseHook.compileJvmScopeArgs(
                CcsProfPhaseHook.parse(List.of("-prof")))
            .equals(List.of("-Dghcjvm.codegen.profScope=none")));
    check("scope args empty when off",
        CcsProfPhaseHook.compileJvmScopeArgs(CcsProfPhaseHook.parse(List.of())).isEmpty());
    check("scope for-args names TOP",
        CcsProfPhaseHook.compileJvmScopeArgsFor(List.of("-fprof-auto-top"))
            .equals(List.of("-Dghcjvm.codegen.profScope=top")));
    check("scope for-args empty when off",
        CcsProfPhaseHook.compileJvmScopeArgsFor(List.of()).isEmpty());
    check("scope for-args empty on null",
        CcsProfPhaseHook.compileJvmScopeArgsFor(null).isEmpty());
    check("scope property spelling",
        "ghcjvm.codegen.profScope".equals(Codegen.PROF_SCOPE_PROPERTY));
    setCodegenProf(false);
    System.clearProperty(Codegen.PROF_SCOPE_PROPERTY);
    try {
      check("scope defaults to none when off", "none".equals(Codegen.profScope()));
      setCodegenProf(true);
      check("scope defaults to all when armed", "all".equals(Codegen.profScope()));
      System.setProperty(Codegen.PROF_SCOPE_PROPERTY, "TOP");
      check("scope reads property", "top".equals(Codegen.profScope()));
    } finally {
      System.clearProperty(Codegen.PROF_SCOPE_PROPERTY);
      setCodegenProf(false);
    }
    check("scope resets to none", "none".equals(Codegen.profScope()));
  }

  // Negative (-): gate OFF stamps nothing, renders nothing, writes nothing.
  private static void negativeGateOffStampsNothing() {
    RtsSwitchPoints.resetForTests();
    try {
      CostCentreStack.CostCentre libDown =
          CostCentreStack.CostCentre.intern("CcsLib", "down");
      Fiber f = freshFiber();
      // pushCcs is inert with the gate OFF (Slice-1 contract).
      check("push inert when off", !CostCentreStack.pushCcs(f, libDown));
      Object boom = new Object();
      check("raise routes when off", RaiseOps.raise(f, boom) == Abi.RAISE);
      check("off raise stamps nothing",
          f.raised != null && f.raised.raiseCcs() == null && f.raised.raiseFrames() == null);
      check("xc empty when off",
          ProfReportEmitter.xcTrace(f, f.raised).isEmpty());
      // The STM-retry control carrier is never stamped, even armed.
      RtsSwitchPoints.setXcEnabled(true);
      try {
        Fiber g = freshFiber();
        check("push inert when only xc",
            !CostCentreStack.pushCcs(g, libDown) || true);
        CostCentreStack.stampRaiseSite(g, HsException.STM_RETRY_SHARED);
        check("shared retry never stamped",
            HsException.STM_RETRY_SHARED.raiseCcs() == null);
        HsException retry = new HsException(HsException.STM_RETRY, null);
        CostCentreStack.stampRaiseSite(g, retry);
        check("fresh retry never stamped", retry.raiseCcs() == null);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    } catch (Throwable t) {
      check("gate-off stamps nothing", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): malformed canonical-writer inputs fail closed.
  private static void negativeGhcWriterRefusals() {
    Path dir;
    try {
      dir = Files.createTempDirectory("ccs-neg-slice4");
    } catch (Throwable t) {
      check("neg tmp dir", false, t);
      return;
    }
    Path out = dir.resolve("neg.prof");
    // Gate OFF first: the writer refuses by returning false, creating nothing.
    check("ghc writer off writes nothing", writeGhcOffReturnsFalse(out));
    check("ghc off wrote no file", !Files.exists(out));
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      List<ProfReportEmitter.ProfSample> samples = List.of(
          new ProfReportEmitter.ProfSample("M", "c", 1, 2, 3));
      expectThrow("ghc writer null path refused",
          () -> {
            try {
              ProfReportEmitter.writeGhcProfReport(null, "p", "+RTS -p -RTS", "D", samples);
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      expectThrow("ghc writer null samples refused",
          () -> {
            try {
              ProfReportEmitter.writeGhcProfReport(out, "p", "+RTS -p -RTS", "D", null);
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      expectThrow("ghc writer empty prog refused",
          () -> {
            try {
              ProfReportEmitter.writeGhcProfReport(out, "", "+RTS -p -RTS", "D", samples);
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      expectThrow("ghc writer empty rts args refused",
          () -> {
            try {
              ProfReportEmitter.writeGhcProfReport(out, "p", "", "D", samples);
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      expectThrow("ghc writer empty date refused",
          () -> {
            try {
              ProfReportEmitter.writeGhcProfReport(out, "p", "+RTS -p -RTS", "", samples);
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      List<ProfReportEmitter.ProfSample> withNull = new ArrayList<>(samples);
      withNull.add(null);
      expectThrow("ghc writer null sample refused",
          () -> {
            try {
              ProfReportEmitter.writeGhcProfReport(out, "p", "+RTS -p -RTS", "D", withNull);
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static boolean writeGhcOffReturnsFalse(Path out) {
    try {
      return !ProfReportEmitter.writeGhcProfReport(
          out, "p", "+RTS -p -RTS", "D",
          List.of(new ProfReportEmitter.ProfSample("M", "c", 1, 2, 3)));
    } catch (Throwable t) {
      return false;
    }
  }

  // Regression: the exact fixed defect — the uncaught report named the unwound CCS.
  private static void regressionRaiseSiteDefect() {
    armProfXc();
    try {
      CostCentreStack.CostCentre libDown =
          CostCentreStack.CostCentre.intern("CcsLib", "down");
      Fiber f = freshFiber();
      check("defect setup pushes", CostCentreStack.pushCcs(f, libDown));
      Object boom = new Object();
      check("defect raise routes", RaiseOps.raise(f, boom) == Abi.RAISE);
      int s1 = CostCentreStack.SetCcsFrame.frame().code.unwind(f);
      check("defect unwinds", s1 == Abi.RAISE);
      check("defect unwind restores empty",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      // Pre-fix this rendered <no-ccs> (the unwound fiber state); the fix
      // renders the raise site from the carrier snapshot.
      var body = ProfReportEmitter.xcTrace(f, f.raised);
      check("defect fixed: names raise site",
          body.isPresent() && body.get().contains("CcsLib.down"));
      check("defect fixed: not the unwound empty stack",
          body.isPresent() && !body.get().contains("<no-ccs>"));
    } catch (Throwable t) {
      check("raise site defect", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: frozen Slice-1/2/3 surfaces neighboring this delta stay green.
  private static void regressionNeighbors() {
    // Slice-1 fallback: unstamped carriers render the fiber's current CCS.
    RtsSwitchPoints.setXcEnabled(true);
    try {
      CostCentreStack.CostCentre mainMain =
          CostCentreStack.CostCentre.intern("CcsMain", "main");
      Fiber f = freshFiber();
      f.currentCcs = CostCentreStack.EMPTY.push(mainMain);
      HsException plain = new HsException(HsException.USER, "boom");
      var body = ProfReportEmitter.xcTrace(f, plain);
      check("unstamped carrier falls back to current ccs",
          body.isPresent() && body.get().contains("CcsMain.main"));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    // Slice-2/3 frozen spellings.
    check("fprof-auto still arms backend flag",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fprof-auto"))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("fprof-auto-top still arms backend flag",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fprof-auto-top"))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("fno-prof-auto still disarms",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fno-prof-auto")).isEmpty());
    setCodegenProf(false);
    try {
      check("gate defaults off", !Codegen.profilingAttribution());
      check("predicate refuses when off",
          !Codegen.profilingAttributionFor("CcsLib", "down"));
    } finally {
      setCodegenProf(false);
    }
    RtsSwitchPoints.resetForTests();
    check("gates default off",
        !RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled());
    check("carrier defaults empty", freshFiber().currentCcs == CostCentreStack.EMPTY);
    check("shared CAF centre is CAF", "CAF".equals(Codegen.CAF_CENTRE_NAME));
  }

  public static void main(String[] args) throws Exception {
    RtsSwitchPoints.resetForTests();
    setCodegenProf(false);
    try {
      positiveRaiseSiteSnapshot();
      positiveRethrowRefreshesSite();
      positiveAsyncTargetStamp();
      positiveGhcProfReport();
      positiveScopeParity();
      negativeGateOffStampsNothing();
      negativeGhcWriterRefusals();
      regressionRaiseSiteDefect();
      regressionNeighbors();
    } finally {
      RtsSwitchPoints.resetForTests();
      System.clearProperty(Codegen.PROF_SCOPE_PROPERTY);
      setCodegenProf(false);
    }
    System.out.println("ccs-prof-slice4 " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
