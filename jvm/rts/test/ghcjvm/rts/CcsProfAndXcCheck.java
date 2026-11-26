// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Comparator;
import java.util.List;

/**
 * Slice-1 CCS / {@code -xc} / {@code .prof} triad (INV-QUAL-007).
 *
 * <p>See Note [Cost-Centre Stacks and -xc Exception Traces] in
 * {@link CostCentreStack}.
 *
 * <p>Positive (+): nested CCS push/append/attribution, {@code SetCcsFrame}
 * restore on normal return, thunk-entry CCS restoration (INV-STACK-002),
 * deterministic {@code -xc} trace output, and valid sorted {@code .prof}
 * emission with exact totals.
 *
 * <p>Negative (-): profiling OFF leaves hot paths untouched and emits no
 * {@code .prof}; null/invalid/corrupt CCS inputs fail closed cleanly.
 *
 * <p>Regression: existing raise/thunk/fiber behavior stays green
 * ({@link RaiseOps}, {@link ThunkUpdate}, {@link ProfileFrame} balance,
 * default gates OFF).
 */
public final class CcsProfAndXcCheck {
  private CcsProfAndXcCheck() {}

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

  private static Fiber fiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, true);
  }

  private static final CostCentreStack.CostCentre CC_MAIN_FOO =
      CostCentreStack.CostCentre.intern("Main", "foo");
  private static final CostCentreStack.CostCentre CC_MAIN_BAR =
      CostCentreStack.CostCentre.intern("Main", "bar");

  // Positive (+): interning, nesting, append, attribution.
  private static void positiveCcsAlgebra() {
    check("intern is flyweight",
        CostCentreStack.CostCentre.intern("Main", "foo") == CC_MAIN_FOO);
    check("idle centre named", "GHC.IDLE".equals(CostCentreStack.CostCentre.IDLE.display()));
    check("empty path", "<no-ccs>".equals(CostCentreStack.EMPTY.ccsPath()));
    CostCentreStack nested = CostCentreStack.EMPTY.push(CC_MAIN_FOO).push(CC_MAIN_BAR);
    check("nested depth", nested.depth() == 2);
    check("nested head", nested.head() == CC_MAIN_BAR);
    check("nested path", "Main.bar:Main.foo".equals(nested.ccsPath()));
    check("contains inner", nested.contains(CC_MAIN_FOO));
    check("contains head", nested.contains(CC_MAIN_BAR));
    CostCentreStack base = CostCentreStack.EMPTY.push(CC_MAIN_FOO);
    CostCentreStack top = CostCentreStack.EMPTY.push(CC_MAIN_BAR);
    CostCentreStack joined = base.append(top);
    check("append depth", joined.depth() == 2);
    check("append path", "Main.bar:Main.foo".equals(joined.ccsPath()));
    check("append null keeps base", base.append(null) == base);
    check("append empty keeps base", base.append(CostCentreStack.EMPTY) == base);
    check("push null keeps stack", base.push(null) == base);
  }

  // Positive (+): SetCcsFrame restores the carrier on normal return.
  private static void positiveSetCcsReturn() {
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      Fiber f = fiber();
      CostCentreStack outer = CostCentreStack.EMPTY.push(CC_MAIN_FOO);
      CostCentreStack inner = outer.push(CC_MAIN_BAR);
      f.currentCcs = outer;
      check("frame pushes", CostCentreStack.SetCcsFrame.push(f, outer));
      f.currentCcs = inner;
      int st = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("return status", st == Abi.RETURN);
      check("return restores enclosing", f.currentCcs == outer);
      check("return balances stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): SetCcsFrame restores the carrier on unwind (INV-STACK-002).
  private static void positiveSetCcsUnwind() {
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      Fiber f = fiber();
      CostCentreStack outer = CostCentreStack.EMPTY.push(CC_MAIN_FOO);
      CostCentreStack inner = outer.push(CC_MAIN_BAR);
      f.currentCcs = outer;
      check("unwind frame pushes", CostCentreStack.SetCcsFrame.push(f, outer));
      f.currentCcs = inner;
      int st = CostCentreStack.SetCcsFrame.frame().code.unwind(f);
      check("unwind status", st == Abi.RAISE);
      check("unwind restores enclosing", f.currentCcs == outer);
      check("unwind balances stack", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): thunk-entry restoration installs the saved CCS.
  private static void positiveThunkEntry() {
    ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-RTS")));
    try {
      check("parse arms profiling", RtsSwitchPoints.isProfilingEnabled());
      Fiber f = fiber();
      CostCentreStack saved = CostCentreStack.EMPTY.push(CC_MAIN_FOO).push(CC_MAIN_BAR);
      check("enterThunk installs", CostCentreStack.enterThunk(f, saved));
      check("enterThunk current", f.currentCcs == saved);
      check("enterThunk frame on top", f.topInfo() == CostCentreStack.SetCcsFrame.frame());
      int st = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("thunk return status", st == Abi.RETURN);
      check("thunk return restores empty", f.currentCcs == CostCentreStack.EMPTY);
      // Direct pushCcs leg.
      check("pushCcs installs", CostCentreStack.pushCcs(f, CC_MAIN_FOO));
      check("pushCcs current", f.currentCcs.ccsPath().equals("Main.foo"));
      int st2 = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("pushCcs return status", st2 == Abi.RETURN);
      check("pushCcs return restores empty", f.currentCcs == CostCentreStack.EMPTY);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): -xc trace over raise# with nested CCS; deterministic.
  private static void positiveXcTrace() {
    ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-xc", "-RTS")));
    try {
      check("parse arms xc", RtsSwitchPoints.isXcEnabled());
      Fiber f = fiber();
      f.currentCcs = CostCentreStack.EMPTY.push(CC_MAIN_FOO).push(CC_MAIN_BAR);
      check("profile frame pushes", ProfileFrame.push(f, "lbl"));
      Object payload = "boom";
      check("raise status", RaiseOps.raise(f, payload) == Abi.RAISE);
      var first = ProfReportEmitter.xcTrace(f, f.raised);
      var second = ProfReportEmitter.xcTrace(f, f.raised);
      check("xc present", first.isPresent() && second.isPresent());
      String t = first.get();
      check("xc deterministic", t.equals(second.get()));
      check("xc header", t.contains("*** Exception (CCS stack trace):"));
      check("xc tag", t.contains(HsException.USER) && t.contains("java.lang.String"));
      check("xc ccs path", t.contains("Main.bar:Main.foo"));
      check("xc frame", t.contains("<profile>"));
      var uncaught = ProfReportEmitter.uncaughtReport(f, f.raised);
      check("uncaught present", uncaught.isPresent());
      check("uncaught header", uncaught.get().startsWith("Uncaught Haskell exception"));
      check("uncaught embeds trace", uncaught.get().contains("*** CCS: Main.bar:Main.foo"));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): valid sorted .prof emission with exact totals.
  private static void positiveProfReport() throws Exception {
    ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(List.of("-p")));
    Path dir = Files.createTempDirectory("ccs-prof-slice1");
    try {
      Path out = dir.resolve("prog.prof");
      List<ProfReportEmitter.ProfSample> samples =
          List.of(
              new ProfReportEmitter.ProfSample("Main", "bar", 5, 50, 1),
              new ProfReportEmitter.ProfSample("Main", "foo", 10, 100, 2),
              new ProfReportEmitter.ProfSample("Lib", "zeta", 7, 70, 3));
      check("prof writes", ProfReportEmitter.writeProfReport(out, samples, "prog"));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("prof header", text.startsWith("GHC-JVM .prof report"));
      check("prof program", text.contains("program: prog"));
      int bar = text.indexOf("bar\tMain\t");
      int foo = text.indexOf("foo\tMain\t");
      int zeta = text.indexOf("zeta\tLib\t");
      check("prof sorted", zeta >= 0 && bar >= 0 && foo >= 0 && zeta < bar && bar < foo);
      check("prof totals", text.contains("TOTAL\t-\t22\t220\t6"));
      Path out2 = dir.resolve("prog2.prof");
      check("prof rewrites", ProfReportEmitter.writeProfReport(out2, samples, "prog"));
      String norm = text.replace("program: prog\n", "program: X\n");
      String norm2 = Files.readString(out2, StandardCharsets.UTF_8).replace("program: prog\n", "program: X\n");
      check("prof deterministic", norm.equals(norm2));
      check("prof no timestamp", !text.matches("(?s).*\\d{4}-\\d{2}-\\d{2}.*"));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): profiling OFF leaves everything untouched.
  private static void negativeGatesOff() throws Exception {
    RtsSwitchPoints.resetForTests();
    check("profiling off by default", !RtsSwitchPoints.isProfilingEnabled());
    check("xc off by default", !RtsSwitchPoints.isXcEnabled());
    Fiber f = fiber();
    int refsBefore = f.stackDepthRefs();
    int wordsBefore = f.stackDepthWords();
    check("enterThunk off is inert",
        !CostCentreStack.enterThunk(f, CostCentreStack.EMPTY.push(CC_MAIN_FOO)));
    check("pushCcs off is inert", !CostCentreStack.pushCcs(f, CC_MAIN_FOO));
    check("off touches no refs", f.stackDepthRefs() == refsBefore);
    check("off touches no words", f.stackDepthWords() == wordsBefore);
    check("off keeps carrier empty", f.currentCcs == CostCentreStack.EMPTY);
    check("xc off is empty", ProfReportEmitter.xcTrace(f, new HsException(HsException.USER, "x")).isEmpty());
    check("uncaught off is empty",
        ProfReportEmitter.uncaughtReport(f, new HsException(HsException.USER, "x")).isEmpty());
    Path dir = Files.createTempDirectory("ccs-prof-off");
    Path out = dir.resolve("must-not-exist.prof");
    check("prof off writes nothing",
        !ProfReportEmitter.writeProfReport(out, List.of(), "prog") && !Files.exists(out));
  }

  // Negative (-): invalid inputs fail closed cleanly (no throw, no stack effect).
  private static void negativeInvalidInputs() {
    RtsSwitchPoints.setProfilingEnabled(true);
    RtsSwitchPoints.setXcEnabled(true);
    try {
      Fiber f = fiber();
      int refsBefore = f.stackDepthRefs();
      check("enterThunk null fiber", !CostCentreStack.enterThunk(null, CostCentreStack.EMPTY));
      check("enterThunk null ccs", !CostCentreStack.enterThunk(f, null));
      check("pushCcs null fiber", !CostCentreStack.pushCcs(null, CC_MAIN_FOO));
      check("pushCcs null cc", !CostCentreStack.pushCcs(f, null));
      check("invalid touches nothing", f.stackDepthRefs() == refsBefore);
      check("currentOf null is empty", CostCentreStack.currentOf(null) == CostCentreStack.EMPTY);
      f.currentCcs = null;
      check("currentOf null carrier is empty", CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      check("xc null fiber empty", ProfReportEmitter.xcTrace(null, f.raised).isEmpty());
      check("xc null exception empty",
          ProfReportEmitter.xcTrace(f, null).isEmpty());
      boolean threw = false;
      try {
        ProfReportEmitter.parseRtsArgs(null);
      } catch (IllegalArgumentException e) {
        threw = true;
      }
      check("parse null fails closed", threw);
      threw = false;
      try {
        CostCentreStack.CostCentre.intern(null, "x");
      } catch (IllegalArgumentException e) {
        threw = true;
      }
      check("intern null fails closed", threw);
      threw = false;
      try {
        new ProfReportEmitter.ProfSample("M", "c", -1, 0, 0);
      } catch (IllegalArgumentException e) {
        threw = true;
      }
      check("negative ticks fail closed", threw);
      // Corrupt frame slot faults instead of installing a bogus CCS.
      Fiber g = fiber();
      g.currentCcs = CostCentreStack.EMPTY;
      check("corrupt setup pushes", CostCentreStack.SetCcsFrame.push(g, CostCentreStack.EMPTY));
      g.rs[g.rsp - 2] = "bogus-residue";
      int st = CostCentreStack.SetCcsFrame.frame().code.run(0, g);
      check("corrupt frame faults", st == Abi.FAULT);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): RTS option parsing details.
  private static void negativeOptionParsing() {
    var empty = ProfReportEmitter.parseRtsArgs(List.of());
    check("no flags arms nothing", !empty.prof() && !empty.xc());
    var mixed = ProfReportEmitter.parseRtsArgs(
        List.of("+RTS", "-p", "-xc", "-fprof-auto", "-RTS", "-O2"));
    check("mixed arms prof", mixed.prof());
    check("mixed arms xc", mixed.xc());
    check("mixed records fprof-auto", mixed.fprofAuto());
    var out = ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-po", "custom.prof", "-RTS"));
    check("po records path", "custom.prof".equals(out.profOutput()));
    var glued = ProfReportEmitter.parseRtsArgs(List.of("-poglued.prof"));
    check("po glued records path", "glued.prof".equals(glued.profOutput()));
    boolean threw = false;
    try {
      ProfReportEmitter.parseRtsArgs(List.of("-po", ""));
    } catch (IllegalArgumentException e) {
      threw = true;
    }
    check("empty po path fails closed", threw);
  }

  // Regression: pre-existing behavior stays green.
  private static void regressionNeighbors() {
    RtsSwitchPoints.resetForTests();
    Fiber f = fiber();
    check("carrier defaults empty", f.currentCcs == CostCentreStack.EMPTY);
    Object payload = new Object();
    check("raise still raises", RaiseOps.raise(f, payload) == Abi.RAISE);
    check("raise still USER", f.raised != null && HsException.USER.equals(f.raised.tag()));
    check("thunk update frame exists", ThunkUpdate.frame() != null);
    check("set-ccs is unwind-special",
        Fiber.isUnwindSpecial(CostCentreStack.SetCcsFrame.frame()));
    Fiber g = fiber();
    check("profile frame pushes", ProfileFrame.push(g, "lbl"));
    int st = ProfileFrame.frame().code.run(0, g);
    check("profile frame returns", st == Abi.RETURN);
    check("profile frame balances", g.stackDepthRefs() == 0);
    check("gates reset off", !RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled());
    check("unwind table classifies set-ccs",
        Info.block(CostCentreStack.SetCcsFrame.frame().code, 0, Abi.RETURN_POINT,
            "<probe>", 0, 0, 0, 1).unwindKind == Info.UNWIND_SPECIAL);
  }

  public static void main(String[] args) throws Exception {
    RtsSwitchPoints.resetForTests();
    try {
      positiveCcsAlgebra();
      positiveSetCcsReturn();
      positiveSetCcsUnwind();
      positiveThunkEntry();
      positiveXcTrace();
      positiveProfReport();
      negativeGatesOff();
      negativeInvalidInputs();
      negativeOptionParsing();
      regressionNeighbors();
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    // Keep the frame-name list sorted for the determinism leg above.
    List<String> names = ProfReportEmitter.liveFrameNames(fiber());
    names.sort(Comparator.naturalOrder());
    System.out.println("ccs-prof-xc " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
