// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;

/**
 * Wave-305 cost-centre / profiling-frame triad (INV-QUAL-007).
 *
 * <p>Positive (+): {@code currentCallStack} formatting (outermost-first,
 * {@code MAIN.MAIN} sentinel skipped, upstream {@code ccsToStrings} order),
 * {@code clearCcs} enter/restore on return and unwind, well-formed
 * {@link ProfileFrame} run/unwind balance, stamped-empty {@code -xc} CCS
 * rendering, LibdwDisabled NULL contract, SymbolDictionary validation.
 *
 * <p>Negative (-): truncated ProfileFrame run/unwind faults (never an
 * array-index throw), null fiber/label refusals, null {@code .prof} sample
 * refused before any file is created, malformed Libdw Addr# values refused.
 *
 * <p>Regression: innermost-first {@code ccsPath} and SetCcsFrame / enterThunk
 * gating unchanged; neighboring CcsProfAndXcCheck stays green.
 */
public final class ProfCostCentreW305Check {
  private ProfCostCentreW305Check() {}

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

  private static final CostCentreStack.CostCentre FOO =
      CostCentreStack.CostCentre.intern("Main", "foo");
  private static final CostCentreStack.CostCentre BAR =
      CostCentreStack.CostCentre.intern("Main", "bar");

  private static void positiveCallStack() {
    CostCentreStack nested = CostCentreStack.EMPTY.push(FOO).push(BAR);
    check("callstack outermost-first",
        nested.currentCallStack().equals(List.of("Main.foo", "Main.bar")));
    check("callstack empty", CostCentreStack.EMPTY.currentCallStack().isEmpty());
    check("callstackOf null fiber",
        CostCentreStack.currentCallStackOf(null).isEmpty());
    CostCentreStack sentinel = CostCentreStack.EMPTY
        .push(CostCentreStack.CostCentre.intern("MAIN", "MAIN")).push(FOO);
    check("callstack skips MAIN.MAIN sentinel",
        sentinel.currentCallStack().equals(List.of("Main.foo")));
    check("ccsPath still innermost-first",
        "Main.bar:Main.foo".equals(nested.ccsPath()));
  }

  private static void positiveClearCcs() {
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      Fiber f = fiber();
      CostCentreStack outer = CostCentreStack.EMPTY.push(FOO);
      f.currentCcs = outer;
      check("clearCcs installs", CostCentreStack.clearCcs(f));
      check("clearCcs empties carrier", f.currentCcs == CostCentreStack.EMPTY);
      check("clearCcs callstack empty", CostCentreStack.currentCallStackOf(f).isEmpty());
      int st = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("clearCcs return restores", st == Abi.RETURN && f.currentCcs == outer);
      check("clearCcs re-installs", CostCentreStack.clearCcs(f));
      int st2 = CostCentreStack.SetCcsFrame.frame().code.unwind(f);
      check("clearCcs unwind restores", st2 == Abi.RAISE && f.currentCcs == outer);
      check("clearCcs null fiber refused", !CostCentreStack.clearCcs(null));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    // clearCCS primop semantics are compile-time gated upstream; the carrier
    // clear itself does not depend on the runtime -p gate.
    Fiber g = fiber();
    CostCentreStack outer = CostCentreStack.EMPTY.push(FOO);
    g.currentCcs = outer;
    check("clearCcs works with gate off", CostCentreStack.clearCcs(g)
        && g.currentCcs == CostCentreStack.EMPTY);
    CostCentreStack.SetCcsFrame.frame().code.run(0, g);
    check("clearCcs gate-off return restores", g.currentCcs == outer);
  }

  private static void positiveStampedEmptyXc() {
    RtsSwitchPoints.setProfilingEnabled(true);
    RtsSwitchPoints.setXcEnabled(true);
    try {
      Fiber f = fiber();
      f.currentCcs = CostCentreStack.EMPTY;
      HsException ex = new HsException(HsException.USER, "boom");
      CostCentreStack.stampRaiseSite(f, ex);
      f.currentCcs = CostCentreStack.EMPTY.push(FOO).push(BAR);
      var trace = ProfReportEmitter.xcTrace(f, ex);
      check("xc stamped-empty present", trace.isPresent());
      check("xc stamped-empty renders <no-ccs>",
          trace.isPresent() && trace.get().contains("*** CCS: <no-ccs>"));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static void positiveProfileFrameAndEvents() {
    Fiber f = fiber();
    check("profile push", ProfileFrame.push(f, "lbl"));
    check("profile run RETURN", ProfileFrame.frame().code.run(0, f) == Abi.RETURN);
    check("profile run balances", f.stackDepthRefs() == 0);
    check("profile push again", ProfileFrame.push(f, "lbl2"));
    check("profile unwind RAISE", ProfileFrame.frame().code.unwind(f) == Abi.RAISE);
    check("profile unwind balances", f.stackDepthRefs() == 0);

    check("libdw take NULL", LibdwDisabled.poolTake().eq(Addr.nullAddr()));
    check("libdw getBacktrace NULL",
        LibdwDisabled.getBacktrace(Addr.nullAddr()).eq(Addr.nullAddr()));
    check("libdw lookup 1",
        LibdwDisabled.lookupLocation(Addr.nullAddr(), Addr.nullAddr(), Addr.nullAddr()) == 1);
    Addr release = LibdwDisabled.poolReleaseAddress();
    Addr free = LibdwDisabled.backtraceFreeAddress();
    check("libdw finalizers distinct stable",
        !release.eq(free) && release == LibdwDisabled.poolReleaseAddress()
            && free == LibdwDisabled.backtraceFreeAddress());
    LibdwDisabled.callPoolRelease(release, Addr.nullAddr());
    LibdwDisabled.callBacktraceFree(free, Addr.nullAddr());
    check("libdw invoke no-op reached", true);

    SymbolDictionaryEvent ev = SymbolDictionaryEvent.create(7L, "base", "Data.List",
        "foldl", "Data/List.hs:1:1", "H_mstg:9f2c");
    check("symbol dict valid", ev.costCenterId == 7L && "foldl".equals(ev.binder));
    check("symbol dict emit disabled is false",
        !SymbolDictionaryEvent.emitIfEnabled(7L, "base", "Data.List", "foldl",
            "Data/List.hs:1:1", "H_mstg:9f2c"));
    ThunkForceEvent tf = new ThunkForceEvent();
    check("thunk-force defaults", tf.producerCostCenterId == 0L && tf.depth == 0);
  }

  private static void negativeTruncatedProfileFrame() {
    Fiber f = fiber();
    f.pushInfo(ProfileFrame.frame()); // Info only: label slot truncated away.
    int st = -1;
    boolean threw = false;
    try {
      st = ProfileFrame.frame().code.run(0, f);
    } catch (RuntimeException e) {
      threw = true;
    }
    check("profile truncated run faults", !threw && st == Abi.FAULT);

    Fiber g = fiber();
    g.pushInfo(ProfileFrame.frame());
    int st2 = -1;
    boolean threw2 = false;
    try {
      st2 = ProfileFrame.frame().code.unwind(g);
    } catch (RuntimeException e) {
      threw2 = true;
    }
    check("profile truncated unwind faults", !threw2 && st2 == Abi.FAULT);

    boolean npe = false;
    try {
      ProfileFrame.push(f, null);
    } catch (NullPointerException e) {
      npe = true;
    }
    check("profile push null label refused", npe);
    npe = false;
    try {
      ProfileFrame.frame().code.unwind(null);
    } catch (NullPointerException e) {
      npe = true;
    }
    check("profile unwind null fiber refused", npe);
  }

  private static void negativeNullSampleAndLibdw() throws Exception {
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      Path out = Files.createTempDirectory("w305-prof").resolve("null-sample.prof");
      boolean iae = false;
      try {
        ProfReportEmitter.writeProfReport(out,
            java.util.Arrays.asList(
                new ProfReportEmitter.ProfSample("Main", "foo", 1, 1, 1), null),
            "prog");
      } catch (IllegalArgumentException e) {
        iae = true;
      } catch (RuntimeException e) {
        iae = false;
      }
      check("prof null sample IAE", iae);
      check("prof null sample creates nothing", !Files.exists(out));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    boolean refused = false;
    try {
      LibdwDisabled.getBacktrace(null);
    } catch (IllegalStateException e) {
      refused = e.getMessage() != null && e.getMessage().startsWith("REFUSED");
    }
    check("libdw java-null session refused", refused);
    refused = false;
    try {
      LibdwDisabled.callPoolRelease(LibdwDisabled.backtraceFreeAddress(), Addr.nullAddr());
    } catch (IllegalStateException e) {
      refused = true;
    }
    check("libdw sibling dispatch refused", refused);
    boolean iae2 = false;
    try {
      SymbolDictionaryEvent.create(0L, "b", "M", "f", "s", "h");
    } catch (IllegalArgumentException e) {
      iae2 = true;
    }
    check("symbol dict zero id refused", iae2);
  }

  public static void main(String[] args) throws Exception {
    RtsSwitchPoints.resetForTests();
    try {
      positiveCallStack();
      positiveClearCcs();
      positiveStampedEmptyXc();
      positiveProfileFrameAndEvents();
      negativeTruncatedProfileFrame();
      negativeNullSampleAndLibdw();
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    System.out.println("prof-costcentre-w305 " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
