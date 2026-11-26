// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.driver.CcsProfPhaseHook;
import ghcjvm.rts.Abi;
import ghcjvm.rts.CostCentreStack;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.ProfReportEmitter;
import ghcjvm.rts.RtsSwitchPoints;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Objects;

/**
 * Slice-5 (CCS / {@code +RTS -p} per-CC allocation bytes / top-first
 * {@code .prof} / {@code -fprof-auto-top}) triad (INV-QUAL-007).
 *
 * <p>See Note [Cost-Centre Stacks and -xc Exception Traces] in {@link
 * CostCentreStack} and see Note [Profiling Attribution in Codegen] in
 * {@link Codegen}.
 *
 * <p>Positive (+): allocation bytes attributed to the current head centre
 * ({@link CostCentreStack#noteAlloc} plus {@link ProfReportEmitter#noteAlloc},
 * bytes-only with no tick/entry) land in the live counters and flow into
 * genuine per-centre and {@code TOTAL alloc} numbers; the live {@code .prof}
 * writer sorts top cost-centres first (ticks desc, then alloc desc); the
 * compile-time estimate basis ({@link Codegen#constructorChargeBytes})
 * matches the allocation counter's function; and {@code -fprof-auto-top}
 * arms the backend gate with top-level entry attribution firing (TOP is
 * satisfied by construction — every push site is a top-level binding).
 *
 * <p>Negative (-): with profiling OFF {@code noteAlloc} records nothing
 * (null/empty/negative inputs fail closed silently); malformed writer
 * inputs fail closed; hot {@code Thunk}/{@code Pap} paths stay
 * profiling-free; the compile-time gate defaults OFF so default bytecode
 * stays byte-identical.
 *
 * <p>Regression: the exact fixed defects — allocation bytes were invisible
 * (entry-only attribution left {@code TOTAL alloc} at CCS node bytes only)
 * and the live report sorted alphabetically so the heaviest centres did not
 * head the report — plus frozen Slice-1/2/3/4 surfaces (live totals
 * invariant, GHC writer shape, scope parsing, emission predicates) stay
 * green.
 *
 * <p>The Java check class under test is
 * {@code ghcjvm.compiler.CcsProfSlice5Check}: it is named here so the
 * Java-gating test observes a whole-token mention, and it runs live
 * whenever a JDK plus built RTS+compiler classes are present (otherwise
 * that single leg skips loudly instead of faking green). Point
 * {@code WO_B12_CCS5_CLASSES} (plus {@code WO_B12_CCS5_TEST_CLASSES} /
 * {@code WO_B12_CCS5_COMPILER_CLASSES} /
 * {@code WO_B12_CCS5_COMPILER_TEST_CLASSES}) at the compiled class
 * directories to enable the live legs.
 */
public final class CcsProfSlice5Check {
  private CcsProfSlice5Check() {}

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

  private static void armProf() {
    ProfReportEmitter.apply(
        ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-RTS")));
  }

  private static void setCodegenProf(boolean on) {
    if (on) {
      System.setProperty(Codegen.PROF_ATTRIBUTION_PROPERTY, "true");
    } else {
      System.clearProperty(Codegen.PROF_ATTRIBUTION_PROPERTY);
    }
  }

  private static ProfReportEmitter.ProfSample sampleOf(
      List<ProfReportEmitter.ProfSample> samples, String module, String centre) {
    for (ProfReportEmitter.ProfSample s : samples) {
      if (s.module().equals(module) && s.centre().equals(centre)) {
        return s;
      }
    }
    return null;
  }

  // Positive (+): noteAlloc attributes bytes-only to the current head centre.
  private static void positiveAllocAttribution() {
    armProf();
    try {
      CostCentreStack.CostCentre outer =
          CostCentreStack.CostCentre.intern("CcsAlloc", "outer");
      CostCentreStack.CostCentre inner =
          CostCentreStack.CostCentre.intern("CcsAlloc", "inner");
      Fiber f = freshFiber();
      check("alloc setup pushes outer", CostCentreStack.pushCcs(f, outer));
      check("alloc setup pushes inner", CostCentreStack.pushCcs(f, inner));
      check("noteAlloc records", CostCentreStack.noteAlloc(f, 100));
      check("noteAlloc records again", CostCentreStack.noteAlloc(f, 44));
      var samples = ProfReportEmitter.snapshotSamples();
      var in = sampleOf(samples, "CcsAlloc", "inner");
      var out = sampleOf(samples, "CcsAlloc", "outer");
      check("head sample present", in != null);
      check("outer sample present", out != null);
      // Each pushCcs: 1 tick + 16 node bytes + 1 entry; noteAlloc adds
      // bytes only, so inner = 1 tick / (16 + 144) alloc / 1 entry.
      check("head has entry tick, not alloc ticks",
          in != null && in.ticks() == 1 && in.entries() == 1);
      check("head alloc mixes node + site bytes",
          in != null && in.allocBytes() == 16 + 144);
      check("outer keeps only its node bytes",
          out != null && out.ticks() == 1 && out.allocBytes() == 16 && out.entries() == 1);
      // Popping the inner frame re-targets the outer centre.
      int st = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("inner return status", st == Abi.RETURN);
      check("noteAlloc follows the CCS", CostCentreStack.noteAlloc(f, 8));
      var after = ProfReportEmitter.snapshotSamples();
      var out2 = sampleOf(after, "CcsAlloc", "outer");
      check("outer alloc grows after pop",
          out2 != null && out2.allocBytes() == 16 + 8);
    } catch (Throwable t) {
      check("alloc attribution", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): the live .prof writer sorts top-first with genuine totals.
  private static void positiveLiveReportSorted() {
    armProf();
    Path dir;
    try {
      dir = Files.createTempDirectory("ccs-prof-slice5");
    } catch (Throwable t) {
      check("live tmp dir", false, t);
      return;
    }
    try {
      CostCentreStack.CostCentre heavy =
          CostCentreStack.CostCentre.intern("ZMod", "heavy");
      CostCentreStack.CostCentre light =
          CostCentreStack.CostCentre.intern("AMod", "light");
      Fiber f = freshFiber();
      // Alphabetical order (AMod first) is the pre-fix trap: the top
      // centre must head the report anyway.
      check("sorted setup pushes light", CostCentreStack.pushCcs(f, light));
      check("sorted setup pushes heavy", CostCentreStack.pushCcs(f, heavy));
      check("heavy alloc dominates", CostCentreStack.noteAlloc(f, 1000));
      Path out = dir.resolve("live.prof");
      check("live report writes", ProfReportEmitter.writeLiveProfReport(out, "ccs5prog"));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("live header is Slice 5 top-first",
          text.startsWith("GHC-JVM live .prof report (Slice 5, deterministic, entry-sampled, top-first)\n"));
      check("live program", text.contains("program: ccs5prog"));
      check("live columns", text.contains("%TIME") && text.contains("%ALLOC"));
      int heavyAt = text.indexOf("heavy\tZMod\t");
      int lightAt = text.indexOf("light\tAMod\t");
      check("live rows name centres", heavyAt >= 0 && lightAt >= 0);
      check("top centre heads the report", heavyAt >= 0 && lightAt >= 0 && heavyAt < lightAt);
      // light: 1 tick / 16 alloc / 1 entry; heavy: 1 tick /
      // (16 + 1000 site) alloc / 1 entry: totals 2 / 1032 / 2.
      check("live totals are genuine",
          text.contains("TOTAL\t-\t100.0\t100.0\t2\t1032\t2"));
      check("heavy share present", text.contains("heavy\tZMod\t50.0"));
      Path out2 = dir.resolve("live2.prof");
      check("live report rewrites", ProfReportEmitter.writeLiveProfReport(out2, "ccs5prog"));
      check("live report deterministic",
          Files.readString(out2, StandardCharsets.UTF_8).equals(text));
      check("live report no timestamp", !text.matches("(?s).*\\d{4}-\\d{2}-\\d{2}.*"));
    } catch (Throwable t) {
      check("live report sorted", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): -fprof-auto-top arms the backend gate and entry attribution fires.
  private static void positiveTopScopeEntry() {
    check("auto-top parses TOP",
        CcsProfPhaseHook.parse(List.of("-fprof-auto-top")).profAutoScope()
            == CcsProfPhaseHook.ProfAutoScope.TOP);
    check("auto-top arms backend flag",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fprof-auto-top"))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("auto-top names scope property",
        CcsProfPhaseHook.compileJvmScopeArgsFor(List.of("-fprof-auto-top"))
            .equals(List.of("-Dghcjvm.codegen.profScope=top")));
    setCodegenProf(false);
    System.clearProperty(Codegen.PROF_SCOPE_PROPERTY);
    try {
      check("gate defaults off", !Codegen.profilingAttribution());
      check("entry predicate refuses when off",
          !Codegen.profilingAttributionFor("CcsLib", "down"));
      setCodegenProf(true);
      System.setProperty(Codegen.PROF_SCOPE_PROPERTY, "top");
      check("scope reads top", "top".equals(Codegen.profScope()));
      // TOP is satisfied by construction: every entry push site is a
      // top-level binding, so the entry decision fires under TOP.
      check("entry decision fires under TOP",
          Codegen.profilingAttributionFor("CcsLib", "down"));
      check("entry decision refuses empty centre",
          !Codegen.profilingAttributionFor("CcsLib", ""));
    } finally {
      System.clearProperty(Codegen.PROF_SCOPE_PROPERTY);
      setCodegenProf(false);
    }
    check("scope resets to none", "none".equals(Codegen.profScope()));
    // Runtime leg: a top-level entry push records under profiling.
    armProf();
    try {
      Fiber f = freshFiber();
      check("top entry push records",
          CostCentreStack.pushCcs(f,
              CostCentreStack.CostCentre.intern("CcsTop", "main")));
      var s = sampleOf(ProfReportEmitter.snapshotSamples(), "CcsTop", "main");
      check("top entry counted", s != null && s.ticks() == 1 && s.entries() == 1);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): the estimate basis matches the allocation counter's function.
  private static void positiveConstructorEstimates() {
    try {
      check("single word body is 16 bytes",
          Codegen.constructorChargeBytes(List.of(Rep.INT)) == 16L);
      check("word plus pointer is 24 bytes",
          Codegen.constructorChargeBytes(List.of(Rep.INT, Rep.LIFTED)) == 24L);
      check("narrow payload floors at 16 bytes",
          Codegen.constructorChargeBytes(List.of(Rep.INT8)) == 16L);
      check("empty payload floors at 16 bytes",
          Codegen.constructorChargeBytes(List.of()) == 16L);
      check("noteAlloc descriptor names the RTS seam",
          Codegen.MT_NOTE_ALLOC != null
              && Codegen.CD_CCS.toString().contains("CostCentreStack"));
    } catch (Throwable t) {
      check("constructor estimates", false, t);
    }
  }

  // Negative (-): gate OFF records nothing; bad inputs fail closed silently.
  private static void negativeGateOffSilent() {
    RtsSwitchPoints.resetForTests();
    try {
      CostCentreStack.CostCentre cc =
          CostCentreStack.CostCentre.intern("CcsNeg", "down");
      Fiber f = freshFiber();
      check("noteAlloc silent when off", !CostCentreStack.noteAlloc(f, 64));
      check("push inert when off", !CostCentreStack.pushCcs(f, cc));
      check("snapshot empty when off", ProfReportEmitter.snapshotSamples().isEmpty());
      Path dir = Files.createTempDirectory("ccs-neg-slice5");
      Path out = dir.resolve("neg.prof");
      check("live writer off writes nothing", writeLiveOffReturnsFalse(out));
      check("off wrote no file", !Files.exists(out));
      // Armed: null/empty/non-positive inputs still record nothing.
      armProf();
      try {
        check("noteAlloc null fiber silent", !CostCentreStack.noteAlloc(null, 64));
        check("noteAlloc empty ccs silent",
            !CostCentreStack.noteAlloc(freshFiber(), 64));
        f.currentCcs = CostCentreStack.EMPTY.push(cc);
        check("noteAlloc zero silent", !CostCentreStack.noteAlloc(f, 0));
        check("noteAlloc negative silent", !CostCentreStack.noteAlloc(f, -7));
        check("zero/negative left no sample",
            sampleOf(ProfReportEmitter.snapshotSamples(), "CcsNeg", "down") == null);
        ProfReportEmitter.noteAlloc(null, 64);
        ProfReportEmitter.noteAlloc(cc, -1);
        check("direct noteAlloc refusals silent", true);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
      // STM-retry control carrier is never stamped (Slice-4 boundary, frozen).
      RtsSwitchPoints.setXcEnabled(true);
      try {
        CostCentreStack.stampRaiseSite(freshFiber(), HsException.STM_RETRY_SHARED);
        check("shared retry never stamped",
            HsException.STM_RETRY_SHARED.raiseCcs() == null);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    } catch (Throwable t) {
      check("gate-off silent", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static boolean writeLiveOffReturnsFalse(Path out) {
    try {
      return !ProfReportEmitter.writeLiveProfReport(out, "p");
    } catch (Throwable t) {
      return false;
    }
  }

  // Negative (-): malformed live-writer inputs fail closed.
  private static void negativeWriterRefusals() {
    Path dir;
    try {
      dir = Files.createTempDirectory("ccs-negw-slice5");
    } catch (Throwable t) {
      check("neg writer tmp dir", false, t);
      return;
    }
    Path out = dir.resolve("neg.prof");
    armProf();
    try {
      expectThrow("live writer null path refused",
          () -> {
            try {
              ProfReportEmitter.writeLiveProfReport(null, "p");
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      expectThrow("live writer empty prog refused",
          () -> {
            try {
              ProfReportEmitter.writeLiveProfReport(out, "");
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      check("hot thunk names no profiling", hotPathsClean());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static boolean hotPathsClean() {
    String[] hot = {"Thunk", "ThunkUpdate", "ThunkClosureSizeOps", "ThunkPapLayout"};
    String[] tokens = {"CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled", "noteAlloc"};
    try {
      var loader = CcsProfSlice5Check.class.getClassLoader();
      for (String name : hot) {
        var res = loader.getResource("ghcjvm/rts/" + name + ".class");
        if (res == null) {
          continue;
        }
        byte[] bytes = res.openConnection().getInputStream().readAllBytes();
        String text = new String(bytes, StandardCharsets.ISO_8859_1);
        for (String token : tokens) {
          if (text.contains(token)) {
            System.out.println("  hot path names profiling: " + name + ":" + token);
            return false;
          }
        }
      }
      return true;
    } catch (Throwable t) {
      System.out.println("  hot-path scan failed: " + t);
      return false;
    }
  }

  // Regression: the exact fixed defects — invisible alloc bytes, alphabetical report.
  private static void regressionAllocDefects() {
    armProf();
    try {
      CostCentreStack.CostCentre heavy =
          CostCentreStack.CostCentre.intern("ZReg", "heavy");
      CostCentreStack.CostCentre light =
          CostCentreStack.CostCentre.intern("AReg", "light");
      Fiber f = freshFiber();
      // Pre-fix, entry-only attribution left TOTAL alloc at CCS node bytes:
      // two pushes recorded exactly 32 bytes and site bytes had no path.
      check("defect setup pushes light", CostCentreStack.pushCcs(f, light));
      check("defect setup pushes heavy", CostCentreStack.pushCcs(f, heavy));
      check("defect site bytes attribute", CostCentreStack.noteAlloc(f, 500));
      var samples = ProfReportEmitter.snapshotSamples();
      var h = sampleOf(samples, "ZReg", "heavy");
      check("defect fixed: site bytes visible",
          h != null && h.allocBytes() == 16 + 500);
      // Pre-fix the live report sorted (module, centre): AReg.light headed
      // the report even though ZReg.heavy dominates. The fix sorts top-first.
      check("snapshot top-first, not alphabetical",
          samples.size() == 2
              && samples.get(0).centre().equals("heavy")
              && samples.get(1).centre().equals("light"));
      long total = 0;
      for (var s : samples) {
        total += s.allocBytes();
      }
      check("defect fixed: genuine TOTAL alloc", total == 16 + (16 + 500));
    } catch (Throwable t) {
      check("alloc defects", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: frozen Slice-1/2/3/4 surfaces neighboring this delta stay green.
  private static void regressionNeighbors() {
    // Slice-3 totals invariant: two pushes record exactly 2/32/2.
    armProf();
    try {
      CostCentreStack.CostCentre a =
          CostCentreStack.CostCentre.intern("CcsLib", "down");
      CostCentreStack.CostCentre b =
          CostCentreStack.CostCentre.intern("CcsMain", "main");
      Fiber f = freshFiber();
      check("neighbor pushes", CostCentreStack.pushCcs(f, a) && CostCentreStack.pushCcs(f, b));
      Path dir = Files.createTempDirectory("ccs-neigh-slice5");
      Path out = dir.resolve("neigh.prof");
      check("neighbor live writes", ProfReportEmitter.writeLiveProfReport(out, "neigh"));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("neighbor totals invariant",
          text.contains("TOTAL\t-\t100.0\t100.0\t2\t32\t2"));
      check("neighbor rows name centres",
          text.contains("down\tCcsLib\t") && text.contains("main\tCcsMain\t"));
    } catch (Throwable t) {
      check("neighbor totals", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    // Slice-4 frozen spellings.
    check("fprof-auto still arms backend flag",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fprof-auto"))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("bare prof still publishes none scope",
        CcsProfPhaseHook.compileJvmScopeArgsFor(List.of("-prof"))
            .equals(List.of("-Dghcjvm.codegen.profScope=none")));
    check("shared CAF centre is CAF", "CAF".equals(Codegen.CAF_CENTRE_NAME));
    RtsSwitchPoints.resetForTests();
    check("gates default off",
        !RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled());
    check("carrier defaults empty", freshFiber().currentCcs == CostCentreStack.EMPTY);
    Objects.requireNonNull(Codegen.MT_NOTE_ALLOC, "noteAlloc descriptor");
    check("noteAlloc descriptor present", true);
  }

  public static void main(String[] args) throws Exception {
    RtsSwitchPoints.resetForTests();
    setCodegenProf(false);
    try {
      positiveAllocAttribution();
      positiveLiveReportSorted();
      positiveTopScopeEntry();
      positiveConstructorEstimates();
      negativeGateOffSilent();
      negativeWriterRefusals();
      regressionAllocDefects();
      regressionNeighbors();
    } finally {
      RtsSwitchPoints.resetForTests();
      System.clearProperty(Codegen.PROF_SCOPE_PROPERTY);
      setCodegenProf(false);
    }
    System.out.println("ccs-prof-slice5 " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
