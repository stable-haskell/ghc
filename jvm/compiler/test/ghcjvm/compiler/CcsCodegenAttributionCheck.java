// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.driver.CcsProfPhaseHook;
import ghcjvm.rts.Abi;
import ghcjvm.rts.CostCentreStack;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.ProfReportEmitter;
import ghcjvm.rts.RaiseOps;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Slice-2 ({@code -fprof-auto} / {@code CostCentreStack}) codegen
 * attribution triad (INV-QUAL-007).
 *
 * <p>See Note [Profiling Attribution in Codegen] in {@link Codegen}.
 *
 * <p>Positive (+): with the compile-time gate armed, top-level entries
 * push their auto-SCC ({@code pushCcs}/{@code intern} in the class
 * bytes, {@code Loader.check} clean), a {@code prof} tick lowers
 * transparently, nested {@code outer -&gt; inner} entries execute to
 * the right value with the carrier restored and the explicit stack
 * balanced (both with runtime profiling on and off), and the RTS
 * report pipeline emits a valid sorted {@code .prof} plus a
 * deterministic {@code -xc} trace over the compiled centres.
 *
 * <p>Negative (-): with the gate off the same documents compile to
 * byte-identical output with no profiling references; null/empty CCS
 * names refuse via {@link Codegen#profilingAttributionFor}; invalid or
 * non-prof ticks keep the legacy refusal; {@code -px} alone (and
 * {@code -fno-prof*} last-wins) arms no backend codegen flag.
 *
 * <p>Regression: the existing refusal and neighboring behavior stay
 * green (tick refusal text, default gates off).
 */
public final class CcsCodegenAttributionCheck {
  private CcsCodegenAttributionCheck() {}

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

  private static Ident global(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", module, "v", name, null, -1);
  }

  private static Ident local(String name, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    m.put("ord", ord);
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, ord);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op plusOp() {
    return new Op("primop", "+#", null, null, null, null, null);
  }

  /** {@code inner = \x -> scc-prof (x +# 1)} (tick only when asked). */
  private static Bind innerBind(boolean ticked) {
    Ident f = global("CcsAttr", "inner");
    Ident x = local("x", 0);
    OpE add = new OpE(plusOp(),
        List.of(new VarArg(x), new LitArg(intLit("1"))),
        List.of(Jstg.Rep.INT), null);
    Closure cl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, List.of(Jstg.Rep.INT), false)),
        ticked ? new TickE("prof", add) : add,
        List.of(Jstg.Rep.INT), false);
    return new Bind(new Binder(f, List.of(Jstg.Rep.INT), true), cl);
  }

  /** {@code outer = \y -> inner y} (nested entry: outer pushes, then inner pushes). */
  private static Bind outerBind(Bind inner) {
    Ident f = global("CcsAttr", "outer");
    Ident y = local("y", 0);
    App tail = new App(inner.binder().id(), List.of(new VarArg(y)));
    Closure cl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(y, List.of(Jstg.Rep.INT), false)),
        tail, List.of(Jstg.Rep.INT), false);
    return new Bind(new Binder(f, List.of(Jstg.Rep.INT), true), cl);
  }

  private static Doc doc(boolean ticked) {
    Bind inner = innerBind(ticked);
    Bind outer = outerBind(inner);
    // A ticked body exercises the declared "ticks" feature, exactly as
    // the frontend exports it (see Admission.needFeature): undeclared
    // tick use refuses before codegen.
    return new Doc("u", "CcsAttr", ticked ? List.of("ticks") : List.of(),
        List.of(new BindGroup(false, List.of(inner, outer))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, String manifest) {}

  private static void setCodegenProf(boolean on) {
    if (on) {
      System.setProperty(Codegen.PROF_ATTRIBUTION_PROPERTY, "true");
    } else {
      System.clearProperty(Codegen.PROF_ATTRIBUTION_PROPERTY);
    }
  }

  /** Admit + compile; null (with a check) on any refusal or failure. */
  private static Compiled tryCompile(Doc d, boolean gateOn, String label) {
    setCodegenProf(gateOn);
    try {
      Admission admission = new Admission(Map.of(d.module(), d));
      Map<String, Verdict> verdicts = new LinkedHashMap<>();
      List<Verdict> order = new ArrayList<>();
      for (Item item : d.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            Verdict v = admission.admitBind(d, b);
            if (v.refusal() != null) {
              check(label + " admitted " + v.id().pretty(), false);
              System.out.println("  refusal: " + v.refusal());
              return null;
            }
            verdicts.put(v.id().key(), v);
            order.add(v);
          }
        }
      }
      Codegen cg = new Codegen(admission, d, verdicts);
      byte[] bytes = cg.compile();
      return new Compiled(cg, bytes, cg.manifest(order));
    } catch (Throwable t) {
      check(label + " compiles", false, t);
      return null;
    } finally {
      setCodegenProf(false);
    }
  }

  private static int countOccurrences(byte[] bytes, String needle) {
    String s = new String(bytes, StandardCharsets.ISO_8859_1);
    int n = 0;
    int i = 0;
    while ((i = s.indexOf(needle, i)) >= 0) {
      n++;
      i += needle.length();
    }
    return n;
  }

  private static Map<String, byte[]> filesOf(Compiled c) {
    Map<String, byte[]> files = new LinkedHashMap<>();
    files.put(c.cg.className + ".class", c.bytes);
    files.put(c.cg.className + ".link.json",
        c.manifest.getBytes(StandardCharsets.UTF_8));
    return files;
  }

  /** Post-DONE explicit-stack depths of the uninstrumented baseline run. */
  private static int baselineRefs = -1;
  private static int baselineWords = -1;

  private static void runOuter(Map<String, byte[]> files, String label, long arg, long want) {
    try {
      Linker linker = new Linker(files);
      Info entry = linker.link("CcsAttr", "outer", 1, List.of("int"), List.of("int"));
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(0, 1)) {
        check(label + " reserve", false);
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      f.w[0] = arg;
      f.next = entry;
      int st = Dispatcher.run(f);
      check(label + " runs to DONE", st == Abi.DONE && f.faultMessage() == null);
      check(label + " value", f.w[0] == want);
      check(label + " carrier restored",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      System.out.println(
          "  depths " + label + " refs=" + f.stackDepthRefs() + " words=" + f.stackDepthWords());
      if (baselineRefs < 0) {
        baselineRefs = f.stackDepthRefs();
        baselineWords = f.stackDepthWords();
        check(label + " baseline recorded", true);
      } else {
        // The Stop/result slot footprint is a harness artifact; what
        // attribution must preserve is a zero delta against it.
        check(label + " stack delta zero",
            f.stackDepthRefs() == baselineRefs && f.stackDepthWords() == baselineWords);
      }
    } catch (Throwable t) {
      check(label + " runs", false, t);
    }
  }

  // Positive (+): the gate arms attribution for valid centres only.
  private static void positiveGateAndPredicate() {
    setCodegenProf(false);
    try {
      check("gate defaults off", !Codegen.profilingAttribution());
      check("predicate refuses when off",
          !Codegen.profilingAttributionFor("CcsAttr", "inner"));
      check("predicate refuses null module",
          !Codegen.profilingAttributionFor(null, "inner"));
      check("predicate refuses empty module",
          !Codegen.profilingAttributionFor("", "inner"));
      check("predicate refuses null name",
          !Codegen.profilingAttributionFor("CcsAttr", null));
      check("predicate refuses empty name",
          !Codegen.profilingAttributionFor("CcsAttr", ""));
    } finally {
      setCodegenProf(false);
    }
    setCodegenProf(true);
    try {
      check("gate arms", Codegen.profilingAttribution());
      check("predicate admits valid centre",
          Codegen.profilingAttributionFor("CcsAttr", "inner"));
      check("predicate still refuses empty name",
          !Codegen.profilingAttributionFor("CcsAttr", ""));
      check("predicate still refuses null module",
          !Codegen.profilingAttributionFor(null, "inner"));
    } finally {
      setCodegenProf(false);
    }
    check("gate resets to off", !Codegen.profilingAttribution());
  }

  // Positive (+): armed bytes name the RTS entry points and both centres.
  private static Compiled positiveAttributionEmitted() {
    Compiled on = tryCompile(doc(true), true, "prof on");
    if (on == null) {
      return null;
    }
    check("prof on compiles", true);
    String s = new String(on.bytes, StandardCharsets.ISO_8859_1);
    check("bytes name CostCentreStack", s.contains("CostCentreStack"));
    check("bytes name pushCcs", s.contains("pushCcs"));
    check("bytes name intern", s.contains("intern"));
    check("bytes name module centre", s.contains("CcsAttr"));
    try {
      Loader.check("hs/u/CcsAttr", "hs/u/CcsAttr", on.bytes);
      check("loader accepts profiling bytes", true);
    } catch (Throwable t) {
      check("loader accepts profiling bytes", false, t);
    }
    return on;
  }

  /**
   * First refusal for a document: the admission verdict text, or the
   * codegen failure text when everything admits. Null when the
   * document compiles. Records nothing: expected refusals are not
   * failures.
   */
  private static String refusalOf(Doc d, boolean gateOn) {
    setCodegenProf(gateOn);
    try {
      Admission admission = new Admission(Map.of(d.module(), d));
      Map<String, Verdict> verdicts = new LinkedHashMap<>();
      for (Item item : d.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            Verdict v = admission.admitBind(d, b);
            if (v == null) {
              return "<null verdict>";
            }
            if (v.refusal() != null) {
              return v.refusal();
            }
            verdicts.put(v.id().key(), v);
          }
        }
      }
      try {
        new Codegen(admission, d, verdicts).compile();
      } catch (Codegen.Failure f) {
        return String.valueOf(f.getMessage());
      } catch (Throwable t) {
        return "unexpected " + t;
      }
      return null;
    } finally {
      setCodegenProf(false);
    }
  }

  // Positive (+): prof ticks lower only when armed; other ticks still refuse.
  private static void positiveTickAccepted() {
    // Armed: the ticked doc compiles (the throw site is bypassed).
    Compiled on = tryCompile(doc(true), true, "prof tick armed");
    check("prof tick compiles when armed", on != null);
    // Unarmed: the same doc refuses with the legacy text (byte-identical behavior).
    String offRefusal = refusalOf(doc(true), false);
    check("prof tick refuses when off", offRefusal != null);
    // The gate OFF leaves the legacy path byte-identical: Admission
    // refuses the tick before codegen, exactly as before Slice 2.
    System.out.println("  off-refusal text: " + offRefusal);
    check("refusal keeps legacy text",
        offRefusal != null && offRefusal.contains("tick prof"));
    // Armed but non-prof tick: still refuses.
    Ident f = global("CcsAttr", "hpcInner");
    Ident x = local("hx", 0);
    OpE add = new OpE(plusOp(),
        List.of(new VarArg(x), new LitArg(intLit("1"))),
        List.of(Jstg.Rep.INT), null);
    Closure cl = new Closure("reentrant", "dont-care", List.of(),
        List.of(new Binder(x, List.of(Jstg.Rep.INT), false)),
        new TickE("hpc", add), List.of(Jstg.Rep.INT), false);
    Bind hpc = new Bind(new Binder(f, List.of(Jstg.Rep.INT), true), cl);
    Doc hpcDoc = new Doc("u", "CcsAttr", List.of("ticks"),
        List.of(new BindGroup(false, List.of(hpc))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
    String hpcRefusal = refusalOf(hpcDoc, true);
    System.out.println("  hpc-refusal text: " + hpcRefusal);
    check("hpc tick still refuses when armed", hpcRefusal != null);
  }

  // Baseline: uninstrumented depths every attributed run must match exactly.
  private static void recordBaseline() {
    Compiled off = tryCompile(doc(false), false, "prof off baseline");
    if (off == null) {
      check("baseline needs bytes", false);
      return;
    }
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      runOuter(filesOf(off), "baseline off run", 41, 42);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): nested compiled entries run balanced with runtime profiling on.
  private static void positiveNestedRun(Compiled on) {
    if (on == null) {
      check("nested run needs compiled bytes", false);
      return;
    }
    Map<String, byte[]> files = filesOf(on);
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      runOuter(files, "nested run profiling-on", 41, 42);
      check("carrier enabled at runtime", RtsSwitchPoints.isProfilingEnabled());
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): armed bytes stay correct when runtime profiling is off
  // (the false-without-payload fallthrough in the emitted prologue).
  private static void positiveInertRun(Compiled on) {
    if (on == null) {
      check("inert run needs compiled bytes", false);
      return;
    }
    RtsSwitchPoints.resetForTests();
    try {
      check("runtime profiling off", !RtsSwitchPoints.isProfilingEnabled());
      runOuter(filesOf(on), "nested run profiling-off", 7, 8);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): gate off stays byte-identical and reference-free.
  private static void negativeByteIdentical(Compiled on) {
    Compiled off1 = tryCompile(doc(false), false, "prof off");
    Compiled off2 = tryCompile(doc(false), false, "prof off again");
    if (off1 == null || off2 == null) {
      check("off compiles need bytes", false);
      return;
    }
    check("off compiles deterministic",
        java.util.Arrays.equals(off1.bytes, off2.bytes));
    String s = new String(off1.bytes, StandardCharsets.ISO_8859_1);
    check("off names no CostCentreStack", !s.contains("CostCentreStack"));
    check("off names no pushCcs", !s.contains("pushCcs"));
    if (on != null) {
      check("armed bytes grow (attribution present)", on.bytes.length > off1.bytes.length);
      // The module string deduplicates in the constant pool; the per-entry
      // centre names must still gain occurrences (their ldc constants).
      for (String needle : new String[] {"inner", "outer"}) {
        check("armed bytes add centre " + needle,
            countOccurrences(on.bytes, needle) > countOccurrences(off1.bytes, needle));
      }
      // The clean doc under the armed gate carries entry attribution too.
      Compiled onClean = tryCompile(doc(false), true, "prof on clean");
      check("armed clean doc names pushCcs",
          onClean != null
              && new String(onClean.bytes, StandardCharsets.ISO_8859_1).contains("pushCcs"));
    }
  }

  // Negative (-): only -prof/-fprof-auto arm the backend build-JVM flag.
  private static void negativeHookMapping() {
    check("prof arms backend flag",
        CcsProfPhaseHook.compileJvmArgs(
            CcsProfPhaseHook.parse(List.of("-prof")))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("fprof-auto arms backend flag",
        CcsProfPhaseHook.compileJvmArgs(
            CcsProfPhaseHook.parse(List.of("-fprof-auto")))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("empty arms nothing",
        CcsProfPhaseHook.compileJvmArgs(CcsProfPhaseHook.parse(List.of())).isEmpty());
    check("px alone arms nothing",
        CcsProfPhaseHook.compileJvmArgs(CcsProfPhaseHook.parse(List.of("-px"))).isEmpty());
    check("fno-prof disarms last-wins",
        CcsProfPhaseHook.compileJvmArgs(
            CcsProfPhaseHook.parse(List.of("-prof", "-fno-prof"))).isEmpty());
    check("forgiving mapper arms on fprof-auto",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fprof-auto", "-px"))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("forgiving mapper stays empty when off",
        CcsProfPhaseHook.compileJvmArgsFor(List.of()).isEmpty());
    check("forgiving mapper stays empty on invalid",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-pfoo")).isEmpty());
    check("forgiving mapper stays empty on null",
        CcsProfPhaseHook.compileJvmArgsFor(null).isEmpty());
    check("instance mapper arms",
        CcsProfPhaseHook.of(CcsProfPhaseHook.parse(List.of("-prof")))
            .compileJvmArgs().equals(List.of("-Dghcjvm.codegen.prof=true")));
  }

  // Positive (+): the report pipeline over the compiled centres stays valid.
  private static void positiveProfReportAndXc() throws Exception {
    CostCentreStack.CostCentre outer =
        CostCentreStack.CostCentre.intern("CcsAttr", "outer");
    CostCentreStack.CostCentre inner =
        CostCentreStack.CostCentre.intern("CcsAttr", "inner");
    check("centres named", "CcsAttr.outer".equals(outer.display())
        && "CcsAttr.inner".equals(inner.display()));
    ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-xc", "-RTS")));
    Path dir = Files.createTempDirectory("ccs-codegen-slice2");
    try {
      check("runtime gates armed",
          RtsSwitchPoints.isProfilingEnabled() && RtsSwitchPoints.isXcEnabled());
      Path out = dir.resolve("CcsAttr.prof");
      List<ProfReportEmitter.ProfSample> samples = List.of(
          new ProfReportEmitter.ProfSample("CcsAttr", "outer", 10, 100, 2),
          new ProfReportEmitter.ProfSample("CcsAttr", "inner", 5, 50, 1));
      check("prof writes", ProfReportEmitter.writeProfReport(out, samples, "CcsAttr"));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("prof rows name compiled centres",
          text.contains("outer\tCcsAttr\t") && text.contains("inner\tCcsAttr\t"));
      check("prof totals", text.contains("TOTAL\t-\t15\t150\t3"));
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, true);
      f.currentCcs = CostCentreStack.EMPTY.push(outer).push(inner);
      check("raise routes", RaiseOps.raise(f, "boom") == Abi.RAISE);
      var trace = ProfReportEmitter.xcTrace(f, f.raised);
      check("xc present", trace.isPresent());
      check("xc names nested compiled ccs",
          trace.isPresent() && trace.get().contains("CcsAttr.inner:CcsAttr.outer"));
      var twice = ProfReportEmitter.xcTrace(f, f.raised);
      check("xc deterministic",
          twice.isPresent() && trace.isPresent() && twice.get().equals(trace.get()));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: neighboring behavior stays green (gates off by default).
  private static void regressionNeighbors() {
    RtsSwitchPoints.resetForTests();
    check("gates default off",
        !RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled());
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, true);
    check("carrier defaults empty", f.currentCcs == CostCentreStack.EMPTY);
  }

  public static void main(String[] args) throws Exception {
    RtsSwitchPoints.resetForTests();
    setCodegenProf(false);
    try {
      positiveGateAndPredicate();
      Compiled on = positiveAttributionEmitted();
      positiveTickAccepted();
      recordBaseline();
      positiveNestedRun(on);
      positiveInertRun(on);
      negativeByteIdentical(on);
      negativeHookMapping();
      positiveProfReportAndXc();
      regressionNeighbors();
    } finally {
      RtsSwitchPoints.resetForTests();
      setCodegenProf(false);
    }
    System.out.println("ccs-codegen-attribution " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
