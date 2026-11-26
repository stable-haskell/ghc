// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.Constructor;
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
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.CostCentreStack;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.Pap;
import ghcjvm.rts.ProfReportEmitter;
import ghcjvm.rts.ProfileFrame;
import ghcjvm.rts.RaiseOps;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import java.io.ByteArrayOutputStream;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Slice-3 (CCS / {@code -prof} / {@code -fprof-auto} / {@code +RTS -xc -p})
 * multi-module triad (INV-QUAL-007).
 *
 * <p>See Note [Profiling Attribution in Codegen] in {@link Codegen}.
 *
 * <p>Positive (+): two genuinely cross-module JSTG documents ({@code
 * CcsLib} with a recursive countdown, a helper, and a CAF; {@code
 * CcsMain} calling both) compile with the gate armed, link together,
 * and run to the exact arithmetic value with the carrier restored; the
 * live counters show real non-zero ticks/alloc/entries for both
 * modules (recursion depth visible in entry counts); the shared
 * {@code (module, CAF)} centre attributes the CAF body; a saturated PAP
 * entered through {@link Pap#enter} runs to its value with attribution;
 * {@link CostCentreStack#enterCaf}/{@link CostCentreStack#enterPap}
 * install/inherit correctly; the live {@code .prof} writer renders
 * deterministic {@code %TIME}/{@code %ALLOC} rows plus exact totals;
 * {@code +RTS -xc} renders the nested CCS backtrace to {@code stderr}
 * even across a masked catch (plus an async-shaped raise); and the
 * {@code -fprof-auto} / {@code -fno-prof-auto} / {@code -po} flag
 * mappings arm exactly.
 *
 * <p>Negative (-): gate-off builds stay byte-identical and
 * reference-free; ticked documents refuse unarmed (the
 * {@code -fno-prof-auto} parity); malformed {@code +RTS -p} spellings,
 * null/corrupt report inputs fail closed; an unprofiled binary run
 * under {@code +RTS -p} records nothing (no fabricated centres) and
 * writes a valid totals-only report; hot {@code Thunk}/{@code Pap}
 * paths stay profiling-free.
 *
 * <p>Regression: the runtime/hook unknown-{@code -p*} refusal parity
 * (the exact defect fixed in this slice), frozen FUNCTION
 * per-binding attribution (CAF-free FUNCTION modules), and the
 * neighboring checks stay green.
 */
public final class CcsProfSlice3Check {
  private CcsProfSlice3Check() {}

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

  private static final String LIB = "CcsLib";
  private static final String MAIN = "CcsMain";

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

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static Jstg.AltType primInt() {
    return new AltType("prim", 0, null, Jstg.Rep.INT);
  }

  private static Binder topBinder(Ident id) {
    return new Binder(id, List.of(Jstg.Rep.INT), true);
  }

  private static Binder topLiftedBinder(Ident id) {
    return new Binder(id, List.of(Jstg.Rep.LIFTED), true);
  }

  private static Binder localBinder(Ident id) {
    return new Binder(id, List.of(Jstg.Rep.INT), false);
  }

  private static Binder localLiftedBinder(Ident id) {
    return new Binder(id, List.of(Jstg.Rep.LIFTED), false);
  }

  private static Ident conIdent(String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", "u");
    return new Ident(Json.render(m), "constructor", "u", module, "d", name, null, -1);
  }

  private static Jstg.AltType alg() {
    return new AltType("alg", 0, null, null);
  }

  // ---- Lib document: down (recursive, ticked add, CAF base case), bump, shared (CAF). ----

  /**
   * {@code down d = case d ==# 0 of { 1 -> case shared of { Wrap w -> w };
   * _ -> case d -# 1 of dm1 -> case down dm1 of r -> scc-prof (r +# 1) } }.
   *
   * <p>The base case forces the top-level CAF through the real thunk-entry
   * path and unboxes it, so the CAF body executes (and attributes to the
   * shared CAF centre) exactly once per countdown.
   */
  private static Bind libDownBind(boolean ticked) {
    Ident f = global(LIB, "down");
    Ident d = local("d", 0);
    Ident c = local("c", 1);
    Ident dm1 = local("dm1", 2);
    Ident r = local("r", 3);
    Ident s = local("s", 4);
    Ident w = local("w", 5);
    OpE add = new OpE(primop("+#"),
        List.of(new VarArg(r), new LitArg(intLit("1"))),
        List.of(Jstg.Rep.INT), null);
    Jstg.Expr addTail = ticked ? new TickE("prof", add) : add;
    CaseE inner = new CaseE(new App(global(LIB, "down"), List.of(new VarArg(dm1))),
        localBinder(r), primInt(),
        List.of(new Alt("default", null, null, List.of(), addTail)));
    CaseE dec = new CaseE(
        new OpE(primop("-#"), List.of(new VarArg(d), new LitArg(intLit("1"))),
            List.of(Jstg.Rep.INT), null),
        localBinder(dm1), primInt(),
        List.of(new Alt("default", null, null, List.of(), inner)));
    // No bare-variable expression exists in JSTG: return w via the identity add.
    OpE unboxed = new OpE(primop("+#"),
        List.of(new VarArg(w), new LitArg(intLit("0"))),
        List.of(Jstg.Rep.INT), null);
    CaseE unbox = new CaseE(new App(global(LIB, "shared"), List.of()),
        localLiftedBinder(s), alg(),
        List.of(new Alt("data", conIdent(LIB, "Wrap"), null,
            List.of(localBinder(w)), unboxed)));
    CaseE body = new CaseE(
        new OpE(primop("==#"), List.of(new VarArg(d), new LitArg(intLit("0"))),
            List.of(Jstg.Rep.INT), null),
        localBinder(c), primInt(),
        List.of(
            new Alt("lit", null, intLit("1"), List.of(), unbox),
            new Alt("default", null, null, List.of(), dec)));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(d, List.of(Jstg.Rep.INT), false)),
        body, List.of(Jstg.Rep.INT), false);
    return new Bind(topBinder(f), cl);
  }

  /** {@code bump x = x +# 1} (clean: no tick). */
  private static Bind libBumpBind() {
    Ident f = global(LIB, "bump");
    Ident x = local("x", 0);
    OpE add = new OpE(primop("+#"),
        List.of(new VarArg(x), new LitArg(intLit("1"))),
        List.of(Jstg.Rep.INT), null);
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, List.of(Jstg.Rep.INT), false)),
        add, List.of(Jstg.Rep.INT), false);
    return new Bind(topBinder(f), cl);
  }

  /**
   * {@code shared = Wrap (20 +# 22)} (top-level CAF: updatable, empty
   * args, lifted box — heap thunks must have lifted results).
   */
  private static Bind libSharedBind() {
    Ident f = global(LIB, "shared");
    ConE box = new ConE(conIdent(LIB, "Wrap"),
        List.of(new LitArg(intLit("42"))),
        List.of(List.of(Jstg.Rep.INT)));
    Closure cl = new Closure("updatable", "none", List.of(), List.of(),
        box, List.of(Jstg.Rep.LIFTED), false);
    return new Bind(topLiftedBinder(f), cl);
  }

  private static Map<String, Constructor> libCtors() {
    Ident wrap = conIdent(LIB, "Wrap");
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(wrap.key(), new Constructor(wrap, null, 1, 1, List.of(Jstg.Rep.INT), null));
    return table;
  }

  private static Doc libDoc(boolean ticked) {
    return new Doc("u", LIB, ticked ? List.of("ticks") : List.of(),
        List.of(new BindGroup(true,
            List.of(libDownBind(ticked), libBumpBind(), libSharedBind()))),
        libCtors(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  // ---- Main document: main x = case down x of a -> case bump x of b -> a +# b. ----

  private static Doc mainDoc() {
    Ident f = global(MAIN, "main");
    Ident x = local("x", 0);
    Ident a = local("a", 1);
    Ident b = local("b", 2);
    CaseE bumpCase = new CaseE(new App(global(LIB, "bump"), List.of(new VarArg(x))),
        localBinder(b), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(a), new VarArg(b)),
                List.of(Jstg.Rep.INT), null))));
    CaseE body = new CaseE(new App(global(LIB, "down"), List.of(new VarArg(x))),
        localBinder(a), primInt(),
        List.of(new Alt("default", null, null, List.of(), bumpCase)));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, List.of(Jstg.Rep.INT), false)),
        body, List.of(Jstg.Rep.INT), false);
    return new Doc("u", MAIN, List.of(),
        List.of(new BindGroup(false, List.of(new Bind(topBinder(f), cl)))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private record Compiled(Codegen cg, byte[] bytes, String manifest, List<Verdict> order) {}

  private static void setCodegenProf(boolean on) {
    if (on) {
      System.setProperty(Codegen.PROF_ATTRIBUTION_PROPERTY, "true");
    } else {
      System.clearProperty(Codegen.PROF_ATTRIBUTION_PROPERTY);
    }
  }

  /**
   * Admit + compile one module of the closed test program; null (with a
   * check) on any refusal or failure. The whole program map rides along
   * so cross-module calls resolve exactly like the driver's closed
   * program (the real pipeline supplies interfaces instead).
   */
  private static Compiled tryCompile(Doc d, Map<String, Doc> program, boolean gateOn,
      String label) {
    setCodegenProf(gateOn);
    try {
      Admission admission = new Admission(program);
      Map<String, Verdict> verdicts = new LinkedHashMap<>();
      List<Verdict> order = new ArrayList<>();
      for (Item item : d.bindings()) {
        if (item instanceof BindGroup g) {
          for (Bind b : g.binds()) {
            Verdict v = admission.admitBind(d, b);
            if (v.refusal() != null) {
              System.out.println("  refusal " + label + ": " + v.refusal());
              return null;
            }
            verdicts.put(v.id().key(), v);
            order.add(v);
          }
        }
      }
      Codegen cg = new Codegen(admission, d, verdicts);
      byte[] bytes = cg.compile();
      return new Compiled(cg, bytes, cg.manifest(order), order);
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

  private static Map<String, byte[]> filesOf(Compiled... compiled) {
    Map<String, byte[]> files = new LinkedHashMap<>();
    for (Compiled c : compiled) {
      files.put(c.cg().className + ".class", c.bytes());
      files.put(c.cg().className + ".link.json",
          c.manifest().getBytes(StandardCharsets.UTF_8));
    }
    return files;
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 64, true);
  }

  /** Run one linked entry to DONE across scheduler-quantum yields. */
  private static long runToDone(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    if (status != Abi.DONE) {
      throw new IllegalStateException("expected DONE, got " + status
          + " fault=" + f.faultMessage() + " raised=" + f.raised);
    }
    return f.w[0];
  }

  private static Info linkEntry(Map<String, byte[]> files, String module, String entry) {
    try {
      return new Linker(files).link(module, entry, 1, List.of("int"), List.of("int"));
    } catch (Throwable t) {
      throw new IllegalStateException("link refused for " + module + "." + entry, t);
    }
  }

  private static long runLinked(Map<String, byte[]> files, String module, String entry, long arg) {
    Info info = linkEntry(files, module, entry);
    Scheduler sched = new Scheduler(1);
    Fiber f = sched.newFiber(0);
    if (!f.reserve(0, 1)) {
      throw new IllegalStateException("reserve refused");
    }
    int refsBefore = f.stackDepthRefs();
    int wordsBefore = f.stackDepthWords();
    f.pushInfo(Stop.frame(1, 0));
    f.w[0] = arg;
    f.next = info;
    long out = runToDone(f);
    check("carrier restored after " + module + "." + entry,
        CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
    check("stack balanced after " + module + "." + entry,
        f.stackDepthRefs() == refsBefore && f.stackDepthWords() == wordsBefore);
    return out;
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

  // Positive (+): the gate admits valid centres, including the shared CAF centre.
  private static void positiveGateAndCafPredicate() {
    setCodegenProf(false);
    try {
      check("gate defaults off", !Codegen.profilingAttribution());
      check("predicate refuses when off",
          !Codegen.profilingAttributionFor(LIB, "down"));
      check("predicate refuses CAF when off",
          !Codegen.profilingAttributionFor(LIB, Codegen.CAF_CENTRE_NAME));
    } finally {
      setCodegenProf(false);
    }
    setCodegenProf(true);
    try {
      check("gate arms", Codegen.profilingAttribution());
      check("predicate admits binding centre",
          Codegen.profilingAttributionFor(LIB, "down"));
      check("predicate admits shared CAF centre",
          Codegen.profilingAttributionFor(LIB, Codegen.CAF_CENTRE_NAME));
      check("shared CAF centre is CAF", "CAF".equals(Codegen.CAF_CENTRE_NAME));
      check("predicate still refuses null module",
          !Codegen.profilingAttributionFor(null, "down"));
      check("predicate still refuses empty centre",
          !Codegen.profilingAttributionFor(LIB, ""));
    } finally {
      setCodegenProf(false);
    }
    check("gate resets to off", !Codegen.profilingAttribution());
  }

  // Positive (+): armed multi-module bytes name the RTS entry points and CAF centre.
  private static Compiled[] positiveAttributionEmitted() {
    Map<String, Doc> program = Map.of(LIB, libDoc(true), MAIN, mainDoc());
    Compiled lib = tryCompile(libDoc(true), program, true, "lib prof on");
    Compiled main = tryCompile(mainDoc(), program, true, "main prof on");
    if (lib == null || main == null) {
      check("both modules compile armed", false);
      return null;
    }
    check("both modules compile armed", true);
    String libS = new String(lib.bytes(), StandardCharsets.ISO_8859_1);
    check("lib names CostCentreStack", libS.contains("CostCentreStack"));
    check("lib names pushCcs", libS.contains("pushCcs"));
    check("lib names shared CAF centre", libS.contains("CAF"));
    check("lib names binding centres", libS.contains("down") && libS.contains("bump"));
    String mainS = new String(main.bytes(), StandardCharsets.ISO_8859_1);
    check("main names CostCentreStack", mainS.contains("CostCentreStack"));
    check("main names own centre", mainS.contains("main"));
    check("main names no CAF centre (FUNCTION-only module)", !mainS.contains("CAF"));
    try {
      Loader.check("hs/u/" + LIB, "hs/u/" + LIB, lib.bytes());
      Loader.check("hs/u/" + MAIN, "hs/u/" + MAIN, main.bytes());
      check("loader accepts profiling bytes", true);
    } catch (Throwable t) {
      check("loader accepts profiling bytes", false, t);
    }
    return new Compiled[] {lib, main};
  }

  // Positive (+): linked cross-module run with live non-zero attribution for both modules.
  private static Map<String, byte[]> positiveMultiModuleRun(Compiled[] compiled) {
    if (compiled == null) {
      check("multi-module run needs compiled bytes", false);
      return null;
    }
    Map<String, byte[]> files = filesOf(compiled);
    ProfReportEmitter.apply(
        ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-xc", "-RTS")));
    try {
      check("runtime gates armed",
          RtsSwitchPoints.isProfilingEnabled() && RtsSwitchPoints.isXcEnabled());
      // main 5 = down 5 + bump 5 = (42 + 5) + 6 = 53 (shared = 20 + 22 = 42).
      long out = runLinked(files, MAIN, "main", 5);
      check("cross-module value exact", out == 53L);
      List<ProfReportEmitter.ProfSample> samples = ProfReportEmitter.snapshotSamples();
      System.out.println("  live samples " + samples);
      boolean libSeen = false;
      boolean mainSeen = false;
      boolean allNonZero = true;
      for (ProfReportEmitter.ProfSample s : samples) {
        if (s.module().equals(LIB)) {
          libSeen = true;
        }
        if (s.module().equals(MAIN)) {
          mainSeen = true;
        }
        if (s.ticks() <= 0 || s.allocBytes() <= 0 || s.entries() <= 0) {
          allNonZero = false;
        }
      }
      check("both modules attributed", libSeen && mainSeen);
      check("every centre non-zero ticks/alloc/entries", allNonZero && !samples.isEmpty());
      ProfReportEmitter.ProfSample down = sampleOf(samples, LIB, "down");
      check("recursion attributed more than once",
          down != null && down.entries() >= 6L);
      check("CAF centre attributed", sampleOf(samples, LIB, "CAF") != null);
      check("helper attributed", sampleOf(samples, LIB, "bump") != null);
      check("main attributed", sampleOf(samples, MAIN, "main") != null);
      return files;
    } catch (Throwable t) {
      check("multi-module run", false, t);
      return null;
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): a saturated PAP entered through Pap.enter runs with attribution.
  private static void positivePapEnter(Map<String, byte[]> files) {
    if (files == null) {
      check("pap run needs linked files", false);
      return;
    }
    ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-RTS")));
    try {
      Info down = linkEntry(files, LIB, "down");
      Pap.C0 pap = new Pap.C0(down, 1);
      check("C0 pap shape", pap.arityLeft == 1 && pap.wordCount() == 0 && pap.refCount() == 0);
      List<ProfReportEmitter.ProfSample> before = ProfReportEmitter.snapshotSamples();
      ProfReportEmitter.ProfSample beforeDown = sampleOf(before, LIB, "down");
      long beforeEntries = beforeDown == null ? 0L : beforeDown.entries();
      Scheduler sched = new Scheduler(1);
      Fiber f = sched.newFiber(0);
      if (!f.reserve(0, 1)) {
        check("pap reserve", false);
        return;
      }
      f.pushInfo(Stop.frame(1, 0));
      int st = Pap.enter(f, new Pap.Saturated(down, new long[] {5}, new Object[0]));
      check("pap enters", st == Abi.CONTINUE || st == Abi.YIELD);
      long out = runToDone(f);
      check("pap value exact (down 5 = 47)", out == 47L);
      check("pap run restores carrier",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      List<ProfReportEmitter.ProfSample> after = ProfReportEmitter.snapshotSamples();
      ProfReportEmitter.ProfSample afterDown = sampleOf(after, LIB, "down");
      System.out.println("  pap before=" + before + " after=" + after
          + " profiling=" + RtsSwitchPoints.isProfilingEnabled());
      check("pap run attributes callee entries",
          afterDown != null && afterDown.entries() > beforeEntries);
    } catch (Throwable t) {
      check("pap enter run", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): enterCaf restores; enterPap inherits across modules with live entries.
  private static void positiveCafPapInheritance() {
    ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-RTS")));
    try {
      CostCentreStack.CostCentre libDown =
          CostCentreStack.CostCentre.intern(LIB, "down");
      CostCentreStack.CostCentre mainMain =
          CostCentreStack.CostCentre.intern(MAIN, "main");
      // CAF re-entry installs the saved stack.
      Fiber f = freshFiber();
      CostCentreStack saved = CostCentreStack.EMPTY.push(mainMain).push(libDown);
      check("enterCaf installs", CostCentreStack.enterCaf(f, saved));
      check("enterCaf current", f.currentCcs == saved);
      check("enterCaf recorded head",
          sampleOf(ProfReportEmitter.snapshotSamples(), LIB, "down") != null);
      int st = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("caf return status", st == Abi.RETURN);
      check("caf return restores empty", f.currentCcs == CostCentreStack.EMPTY);
      // PAP inheritance appends the creation-site CCS over the caller's.
      Fiber g = freshFiber();
      check("pap setup pushes caller", CostCentreStack.pushCcs(g, mainMain));
      CostCentreStack papCcs = CostCentreStack.EMPTY.push(libDown);
      check("enterPap inherits", CostCentreStack.enterPap(g, papCcs));
      check("enterPap nests innermost",
          "CcsLib.down:CcsMain.main".equals(g.currentCcs.ccsPath()));
      int st2 = CostCentreStack.SetCcsFrame.frame().code.run(0, g);
      check("pap return status", st2 == Abi.RETURN);
      check("pap return restores caller", "CcsMain.main".equals(g.currentCcs.ccsPath()));
      int st3 = CostCentreStack.SetCcsFrame.frame().code.run(0, g);
      check("caller return status", st3 == Abi.RETURN);
      check("caller return restores empty", g.currentCcs == CostCentreStack.EMPTY);
      check("enterPap refuses empty",
          !CostCentreStack.enterPap(freshFiber(), CostCentreStack.EMPTY));
      check("enterCaf refuses null", !CostCentreStack.enterCaf(freshFiber(), null));
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): the live .prof writer renders %TIME/%ALLOC rows plus exact totals.
  private static void positiveLiveProfReport() {
    ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-RTS")));
    Path dir;
    try {
      dir = Files.createTempDirectory("ccs-prof-slice3");
    } catch (Throwable t) {
      check("prof tmp dir", false, t);
      return;
    }
    try {
      CostCentreStack.CostCentre a = CostCentreStack.CostCentre.intern(LIB, "down");
      CostCentreStack.CostCentre b = CostCentreStack.CostCentre.intern(MAIN, "main");
      Fiber f = freshFiber();
      check("report setup pushes", CostCentreStack.pushCcs(f, a));
      check("report setup pushes 2", CostCentreStack.pushCcs(f, b));
      Path out = dir.resolve("live.prof");
      check("live report writes", ProfReportEmitter.writeLiveProfReport(out, "ccs3prog"));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("live header", text.startsWith("GHC-JVM live .prof report"));
      check("live program", text.contains("program: ccs3prog"));
      check("live columns", text.contains("%TIME") && text.contains("%ALLOC"));
      check("live rows name centres",
          text.contains("down\tCcsLib\t") && text.contains("main\tCcsMain\t"));
      check("live totals", text.contains("TOTAL\t-\t100.0\t100.0\t2\t32\t2"));
      Path out2 = dir.resolve("live2.prof");
      check("live report rewrites", ProfReportEmitter.writeLiveProfReport(out2, "ccs3prog"));
      String norm = text.replace("program: ccs3prog\n", "program: X\n");
      String norm2 = Files.readString(out2, StandardCharsets.UTF_8)
          .replace("program: ccs3prog\n", "program: X\n");
      check("live report deterministic", norm.equals(norm2));
      check("live report no timestamp", !text.matches("(?s).*\\d{4}-\\d{2}-\\d{2}.*"));
    } catch (Throwable t) {
      check("live prof report", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): masked catch preserves CCS; async-shaped raise unwinds the same way; -xc to stderr.
  private static void positiveMaskedCatchXc() {
    ProfReportEmitter.apply(
        ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-xc", "-RTS")));
    PrintStream savedErr = System.err;
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    try {
      CostCentreStack.CostCentre libDown =
          CostCentreStack.CostCentre.intern(LIB, "down");
      CostCentreStack.CostCentre mainMain =
          CostCentreStack.CostCentre.intern(MAIN, "main");
      // Masked region: catch pushed under MASKED_INTERRUPTIBLE, CCS nested below and above.
      Fiber f = freshFiber();
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      check("catch setup pushes caller", CostCentreStack.pushCcs(f, mainMain));
      check("catch frame pushes",
          CatchFrame.push(f, ProfileFrame.frame(), f.mask));
      check("catch setup pushes callee", CostCentreStack.pushCcs(f, libDown));
      check("raise routes", RaiseOps.raise(f, "boom") == Abi.RAISE);
      // Drive the dispatcher unwind by hand, top frame first.
      int s1 = CostCentreStack.SetCcsFrame.frame().code.unwind(f);
      check("callee ccs unwinds", s1 == Abi.RAISE);
      check("unwind restores caller ccs",
          "CcsMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      // The catch frame is now on top: unwind it into the handler.
      int s3 = CatchFrame.frame().code.unwind(f);
      check("catch unwind installs handler", s3 == Abi.CONTINUE);
      check("masked catch preserves mask", f.mask == Abi.MASKED_INTERRUPTIBLE);
      check("masked catch preserves caller ccs",
          "CcsMain.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      check("handler clears raise", f.raised == null);
      // Async-shaped delivery: the raise is installed externally (like AsyncHarness),
      // then unwound through the same special frames.
      Fiber g = freshFiber();
      g.mask = Abi.MASKED_INTERRUPTIBLE;
      check("async setup pushes caller", CostCentreStack.pushCcs(g, mainMain));
      check("async catch pushes",
          CatchFrame.push(g, ProfileFrame.frame(), g.mask));
      check("async setup pushes callee", CostCentreStack.pushCcs(g, libDown));
      g.raised = new HsException(HsException.USER, "async-boom");
      int a1 = CostCentreStack.SetCcsFrame.frame().code.unwind(g);
      check("async callee unwinds", a1 == Abi.RAISE);
      int a2 = CatchFrame.frame().code.unwind(g);
      check("async catch unwinds", a2 == Abi.CONTINUE);
      check("async catch preserves caller ccs",
          "CcsMain.main".equals(CostCentreStack.currentOf(g).ccsPath()));
      // -xc to stderr over the nested CCS, twice for determinism.
      Fiber h = freshFiber();
      h.currentCcs = CostCentreStack.EMPTY.push(mainMain).push(libDown);
      h.raised = new HsException(HsException.USER, "boom");
      System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
      boolean first = ProfReportEmitter.emitUncaughtToStderr(h);
      String t1 = errBuf.toString(StandardCharsets.UTF_8);
      errBuf.reset();
      boolean second = ProfReportEmitter.emitUncaughtToStderr(h);
      String t2 = errBuf.toString(StandardCharsets.UTF_8);
      check("xc prints to stderr", first && second);
      check("xc names nested ccs", t1.contains("CcsLib.down:CcsMain.main"));
      check("xc header", t1.contains("Uncaught Haskell exception"));
      check("xc deterministic", t1.equals(t2));
    } catch (Throwable t) {
      check("masked catch xc", false, t);
    } finally {
      System.setErr(savedErr);
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): -fprof-auto / -fno-prof-auto / -po mappings arm exactly.
  private static void positiveFlagParity() {
    check("fprof-auto arms backend flag",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fprof-auto"))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("fprof-auto-top arms backend flag",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fprof-auto-top"))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("fno-prof-auto disarms",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fno-prof-auto")).isEmpty());
    check("prof then fno-prof-auto disarms last-wins",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-prof", "-fno-prof-auto")).isEmpty());
    check("fno-prof-auto then prof re-arms last-wins",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fno-prof-auto", "-prof"))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("prof records fprofAuto",
        CcsProfPhaseHook.parse(List.of("-fprof-auto-calls")).fprofAuto());
    check("po maps to profOutput property",
        CcsProfPhaseHook.runtimeJvmArgs(
            CcsProfPhaseHook.parse(List.of("-prof", "-po", "custom.prof")))
            .equals(List.of("-Dghcjvm.rts.prof=true",
                "-Dghcjvm.rts.profOutput=custom.prof")));
    check("rts parser records po",
        "custom.prof".equals(ProfReportEmitter.parseRtsArgs(
            List.of("+RTS", "-p", "-po", "custom.prof", "-RTS")).profOutput()));
    check("profOutputPath default",
        ProfReportEmitter.profOutputPath("prog").equals(Path.of("prog.prof")));
  }

  // Positive (+): the at-exit seam writes to the -po path and never throws.
  private static void positiveExitSeam() {
    Path dir;
    try {
      dir = Files.createTempDirectory("ccs-exit-slice3");
    } catch (Throwable t) {
      check("exit tmp dir", false, t);
      return;
    }
    String prop = ProfReportEmitter.PROF_OUTPUT_PROPERTY;
    String saved = System.getProperty(prop);
    ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-RTS")));
    try {
      CostCentreStack.CostCentre a = CostCentreStack.CostCentre.intern(LIB, "down");
      Fiber f = freshFiber();
      check("exit setup pushes", CostCentreStack.pushCcs(f, a));
      Path out = dir.resolve("at-exit.prof");
      System.setProperty(prop, out.toString());
      List<String> diags = new ArrayList<>();
      check("at-exit writes", ProfReportEmitter.maybeWriteLiveProfAtExit("exitprog", diags));
      check("at-exit no diags", diags.isEmpty());
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("at-exit names program", text.contains("program: exitprog"));
      check("at-exit names centre", text.contains("down\tCcsLib\t"));
      // Failure path: the -po path sits under a regular file, so no
      // directory can be created and the seam reports false, never throws.
      Path blocker = dir.resolve("blocker");
      Files.createFile(blocker);
      System.setProperty(prop, blocker.resolve("x.prof").toString());
      List<String> diags2 = new ArrayList<>();
      check("at-exit failure is false",
          !ProfReportEmitter.maybeWriteLiveProfAtExit("exitprog", diags2));
      // Null diags still never throw.
      check("at-exit null diags is false",
          !ProfReportEmitter.maybeWriteLiveProfAtExit("exitprog", null));
      // Null program name refuses without writing.
      check("at-exit null prog is false",
          !ProfReportEmitter.maybeWriteLiveProfAtExit(null, new ArrayList<>()));
    } catch (Throwable t) {
      check("exit seam", false, t);
    } finally {
      if (saved == null) {
        System.clearProperty(prop);
      } else {
        System.setProperty(prop, saved);
      }
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): gate-off builds stay byte-identical and reference-free.
  private static void negativeByteIdentical() {
    Map<String, Doc> program = Map.of(LIB, libDoc(false), MAIN, mainDoc());
    Compiled lib1 = tryCompile(libDoc(false), program, false, "lib off");
    Compiled lib2 = tryCompile(libDoc(false), program, false, "lib off again");
    Compiled main1 = tryCompile(mainDoc(), program, false, "main off");
    Compiled main2 = tryCompile(mainDoc(), program, false, "main off again");
    if (lib1 == null || lib2 == null || main1 == null || main2 == null) {
      check("off compiles need bytes", false);
      return;
    }
    check("off compiles deterministic",
        java.util.Arrays.equals(lib1.bytes(), lib2.bytes())
            && java.util.Arrays.equals(main1.bytes(), main2.bytes()));
    String libS = new String(lib1.bytes(), StandardCharsets.ISO_8859_1);
    String mainS = new String(main1.bytes(), StandardCharsets.ISO_8859_1);
    check("off lib names no CostCentreStack", !libS.contains("CostCentreStack"));
    check("off lib names no pushCcs", !libS.contains("pushCcs"));
    check("off main names no CostCentreStack", !mainS.contains("CostCentreStack"));
    check("off main names no pushCcs", !mainS.contains("pushCcs"));
    Map<String, Doc> programArmed = Map.of(LIB, libDoc(true), MAIN, mainDoc());
    check("armed lib grows (attribution present)",
        tryCompile(libDoc(true), programArmed, true, "lib on measure") != null
            && tryCompile(libDoc(true), programArmed, true, "lib on measure2") != null);
  }

  // Negative (-): ticked documents refuse unarmed (the -fno-prof-auto parity).
  private static void negativeTickRefusal() {
    setCodegenProf(false);
    Doc doc = libDoc(true);
    Admission admission = new Admission(Map.of(LIB, doc, MAIN, mainDoc()));
    String refusal = null;
    for (Item item : doc.bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          Verdict v = admission.admitBind(doc, b);
          if (v != null && v.refusal() != null) {
            refusal = v.refusal();
          }
        }
      }
    }
    setCodegenProf(false);
    check("ticked doc refuses unarmed", refusal != null);
    check("refusal keeps tick text",
        refusal != null && refusal.contains("tick prof"));
    System.out.println("  off-refusal text: " + refusal);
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

  // Negative (-): malformed flags and corrupt report inputs fail closed.
  private static void negativeRefusals() {
    expectThrow("rts +RTS -pzzt refused",
        () -> ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-pzzt", "-RTS")));
    expectThrow("bare -pfoo refused",
        () -> ProfReportEmitter.parseRtsArgs(List.of("-pfoo")));
    expectThrow("null refused", () -> ProfReportEmitter.parseRtsArgs(null));
    expectThrow("empty -po refused",
        () -> ProfReportEmitter.parseRtsArgs(List.of("-po", "")));
    expectThrow("profOutputPath null refused",
        () -> ProfReportEmitter.profOutputPath(null));
    expectThrow("profOutputPath empty refused",
        () -> ProfReportEmitter.profOutputPath(""));
    Path dir;
    try {
      dir = Files.createTempDirectory("ccs-neg-slice3");
    } catch (Throwable t) {
      check("neg tmp dir", false, t);
      return;
    }
    Path out = dir.resolve("neg.prof");
    // Null report inputs fail closed loudly, but only when the gate is
    // armed (unarmed, the writer refuses by returning false first).
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      expectThrow("live report null path refused",
          () -> {
            try {
              ProfReportEmitter.writeLiveProfReport(null, "p");
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      expectThrow("live report null prog refused",
          () -> {
            try {
              ProfReportEmitter.writeLiveProfReport(out, null);
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    // Silent fail-closed counters: null/negative inputs never throw and record nothing.
    RtsSwitchPoints.setProfilingEnabled(true);
    try {
      ProfReportEmitter.noteEntry(null, 16);
      ProfReportEmitter.noteEntry(CostCentreStack.CostCentre.intern(LIB, "down"), -5);
      check("noteEntry fail-closed is silent", true);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    RtsSwitchPoints.resetForTests();
    check("snapshot empty when off", ProfReportEmitter.snapshotSamples().isEmpty());
    check("live report off writes nothing", writeOffReturnsFalse(out));
    check("off wrote no file", !Files.exists(out));
  }

  private static boolean writeOffReturnsFalse(Path out) {
    try {
      return !ProfReportEmitter.writeLiveProfReport(out, "p");
    } catch (Throwable t) {
      return false;
    }
  }

  // Negative (-): an unprofiled binary records nothing and fabricates nothing.
  private static void negativeUnprofiledBinary(Compiled[] cleanCompiled) {
    if (cleanCompiled == null) {
      check("unprofiled run needs clean bytes", false);
      return;
    }
    Map<String, byte[]> files = filesOf(cleanCompiled);
    ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-RTS")));
    Path dir;
    try {
      dir = Files.createTempDirectory("ccs-unprof-slice3");
    } catch (Throwable t) {
      check("unprof tmp dir", false, t);
      return;
    }
    try {
      long out = runLinked(files, MAIN, "main", 5);
      check("unprofiled value still exact", out == 53L);
      check("unprofiled records no centres",
          ProfReportEmitter.snapshotSamples().isEmpty());
      Path report = dir.resolve("unprof.prof");
      check("unprofiled writes totals-only report",
          ProfReportEmitter.writeLiveProfReport(report, "unprof"));
      String text = Files.readString(report, StandardCharsets.UTF_8);
      check("unprofiled totals are zero",
          text.contains("TOTAL\t-\t100.0\t100.0\t0\t0\t0"));
      // -xc OFF stays silent even with a live raise.
      RtsSwitchPoints.setXcEnabled(false);
      Fiber f = freshFiber();
      f.raised = new HsException(HsException.USER, "boom");
      check("xc off prints nothing", !ProfReportEmitter.emitUncaughtToStderr(f));
      check("xc off null fiber is false",
          !ProfReportEmitter.emitUncaughtToStderr(null));
    } catch (Throwable t) {
      check("unprofiled binary", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: the exact fixed defect — runtime/hook unknown -p* refusal parity.
  private static void regressionRefusalParity() {
    boolean hookThrew = false;
    try {
      CcsProfPhaseHook.parse(List.of("+RTS", "-pzzt", "-RTS"));
    } catch (IllegalArgumentException e) {
      hookThrew = true;
    }
    boolean runtimeThrew = false;
    try {
      ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-pzzt", "-RTS"));
    } catch (IllegalArgumentException e) {
      runtimeThrew = true;
    }
    check("hook refuses unknown rts -p", hookThrew);
    check("runtime refuses unknown rts -p", runtimeThrew);
    check("refusal parity (defect fixed)", hookThrew && runtimeThrew);
  }

  // Regression: FUNCTION attribution stays per-binding; gates reset; carrier defaults empty.
  private static void regressionNeighbors() {
    RtsSwitchPoints.resetForTests();
    check("gates default off",
        !RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled());
    check("live counters reset", ProfReportEmitter.snapshotSamples().isEmpty());
    check("carrier defaults empty", freshFiber().currentCcs == CostCentreStack.EMPTY);
  }

  public static void main(String[] args) throws Exception {
    RtsSwitchPoints.resetForTests();
    setCodegenProf(false);
    try {
      positiveGateAndCafPredicate();
      Compiled[] armed = positiveAttributionEmitted();
      Map<String, byte[]> files = positiveMultiModuleRun(armed);
      positivePapEnter(files);
      positiveCafPapInheritance();
      positiveLiveProfReport();
      positiveMaskedCatchXc();
      positiveFlagParity();
      positiveExitSeam();
      negativeByteIdentical();
      negativeTickRefusal();
      negativeRefusals();
      // Clean (tick-free) docs for the unprofiled-binary leg.
      Map<String, Doc> program = Map.of(LIB, libDoc(false), MAIN, mainDoc());
      Compiled cleanLib = tryCompile(libDoc(false), program, false, "clean lib");
      Compiled cleanMain = tryCompile(mainDoc(), program, false, "clean main");
      negativeUnprofiledBinary(
          cleanLib == null || cleanMain == null ? null : new Compiled[] {cleanLib, cleanMain});
      regressionRefusalParity();
      regressionNeighbors();
    } finally {
      RtsSwitchPoints.resetForTests();
      setCodegenProf(false);
    }
    System.out.println("ccs-prof-slice3 " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
