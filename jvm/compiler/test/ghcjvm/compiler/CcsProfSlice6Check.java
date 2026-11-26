// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Admission.Verdict;
import ghcjvm.compiler.Jstg;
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
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.driver.CcsProfPhaseHook;
import ghcjvm.rts.Abi;
import ghcjvm.rts.ApStack;
import ghcjvm.rts.AsyncHarness;
import ghcjvm.rts.AsyncUnwind;
import ghcjvm.rts.AtomicallyFrame;
import ghcjvm.rts.CatchFrame;
import ghcjvm.rts.CatchStmFrame;
import ghcjvm.rts.Code;
import ghcjvm.rts.CostCentreStack;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MaskFrame;
import ghcjvm.rts.ProfReportEmitter;
import ghcjvm.rts.ProfileFrame;
import ghcjvm.rts.RaiseOps;
import ghcjvm.rts.RtsSwitchPoints;
import ghcjvm.rts.Scheduler;
import ghcjvm.rts.Stop;
import ghcjvm.rts.Thunk;
import ghcjvm.rts.ThunkUpdate;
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
 * Slice-6 (CCS / {@code +RTS -p -xc} multi-module call-graph, async/STM
 * unwind fidelity, corrupt-frame fail-closed) triad (INV-QUAL-007).
 *
 * <p>See Note [Cost-Centre Stacks and -xc Exception Traces] in {@link
 * CostCentreStack} and see Note [Profiling Attribution in Codegen] in
 * {@link Codegen}.
 *
 * <p>Positive (+): three genuinely cross-module JSTG documents ({@code
 * S6LibA} leaf, {@code S6LibB} mid forced through a per-module CAF,
 * {@code S6Main} driver) compile with the gate armed, link together, and
 * run to the exact arithmetic value with the carrier restored; the live
 * per-centre counters name all three modules plus the CAF centre; the
 * live per-path counters name the exact nested CCS paths
 * ({@code S6Main.main}, {@code S6LibB.mid:S6Main.main}, the leaf path
 * under the CAF) and the tree writer renders them indented with
 * per-path {@code %TIME}/{@code %ALLOC} shares; re-entering a CAF
 * records ticks but zero allocation bytes; the real {@code throwTo}
 * delivery chain (enqueue, safe-point deliver, {@code AsyncUnwind} walk)
 * restores the CCS in both the zero-allocation walk (to the empty stack,
 * with the mask restored) and the capturing walk (to the handler-time
 * CCS, with the suspension published); synchronous USER aborts and
 * STM-retry aborts through {@code AtomicallyFrame}, plus retry bypass
 * through {@code CatchStmFrame}, unwind to the empty stack with the
 * transaction restored and the {@code -xc} snapshot naming the site —
 * all with {@code +RTS -p -xc} armed together.
 *
 * <p>Negative (-): with profiling OFF every seam (push/enter/alloc/path,
 * both writers, {@code -xc}) stays inert; null/empty/negative path and
 * writer inputs fail closed; a corrupt {@code SetCcsFrame} residue
 * (non-{@code CostCentreStack} slot) faults the fiber instead of
 * installing a bogus CCS in the return, unwind, and both async legs; a
 * truncated {@code SetCcsFrame} (top {@code Info} with no saved stack)
 * faults instead of throwing out of bounds; hot {@code Thunk}/{@code
 * Pap} paths still name no profiling class.
 *
 * <p>Regression: the exact fixed defect — the async unwind dropped
 * {@code SetCcsFrame} slots via the generic pop/snap path without
 * restoring the carrier, so a {@code throwTo} delivered under profiling
 * leaked the raised region's CCS (the uncaught {@code -xc} report then
 * named the stale stack, or an empty report hid it) — plus frozen
 * Slice-1/2/3/4/5 surfaces (live flat totals invariant, GHC writer
 * shape, raise-site snapshot, scope parsing, TOP entry, constructor
 * estimates, zero-alloc installs) stay green.
 *
 * <p>The Java check class under test is
 * {@code ghcjvm.compiler.CcsProfSlice6Check}: it is named here so the
 * Java-gating test observes a whole-token mention, and it runs live
 * whenever a JDK plus built RTS+compiler classes are present (otherwise
 * that single leg skips loudly instead of faking green). Point
 * {@code WO_B12_CCS6_CLASSES} (plus
 * {@code WO_B12_CCS6_TEST_CLASSES} / {@code WO_B12_CCS6_COMPILER_CLASSES}
 * / {@code WO_B12_CCS6_COMPILER_TEST_CLASSES}) at the compiled class
 * directories to enable the live legs.
 */
public final class CcsProfSlice6Check {
  private CcsProfSlice6Check() {}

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

  private static final String LIBA = "S6LibA";
  private static final String LIBB = "S6LibB";
  private static final String MAIN = "S6Main";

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

  /** {@code leaf x = x +# 1} (clean: no tick, no allocation). */
  private static Bind leafBind() {
    Ident f = global(LIBA, "leaf");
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
   * {@code mid x = case cached of { Wrap w -> case leaf x of { r -> r +# w } }}.
   *
   * <p>The base case forces the top-level CAF through the real thunk-entry
   * path (mirroring the Slice-3 countdown), so the CAF body executes and
   * attributes to the shared per-module CAF centre exactly once.
   */
  private static Bind midBind() {
    Ident f = global(LIBB, "mid");
    Ident x = local("x", 0);
    Ident s = local("s", 1);
    Ident w = local("w", 2);
    Ident r = local("r", 3);
    OpE add = new OpE(primop("+#"),
        List.of(new VarArg(r), new VarArg(w)),
        List.of(Jstg.Rep.INT), null);
    CaseE leafCase = new CaseE(new App(global(LIBA, "leaf"), List.of(new VarArg(x))),
        localBinder(r), primInt(),
        List.of(new Alt("default", null, null, List.of(), add)));
    CaseE unbox = new CaseE(new App(global(LIBB, "cached"), List.of()),
        localLiftedBinder(s), alg(),
        List.of(new Alt("data", conIdent(LIBB, "Wrap"), null,
            List.of(localBinder(w)), leafCase)));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, List.of(Jstg.Rep.INT), false)),
        unbox, List.of(Jstg.Rep.INT), false);
    return new Bind(topBinder(f), cl);
  }

  /** {@code cached = Wrap 7} (top-level CAF: updatable, empty args, lifted box). */
  private static Bind cachedBind() {
    Ident f = global(LIBB, "cached");
    ConE box = new ConE(conIdent(LIBB, "Wrap"),
        List.of(new LitArg(intLit("7"))),
        List.of(List.of(Jstg.Rep.INT)));
    Closure cl = new Closure("updatable", "none", List.of(), List.of(),
        box, List.of(Jstg.Rep.LIFTED), false);
    return new Bind(topLiftedBinder(f), cl);
  }

  private static Map<String, Constructor> libBCtors() {
    Ident wrap = conIdent(LIBB, "Wrap");
    Map<String, Constructor> table = new LinkedHashMap<>();
    table.put(wrap.key(), new Constructor(wrap, null, 1, 1, List.of(Jstg.Rep.INT), null));
    return table;
  }

  /** {@code main x = case mid x of { m -> m +# 100 }}. */
  private static Bind mainBind() {
    Ident f = global(MAIN, "main");
    Ident x = local("x", 0);
    Ident m = local("m", 1);
    CaseE midCase = new CaseE(new App(global(LIBB, "mid"), List.of(new VarArg(x))),
        localBinder(m), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new OpE(primop("+#"), List.of(new VarArg(m), new LitArg(intLit("100"))),
                List.of(Jstg.Rep.INT), null))));
    Closure cl = new Closure("reentrant", "none", List.of(),
        List.of(new Binder(x, List.of(Jstg.Rep.INT), false)),
        midCase, List.of(Jstg.Rep.INT), false);
    return new Bind(topBinder(f), cl);
  }

  private static Doc libADoc() {
    return new Doc("u", LIBA, List.of(),
        List.of(new BindGroup(false, List.of(leafBind()))),
        Map.of(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private static Doc libBDoc() {
    return new Doc("u", LIBB, List.of(),
        List.of(new BindGroup(true, List.of(cachedBind(), midBind()))),
        libBCtors(), Map.of(), Map.of(), new Interface("0", Map.of()));
  }

  private static Doc mainDoc() {
    return new Doc("u", MAIN, List.of(),
        List.of(new BindGroup(false, List.of(mainBind()))),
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

  private static ProfReportEmitter.PathSample pathOf(
      List<ProfReportEmitter.PathSample> paths, String path) {
    for (ProfReportEmitter.PathSample s : paths) {
      if (s.path().equals(path)) {
        return s;
      }
    }
    return null;
  }

  private static void armProfXc() {
    ProfReportEmitter.apply(
        ProfReportEmitter.parseRtsArgs(List.of("+RTS", "-p", "-xc", "-RTS")));
  }

  // Positive (+): the three-module program compiles armed and runs to the exact value.
  private static Compiled[] positiveThreeModuleCompile() {
    Map<String, Doc> program = Map.of(LIBA, libADoc(), LIBB, libBDoc(), MAIN, mainDoc());
    Compiled libA = tryCompile(libADoc(), program, true, "libA prof on");
    Compiled libB = tryCompile(libBDoc(), program, true, "libB prof on");
    Compiled main = tryCompile(mainDoc(), program, true, "main prof on");
    if (libA == null || libB == null || main == null) {
      check("three modules compile armed", false);
      return null;
    }
    check("three modules compile armed", true);
    String libAS = new String(libA.bytes(), StandardCharsets.ISO_8859_1);
    check("libA names CostCentreStack", libAS.contains("CostCentreStack"));
    check("libA names pushCcs", libAS.contains("pushCcs"));
    String libBS = new String(libB.bytes(), StandardCharsets.ISO_8859_1);
    check("libB names shared CAF centre", libBS.contains("CAF"));
    check("libB names own centres", libBS.contains("mid") && libBS.contains("cached"));
    String mainS = new String(main.bytes(), StandardCharsets.ISO_8859_1);
    check("main names own centre", mainS.contains("main"));
    try {
      Loader.check("hs/u/" + LIBA, "hs/u/" + LIBA, libA.bytes());
      Loader.check("hs/u/" + LIBB, "hs/u/" + LIBB, libB.bytes());
      Loader.check("hs/u/" + MAIN, "hs/u/" + MAIN, main.bytes());
      check("loader accepts profiling bytes", true);
    } catch (Throwable t) {
      check("loader accepts profiling bytes", false, t);
    }
    return new Compiled[] {libA, libB, main};
  }

  // Positive (+): linked cross-module run attributes every module, CAF, and nested path.
  private static void positiveThreeModuleRun(Compiled[] compiled) {
    if (compiled == null) {
      check("three-module run needs compiled bytes", false);
      return;
    }
    Map<String, byte[]> files = filesOf(compiled);
    armProfXc();
    try {
      check("runtime gates armed",
          RtsSwitchPoints.isProfilingEnabled() && RtsSwitchPoints.isXcEnabled());
      // main 0 = mid 0 + 100 = (leaf 0 + cached) + 100 = ((0 + 1) + 7) + 100.
      long out = runLinked(files, MAIN, "main", 0);
      check("cross-module value exact", out == 108L);
      System.out.println("slice6-linked-value " + out);
      List<ProfReportEmitter.ProfSample> samples = ProfReportEmitter.snapshotSamples();
      System.out.println("  live samples " + samples);
      for (String[] want : new String[][] {
          {LIBA, "leaf"}, {LIBB, "mid"}, {MAIN, "main"}, {LIBB, "CAF"}}) {
        ProfReportEmitter.ProfSample s = sampleOf(samples, want[0], want[1]);
        check("centre present " + want[0] + "." + want[1], s != null);
        check("centre non-zero " + want[0] + "." + want[1],
            s != null && s.ticks() > 0 && s.entries() > 0);
      }
      List<ProfReportEmitter.PathSample> paths = ProfReportEmitter.snapshotPaths();
      System.out.println("  live paths " + paths);
      ProfReportEmitter.PathSample root = pathOf(paths, MAIN + ".main");
      check("root path recorded", root != null && root.depth() == 1);
      ProfReportEmitter.PathSample mid = pathOf(paths, LIBB + ".mid:" + MAIN + ".main");
      check("mid path recorded", mid != null && mid.depth() == 2);
      ProfReportEmitter.PathSample leaf = null;
      ProfReportEmitter.PathSample caf = null;
      for (ProfReportEmitter.PathSample p : paths) {
        if (p.path().startsWith(LIBA + ".leaf:")) {
          leaf = p;
        }
        if (p.path().contains(LIBB + ".CAF")) {
          caf = p;
        }
      }
      check("leaf path nests under callers", leaf != null && leaf.depth() >= 3);
      check("CAF path recorded", caf != null && caf.ticks() > 0);
      // The flat live report names every module with genuine totals.
      Path dir = Files.createTempDirectory("ccs-prof-slice6");
      Path live = dir.resolve("live.prof");
      check("live report writes", ProfReportEmitter.writeLiveProfReport(live, "s6prog"));
      String liveText = Files.readString(live, StandardCharsets.UTF_8);
      check("live rows name all modules",
          liveText.contains("leaf\t" + LIBA + "\t")
              && liveText.contains("mid\t" + LIBB + "\t")
              && liveText.contains("main\t" + MAIN + "\t")
              && liveText.contains("CAF\t" + LIBB + "\t"));
      // The tree report indents nested paths with per-path shares.
      Path tree = dir.resolve("tree.prof");
      check("tree report writes", ProfReportEmitter.writeLiveProfTreeReport(tree, "s6prog"));
      String treeText = Files.readString(tree, StandardCharsets.UTF_8);
      check("tree header is Slice 6 call-graph",
          treeText.startsWith(
              "GHC-JVM live call-graph report (Slice 6, deterministic, entry-sampled)\n"));
      check("tree names program", treeText.contains("program: s6prog"));
      check("tree columns name shares",
          treeText.contains("CALL PATH") && treeText.contains("%TIME")
              && treeText.contains("%ALLOC"));
      check("tree root at indent zero", treeText.contains("\n" + MAIN + ".main\t"));
      check("tree mid indented one level",
          treeText.contains("\n  " + LIBB + ".mid:" + MAIN + ".main\t"));
      check("tree totals present", treeText.contains("TOTAL\t-\t100.0\t100.0\t"));
      Path tree2 = dir.resolve("tree2.prof");
      check("tree report rewrites", ProfReportEmitter.writeLiveProfTreeReport(tree2, "s6prog"));
      check("tree report deterministic",
          Files.readString(tree2, StandardCharsets.UTF_8).equals(treeText));
      check("tree report no timestamp", !treeText.matches("(?s).*\\d{4}-\\d{2}-\\d{2}.*"));
    } catch (Throwable t) {
      check("three-module run", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): re-entering a CAF records ticks but zero allocation bytes.
  private static void positiveZeroAllocCaf() {
    armProfXc();
    try {
      CostCentreStack.CostCentre caf =
          CostCentreStack.CostCentre.intern("S6Caf", "CAF");
      Fiber f = freshFiber();
      CostCentreStack saved = CostCentreStack.EMPTY.push(caf);
      check("caf enter one", CostCentreStack.enterCaf(f, saved));
      check("caf enter two", CostCentreStack.enterCaf(f, saved));
      var samples = ProfReportEmitter.snapshotSamples();
      var s = sampleOf(samples, "S6Caf", "CAF");
      check("caf ticks count re-entries", s != null && s.ticks() == 2 && s.entries() == 2);
      check("caf alloc stays zero", s != null && s.allocBytes() == 0);
      var paths = ProfReportEmitter.snapshotPaths();
      var p = pathOf(paths, "S6Caf.CAF");
      check("caf path ticks count re-entries",
          p != null && p.ticks() == 2 && p.entries() == 2);
      check("caf path alloc stays zero", p != null && p.allocBytes() == 0);
      int st = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("caf inner return status", st == Abi.RETURN);
      int st2 = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("caf outer return status", st2 == Abi.RETURN);
      check("carrier restored after caf", CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
    } catch (Throwable t) {
      check("zero-alloc caf", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): PAP entry inherits the creation-site CCS across modules.
  private static void positivePapInheritance() {
    armProfXc();
    try {
      CostCentreStack.CostCentre caller =
          CostCentreStack.CostCentre.intern("S6PapA", "caller");
      CostCentreStack.CostCentre pap =
          CostCentreStack.CostCentre.intern("S6PapB", "pap");
      Fiber f = freshFiber();
      check("pap setup pushes caller", CostCentreStack.pushCcs(f, caller));
      check("pap entry inherits",
          CostCentreStack.enterPap(f, CostCentreStack.EMPTY.push(pap)));
      check("pap path is creation-site over caller",
          ("S6PapB.pap:S6PapA.caller").equals(CostCentreStack.currentOf(f).ccsPath()));
      check("pap noteAlloc attributes head", CostCentreStack.noteAlloc(f, 10));
      var paths = ProfReportEmitter.snapshotPaths();
      var base = pathOf(paths, "S6PapA.caller");
      check("pap caller path exact",
          base != null && base.ticks() == 1 && base.allocBytes() == 16 && base.entries() == 1);
      var full = pathOf(paths, "S6PapB.pap:S6PapA.caller");
      check("pap full path exact",
          full != null && full.depth() == 2 && full.ticks() == 1 && full.entries() == 1);
      check("pap full path alloc mixes node and site bytes",
          full != null && full.allocBytes() == 16 + 10);
      var samples = ProfReportEmitter.snapshotSamples();
      var ps = sampleOf(samples, "S6PapB", "pap");
      check("pap head sample exact",
          ps != null && ps.ticks() == 1 && ps.allocBytes() == 16 + 10 && ps.entries() == 1);
    } catch (Throwable t) {
      check("pap inheritance", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Body for the capturing-walk suspension: never runs, only names the thunk. */
  private static final class Raiser extends Code {
    private final Info self = Info.block(this, 0, Abi.FUNCTION, "s6-raiser", 0, 0, 0, 0);

    private Info self() {
      return self;
    }

    @Override
    public int run(int label, Fiber f) {
      return f.fault("s6-raiser must never run");
    }

    @Override
    public Info info(int label) {
      return self;
    }
  }

  // Positive (+): the real throwTo chain delivers and unwinds without CCS leakage.
  private static void positiveThrowToUnwind() {
    armProfXc();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("S6Async", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("S6Async", "down");
      AsyncHarness h = new AsyncHarness();
      Fiber f = freshFiber();
      check("async setup pushes caller", CostCentreStack.pushCcs(f, main));
      f.mask = Abi.UNMASKED;
      check("async setup pushes mask", MaskFrame.push(f, Abi.UNMASKED));
      check("async setup pushes callee", CostCentreStack.pushCcs(f, down));
      HsException ex = new HsException(HsException.USER, "async-boom");
      h.throwTo(f, ex, "slice6");
      int delivered = h.tryDeliver(f, "slice6-site");
      check("throwTo delivers at safe point", delivered == Abi.RAISE);
      check("delivery installs the request", f.raised == ex && f.deliveringAsync);
      check("delivery stamps the target site",
          ex.raiseCcs() != null && "S6Async.down:S6Async.main".equals(ex.raiseCcs().ccsPath()));
      int st = AsyncUnwind.run(f);
      check("async unwind runs to bottom", st == Abi.FAULT);
      check("async unwind restores empty CCS",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      check("async unwind restores mask", f.mask == Abi.UNMASKED);
      var body = ProfReportEmitter.xcTrace(f, ex);
      check("xc names the delivery site after full unwind",
          body.isPresent() && body.get().contains("S6Async.down:S6Async.main"));
      System.out.println("slice6-async-caught async-boom");
    } catch (Throwable t) {
      check("throwTo unwind", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): masked async delivery to a handler keeps the handler-time CCS.
  private static void positiveMaskedAsyncToHandler() {
    armProfXc();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("S6Mask", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("S6Mask", "down");
      Fiber f = freshFiber();
      check("masked setup pushes caller", CostCentreStack.pushCcs(f, main));
      f.mask = Abi.MASKED_INTERRUPTIBLE;
      check("masked catch pushes",
          CatchFrame.push(f, ProfileFrame.frame(), Abi.MASKED_INTERRUPTIBLE));
      check("masked setup pushes callee", CostCentreStack.pushCcs(f, down));
      HsException ex = new HsException(HsException.USER, "masked-boom");
      CostCentreStack.stampRaiseSite(f, ex);
      f.deliveringAsync = true;
      f.raised = ex;
      int st = AsyncUnwind.run(f);
      check("masked async installs handler", st == Abi.CONTINUE);
      check("masked async keeps caller CCS",
          "S6Mask.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      check("masked async keeps mask", f.mask == Abi.MASKED_INTERRUPTIBLE);
      check("masked async clears raise", f.raised == null);
    } catch (Throwable t) {
      check("masked async to handler", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): the capturing walk restores the CCS and publishes the suspension.
  private static void positiveCapturingWalk() {
    armProfXc();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("S6Cap", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("S6Cap", "down");
      Fiber f = freshFiber();
      check("capture setup pushes caller", CostCentreStack.pushCcs(f, main));
      check("capture catch pushes",
          CatchFrame.push(f, ProfileFrame.frame(), Abi.UNMASKED));
      check("capture setup pushes callee", CostCentreStack.pushCcs(f, down));
      Raiser body = new Raiser();
      Thunk t = new Thunk(Info.thunk(body, 0, "s6-capture"));
      if (!f.reserve(0, 2)) {
        check("capture reserve", false);
        return;
      }
      f.pushR(t);
      f.pushInfo(ThunkUpdate.frame());
      HsException ex = new HsException(HsException.USER, "capture-boom");
      CostCentreStack.stampRaiseSite(f, ex);
      f.deliveringAsync = true;
      f.raised = ex;
      int st = AsyncUnwind.run(f);
      check("capturing walk installs handler", st == Abi.CONTINUE);
      check("capturing walk restores handler-time CCS",
          "S6Cap.main".equals(CostCentreStack.currentOf(f).ccsPath()));
      check("capturing walk publishes suspension",
          t.stateAcquire() == Thunk.INDIRECTION && t.payload() instanceof ApStack);
      check("capturing walk keeps delivery site",
          ex.raiseCcs() != null
              && "S6Cap.down:S6Cap.main".equals(ex.raiseCcs().ccsPath()));
    } catch (Throwable t) {
      check("capturing walk", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  /** Drain a synchronous unwind frame by frame (mirrors Dispatcher.unwindRaise). */
  private static int drainSync(Fiber f, int st) {
    int guard = 0;
    while (st == Abi.RAISE && f.stackDepthRefs() > 0 && guard++ < 50) {
      st = f.topInfo().code.unwind(f);
    }
    return st;
  }

  // Positive (+): a USER abort through atomically unwinds with the CCS and txn restored.
  private static void positiveStmUserAbort() {
    armProfXc();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("S6Stm", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("S6Stm", "down");
      Fiber f = freshFiber();
      check("stm setup pushes caller", CostCentreStack.pushCcs(f, main));
      check("atomically pushes", AtomicallyFrame.push(f, new Object()));
      check("stm setup pushes callee", CostCentreStack.pushCcs(f, down));
      int st = RaiseOps.raise(f, "stm-boom");
      check("stm abort raises", st == Abi.RAISE);
      st = drainSync(f, st);
      check("stm abort drains", st == Abi.RAISE && f.stackDepthRefs() == 0);
      check("stm abort restores empty CCS",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      check("stm abort restores parent txn", f.currentTxn == null);
      check("stm abort keeps payload",
          f.raised != null && HsException.USER.equals(f.raised.tag()));
    } catch (Throwable t) {
      check("stm user abort", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Positive (+): an STM retry abort unwinds with the CCS restored and -xc naming the site.
  //
  // <p>Boundary (documented, not faked): the retry itself is control
  // transfer and is never stamped; the empty-read-set abort below stamps
  // the abort-time (enclosing) CCS, matching the Slice-4 latest-site-wins
  // rule for re-raises.
  private static void positiveStmRetryAbort() {
    armProfXc();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("S6Retry", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("S6Retry", "down");
      Fiber f = freshFiber();
      check("retry setup pushes caller", CostCentreStack.pushCcs(f, main));
      check("retry atomically pushes", AtomicallyFrame.push(f, new Object()));
      check("retry catchStm pushes",
          CatchStmFrame.push(f, new Object(), new Object()));
      check("retry setup pushes callee", CostCentreStack.pushCcs(f, down));
      int st = f.raise(new HsException(HsException.STM_RETRY, null));
      check("retry raises", st == Abi.RAISE);
      st = drainSync(f, st);
      check("retry abort drains", st == Abi.RAISE && f.stackDepthRefs() == 0);
      check("retry abort restores empty CCS",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      check("retry abort restores parent txn", f.currentTxn == null);
      check("retry abort raises blockedIndefinitely",
          f.raised != null && HsException.USER.equals(f.raised.tag()));
      var body = ProfReportEmitter.xcTrace(f,
          f.raised instanceof HsException h ? h : null);
      check("xc names the abort-time site",
          body.isPresent() && body.get().contains("S6Retry.main"));
      System.out.println("slice6-stm-abort blockedIndefinitely");
    } catch (Throwable t) {
      check("stm retry abort", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): gate OFF keeps every Slice-6 seam inert.
  private static void negativeGateOffSilent() {
    RtsSwitchPoints.resetForTests();
    try {
      CostCentreStack.CostCentre cc =
          CostCentreStack.CostCentre.intern("S6Neg", "down");
      Fiber f = freshFiber();
      check("push inert when off", !CostCentreStack.pushCcs(f, cc));
      check("enterThunk inert when off",
          !CostCentreStack.enterThunk(f, CostCentreStack.EMPTY.push(cc)));
      check("enterCaf inert when off",
          !CostCentreStack.enterCaf(f, CostCentreStack.EMPTY.push(cc)));
      check("enterPap inert when off",
          !CostCentreStack.enterPap(f, CostCentreStack.EMPTY.push(cc)));
      check("noteAlloc silent when off", !CostCentreStack.noteAlloc(f, 64));
      ProfReportEmitter.notePathEntry(CostCentreStack.EMPTY.push(cc), 16);
      check("snapshot samples empty when off",
          ProfReportEmitter.snapshotSamples().isEmpty());
      check("snapshot paths empty when off", ProfReportEmitter.snapshotPaths().isEmpty());
      check("xc empty when off",
          ProfReportEmitter.xcTrace(f, new HsException(HsException.USER, "x")).isEmpty());
      Path dir = Files.createTempDirectory("ccs-neg-slice6");
      Path live = dir.resolve("neg.prof");
      Path tree = dir.resolve("neg-tree.prof");
      boolean liveOff;
      boolean treeOff;
      try {
        liveOff = !ProfReportEmitter.writeLiveProfReport(live, "p");
      } catch (Throwable t) {
        liveOff = false;
      }
      try {
        treeOff = !ProfReportEmitter.writeLiveProfTreeReport(tree, "p");
      } catch (Throwable t) {
        treeOff = false;
      }
      check("live writer off writes nothing", liveOff);
      check("tree writer off writes nothing", treeOff);
      check("off wrote no files", !Files.exists(live) && !Files.exists(tree));
      // Armed: null/empty path inputs record nothing; a negative size is
      // fail-closed to 0 bytes with the tick still recorded (mirroring
      // noteEntry), and non-positive path allocs record nothing at all.
      armProfXc();
      try {
        ProfReportEmitter.notePathEntry(null, 16);
        ProfReportEmitter.notePathEntry(CostCentreStack.EMPTY, 16);
        check("null/empty path inputs record nothing",
            pathOf(ProfReportEmitter.snapshotPaths(), "S6Neg.down") == null);
        ProfReportEmitter.notePathEntry(CostCentreStack.EMPTY.push(cc), -5);
        var clamped = pathOf(ProfReportEmitter.snapshotPaths(), "S6Neg.down");
        check("negative path size clamps to zero alloc",
            clamped != null && clamped.ticks() == 1 && clamped.allocBytes() == 0
                && clamped.entries() == 1);
        ProfReportEmitter.notePathAlloc(null, 16);
        ProfReportEmitter.notePathAlloc(CostCentreStack.EMPTY, 16);
        ProfReportEmitter.notePathAlloc(CostCentreStack.EMPTY.push(cc), -5);
        ProfReportEmitter.notePathAlloc(CostCentreStack.EMPTY.push(cc), 0);
        var still = pathOf(ProfReportEmitter.snapshotPaths(), "S6Neg.down");
        check("path alloc refusals add no bytes",
            still != null && still.allocBytes() == 0 && still.ticks() == 1);
      } finally {
        RtsSwitchPoints.resetForTests();
      }
    } catch (Throwable t) {
      check("gate-off silent", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Negative (-): malformed tree-writer and path-sample inputs fail closed.
  private static void negativeWriterRefusals() {
    Path dir;
    try {
      dir = Files.createTempDirectory("ccs-negw-slice6");
    } catch (Throwable t) {
      check("neg writer tmp dir", false, t);
      return;
    }
    Path out = dir.resolve("neg.prof");
    armProfXc();
    try {
      expectThrow("tree writer null path refused",
          () -> {
            try {
              ProfReportEmitter.writeLiveProfTreeReport(null, "p");
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      expectThrow("tree writer empty prog refused",
          () -> {
            try {
              ProfReportEmitter.writeLiveProfTreeReport(out, "");
            } catch (java.io.IOException e) {
              throw new IllegalArgumentException(e);
            }
          });
      expectThrow("path sample null path refused",
          () -> new ProfReportEmitter.PathSample(null, 1, 0, 0, 0));
      expectThrow("path sample empty path refused",
          () -> new ProfReportEmitter.PathSample("", 1, 0, 0, 0));
      expectThrow("path sample shallow depth refused",
          () -> new ProfReportEmitter.PathSample("M.c", 0, 0, 0, 0));
      expectThrow("path sample negative ticks refused",
          () -> new ProfReportEmitter.PathSample("M.c", 1, -1, 0, 0));
      expectThrow("path sample negative alloc refused",
          () -> new ProfReportEmitter.PathSample("M.c", 1, 0, -1, 0));
      expectThrow("path sample negative entries refused",
          () -> new ProfReportEmitter.PathSample("M.c", 1, 0, 0, -1));
      // An empty snapshot still writes a valid totals-only tree report.
      check("empty tree report writes",
          ProfReportEmitter.writeLiveProfTreeReport(out, "empty6"));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("empty tree totals are zero",
          text.contains("CALL PATH") && text.contains("TOTAL\t-\t100.0\t100.0\t0\t0\t0"));
      check("hot thunk names no profiling", hotPathsClean());
    } catch (Throwable t) {
      check("writer refusals", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  private static boolean hotPathsClean() {
    String[] hot = {"Thunk", "ThunkUpdate", "ThunkClosureSizeOps", "ThunkPapLayout"};
    String[] tokens = {"CostCentre", "ProfReport", "isProfilingEnabled", "isXcEnabled",
        "noteAlloc", "notePathEntry", "notePathAlloc", "snapshotPaths", "unwindAsyncStep"};
    try {
      var loader = CcsProfSlice6Check.class.getClassLoader();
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
      for (String prefix : new String[] {"Pap", "ThunkPap"}) {
        // Pap-family classes live beside Thunk; scan any that exist.
        for (String name : new String[] {"Pap", "PapEntry", "PapLayout"}) {
          if (!name.startsWith(prefix)) {
            continue;
          }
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
      }
      return true;
    } catch (Throwable t) {
      System.out.println("  hot-path scan failed: " + t);
      return false;
    }
  }

  // Negative (-): corrupt and truncated SetCcsFrame faults the fiber (INV-QUAL-003).
  private static void negativeCorruptFrames() {
    armProfXc();
    try {
      // Corrupt residue under the Info: sync return faults.
      Fiber f = freshFiber();
      if (!f.reserve(0, 2)) {
        check("corrupt reserve", false);
        return;
      }
      f.pushR("not-a-ccs");
      f.pushInfo(CostCentreStack.SetCcsFrame.frame());
      int st = CostCentreStack.SetCcsFrame.frame().code.run(0, f);
      check("corrupt return faults", st == Abi.FAULT);
      check("corrupt return names the frame",
          f.faultMessage() != null && f.faultMessage().contains("SETCCS"));
      // Corrupt residue: sync unwind faults.
      Fiber g = freshFiber();
      if (!g.reserve(0, 2)) {
        check("corrupt unwind reserve", false);
        return;
      }
      g.pushR("not-a-ccs");
      g.pushInfo(CostCentreStack.SetCcsFrame.frame());
      g.raised = new HsException(HsException.USER, "unwind-boom");
      int su = CostCentreStack.SetCcsFrame.frame().code.unwind(g);
      check("corrupt unwind faults", su == Abi.FAULT);
      check("corrupt unwind names the frame",
          g.faultMessage() != null && g.faultMessage().contains("SETCCS"));
      // Truncated frame (Info with no saved stack): faults, never throws.
      Fiber h = freshFiber();
      if (!h.reserve(0, 1)) {
        check("truncated reserve", false);
        return;
      }
      h.pushInfo(CostCentreStack.SetCcsFrame.frame());
      int sr = CostCentreStack.SetCcsFrame.frame().code.run(0, h);
      check("truncated return faults", sr == Abi.FAULT);
      check("truncated return is fail-closed",
          h.faultMessage() != null && h.faultMessage().contains("truncated"));
      Fiber i = freshFiber();
      if (!i.reserve(0, 1)) {
        check("truncated unwind reserve", false);
        return;
      }
      i.pushInfo(CostCentreStack.SetCcsFrame.frame());
      i.raised = new HsException(HsException.USER, "truncated-boom");
      int si;
      try {
        si = CostCentreStack.SetCcsFrame.frame().code.unwind(i);
      } catch (RuntimeException e) {
        check("truncated unwind never throws", false, e);
        return;
      }
      check("truncated unwind faults", si == Abi.FAULT);
      // Corrupt frame under a real async walk faults (zero-allocation leg).
      Fiber j = freshFiber();
      if (!j.reserve(0, 2)) {
        check("async corrupt reserve", false);
        return;
      }
      j.pushR("not-a-ccs");
      j.pushInfo(CostCentreStack.SetCcsFrame.frame());
      j.deliveringAsync = true;
      j.raised = new HsException(HsException.USER, "async-corrupt");
      int sj = AsyncUnwind.run(j);
      check("async corrupt faults", sj == Abi.FAULT);
      check("async corrupt names the frame",
          j.faultMessage() != null && j.faultMessage().contains("SETCCS"));
      // Truncated frame under a real async walk faults (capturing leg).
      Fiber k = freshFiber();
      if (!k.reserve(0, 1)) {
        check("async truncated reserve", false);
        return;
      }
      k.pushInfo(CostCentreStack.SetCcsFrame.frame());
      k.deliveringAsync = true;
      k.raised = new HsException(HsException.USER, "async-truncated");
      int sk;
      try {
        sk = AsyncUnwind.run(k);
      } catch (RuntimeException e) {
        check("async truncated never throws", false, e);
        return;
      }
      check("async truncated faults", sk == Abi.FAULT);
      check("async truncated names truncation",
          k.faultMessage() != null && k.faultMessage().contains("truncated"));
    } catch (Throwable t) {
      check("corrupt frames", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: the exact fixed defect — the async unwind leaked the raised CCS.
  private static void regressionAsyncCcsLeak() {
    armProfXc();
    try {
      CostCentreStack.CostCentre main =
          CostCentreStack.CostCentre.intern("S6Leak", "main");
      CostCentreStack.CostCentre down =
          CostCentreStack.CostCentre.intern("S6Leak", "down");
      Fiber f = freshFiber();
      check("leak setup pushes caller", CostCentreStack.pushCcs(f, main));
      check("leak setup pushes callee", CostCentreStack.pushCcs(f, down));
      HsException ex = new HsException(HsException.USER, "leak-boom");
      CostCentreStack.stampRaiseSite(f, ex);
      f.deliveringAsync = true;
      f.raised = ex;
      // Pre-fix this walk popped both SetCcsFrame slots without restoring,
      // so the carrier kept "S6Leak.down:S6Leak.main" past the bottom.
      int st = AsyncUnwind.run(f);
      check("leak unwind runs to bottom", st == Abi.FAULT);
      check("leak fixed: carrier is empty, not stale",
          CostCentreStack.currentOf(f) == CostCentreStack.EMPTY);
      // The raise-site snapshot still renders the true site (Slice-4 policy).
      var body = ProfReportEmitter.xcTrace(f, ex);
      check("leak fixed: xc names the true site, not the empty stack",
          body.isPresent() && body.get().contains("S6Leak.down:S6Leak.main"));
    } catch (Throwable t) {
      check("async ccs leak", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
  }

  // Regression: frozen Slice-1/2/3/4/5 surfaces neighboring this delta stay green.
  private static void regressionNeighbors() {
    // Slice-3 totals invariant: two pushes record exactly 2/32/2.
    armProfXc();
    try {
      CostCentreStack.CostCentre a =
          CostCentreStack.CostCentre.intern("S6Lib", "down");
      CostCentreStack.CostCentre b =
          CostCentreStack.CostCentre.intern("S6Main", "main");
      Fiber f = freshFiber();
      check("neighbor pushes", CostCentreStack.pushCcs(f, a) && CostCentreStack.pushCcs(f, b));
      Path dir = Files.createTempDirectory("ccs-neigh-slice6");
      Path out = dir.resolve("neigh.prof");
      check("neighbor live writes", ProfReportEmitter.writeLiveProfReport(out, "neigh"));
      String text = Files.readString(out, StandardCharsets.UTF_8);
      check("neighbor totals invariant",
          text.contains("TOTAL\t-\t100.0\t100.0\t2\t32\t2"));
      check("neighbor rows name centres",
          text.contains("down\tS6Lib\t") && text.contains("main\tS6Main\t"));
    } catch (Throwable t) {
      check("neighbor totals", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    // Slice-5 constructor estimates and noteAlloc boundary.
    try {
      check("single word body is 16 bytes",
          Codegen.constructorChargeBytes(List.of(Jstg.Rep.INT)) == 16L);
      check("noteAlloc descriptor present",
          Codegen.MT_NOTE_ALLOC != null
              && Codegen.CD_CCS.toString().contains("CostCentreStack"));
    } catch (Throwable t) {
      check("neighbor estimates", false, t);
    }
    // Slice-4 GHC writer shape and scope parsing.
    check("fprof-auto still arms backend flag",
        CcsProfPhaseHook.compileJvmArgsFor(List.of("-fprof-auto"))
            .equals(List.of("-Dghcjvm.codegen.prof=true")));
    check("bare prof still publishes none scope",
        CcsProfPhaseHook.compileJvmScopeArgsFor(List.of("-prof"))
            .equals(List.of("-Dghcjvm.codegen.profScope=none")));
    check("shared CAF centre is CAF", "CAF".equals(Codegen.CAF_CENTRE_NAME));
    // Slice-4 raise-site snapshot and shared-retry refusal.
    armProfXc();
    try {
      Fiber f = freshFiber();
      CostCentreStack.CostCentre libDown =
          CostCentreStack.CostCentre.intern("S6Lib", "down");
      check("neighbor pushes nested", CostCentreStack.pushCcs(f, libDown));
      Object boom = new Object();
      check("neighbor raises", RaiseOps.raise(f, boom) == Abi.RAISE);
      check("neighbor stamps site",
          f.raised != null && f.raised.raiseCcs() != null
              && "S6Lib.down".equals(f.raised.raiseCcs().ccsPath()));
      CostCentreStack.stampRaiseSite(freshFiber(), HsException.STM_RETRY_SHARED);
      check("shared retry never stamped",
          HsException.STM_RETRY_SHARED.raiseCcs() == null);
    } catch (Throwable t) {
      check("neighbor snapshot", false, t);
    } finally {
      RtsSwitchPoints.resetForTests();
    }
    RtsSwitchPoints.resetForTests();
    check("gates default off",
        !RtsSwitchPoints.isProfilingEnabled() && !RtsSwitchPoints.isXcEnabled());
    check("carrier defaults empty", freshFiber().currentCcs == CostCentreStack.EMPTY);
    // -xc to stderr still renders over the live carrier (Slice-1/3 seam, frozen).
    PrintStream savedErr = System.err;
    ByteArrayOutputStream errBuf = new ByteArrayOutputStream();
    try {
      Fiber h = freshFiber();
      CostCentreStack.CostCentre leaf =
          CostCentreStack.CostCentre.intern("S6Lib", "leaf");
      h.currentCcs = CostCentreStack.EMPTY.push(leaf);
      h.raised = new HsException(HsException.USER, "boom");
      RtsSwitchPoints.setXcEnabled(true);
      System.setErr(new PrintStream(errBuf, true, StandardCharsets.UTF_8));
      check("xc prints to stderr", ProfReportEmitter.emitUncaughtToStderr(h));
      check("xc names nested ccs",
          errBuf.toString(StandardCharsets.UTF_8).contains("S6Lib.leaf"));
    } catch (Throwable t) {
      check("neighbor xc", false, t);
    } finally {
      System.setErr(savedErr);
      RtsSwitchPoints.resetForTests();
    }
  }

  public static void main(String[] args) throws Exception {
    RtsSwitchPoints.resetForTests();
    setCodegenProf(false);
    try {
      Compiled[] compiled = positiveThreeModuleCompile();
      positiveThreeModuleRun(compiled);
      positiveZeroAllocCaf();
      positivePapInheritance();
      positiveThrowToUnwind();
      positiveMaskedAsyncToHandler();
      positiveCapturingWalk();
      positiveStmUserAbort();
      positiveStmRetryAbort();
      negativeGateOffSilent();
      negativeWriterRefusals();
      negativeCorruptFrames();
      regressionAsyncCcsLeak();
      regressionNeighbors();
    } finally {
      RtsSwitchPoints.resetForTests();
      System.clearProperty(Codegen.PROF_SCOPE_PROPERTY);
      setCodegenProf(false);
    }
    System.out.println("ccs-prof-slice6 " + checks + " checks failures " + failures);
    if (failures != 0) {
      throw new AssertionError(failures + " of " + checks + " failed");
    }
  }
}
