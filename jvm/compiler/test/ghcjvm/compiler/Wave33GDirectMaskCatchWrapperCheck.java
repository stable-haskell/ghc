// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Bind;
import ghcjvm.compiler.Jstg.BindGroup;
import ghcjvm.compiler.Jstg.Binder;
import ghcjvm.compiler.Jstg.CaseE;
import ghcjvm.compiler.Jstg.Closure;
import ghcjvm.compiler.Jstg.ConE;
import ghcjvm.compiler.Jstg.ConRhs;
import ghcjvm.compiler.Jstg.Constructor;
import ghcjvm.compiler.Jstg.Doc;
import ghcjvm.compiler.Jstg.Expr;
import ghcjvm.compiler.Jstg.External;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TyConEntry;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.rts.Abi;
import ghcjvm.rts.AsyncHarness;
import ghcjvm.rts.BigNatOps;
import ghcjvm.rts.Con;
import ghcjvm.rts.Dispatcher;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.HsException;
import ghcjvm.rts.Info;
import ghcjvm.rts.Json;
import ghcjvm.rts.Linker;
import ghcjvm.rts.Loader;
import ghcjvm.rts.MVar;
import ghcjvm.rts.Stop;
import java.lang.classfile.ClassFile;
import java.lang.classfile.CodeElement;
import java.lang.classfile.MethodModel;
import java.lang.classfile.instruction.InvokeInstruction;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * Wave 33G Gate-1 check: 1-level mask-wrapper inlining inside {@code catch#}
 * ({@code bracket_} / {@code finally} / {@code onException} frames).
 *
 * <p>A GHC-faithful frame binds, in nested single-bind non-recursive
 * {@code LetE}s, a handler, a local {@code [VOID]} inner closure, and a
 * 1-node wrapper action ({@code action = \s -> unmaskAsyncExceptions# inner s}
 * or {@code unmaskAsyncExceptions# inner GHC.Internal.Prim.void#}) used only
 * as the {@code catch#} action. Wave 33G records the wrapper and inlines its
 * mask toggle around the inner invocation: no {@code b_action$direct} worker
 * runs on the hot path, and a single-use inner closure allocates no heap
 * {@code Pap} on the hot path either (only its cold {@code !tryEnterApplyDirect}
 * arm builds one). Direct action/handler calls run under {@code
 * Fiber.tryEnterApplyDirect} (256-deep under fast gates per {@code
 * Fiber.MAX_APPLY_DIRECT_DEPTH}, 24-deep otherwise), and return
 * continuations enter {@code Fiber.tryEnterBoundedTail} directly.
 */
public final class Wave33GDirectMaskCatchWrapperCheck {
  private Wave33GDirectMaskCatchWrapperCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    maskWrapperEmission();
    deepBracketExact();
    deepFallback300();
    blockThrowToMasked();
    multiUseInner();
    globalVoidTokenWrapper();
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("wave33g-direct-mask-catch-wrapper-cases ok");
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  // ------------------------------------------------------------ JSTG builders

  private static Ident gid(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "v");
    m.put("unit", unit);
    return new Ident(Json.render(m), "binding", unit, module, "v", name, null, -1);
  }

  private static Ident lid(String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "binding");
    m.put("name", name);
    m.put("ns", "v");
    return new Ident(Json.render(m), "binding", null, null, "v", name, null, 0);
  }

  private static Ident conIdent(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "constructor");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "d");
    m.put("unit", unit);
    return new Ident(Json.render(m), "constructor", unit, module, "d", name, null, -1);
  }

  private static Ident tyconId(String unit, String module, String name) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", "tycon");
    m.put("module", module);
    m.put("name", name);
    m.put("ns", "t");
    m.put("unit", unit);
    return new Ident(Json.render(m), "tycon", unit, module, "t", name, null, -1);
  }

  private static Binder topBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, true);
  }

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static Binder voidBinder(Ident id) {
    return new Binder(id, List.of(), false);
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

  private static Bind fun(Ident id, List<Binder> formals, List<Rep> typeReps, Expr body) {
    return new Bind(topBinder(id, typeReps),
        new Closure("reentrant", "none", List.of(), formals, body, typeReps, false));
  }

  // ------------------------------------------------------------ module harness

  private static final String EXC_UNIT = "u";
  private static final String EXC_MOD = "W33GExc";

  private static Ident gId(String name) {
    return gid(EXC_UNIT, EXC_MOD, name);
  }

  private static Ident gLocal(String name) {
    return lid("w33g-x-" + name);
  }

  private static Ident gBoxCon() {
    return conIdent(EXC_UNIT, EXC_MOD, "LBox");
  }

  private static Ident gBoxTy() {
    return tyconId(EXC_UNIT, EXC_MOD, "LBoxT");
  }

  private static Ident gMkSoloCon() {
    return conIdent("ghc-internal", "GHC.Internal.Types", "MkSolo#");
  }

  private static ConE gBox(int value) {
    return new ConE(gBoxCon(), List.of(new LitArg(intLit(Integer.toString(value)))), List.of());
  }

  private static Map<String, Constructor> gCtors() {
    Map<String, Constructor> out = new LinkedHashMap<>();
    Constructor box = new Constructor(gBoxCon(), gBoxTy(), 1, 1, List.of(Rep.INT), null);
    out.put(box.id().key(), box);
    Constructor solo = new Constructor(gMkSoloCon(), gBoxTy(), 1, 1, List.of(Rep.LIFTED), "tuple");
    out.put(solo.id().key(), solo);
    return out;
  }

  private static Map<String, TyConEntry> gTycons(Map<String, Constructor> ctors) {
    Map<String, TyConEntry> out = new LinkedHashMap<>();
    out.put(gBoxTy().key(), new TyConEntry(gBoxTy(), List.of(gBoxCon()), List.of(1)));
    return out;
  }

  private record GProgram(Doc doc, Map<String, byte[]> files) {}

  private static GProgram compileG(String tag, List<Bind> binds) throws Exception {
    return compileG(tag, binds, Map.of());
  }

  private static GProgram compileG(String tag, List<Bind> binds,
      Map<String, External> externals) throws Exception {
    Map<String, Constructor> ctors = gCtors();
    Doc doc = new Doc(EXC_UNIT, EXC_MOD, List.of(), new ArrayList<Item>(List.of(new BindGroup(false, binds))), ctors,
        gTycons(ctors), externals,
        new Interface("cccccccccccccccccccccccccccccccc", Map.of()));
    String json = Writer.write(doc);
    Path dir = Files.createTempDirectory("w33g-" + tag);
    Path path = dir.resolve(EXC_MOD + ".jstg.json");
    Files.writeString(path, json);
    Map<String, byte[]> files = Main.compile(List.of(path));
    return new GProgram(doc, files);
  }

  private static byte[] gClassBytes(GProgram prog) {
    byte[][] found = new byte[1][];
    String[] name = new String[1];
    for (Map.Entry<String, byte[]> e : prog.files().entrySet()) {
      if (e.getKey().endsWith(".class") && e.getKey().contains("W33GExc")) {
        if (found[0] == null || e.getValue().length > found[0].length) {
          found[0] = e.getValue();
          name[0] = e.getKey();
        }
      }
    }
    if (found[0] == null) {
      throw new IllegalStateException("no W33GExc class in " + prog.files().keySet());
    }
    String className = name[0].substring(0, name[0].length() - ".class".length());
    try {
      Loader.check(className, className, found[0]);
      check("w33g: exc class passes Loader.check", true, "");
    } catch (Loader.Rejected rej) {
      check("w33g: exc class passes Loader.check", false, String.valueOf(rej));
    }
    return found[0];
  }

  private static boolean hasInvoke(byte[] bytes, String owner, String name) throws Exception {
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().equals(owner)
            && inv.method().name().stringValue().equals(name)) {
          return true;
        }
      }
    }
    return false;
  }

  private static int countInvokes(byte[] bytes, String ownerPrefix, String namePrefix)
      throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().owner().asInternalName().startsWith(ownerPrefix)
            && inv.method().name().stringValue().startsWith(namePrefix)) {
          n++;
        }
      }
    }
    return n;
  }

  private static int countDirectInvokes(byte[] bytes) throws Exception {
    int n = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv
            && inv.method().name().stringValue().endsWith("$direct")) {
          n++;
        }
      }
    }
    return n;
  }

  private static int countPapFlat(byte[] bytes) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/Pap", "of")
        - countInvokes(bytes, "ghcjvm/rts/Pap", "ofFunction");
  }

  private static int countPapShared(byte[] bytes) throws Exception {
    return countInvokes(bytes, "ghcjvm/rts/Pap", "unsafeSharingEnv")
        + countInvokes(bytes, "ghcjvm/rts/Pap", "seal");
  }

  private static boolean isFiberGrant(InvokeInstruction inv) {
    return inv.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
        && inv.method().name().stringValue().startsWith("tryEnter");
  }

  /**
   * Wave 33G: per-method hot/cold split of flat {@code Pap.of*} builds at
   * the first {@code Fiber.tryEnter*} grant. Phase-1 (hot) constructions
   * always precede body emission in a method, so {@code of*} invokes before
   * the first grant are hot-path allocations while later ones sit in cold
   * fallback arms. Returns {@code [hot, cold]}.
   */
  private static int[] countPapHotCold(byte[] bytes) throws Exception {
    int hot = 0;
    int cold = 0;
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty()) {
        continue;
      }
      boolean seenGrant = false;
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (!(el instanceof InvokeInstruction inv)) {
          continue;
        }
        if (!seenGrant && isFiberGrant(inv)) {
          seenGrant = true;
        }
        String owner = inv.method().owner().asInternalName();
        String mname = inv.method().name().stringValue();
        if (owner.equals("ghcjvm/rts/Pap") && mname.startsWith("of")
            && !mname.startsWith("ofFunction")) {
          if (seenGrant) {
            cold++;
          } else {
            hot++;
          }
        }
      }
    }
    return new int[] {hot, cold};
  }

  private static Fiber freshFiber() {
    return new Fiber(Abi.DEFAULT_FUEL, 1 << 20, false);
  }

  private static int pump(Fiber f) {
    int status = Dispatcher.run(f);
    while (status == Abi.YIELD) {
      status = Dispatcher.run(f);
    }
    return status;
  }

  private record WorkerWindows(int count, java.util.Set<String> callees) {}

  /**
   * Wave 33G: Pap-free {@code tryEnterApplyDirect} windows inside {@code
   * $direct} worker methods (the live worker-to-worker hot path).
   * Block-to-twin and runDirect entries carry no grant and are excluded, so
   * the count is exactly the live cross-worker direct calls. Throws when a
   * {@code Pap} is built between a grant and its direct call.
   */
  private static WorkerWindows workerWindows(byte[] bytes) throws Exception {
    int n = 0;
    java.util.Set<String> callees = new java.util.TreeSet<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty() || !m.methodName().stringValue().endsWith("$direct")) {
        continue;
      }
      boolean armed = false;
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (!(el instanceof InvokeInstruction inv)) {
          continue;
        }
        String iname = inv.method().name().stringValue();
        if (inv.method().owner().asInternalName().equals("ghcjvm/rts/Fiber")
            && iname.equals("tryEnterApplyDirect")) {
          armed = true;
        } else if (armed && iname.endsWith("$direct")) {
          n++;
          callees.add(iname);
          armed = false;
        } else if (armed && inv.method().owner().asInternalName().equals("ghcjvm/rts/Pap")) {
          throw new IllegalStateException(
              "Pap construction on worker hot path in " + m.methodName().stringValue());
        }
      }
    }
    return new WorkerWindows(n, callees);
  }

  /**
   * Wave 33G: names of wrapper-action {@code $direct} workers: a worker
   * that pushes a {@code MaskFrame} and then applies, with no grant and no
   * nested {@code $direct} call. The inlined (dead) action worker has this
   * shape; a non-inlined (live) one would be reached from a worker window.
   */
  private static java.util.Set<String> actionWorkerNames(byte[] bytes) throws Exception {
    java.util.Set<String> out = new java.util.TreeSet<>();
    for (MethodModel m : ClassFile.of().parse(bytes).methods()) {
      if (m.code().isEmpty() || !m.methodName().stringValue().endsWith("$direct")) {
        continue;
      }
      boolean push = false;
      boolean grant = false;
      boolean directOut = false;
      for (CodeElement el : new ArrayList<>(m.code().get().elementList())) {
        if (el instanceof InvokeInstruction inv) {
          String iname = inv.method().name().stringValue();
          String owner = inv.method().owner().asInternalName();
          if (owner.equals("ghcjvm/rts/MaskFrame") && iname.equals("push")) {
            push = true;
          }
          if (owner.equals("ghcjvm/rts/Fiber") && iname.startsWith("tryEnter")) {
            grant = true;
          }
          if (iname.endsWith("$direct")) {
            directOut = true;
          }
        }
      }
      if (push && !grant && !directOut) {
        out.add(m.methodName().stringValue());
      }
    }
    return out;
  }

  /**
   * Wave 33G: no {@code b_action$direct} on the hot path. Every recorded
   * wrapper-action worker must exist (the test shape really contains a
   * wrapper) and no worker-to-worker window may target one.
   */
  private static void checkNoActionOnHotPath(byte[] bytes, String what) throws Exception {
    WorkerWindows ww = workerWindows(bytes);
    java.util.Set<String> actions = actionWorkerNames(bytes);
    check("w33g: " + what + " contains wrapper-action workers", !actions.isEmpty(),
        "actions=" + actions);
    java.util.Set<String> hit = new java.util.TreeSet<>(ww.callees());
    hit.retainAll(actions);
    check("w33g: " + what + " has no b_action$direct on the hot path", hit.isEmpty(),
        "hit=" + hit + " callees=" + ww.callees());
  }

  private static Fiber runGEntry(Linker linker, String name, int arity, List<String> argReps,
      List<String> resultReps, Object[] args) throws Exception {
    Info entry = linker.link(EXC_MOD, name, arity, argReps, resultReps);
    Fiber f = new Fiber(50_000, 1 << 18, true);
    f.pushInfo(Stop.frame(0, 1));
    for (int i = 0; i < args.length; i++) {
      f.r[i] = args[i];
    }
    f.next = entry;
    f.asyncHarness = new AsyncHarness();
    int st = pump(f);
    if (st != Abi.DONE) {
      throw new IllegalStateException(
          name + ": expected DONE, got " + st + " fault=" + f.faultMessage());
    }
    if (f.directDepth != 0) {
      throw new IllegalStateException(name + ": directDepth=" + f.directDepth);
    }
    if (f.mask != Abi.UNMASKED) {
      throw new IllegalStateException(name + ": mask=" + f.mask);
    }
    if (f.stackDepthRefs() != 0) {
      throw new IllegalStateException(name + ": stackDepthRefs=" + f.stackDepthRefs());
    }
    if (f.stackDepthWords() != 0) {
      throw new IllegalStateException(name + ": stackDepthWords=" + f.stackDepthWords());
    }
    return f;
  }

  /**
   * Scrutinize a single-{@code LBox} primop result and rebox the payload,
   * preserving the exact value (mirrors the Wave30G mask/catch case
   * template).
   */
  private static Expr boxCase(Expr scrut, String tag, int ord) {
    Ident ds = gLocal(tag + "Ds" + ord);
    Ident v = gLocal(tag + "V" + ord);
    return new CaseE(scrut, localBinder(ds, LIFTED),
        new AltType("alg", 0, gBoxTy(), null),
        List.of(new Alt("data", gBoxCon(), null, List.of(localBinder(v, INT)),
            new ConE(gBoxCon(), List.of(new VarArg(v)), List.of()))));
  }

  /** Handler body that re-raises the boxed payload incremented by one. */
  private static Expr incrReraise(Ident eK, Ident scK, int ord) {
    Ident vK = gLocal("v" + ord);
    Ident wK = gLocal("w" + ord);
    Ident bwK = gLocal("bw" + ord);
    Expr raise = new LetE(false, false,
        List.of(new Bind(localBinder(bwK, LIFTED),
            new ConRhs("none", gBoxCon(), List.of(new VarArg(wK)), List.of()))),
        new OpE(primop("raiseIO#"), List.of(new VarArg(bwK), new VarArg(scK)), LIFTED, null));
    Expr add = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(vK), new LitArg(intLit("1"))),
            List.of(Rep.INT), null),
        localBinder(wK, INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), raise)));
    return new CaseE(new App(eK, List.of()), localBinder(gLocal("scr" + ord), LIFTED),
        new AltType("alg", 0, gBoxTy(), null),
        List.of(new Alt("data", gBoxCon(), null, List.of(localBinder(vK, INT)), add)));
  }

  /**
   * Wave 33G: one GHC-faithful bracket frame with three nested single-bind
   * non-recursive {@code LetE}s ({@code let hK in let iK in let aK in
   * catch#}).
   *
   * <pre>
   * lvlK = \sK -> let mK = \saK -> let hK = \eK scK -> HBODY
   *                                 in let iK = \siK -> nextFrame siK
   *                                 in let aK = \sbK -> unmask# iK sbK
   *                                 in case catch# aK hK saK of LBox v -&gt; LBox v
   *                in case mask# mK sK of LBox v -&gt; LBox v
   * </pre>
   *
   * <p>Nested single-bind lets are the only admissible NonRec shape (the
   * reader and Admission refuse sibling references in one multi-bind
   * NonRec {@code LetE}). {@code aK} is a single-use {@code [VOID]}
   * mask-wrapper action (heap {@code Pap} elided, toggle inlined at the
   * {@code catch#} site); {@code iK} is referenced from the nested action
   * body, so it stays materialized while the wrapper toggle still inlines
   * around the direct inner call; {@code hK} is the materialized
   * {@code [REF, VOID]} handler.
   */
  private static Bind gLevelNested(int k, Ident nextFrame, boolean raising) {
    Ident sK = gLocal("ns" + k);
    Ident saK = gLocal("nsa" + k);
    Ident sbK = gLocal("nsb" + k);
    Ident siK = gLocal("nsi" + k);
    Ident eK = gLocal("ne" + k);
    Ident scK = gLocal("nsc" + k);
    Ident mK = gLocal("nm" + k);
    Ident aK = gLocal("na" + k);
    Ident iK = gLocal("ni" + k);
    Ident hK = gLocal("nh" + k);
    Closure innerCl = new Closure("reentrant", "none", List.of(), List.of(voidBinder(siK)),
        new App(nextFrame, List.of(new VarArg(siK))), LIFTED, false);
    Closure actionCl = new Closure("reentrant", "none", List.of(iK), List.of(voidBinder(sbK)),
        new OpE(primop("unmaskAsyncExceptions#"),
            List.of(new VarArg(iK), new VarArg(sbK)), LIFTED, null),
        LIFTED, false);
    Expr handlerBody = raising ? incrReraise(eK, scK, 1000 + k) : gBox(-1);
    Closure handlerCl = new Closure("reentrant", "none", List.of(),
        List.of(localBinder(eK, LIFTED), voidBinder(scK)), handlerBody, LIFTED, false);
    Expr catches = boxCase(new OpE(primop("catch#"),
        List.of(new VarArg(aK), new VarArg(hK), new VarArg(saK)), LIFTED, null), "nc" + k, k);
    Expr frameBody = new LetE(false, false, List.of(new Bind(localBinder(hK, LIFTED), handlerCl)),
        new LetE(false, false, List.of(new Bind(localBinder(iK, LIFTED), innerCl)),
            new LetE(false, false, List.of(new Bind(localBinder(aK, LIFTED), actionCl)), catches)));
    Closure mCl =
        new Closure("reentrant", "none", List.of(), List.of(voidBinder(saK)), frameBody, LIFTED,
            false);
    Expr lvlBody = new LetE(false, false, List.of(new Bind(localBinder(mK, LIFTED), mCl)),
        boxCase(new OpE(primop("maskAsyncExceptions#"),
            List.of(new VarArg(mK), new VarArg(sK)), LIFTED, null), "nm" + k, k));
    return fun(gId("nlvl" + k), List.of(voidBinder(sK)), LIFTED, lvlBody);
  }

  private static List<Bind> gBinds(int levels, boolean raising, Ident termAction) {
    List<Bind> binds = new ArrayList<>();
    for (int k = levels - 1; k >= 0; k--) {
      Ident inner = k == levels - 1 ? termAction : gId("nlvl" + (k + 1));
      binds.add(gLevelNested(k, inner, raising));
    }
    return binds;
  }

  private static Bind terminalBox(String name, int value) {
    Ident s = gLocal(name + "S");
    return fun(gId(name), List.of(voidBinder(s)), LIFTED, gBox(value));
  }

  private static Bind terminalRaise(String name, int value) {
    Ident s = gLocal(name + "S");
    Ident b = gLocal(name + "B");
    return fun(gId(name), List.of(voidBinder(s)), LIFTED,
        new LetE(false, false,
            List.of(new Bind(localBinder(b, LIFTED),
                new ConRhs("none", gBoxCon(), List.of(new LitArg(intLit(Integer.toString(value)))),
                    List.of()))),
            new OpE(primop("raiseIO#"), List.of(new VarArg(b), new VarArg(s)), LIFTED, null)));
  }

  // ------------------------------------------------------------ Test 1: emission

  /**
   * Test 1 (bytecode and allocation): a 3-level GHC-faithful {@code
   * bracket_} nest in nested-{@code LetE} form (the only admissible NonRec
   * shape). The wrapper action's {@code b_action$direct} must vanish from
   * the hot path, the action {@code Pap} ({@code ofR1}) is never built at
   * all, direct calls run under {@code tryEnterApplyDirect} (no {@code
   * tryEnterDirect}), and the hot/cold {@code Pap.of*} split shows handler
   * plus the materialized inner hot.
   */
  private static void maskWrapperEmission() {
    try {
      // Nested normal-return nest.
      List<Bind> bindsN = new ArrayList<>(gBinds(3, false, gId("ntermN")));
      bindsN.add(terminalBox("ntermN", 7));
      Ident runNS = gLocal("nrunNS");
      bindsN.add(fun(gId("nrunN"), List.of(voidBinder(runNS)), LIFTED,
          new App(gId("nlvl0"), List.of(new VarArg(runNS)))));
      GProgram progN = compileG("emitN", bindsN);
      byte[] classN = gClassBytes(progN);
      check("w33g: nested nest emits live direct calls",
          countDirectInvokes(classN) >= 9, "direct=" + countDirectInvokes(classN));
      check("w33g: nested nest Pap count matches 3 hot + 6 cold",
          countPapFlat(classN) == 9, "flat Pap count=" + countPapFlat(classN));
      check("w33g: nested nest builds no action Pap (ofR1)",
          countInvokes(classN, "ghcjvm/rts/Pap", "ofR1") == 0,
          "ofR1=" + countInvokes(classN, "ghcjvm/rts/Pap", "ofR1"));
      check("w33g: nested nest uses no shared Pap envs", countPapShared(classN) == 0,
          "shared=" + countPapShared(classN));
      check("w33g: nested nest uses tryEnterApplyDirect",
          hasInvoke(classN, "ghcjvm/rts/Fiber", "tryEnterApplyDirect"), "no apply-direct grant");
      check("w33g: nested nest uses no tryEnterDirect",
          countInvokes(classN, "ghcjvm/rts/Fiber", "tryEnterDirect") == 0,
          "direct=" + countInvokes(classN, "ghcjvm/rts/Fiber", "tryEnterDirect"));
      int[] hcN = countPapHotCold(classN);
      check("w33g: nested nest hot/cold Pap split is 0 hot + 9 cold",
          hcN[0] == 0 && hcN[1] == 9, "hot=" + hcN[0] + " cold=" + hcN[1]);
      check("w33g: nested nest has 9 worker hot-path windows",
          workerWindows(classN).count() == 9,
          "windows=" + workerWindows(classN).count());
      checkNoActionOnHotPath(classN, "nested nest");
      Linker linkerN = new Linker(progN.files());
      Fiber fN = runGEntry(linkerN, "nrunN", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33g: 3-level nested normal return is exact",
          fN.r[0] instanceof Con.W1 w && w.w0 == 7L, String.valueOf(fN.r[0]));

      // Nested raising nest: terminal raises 100, each handler adds one.
      List<Bind> bindsR = new ArrayList<>(gBinds(3, true, gId("nraiseN")));
      bindsR.add(terminalRaise("nraiseN", 100));
      Ident topE = gLocal("ntopE");
      Ident topS = gLocal("ntopS");
      bindsR.add(fun(gId("ntopH"), List.of(localBinder(topE, LIFTED), voidBinder(topS)), LIFTED,
          new App(topE, List.of())));
      Ident runRS = gLocal("nrunRS");
      bindsR.add(fun(gId("nrunR"), List.of(voidBinder(runRS)), LIFTED,
          new OpE(primop("catch#"), List.of(new VarArg(gId("nlvl0")), new VarArg(gId("ntopH")),
              new VarArg(runRS)), LIFTED, null)));
      GProgram progR = compileG("emitR", bindsR);
      byte[] classR = gClassBytes(progR);
      check("w33g: nested raising nest emits live direct calls",
          countDirectInvokes(classR) >= 9, "direct=" + countDirectInvokes(classR));
      check("w33g: nested raising nest Pap count matches 3 hot + 6 cold",
          countPapFlat(classR) == 9, "flat Pap count=" + countPapFlat(classR));
      check("w33g: nested raising nest builds no action Pap (ofR1)",
          countInvokes(classR, "ghcjvm/rts/Pap", "ofR1") == 0,
          "ofR1=" + countInvokes(classR, "ghcjvm/rts/Pap", "ofR1"));
      int[] hcR = countPapHotCold(classR);
      check("w33g: nested raising nest hot/cold Pap split is 0 hot + 9 cold",
          hcR[0] == 0 && hcR[1] == 9, "hot=" + hcR[0] + " cold=" + hcR[1]);
      check("w33g: nested raising nest has 9 worker hot-path windows",
          workerWindows(classR).count() == 9,
          "windows=" + workerWindows(classR).count());
      checkNoActionOnHotPath(classR, "nested raising nest");
      Linker linkerR = new Linker(progR.files());
      Fiber fR = runGEntry(linkerR, "nrunR", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33g: 3-level nested sync unwind increments to 103",
          fR.r[0] instanceof Con.W1 w2 && w2.w0 == 103L, String.valueOf(fR.r[0]));
    } catch (Throwable t) {
      check("w33g: mask wrapper emission", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 2: 64-deep

  /**
   * Test 2: a 64-deep nested {@code bracket_} in nested-{@code LetE} form,
   * both normal completion and a throw at depth 64. Every level's handler
   * runs exactly once on unwind (100 + 64 = 164), and the fiber is clean on
   * exit (zero direct depth, restored mask, empty explicit stack).
   */
  private static void deepBracketExact() {
    try {
      List<Bind> binds64N = new ArrayList<>(gBinds(64, false, gId("nterm64")));
      binds64N.add(terminalBox("nterm64", 7));
      Ident run64S = gLocal("nrun64S");
      binds64N.add(fun(gId("nrun64"), List.of(voidBinder(run64S)), LIFTED,
          new App(gId("nlvl0"), List.of(new VarArg(run64S)))));
      GProgram prog64N = compileG("deep64N", binds64N);
      byte[] class64N = gClassBytes(prog64N);
      check("w33g: 64-deep nest emits live direct calls",
          countDirectInvokes(class64N) >= 192, "direct=" + countDirectInvokes(class64N));
      check("w33g: 64-deep nest Pap count matches 64 hot + 128 cold",
          countPapFlat(class64N) == 192, "flat Pap count=" + countPapFlat(class64N));
      int[] hc64N = countPapHotCold(class64N);
      check("w33g: 64-deep nest hot/cold Pap split is 0 hot + 192 cold",
          hc64N[0] == 0 && hc64N[1] == 192, "hot=" + hc64N[0] + " cold=" + hc64N[1]);
      check("w33g: 64-deep nest has live worker hot-path windows",
          workerWindows(class64N).count() >= 192,
          "windows=" + workerWindows(class64N).count());
      checkNoActionOnHotPath(class64N, "64-deep nest");
      Linker linker64N = new Linker(prog64N.files());
      Fiber f64N =
          runGEntry(linker64N, "nrun64", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33g: 64-deep normal return is exact",
          f64N.r[0] instanceof Con.W1 w64 && w64.w0 == 7L, String.valueOf(f64N.r[0]));

      List<Bind> binds64R = new ArrayList<>(gBinds(64, true, gId("nraise64")));
      binds64R.add(terminalRaise("nraise64", 100));
      Ident top64E = gLocal("ntop64E");
      Ident top64S = gLocal("ntop64S");
      binds64R.add(fun(gId("ntopH64"),
          List.of(localBinder(top64E, LIFTED), voidBinder(top64S)), LIFTED,
          new App(top64E, List.of())));
      Ident run64RS = gLocal("nrun64RS");
      binds64R.add(fun(gId("nrun64R"), List.of(voidBinder(run64RS)), LIFTED,
          new OpE(primop("catch#"), List.of(new VarArg(gId("nlvl0")),
              new VarArg(gId("ntopH64")), new VarArg(run64RS)), LIFTED, null)));
      GProgram prog64R = compileG("deep64R", binds64R);
      byte[] class64R = gClassBytes(prog64R);
      check("w33g: 64-deep raising nest emits live direct calls",
          countDirectInvokes(class64R) >= 192, "direct=" + countDirectInvokes(class64R));
      check("w33g: 64-deep raising nest Pap count matches 64 hot + 128 cold",
          countPapFlat(class64R) == 192, "flat Pap count=" + countPapFlat(class64R));
      checkNoActionOnHotPath(class64R, "64-deep raising nest");
      Linker linker64R = new Linker(prog64R.files());
      Fiber f64R =
          runGEntry(linker64R, "nrun64R", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33g: 64-deep sync unwind increments to 164",
          f64R.r[0] instanceof Con.W1 w164 && w164.w0 == 164L, String.valueOf(f64R.r[0]));
    } catch (Throwable t) {
      check("w33g: deep bracket exact", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 3: 300-deep fallback

  /**
   * Test 3: a 300-deep nested {@code bracket_} (nested-{@code LetE} form),
   * normal return and synchronous unwind. Past {@code
   * MAX_APPLY_DIRECT_DEPTH} (256, fast gates) or {@code MAX_DIRECT_DEPTH}
   * (24, default mode) the direct grant declines and the cold arm lazily
   * materializes the inner {@code Pap} and applies it, with exact cleanup
   * counts (100 + 300 = 400) and a clean fiber on exit.
   */
  private static void deepFallback300() {
    try {
      List<Bind> binds300N = new ArrayList<>(gBinds(300, false, gId("nterm300")));
      binds300N.add(terminalBox("nterm300", 7));
      Ident run300S = gLocal("run300S");
      binds300N.add(fun(gId("nrun300"), List.of(voidBinder(run300S)), LIFTED,
          new App(gId("nlvl0"), List.of(new VarArg(run300S)))));
      GProgram prog300N = compileG("deep300N", binds300N);
      byte[] class300N = gClassBytes(prog300N);
      check("w33g: 300-deep nest emits live direct calls",
          countDirectInvokes(class300N) >= 900, "direct=" + countDirectInvokes(class300N));
      check("w33g: 300-deep nest Pap count matches 300 hot + 600 cold",
          countPapFlat(class300N) == 900, "flat Pap count=" + countPapFlat(class300N));
      int[] hc300N = countPapHotCold(class300N);
      check("w33g: 300-deep nest hot/cold Pap split is 0 hot + 900 cold",
          hc300N[0] == 0 && hc300N[1] == 900, "hot=" + hc300N[0] + " cold=" + hc300N[1]);
      check("w33g: 300-deep nest has live worker hot-path windows",
          workerWindows(class300N).count() >= 900,
          "windows=" + workerWindows(class300N).count());
      checkNoActionOnHotPath(class300N, "300-deep nest");
      Linker linker300N = new Linker(prog300N.files());
      Fiber f300N =
          runGEntry(linker300N, "nrun300", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33g: 300-deep normal return is exact",
          f300N.r[0] instanceof Con.W1 w300 && w300.w0 == 7L, String.valueOf(f300N.r[0]));

      List<Bind> binds300R = new ArrayList<>(gBinds(300, true, gId("nraise300")));
      binds300R.add(terminalRaise("nraise300", 100));
      Ident top300E = gLocal("top300E");
      Ident top300S = gLocal("top300S");
      binds300R.add(fun(gId("ntopH300"),
          List.of(localBinder(top300E, LIFTED), voidBinder(top300S)), LIFTED,
          new App(top300E, List.of())));
      Ident run300RS = gLocal("run300RS");
      binds300R.add(fun(gId("nrun300R"), List.of(voidBinder(run300RS)), LIFTED,
          new OpE(primop("catch#"), List.of(new VarArg(gId("nlvl0")),
              new VarArg(gId("ntopH300")), new VarArg(run300RS)), LIFTED, null)));
      GProgram prog300R = compileG("deep300R", binds300R);
      byte[] class300R = gClassBytes(prog300R);
      check("w33g: 300-deep raising nest emits live direct calls",
          countDirectInvokes(class300R) >= 900, "direct=" + countDirectInvokes(class300R));
      checkNoActionOnHotPath(class300R, "300-deep raising nest");
      Linker linker300R = new Linker(prog300R.files());
      Fiber f300R =
          runGEntry(linker300R, "nrun300R", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33g: 300-deep sync unwind increments to 400",
          f300R.r[0] instanceof Con.W1 w400 && w400.w0 == 400L, String.valueOf(f300R.r[0]));
    } catch (Throwable t) {
      check("w33g: deep fallback 300", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 4: block + throwTo

  /**
   * Test 4: blocking inside a masked-wrapper {@code catch#}. The take
   * action captures the {@code MVar} and blocks with {@code Abi.BLOCK}; the
   * inlined unmask toggle leaves the fiber {@code Abi.UNMASKED} so an async
   * {@code throwTo} from another fiber interrupts it, unwinds the {@code
   * MaskFrame} plus the {@code CatchFrame}, and runs the handler under
   * {@code Abi.MASKED_INTERRUPTIBLE}.
   */
  private static void blockThrowToMasked() {
    try {
      Ident mv = gLocal("bmv");
      Ident s = gLocal("bs");
      Ident sa = gLocal("bsa");
      Ident sai = gLocal("bsai");
      Ident sab = gLocal("bsab");
      Ident sc = gLocal("bsc");
      Ident ex = gLocal("be");
      Ident tk = gLocal("btk");
      Ident ta = gLocal("bta");
      Ident hk = gLocal("bhk");
      Ident v = gLocal("bv");
      Ident ds = gLocal("bds");
      Ident mo = gLocal("bmo");
      Expr takeBody = new CaseE(
          new OpE(primop("takeMVar#"), List.of(new VarArg(mv), new VarArg(sai)),
              List.of(Rep.LIFTED), null),
          localBinder(ds, LIFTED), new AltType("multi", 1, null, null),
          List.of(new Alt("data", gMkSoloCon(), null, List.of(localBinder(v, LIFTED)),
              gBox(-1))));
      Closure takeCl = new Closure("reentrant", "none", List.of(mv),
          List.of(voidBinder(sai)), takeBody, LIFTED, false);
      Closure wrapCl = new Closure("reentrant", "none", List.of(tk), List.of(voidBinder(sab)),
          new OpE(primop("unmaskAsyncExceptions#"),
              List.of(new VarArg(tk), new VarArg(sab)), LIFTED, null),
          LIFTED, false);
      Closure hCl = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(ex, LIFTED), voidBinder(sc)), new App(ex, List.of()), LIFTED,
          false);
      Expr catches = boxCase(new OpE(primop("catch#"),
          List.of(new VarArg(ta), new VarArg(hk), new VarArg(sa)), LIFTED, null), "btakeC", 0);
      Expr frameBody = new LetE(false, false, List.of(new Bind(localBinder(tk, LIFTED), takeCl)),
          new LetE(false, false, List.of(new Bind(localBinder(ta, LIFTED), wrapCl)),
              new LetE(false, false, List.of(new Bind(localBinder(hk, LIFTED), hCl)), catches)));
      Closure mCl =
          new Closure("reentrant", "none", List.of(mv), List.of(voidBinder(sa)), frameBody, LIFTED,
              false);
      Expr entryBody = new LetE(false, false, List.of(new Bind(localBinder(mo, LIFTED), mCl)),
          boxCase(new OpE(primop("maskAsyncExceptions#"),
              List.of(new VarArg(mo), new VarArg(s)), LIFTED, null), "bmo", 0));
      List<Bind> binds = List.of(fun(gId("btakeEntry"),
          List.of(localBinder(mv, List.of(Rep.UNLIFTED)), voidBinder(s)), LIFTED, entryBody));
      GProgram prog = compileG("block", binds);
      byte[] classBytes = gClassBytes(prog);
      check("w33g: blocking masked action uses direct calls",
          countDirectInvokes(classBytes) >= 3, "direct=" + countDirectInvokes(classBytes));
      check("w33g: blocking nest Pap count matches 1 hot + 2 cold",
          countPapFlat(classBytes) == 3, "flat Pap count=" + countPapFlat(classBytes));
      check("w33g: blocking nest builds two ofR1 (take cold, mask-outer cold; never the wrapper)",
          countInvokes(classBytes, "ghcjvm/rts/Pap", "ofR1") == 2,
          "ofR1=" + countInvokes(classBytes, "ghcjvm/rts/Pap", "ofR1"));
      int[] hcB = countPapHotCold(classBytes);
      check("w33g: blocking nest hot/cold Pap split is 0 hot + 3 cold",
          hcB[0] == 0 && hcB[1] == 3, "hot=" + hcB[0] + " cold=" + hcB[1]);
      check("w33g: blocking nest has 3 worker hot-path windows",
          workerWindows(classBytes).count() == 3,
          "windows=" + workerWindows(classBytes).count());
      checkNoActionOnHotPath(classBytes, "blocking nest");

      Linker linker = new Linker(prog.files());
      Info entry = linker.link(EXC_MOD, "btakeEntry", 2, List.of("unlifted"), List.of("lifted"));
      MVar cell = new MVar();
      Fiber f = new Fiber(50_000, 1 << 18, true);
      f.pushInfo(Stop.frame(0, 1));
      f.r[0] = cell;
      f.next = entry;
      f.asyncHarness = new AsyncHarness();
      int blocked = pump(f);
      check("w33g: takeMVar# inside masked catch# blocks",
          blocked == Abi.BLOCK && f.blockedOn == cell,
          "status=" + blocked + " blockedOn=" + f.blockedOn);
      check("w33g: park leaves direct depth clean", f.directDepth == 0,
          "depth=" + f.directDepth);
      check("w33g: inner MaskFrame leaves the fiber unmasked while blocked",
          f.mask == Abi.UNMASKED, "mask=" + f.mask);

      Fiber fw = freshFiber();
      Con payload = BigNatOps.boxIS(fw, 555L,
          Info.constructor("IS", 1, new byte[] {Abi.REP_INT}));
      f.asyncHarness.throwTo(f, new HsException(HsException.USER, payload), "w33g-block");
      int raised = f.asyncHarness.tryDeliver(f, "w33g-block");
      check("w33g: throwTo interrupts the blocked masked take", raised == Abi.RAISE,
          "tryDeliver=" + raised);
      int done = pump(f);
      check("w33g: handler runs to DONE", done == Abi.DONE && f.faultMessage() == null,
          "status=" + done + " fault=" + f.faultMessage());
      check("w33g: handler returns the thrown payload",
          f.r[0] instanceof Con.W1 w && w.w0 == 555L, String.valueOf(f.r[0]));
      check("w33g: depth and mask clean after unwind",
          f.directDepth == 0 && f.mask == Abi.UNMASKED
              && f.stackDepthRefs() == 0 && f.stackDepthWords() == 0,
          "depth=" + f.directDepth + " mask=" + f.mask);
    } catch (Throwable t) {
      check("w33g: block throwTo masked", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 5: multi-use inner

  /**
   * Test 5: when the inner closure is referenced twice (once in the wrapper
   * action body, once in a case alternative), it must still be allocated
   * normally while the wrapper toggle inlines cleanly around the direct
   * inner call (no {@code b_action$direct} on the hot path).
   */
  private static void multiUseInner() {
    try {
      Ident s = gLocal("qs");
      Ident sb = gLocal("qsb");
      Ident si = gLocal("qsi");
      Ident e = gLocal("qe");
      Ident sc = gLocal("qsc");
      Ident h = gLocal("qh");
      Ident i = gLocal("qi");
      Ident a = gLocal("qa");
      Ident ds = gLocal("qds");
      Ident v = gLocal("qv");
      Closure innerCl = new Closure("reentrant", "none", List.of(), List.of(voidBinder(si)),
          gBox(42), LIFTED, false);
      Closure actionCl = new Closure("reentrant", "none", List.of(i), List.of(voidBinder(sb)),
          new OpE(primop("unmaskAsyncExceptions#"),
              List.of(new VarArg(i), new VarArg(sb)), LIFTED, null),
          LIFTED, false);
      Closure handlerCl = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(e, LIFTED), voidBinder(sc)), new App(e, List.of()), LIFTED, false);
      Ident ux = gLocal("qux");
      List<Bind> useBind =
          List.of(fun(gId("quse"), List.of(localBinder(ux, LIFTED)), LIFTED, gBox(42)));
      Expr catches = new CaseE(
          new OpE(primop("catch#"), List.of(new VarArg(a), new VarArg(h), new VarArg(s)),
              LIFTED, null),
          localBinder(ds, LIFTED), new AltType("alg", 0, gBoxTy(), null),
          List.of(new Alt("data", gBoxCon(), null, List.of(localBinder(v, INT)),
              new App(gId("quse"), List.of(new VarArg(i))))));
      Expr body = new LetE(false, false, List.of(new Bind(localBinder(h, LIFTED), handlerCl)),
          new LetE(false, false, List.of(new Bind(localBinder(i, LIFTED), innerCl)),
              new LetE(false, false, List.of(new Bind(localBinder(a, LIFTED), actionCl)),
                  catches)));
      List<Bind> binds = new ArrayList<>(useBind);
      binds.add(fun(gId("qrun"), List.of(voidBinder(s)), LIFTED, body));
      GProgram prog = compileG("multi", binds);
      byte[] classBytes = gClassBytes(prog);
      check("w33g: multi-use nest emits live direct calls (inner + handler)",
          countDirectInvokes(classBytes) >= 2, "direct=" + countDirectInvokes(classBytes));
      check("w33g: multi-use nest keeps both Paps hot",
          countPapFlat(classBytes) == 2, "flat Pap count=" + countPapFlat(classBytes));
      int[] hc = countPapHotCold(classBytes);
      check("w33g: multi-use nest hot/cold Pap split is 1 hot + 1 cold",
          hc[0] == 1 && hc[1] == 1, "hot=" + hc[0] + " cold=" + hc[1]);
      check("w33g: multi-use nest has 2 worker hot-path windows",
          workerWindows(classBytes).count() == 2,
          "windows=" + workerWindows(classBytes).count());
      checkNoActionOnHotPath(classBytes, "multi-use nest");
      Linker linker = new Linker(prog.files());
      Fiber f = runGEntry(linker, "qrun", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33g: multi-use inner returns exact",
          f.r[0] instanceof Con.W1 w && w.w0 == 42L, String.valueOf(f.r[0]));
    } catch (Throwable t) {
      check("w33g: multi-use inner", false, String.valueOf(t));
    }
  }

  // ------------------------------------------------------------ Test 6: global void#

  /**
   * Test 6: real GHC STG passes {@code GHC.Internal.Prim.void#} rather than
   * the closure's local void formal to {@code maskUninterruptible#} /
   * {@code unmaskAsyncExceptions#} inside a nested non-recursive {@code LetE}.
   * Both the wrapper action and the single-use inner closure must be elided on
   * the hot path (only the handler Pap stays hot), and both normal return and
   * synchronous raise must stay exact.
   */
  private static void globalVoidTokenWrapper() {
    try {
      Ident voidTok = gid("ghc-internal", "GHC.Internal.Prim", "void#");
      Ident s = gLocal("gvs");
      Ident sb = gLocal("gvsb");
      Ident si = gLocal("gvsi");
      Ident e = gLocal("gve");
      Ident sc = gLocal("gvsc");
      Ident h = gLocal("gvh");
      Ident i = gLocal("gvi");
      Ident a = gLocal("gva");
      Closure innerCl = new Closure("reentrant", "none", List.of(), List.of(voidBinder(si)),
          gBox(99), LIFTED, false);
      Closure actionCl = new Closure("reentrant", "none", List.of(i), List.of(voidBinder(sb)),
          new OpE(primop("maskUninterruptible#"),
              List.of(new VarArg(i), new VarArg(voidTok)), LIFTED, null),
          LIFTED, false);
      Closure handlerCl = new Closure("reentrant", "none", List.of(),
          List.of(localBinder(e, LIFTED), voidBinder(sc)), new App(e, List.of()), LIFTED, false);
      Expr catches = boxCase(new OpE(primop("catch#"),
          List.of(new VarArg(a), new VarArg(h), new VarArg(voidTok)), LIFTED, null), "gvc", 0);
      Expr body = new LetE(false, false, List.of(new Bind(localBinder(h, LIFTED), handlerCl)),
          new LetE(false, false, List.of(new Bind(localBinder(i, LIFTED), innerCl)),
              new LetE(false, false, List.of(new Bind(localBinder(a, LIFTED), actionCl)),
                  catches)));
      List<Bind> binds = List.of(fun(gId("gvrun"), List.of(voidBinder(s)), LIFTED, body));
      Map<String, External> externals = Map.of(voidTok.key(),
          new External(voidTok, 0, "other", "other", List.of(), false));
      GProgram prog = compileG("globalvoid", binds, externals);
      byte[] classBytes = gClassBytes(prog);
      check("w33g: global void# wrapper builds no action Pap (ofR1)",
          countInvokes(classBytes, "ghcjvm/rts/Pap", "ofR1") == 0,
          "ofR1=" + countInvokes(classBytes, "ghcjvm/rts/Pap", "ofR1"));
      int[] hc = countPapHotCold(classBytes);
      check("w33g: global void# wrapper hot/cold Pap split is 0 hot + 2 cold",
          hc[0] == 0 && hc[1] == 2, "hot=" + hc[0] + " cold=" + hc[1]);
      checkNoActionOnHotPath(classBytes, "global void# wrapper");
      Linker linker = new Linker(prog.files());
      Fiber f = runGEntry(linker, "gvrun", 1, List.of(), List.of("lifted"), new Object[0]);
      check("w33g: global void# wrapper returns exact",
          f.r[0] instanceof Con.W1 w && w.w0 == 99L, String.valueOf(f.r[0]));
    } catch (Throwable t) {
      check("w33g: global void# wrapper", false, String.valueOf(t));
    }
  }
}
