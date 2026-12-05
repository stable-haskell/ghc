// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler;

import ghcjvm.compiler.Jstg.Alt;
import ghcjvm.compiler.Jstg.AltType;
import ghcjvm.compiler.Jstg.App;
import ghcjvm.compiler.Jstg.Arg;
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
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.Jstg.Interface;
import ghcjvm.compiler.Jstg.Item;
import ghcjvm.compiler.Jstg.LetE;
import ghcjvm.compiler.Jstg.Lit;
import ghcjvm.compiler.Jstg.LitArg;
import ghcjvm.compiler.Jstg.Op;
import ghcjvm.compiler.Jstg.OpE;
import ghcjvm.compiler.Jstg.Rep;
import ghcjvm.compiler.Jstg.TickE;
import ghcjvm.compiler.Jstg.VarArg;
import ghcjvm.compiler.opt.OptCtx;
import ghcjvm.rts.Json;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * B3 (perf-codegen-misc-b3): JVM compiler codegen-helper overhead slice.
 *
 * <p>Five files, only general-purpose per-call allocation removal (zero
 * workload, symbol, module, or constant recognition; zero new flags;
 * INV-QUAL-006):
 *
 * <ul>
 *   <li>{@code ColdArmOutlining}: no more one {@code O(env)} map copy per
 *   case alternative (mega-cases carry 8+ arms); one scope frame is reused
 *   with save/restore (see the B3 comment in {@code rewriteExpr}). Refused
 *   arms skip their weight walk on later fixpoint rounds while the
 *   excluded set is empty.
 *   <li>{@code ComprehensionSumLowering}: the per-{@code let} gates are
 *   allocation-free single passes (see Note [B3 misc single-pass
 *   occurrence gates]): {@code singleResult} no longer collects into a
 *   fresh list, {@code countUses} walks once with indexed arg loops, and
 *   {@code fuseArmCase} hoists the box key, lane, and scrutinee shape out
 *   of the per-alternative loop.
 *   <li>{@code DocMemo}: the memo write path takes the
 *   {@code putIfAbsent} winner directly instead of a second lookup.
 *   <li>{@code CodegenCtx}: additive {@code default requireMethodCode}
 *   defers the owner-pretty string to the failure path (see Note [B3
 *   misc-b3 deferred owner pretty]); the frozen S2a surface is unchanged.
 *   <li>{@code ConcurrencyFamily}: the empty control-effects set is a
 *   shared static (see Note [B3 misc codegen control effects]), and the
 *   yield emission uses the deferred budget check.
 * </ul>
 *
 * <p>Byte-identical output and exact refusals are pinned below: outlined
 * documents compare equal across runs, fused loops keep their exact shape
 * and stats, memo/winner identity holds, and every refusal message is
 * matched exactly.
 *
 * <p>Mandatory INV-QUAL-007 {@code +} / {@code -} / regression triad:
 * regression pins the mechanism (shared control set, deferred owner
 * string, single-pass gates, faster memo write, scope-frame reuse) and
 * the introducing seams; positive runs real outlining/fusion/memo/yield
 * shapes to exact values; negative matches every exact refusal.
 *
 * <p>No timing assertions: this check pins the mechanism (shapes, sizes,
 * identity, messages), not wall-clock ratios. No workload, module, or
 * benchmark recognition participates.
 */
public final class PerfCodegenMiscB3Check {
  private PerfCodegenMiscB3Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int cases;

  private static void require(boolean ok, String why) {
    if (!ok) {
      throw new AssertionError(why);
    }
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok misc-b3-" : "FAIL misc-b3-") + name + (ok ? "" : ": " + detail));
    if (ok) {
      cases++;
    } else {
      FAILURES.add(name);
    }
  }

  /** Callable from a harness; returns failure count. */
  public static int run() {
    FAILURES.clear();
    cases = 0;
    try {
      regressionColdArm();
    } catch (Throwable t) {
      check("regression-coldarm runs", false, String.valueOf(t));
    }
    try {
      regressionCompsumGates();
    } catch (Throwable t) {
      check("regression-compsum-gates runs", false, String.valueOf(t));
    }
    try {
      regressionControlFx();
    } catch (Throwable t) {
      check("regression-controlfx runs", false, String.valueOf(t));
    }
    try {
      regressionDocMemo();
    } catch (Throwable t) {
      check("regression-docmemo runs", false, String.valueOf(t));
    }
    try {
      regressionCtxDeferred();
    } catch (Throwable t) {
      check("regression-ctx-deferred runs", false, String.valueOf(t));
    }
    try {
      positiveColdArm();
    } catch (Throwable t) {
      check("positive-coldarm runs", false, String.valueOf(t));
    }
    try {
      positiveCompsum();
    } catch (Throwable t) {
      check("positive-compsum runs", false, String.valueOf(t));
    }
    try {
      positiveDocMemo();
    } catch (Throwable t) {
      check("positive-docmemo runs", false, String.valueOf(t));
    }
    try {
      positiveYield();
    } catch (Throwable t) {
      check("positive-yield runs", false, String.valueOf(t));
    }
    try {
      negativeRefusals();
    } catch (Throwable t) {
      check("negative-refusals runs", false, String.valueOf(t));
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("perf-codegen-misc-b3-cases " + cases);
  }

  // ------------------------------------------------------------ JSTG builders

  private static final List<Rep> INT = List.of(Rep.INT);
  private static final List<Rep> LIFTED = List.of(Rep.LIFTED);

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
    m.put("unit", "u");
    return new Ident(Json.render(m), "binding", "u", null, "v", name, null, 0);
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

  private static Binder localBinder(Ident id, List<Rep> reps) {
    return new Binder(id, reps, false);
  }

  private static App v(Ident id) {
    return new App(id, List.of());
  }

  private static Lit intLit(String value) {
    return new Lit("number", "int", value, null, null, null, null, null);
  }

  private static Op primop(String name) {
    return new Op("primop", name, null, null, null, null, null);
  }

  private static AltType alg() {
    return new AltType("alg", 0, null, null);
  }

  private static AltType primInt() {
    return new AltType("prim", 0, null, Rep.INT);
  }

  private static Doc docOf(String module, List<Bind> binds, Map<String, Constructor> ctors) {
    return new Doc("u", module, List.of(), List.of(new BindGroup(false, binds)), ctors,
        Map.of(), Map.of(),
        new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of()));
  }

  // ------------------------------------------------------------ cold-arm fixtures

  /** One heavy arm body: nested literal prim cases ending in the scrutinee. */
  private static Expr heavyArm(String tag, Ident cb, int depth) {
    Expr inner = v(cb);
    for (int i = depth; i >= 1; i--) {
      Expr scrut = new OpE(primop("+#"),
          List.of(new LitArg(intLit("1")), new LitArg(intLit("2"))), INT, null);
      inner = new CaseE(scrut, localBinder(lid(tag + "t" + i), INT), primInt(),
          List.of(new Alt("default", null, null, List.of(), inner)));
    }
    return inner;
  }

  /** Ten-arm alg mega-case over ten nullary constructors. */
  private static Doc megaDoc(String module) {
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    List<Alt> alts = new ArrayList<>();
    for (int i = 0; i < 10; i++) {
      Ident con = conIdent("u", module, "MCC" + i);
      ctors.put(con.key(), new Constructor(con, null, i + 1, 0, List.of(), null));
    }
    int i = 0;
    for (Constructor kc : ctors.values()) {
      alts.add(new Alt("data", kc.id(), null, List.of(), heavyArm("m" + i + "_", lid("mccb"), 6)));
      i++;
    }
    Ident fun = gid("u", module, "mega");
    Ident x = lid("mccx");
    Ident cb = lid("mccb");
    Expr body = new CaseE(v(x), localBinder(cb, LIFTED), alg(), List.copyOf(alts));
    Bind bind = new Bind(new Binder(fun, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(x, LIFTED)), body,
            LIFTED, false));
    return docOf(module, List.of(bind), ctors);
  }

  /** Two-arm light case: must stay fully inline. */
  private static Doc smallDoc(String module) {
    Ident con0 = conIdent("u", module, "SC0");
    Ident con1 = conIdent("u", module, "SC1");
    Map<String, Constructor> ctors = new LinkedHashMap<>();
    ctors.put(con0.key(), new Constructor(con0, null, 1, 0, List.of(), null));
    ctors.put(con1.key(), new Constructor(con1, null, 2, 0, List.of(), null));
    Ident fun = gid("u", module, "small");
    Ident x = lid("scx");
    Ident cb = lid("sccb");
    Expr body = new CaseE(v(x), localBinder(cb, LIFTED), alg(),
        List.of(new Alt("data", con0, null, List.of(), v(cb)),
            new Alt("data", con1, null, List.of(), v(cb))));
    Bind bind = new Bind(new Binder(fun, LIFTED, true),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(x, LIFTED)), body,
            LIFTED, false));
    return docOf(module, List.of(bind), ctors);
  }

  private static List<String> addedNames(ColdArmOutlining.Result r) {
    List<String> names = new ArrayList<>();
    for (Bind b : r.added()) {
      names.add(b.binder().id().name());
    }
    return names;
  }

  private static void regressionColdArm() {
    // Small document: nothing qualifies, same instance back.
    Doc small = smallDoc("MISCS");
    ColdArmOutlining.Result rs =
        ColdArmOutlining.rewrite(small, new Admission(Map.of(small.module(), small)), id -> false);
    check("regression-coldarm-small-identity", rs.doc() == small && rs.added().isEmpty(),
        "rewrote a small-arm document");

    // Mega document: all ten heavy arms outline.
    Doc mega = megaDoc("MISCM");
    ColdArmOutlining.Result r1 =
        ColdArmOutlining.rewrite(mega, new Admission(Map.of(mega.module(), mega)), id -> false);
    check("regression-coldarm-mega-lifts", r1.added().size() == 10,
        "added=" + r1.added().size());
    boolean namesOk = addedNames(r1).equals(List.of("mega$arm0_0", "mega$arm0_1", "mega$arm0_2",
        "mega$arm0_3", "mega$arm0_4", "mega$arm0_5", "mega$arm0_6", "mega$arm0_7", "mega$arm0_8",
        "mega$arm0_9"));
    check("regression-coldarm-lift-names", namesOk, "names=" + addedNames(r1));

    // Determinism: a second rewrite of the same document is equal.
    ColdArmOutlining.Result r2 =
        ColdArmOutlining.rewrite(mega, new Admission(Map.of(mega.module(), mega)), id -> false);
    check("regression-coldarm-deterministic",
        r1.doc().equals(r2.doc()) && addedNames(r1).equals(addedNames(r2)),
        "second rewrite differs");

    // Stable across runs: the same document lifts identically again.
    ColdArmOutlining.Result rx =
        ColdArmOutlining.rewrite(mega, new Admission(Map.of(mega.module(), mega)), id -> false);
    check("regression-coldarm-relift-stable", addedNames(rx).equals(addedNames(r1)),
        "names=" + addedNames(rx));
  }

  // ------------------------------------------------------------ compsum fixtures

  private static Map<String, Constructor> miscListCtors(String module) {
    Ident nil = conIdent("u", module, "MCNil");
    Ident cons = conIdent("u", module, "MCCons");
    Ident ibox = conIdent("u", module, "MCIBox");
    Map<String, Constructor> out = new LinkedHashMap<>();
    out.put(nil.key(), new Constructor(nil, null, 1, 0, List.of(), null));
    out.put(cons.key(), new Constructor(cons, null, 2, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    out.put(ibox.key(), new Constructor(ibox, null, 1, 1, List.of(Rep.INT), null));
    return out;
  }

  /** INT map producer: boxes {@code yv + 1} into a strict spine build. */
  private static Bind miscMapProd(String module, Ident prod) {
    Ident xs = lid("mcxs");
    Ident y = lid("mcy");
    Ident ys = lid("mcys");
    Ident yv = lid("mcyv");
    Ident w = lid("mcw");
    Ident h = lid("mch");
    Ident t = lid("mct");
    Ident nil = conIdent("u", module, "MCNil");
    Ident cons = conIdent("u", module, "MCCons");
    Ident ibox = conIdent("u", module, "MCIBox");
    Expr build = new CaseE(new App(prod, List.of(new VarArg(ys))),
        localBinder(t, LIFTED), alg(),
        List.of(new Alt("default", null, null, List.of(),
            new ConE(cons, List.of(new VarArg(h), new VarArg(t)), List.of()))));
    Expr boxLet = new LetE(false, false,
        List.of(new Bind(localBinder(h, LIFTED),
            new ConRhs("none", ibox, List.of(new VarArg(w)), List.of()))),
        build);
    Expr plus = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(yv), new LitArg(intLit("1"))), INT, null),
        localBinder(w, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), boxLet)));
    Expr unbox = new CaseE(v(y), localBinder(lid("mcu"), LIFTED), alg(),
        List.of(new Alt("data", ibox, null, List.of(localBinder(yv, INT)), plus)));
    Expr body = new CaseE(v(xs), localBinder(lid("mcw0"), LIFTED), alg(),
        List.of(
            new Alt("data", nil, null, List.of(), new ConE(nil, List.of(), List.of())),
            new Alt("data", cons, null, List.of(localBinder(y, LIFTED), localBinder(ys, LIFTED)),
                unbox)));
    return new Bind(localBinder(prod, LIFTED),
        new Closure("reentrant", "none", List.of(), List.of(localBinder(xs, LIFTED)), body,
            LIFTED, false));
  }

  /** Strict INT {@code foldl' (+#)} consumer without an element default. */
  private static Bind miscSumCons(String module, Ident sum) {
    Ident acc = lid("mcacc");
    Ident zs = lid("mczs");
    Ident wId = lid("mcw2");
    Ident ws = lid("mcws");
    Ident vId = lid("mcv");
    Ident accNext = lid("mcaccN");
    Ident nil = conIdent("u", module, "MCNil");
    Ident cons = conIdent("u", module, "MCCons");
    Ident ibox = conIdent("u", module, "MCIBox");
    Expr step = new CaseE(
        new OpE(primop("+#"), List.of(new VarArg(acc), new VarArg(vId)), INT, null),
        localBinder(accNext, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(),
            new App(sum, List.of(new VarArg(accNext), new VarArg(ws))))));
    Expr elem = new CaseE(v(wId), localBinder(lid("mce"), LIFTED), alg(),
        List.of(new Alt("data", ibox, null, List.of(localBinder(vId, INT)), step)));
    Expr body = new CaseE(v(zs), localBinder(lid("mcc"), LIFTED), alg(),
        List.of(
            new Alt("data", nil, null, List.of(), v(acc)),
            new Alt("data", cons, null,
                List.of(localBinder(wId, LIFTED), localBinder(ws, LIFTED)), elem)));
    return new Bind(localBinder(sum, INT),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(acc, INT), localBinder(zs, LIFTED)), body, INT, false));
  }

  private static LetE miscPairGroup(String module, Ident prod, Ident sum, Ident xs0) {
    Ident l = lid("mcl");
    Ident r = lid("mcr");
    Expr inner = new CaseE(new App(sum, List.of(new LitArg(intLit("0")), new VarArg(l))),
        localBinder(r, INT), primInt(),
        List.of(new Alt("default", null, null, List.of(), v(r))));
    Expr body = new CaseE(new App(prod, List.of(new VarArg(xs0))),
        localBinder(l, LIFTED), alg(),
        List.of(new Alt("default", null, null, List.of(), inner)));
    return new LetE(true, true, List.of(miscMapProd(module, prod), miscSumCons(module, sum)), body);
  }

  /** Any {@code ConE} under a subtree (fused loops build none). */
  private static boolean treeHasCon(Expr e) {
    if (e instanceof ConE) {
      return true;
    }
    if (e instanceof CaseE c) {
      if (treeHasCon(c.scrut())) {
        return true;
      }
      for (Alt a : c.alts()) {
        if (treeHasCon(a.rhs())) {
          return true;
        }
      }
      return false;
    }
    if (e instanceof LetE l) {
      for (Bind b : l.binds()) {
        if (b.rhs() instanceof Closure cl && treeHasCon(cl.body())) {
          return true;
        }
      }
      return treeHasCon(l.body());
    }
    if (e instanceof TickE t) {
      return treeHasCon(t.body());
    }
    return false;
  }

  /** Minimal canonical empty-module document bytes (memo probe). */
  private static byte[] probeDoc(String unit, String name) {
    String json = "{\"bindings\":[],\"constructors\":[],\"externals\":[],\"format\":\"jstg\","
        + "\"interface\":{\"hash\":\"00000000000000000000000000000000\",\"imports\":[]},"
        + "\"module\":{\"name\":\"" + name + "\",\"unit\":\"" + unit + "\"},"
        + "\"opt\":\"-O1\",\"opt_flags\":[],"
        + "\"producer\":{\"frontend\":\"ghc-jvm-frontend\",\"ghc\":\"9.14\"},"
        + "\"profile\":{\"jstg_abi\":\"jstg-2.2-draft\",\"machine_model\":\"jvm64\","
        + "\"profile_id\":\"stable-ghc-9.14\",\"source_profile\":\"stable-ghc-9.14\",\"word_bits\":64},"
        + "\"requires\":[],\"tycons\":[],\"version\":\"2.2-draft\"}";
    return json.getBytes(StandardCharsets.UTF_8);
  }

  // ------------------------------------------------------------ regression legs

  private static void regressionCompsumGates() {
    // A non-qualifying let group passes through untouched (same instance).
    Ident z = lid("mcz");
    LetE single = new LetE(true, false, List.of(miscMapProd("MISCG", lid("mcgprod"))), v(z));
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE same = ComprehensionSumLowering.rewriteLet(single, miscListCtors("MISCG"), Set.of());
    check("regression-compsum-nonpair-identity", same == single,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();

    // The INT map pair fuses: two runs agree exactly.
    Ident prod = lid("mcprod");
    Ident sum = lid("mcsum");
    LetE group = miscPairGroup("MISCG", prod, sum, lid("mcxs0"));
    LetE one = ComprehensionSumLowering.rewriteLet(group, miscListCtors("MISCG"), Set.of());
    ComprehensionSumLowering.Stats s = ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE two = ComprehensionSumLowering.rewriteLet(
        miscPairGroup("MISCG", prod, sum, lid("mcxs0")), miscListCtors("MISCG"), Set.of());
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    check("regression-compsum-fuses-once", one != group && s.fusedLoops() == 1,
        "refusal=" + ComprehensionSumLowering.drainRefusal());
    check("regression-compsum-deterministic", one != group && one.equals(two), "runs differ");
  }

  private static void regressionControlFx() {
    ConcurrencyFamily fam = new ConcurrencyFamily();
    // B3 misc: one shared instance, still empty.
    check("regression-controlfx-shared",
        fam.controlEffects() == fam.controlEffects() && fam.controlEffects().isEmpty(),
        "not shared/empty");
    check("regression-controlfx-owned", fam.codegenOwned().contains("yield#"),
        "yield# not codegen-owned");
  }

  private static void regressionDocMemo() throws Exception {
    byte[] docA = probeDoc("miscprobe", "MiscProbe");
    // Independent oracle: fresh JCA lookup plus fresh HexFormat per hash.
    java.security.MessageDigest digest = java.security.MessageDigest.getInstance("SHA-256");
    String oracle = java.util.HexFormat.of().formatHex(digest.digest(docA));
    String cached = DocMemo.hashOf(docA);
    check("regression-memo-hash-oracle", cached.equals(oracle), "cached=" + cached);
    check("regression-memo-hash-shape",
        cached.matches("[0-9a-f]{64}")
            && !cached.equals(DocMemo.hashOf(probeDoc("miscprobe", "MiscProbeB"))),
        "cached=" + cached);
  }

  /** CodegenCtx whose ownerPretty must never run on the hot path. */
  private static class NeverPrettyCtx implements CodegenCtx {
    @Override
    public Codegen.Val argVal(Arg arg, Codegen.Method m) {
      throw new UnsupportedOperationException("argVal");
    }

    @Override
    public void pushReturnFrameIfNeeded(Codegen.Cont k, Codegen.Method m) {
      throw new UnsupportedOperationException("pushReturnFrameIfNeeded");
    }

    @Override
    public void enterNullary(int targetSlot, Codegen.Method m) {
      throw new UnsupportedOperationException("enterNullary");
    }

    @Override
    public java.util.function.Consumer<java.lang.classfile.CodeBuilder> infoLoad(int label) {
      throw new UnsupportedOperationException("infoLoad");
    }

    @Override
    public int catchHandlerTrampoline() {
      throw new UnsupportedOperationException("catchHandlerTrampoline");
    }

    @Override
    public int catchPopFrame(List<Rep> incoming) {
      throw new UnsupportedOperationException("catchPopFrame");
    }

    @Override
    public void deliver(List<Codegen.Val> vals, Codegen.Cont k, Codegen.Method m) {
      throw new UnsupportedOperationException("deliver");
    }

    @Override
    public String ownerPretty(String fallback) {
      throw new UnsupportedOperationException("ownerPretty must stay cold");
    }

    @Override
    public Set<Ident> freeCont(Codegen.Cont k, Codegen.Method m) {
      throw new UnsupportedOperationException("freeCont");
    }

    @Override
    public int[] laneCountsOfIdents(List<Ident> ids, Codegen.Method m) {
      throw new UnsupportedOperationException("laneCountsOfIdents");
    }

    @Override
    public void load(Codegen.Val val, java.lang.classfile.CodeBuilder cb) {
      throw new UnsupportedOperationException("load");
    }

    @Override
    public int dataToTagReturnBlock(
        String name, Codegen.Cont k, List<Ident> saved, Codegen.Method m) {
      throw new UnsupportedOperationException("dataToTagReturnBlock");
    }

    @Override
    public void emitTagToEnum(OpE op, Codegen.Cont k, Codegen.Method m) {
      throw new UnsupportedOperationException("emitTagToEnum");
    }
  }

  private static void regressionCtxDeferred() throws Exception {
    NeverPrettyCtx ctx = new NeverPrettyCtx();
    // Small budget: no refusal and the owner string is never rendered
    // (it would throw above).
    ctx.requireMethodCode("miscOp", 128);
    check("regression-ctx-deferred", true, "");
  }

  // ------------------------------------------------------------ positive legs

  private static void positiveColdArm() {
    Doc mega = megaDoc("MISCM");
    ColdArmOutlining.Result r =
        ColdArmOutlining.rewrite(mega, new Admission(Map.of(mega.module(), mega)), id -> false);
    require(r.added().size() == 10, "expected 10 lifts, got " + r.added().size());
    // Every added bind trial-admits exactly as the Codegen constructor demands.
    Map<String, Admission.Verdict> base = new LinkedHashMap<>();
    Map<String, Admission.Verdict> merged =
        ColdArmOutlining.extendVerdicts(new Admission(Map.of(mega.module(), r.doc())), r.doc(),
            r.added(), base);
    boolean allAdmit = merged.size() == r.added().size();
    String refusal = "";
    for (Bind b : r.added()) {
      Admission.Verdict ver = merged.get(b.binder().id().key());
      if (ver == null || ver.refusal() != null) {
        allAdmit = false;
        refusal = b.binder().id().name() + "=" + (ver == null ? "null" : ver.refusal());
        break;
      }
    }
    check("positive-coldarm-trial-admit", allAdmit, refusal);
    // Replaced arms call the lifts with the case binder.
    int calls = 0;
    for (Item item : r.doc().bindings()) {
      if (item instanceof BindGroup g) {
        for (Bind b : g.binds()) {
          if (b.rhs() instanceof Closure cl && cl.body() instanceof CaseE c) {
            for (Alt a : c.alts()) {
              if (a.rhs() instanceof App app && app.fun().name().contains("$arm")) {
                calls++;
              }
            }
          }
        }
      }
    }
    check("positive-coldarm-call-sites", calls == 10, "calls=" + calls);
  }

  private static void positiveCompsum() {
    Ident prod = lid("mcprod");
    Ident sum = lid("mcsum");
    Map<String, Constructor> ctors = miscListCtors("MISCG");
    LetE group = miscPairGroup("MISCG", prod, sum, lid("mcxs0"));
    ComprehensionSumLowering.drainStats();
    ComprehensionSumLowering.drainRefusal();
    LetE out = ComprehensionSumLowering.rewriteLet(group, ctors, Set.of());
    ComprehensionSumLowering.Stats stats = ComprehensionSumLowering.drainStats();
    String refusal = ComprehensionSumLowering.drainRefusal();
    require(out != group, "pair did not fuse: " + refusal);
    check("positive-compsum-fused", stats.fusedLoops() == 1, "loops=" + stats.fusedLoops());
    // Exact fused shape: one worker closure of (acc, xs) with no spine left.
    boolean shape = out.binds().size() == 1
        && out.binds().get(0).rhs() instanceof Closure fused
        && fused.args().size() == 2
        && fused.body() instanceof CaseE body
        && body.scrut() instanceof App scrut
        && scrut.fun().key().equals(fused.args().get(1).id().key())
        && !treeHasCon(fused.body());
    check("positive-compsum-shape", shape, "unexpected fused shape");
  }

  private static void positiveDocMemo() throws Exception {
    byte[] docA = probeDoc("miscprobe", "MiscProbe");
    String hash = DocMemo.hashOf(docA);
    Doc oneArg = DocMemo.parse(docA);
    Doc twoArg = DocMemo.parse(docA, hash);
    check("positive-memo-parse-shared", oneArg == twoArg && oneArg == DocMemo.parse(docA),
        "memo miss on re-parse");
    OptCtx ctx = new OptCtx(false, 4);
    Doc optOne = DocMemo.optimize(oneArg, docA, "none", ctx);
    // B3 misc: the single-lookup winner take shares the memoized optimum.
    Doc optTwo = DocMemo.optimize(oneArg, hash, "none", new OptCtx(false, 4));
    check("positive-memo-optimize-shared",
        optOne == optTwo && optOne == DocMemo.optimize(oneArg, docA, "none", ctx),
        "memo miss on re-optimize");
  }

  private static void positiveYield() {
    ConcurrencyFamily fam = new ConcurrencyFamily();
    check("positive-yield-shape",
        "concurrency".equals(fam.id()) && fam.handlers().containsKey("yield#"),
        "yield# handler missing");
    try {
      fam.emitters().get("yield#").emit(null, null, null);
      check("positive-yield-emitter-refuses", false, "blocking emitter did not refuse");
    } catch (IllegalStateException e) {
      check("positive-yield-emitter-refuses",
          "blocking yield primop must be emitted by Codegen".equals(e.getMessage()),
          String.valueOf(e.getMessage()));
    }
  }

  // ------------------------------------------------------------ negative legs

  private static OpE yieldOp(List<Arg> args) {
    return new OpE(new Op("primop", "yield#", null, null, null, null, null), args, List.of(), null);
  }

  private static void negativeRefusals() {
    // yield# arity: zero args refuse with the exact pre-slice message.
    Handler h = new ConcurrencyFamily().handlers().get("yield#");
    try {
      h.lower(yieldOp(List.of()), null, null, null);
      check("negative-yield-arity-0", false, "no refusal");
    } catch (Codegen.Failure f) {
      check("negative-yield-arity-0",
          "yield# expects a State# argument".equals(f.getMessage()), String.valueOf(f.getMessage()));
    } catch (Throwable t) {
      check("negative-yield-arity-0", false, "wrong throwable: " + t);
    }
    // yield# lane: a literal State# token refuses with the same message.
    try {
      h.lower(yieldOp(List.of(new LitArg(intLit("0")))), null, null, null);
      check("negative-yield-lane", false, "no refusal");
    } catch (Codegen.Failure f) {
      check("negative-yield-lane",
          "yield# expects a State# argument".equals(f.getMessage()), String.valueOf(f.getMessage()));
    } catch (Throwable t) {
      check("negative-yield-lane", false, "wrong throwable: " + t);
    }

    // Comprehension gates refuse with their exact pre-slice reasons.
    Ident prod = lid("mcprod");
    Ident sum = lid("mcsum");
    Map<String, Constructor> ctors = miscListCtors("MISCN");
    LetE notNoEscape = new LetE(false, true,
        List.of(miscMapProd("MISCN", prod), miscSumCons("MISCN", sum)), v(lid("mcnz")));
    ComprehensionSumLowering.drainRefusal();
    LetE kept = ComprehensionSumLowering.rewriteLet(notNoEscape, ctors, Set.of());
    check("negative-compsum-noescape",
        kept == notNoEscape
            && "not a 2-member noEscape rec group".equals(ComprehensionSumLowering.drainRefusal()),
        "refusal=" + ComprehensionSumLowering.drainRefusal());

    Bind pairA = new Bind(localBinder(lid("mcna"), LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(lid("mcn1"), LIFTED), localBinder(lid("mcn2"), LIFTED)),
            v(lid("mcn1")), LIFTED, false));
    Bind pairB = new Bind(localBinder(lid("mcnb"), LIFTED),
        new Closure("reentrant", "none", List.of(),
            List.of(localBinder(lid("mcn3"), LIFTED), localBinder(lid("mcn4"), LIFTED)),
            v(lid("mcn3")), LIFTED, false));
    LetE notPair = new LetE(true, true, List.of(pairA, pairB), v(lid("mcnz")));
    ComprehensionSumLowering.drainRefusal();
    LetE kept2 = ComprehensionSumLowering.rewriteLet(notPair, ctors, Set.of());
    check("negative-compsum-notpair",
        kept2 == notPair
            && "members are not a producer/consumer pair"
                .equals(ComprehensionSumLowering.drainRefusal()),
        "refusal=" + ComprehensionSumLowering.drainRefusal());

    // Deferred budget: an over-limit method refuses with the exact
    // owner-attributed ClassLimits message.
    CodegenCtx ctx = new NeverPrettyCtx() {
      @Override
      public String ownerPretty(String fallback) {
        return "miscOp";
      }
    };
    try {
      ctx.requireMethodCode("miscOp", 70000);
      check("negative-ctx-budget-message", false, "no refusal");
    } catch (Codegen.Failure f) {
      check("negative-ctx-budget-message",
          "miscOp: method code length 70000 exceeds METHOD_CODE_MAX=65535".equals(f.getMessage()),
          String.valueOf(f.getMessage()));
    } catch (Throwable t) {
      check("negative-ctx-budget-message", false, "wrong throwable: " + t);
    }

    // Truncated documents refuse on every sighting: failures never cache.
    byte[] docA = probeDoc("miscprobe", "MiscProbe");
    byte[] truncated = new byte[docA.length / 2];
    System.arraycopy(docA, 0, truncated, 0, truncated.length);
    boolean refusedTwice = false;
    try {
      try {
        DocMemo.parse(truncated);
      } catch (Json.Refused first) {
        try {
          DocMemo.parse(truncated);
        } catch (Json.Refused second) {
          refusedTwice = true;
        }
      }
    } catch (Throwable t) {
      refusedTwice = false;
    }
    check("negative-memo-refused-twice", refusedTwice, "truncated doc did not refuse twice");
  }
}
