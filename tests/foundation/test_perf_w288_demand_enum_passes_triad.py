#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-e15): tick/let-transparent demanded shapes.
Regression: unticked enclosing-case collapse, bare-ConE producer clone, and
unticked enum seq-spine fusion (all pre-existing shapes keep firing).
Positive (+): tick[case tick[t]] collapse with tick spines rebuilt; let-
prefixed MkBox producer cloned+retargeted; ticked seq-spine (tick[s] force,
tick[tail] turn) enum fold fused -- each verify-green.
Negative (-): alt binder rebinding the collapsed thunk key under ticks,
self-recursive let-prefixed producer, and bare lazy combining let (no seq
force) under a ticked tail all fail closed."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.util.*;
public final class W288Probe {
  static int bad;
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad++; }
  static Ident id(String n, String e, String mod, int ord) { Map<String, Object> m = new LinkedHashMap<>(); m.put("entity", e); if (mod != null) m.put("module", mod); m.put("name", n); m.put("ns", e.equals("constructor") ? "d" : e.equals("tycon") ? "t" : "v"); if (mod != null) m.put("unit", "main"); if (ord >= 0) m.put("ord", ord); return new Ident(ghcjvm.rts.Json.render(m), e, mod == null ? null : "main", mod, e.equals("constructor") ? "d" : e.equals("tycon") ? "t" : "v", n, null, ord); }
  static Ident top(String n) { return id(n, "binding", "Demo", -1); }
  static Ident loc(String n) { return id(n, "binding", null, 0); }
  static Ident con(String n) { return id(n, "constructor", "Demo", -1); }
  static Ident ty(String n) { return id(n, "tycon", "Demo", -1); }
  static final Ident BOX = con("MkBox"), BOXTY = ty("Box"), LF = con("Left"), RT = con("Right"), ETY = ty("Either"), LISTY = ty("List"), INTY = ty("Int");
  static final AltType ALG = new AltType("alg", 0, null, null), PRIMI = new AltType("prim", 0, null, Rep.INT), POLY = new AltType("poly", 0, null, null);
  static Binder B(String k) { return new Binder(loc(k), List.of(Rep.LIFTED), false); }
  static Binder BI(String k) { return new Binder(loc(k), List.of(Rep.INT), false); }
  static Binder BT(Ident i) { return new Binder(i, List.of(Rep.LIFTED), false); }
  static VarArg v(String k) { return new VarArg(loc(k)); }
  static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static LitArg litA(String x) { return new LitArg(lit(x)); }
  static OpE op(String n, Arg... as) { return new OpE(new Op("primop", n, null, null, null, null, null), List.of(as), List.of(Rep.INT), null); }
  static Closure fn(List<Binder> a, Expr body) { return new Closure("reentrant", "none", List.of(), a, body, List.of(Rep.LIFTED), false); }
  static Closure fnf(List<Ident> f, List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", f, a, body, res, false); }
  static App A(Ident f, Arg... xs) { return new App(f, List.of(xs)); }
  static App av(String k) { return new App(loc(k), List.of()); }
  static Alt def(Expr e) { return new Alt("default", null, null, List.of(), e); }
  static CaseE pcase(Expr s, String bn, Expr r) { return new CaseE(s, BI(bn), PRIMI, List.of(def(r))); }
  static long cnt(OptCtx ctx, String pass, String rule) { return ctx.statsFor(pass).counters().getOrDefault("rewrote/" + rule, 0L); }
  static Doc doc(List<Item> items) { Map<String, Constructor> cs = new LinkedHashMap<>(); cs.put(BOX.key(), new Constructor(BOX, BOXTY, 0, 1, List.of(Rep.LIFTED), null)); cs.put(LF.key(), new Constructor(LF, ETY, 1, 1, List.of(Rep.LIFTED), null)); cs.put(RT.key(), new Constructor(RT, ETY, 2, 1, List.of(Rep.LIFTED), null)); cs.put("[]", new Constructor(con("[]"), LISTY, 0, 0, List.of(), null)); cs.put(":", new Constructor(con(":"), LISTY, 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null)); cs.put("I#", new Constructor(con("I#"), INTY, 0, 1, List.of(Rep.INT), null)); Map<String, TyConEntry> ts = new LinkedHashMap<>(); ts.put(BOXTY.key(), new TyConEntry(BOXTY, List.of(BOX), List.of(1))); ts.put(ETY.key(), new TyConEntry(ETY, List.of(LF, RT), List.of(1, 2))); ts.put(LISTY.key(), new TyConEntry(LISTY, List.of(con("[]"), con(":")), List.of(0, 2))); ts.put(INTY.key(), new TyConEntry(INTY, List.of(con("I#")), List.of(1))); return new Doc("main", "Demo", List.of(), items, cs, ts, Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of())); }
  static BindGroup grp(Ident i, Closure c) { return new BindGroup(false, List.of(new Bind(BT(i), c))); }
  static CaseE boxCase(Expr s, String w, String f) { return new CaseE(s, B(w), new AltType("alg", 1, BOXTY, Rep.LIFTED), List.of(new Alt("data", BOX, null, List.of(B(f)), av(f)))); }
  // ---- DemandThunkElision: enclosing-case collapse ----
  static Doc thunkDoc(Expr body) { Ident g = top("wg"), t = loc("wt"), u = loc("wu"); Closure th = new Closure("updatable", "none", List.of(u), List.of(), A(g), List.of(Rep.LIFTED), false); Expr letBody = new LetE(false, false, List.of(new Bind(B("wt"), th)), body); return doc(List.of(grp(g, fn(List.of(), new LitE(lit("0")))), grp(top("wmain"), fn(List.of(BT(u)), letBody)))); }
  static Expr mainBody(Doc d) { for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds()) if (b.binder().id().name().equals("wmain") && b.rhs() instanceof Closure c) return c.body(); return null; }
  static void thunkLegs() { OptCtx c1 = new OptCtx(); Doc o1 = new DemandThunkElisionPass().apply(c1, thunkDoc(boxCase(av("wt"), "ww", "wf"))); JstgVerify.verify(o1); ck(cnt(c1, DemandThunkElisionPass.NAME, "enclosing-case-collapse") >= 1, "regression plain collapse"); Expr ticked = new TickE("scc", boxCase(new TickE("scc2", av("wt")), "ww", "wf")); OptCtx c2 = new OptCtx(); Doc o2 = new DemandThunkElisionPass().apply(c2, thunkDoc(ticked)); JstgVerify.verify(o2); ck(cnt(c2, DemandThunkElisionPass.NAME, "enclosing-case-collapse") == 1 && mainBody(o2) instanceof TickE, "positive ticked collapse preserves ticks"); CaseE cap = new CaseE(new TickE("scc2", av("wt")), B("ww"), new AltType("alg", 1, BOXTY, Rep.LIFTED), List.of(new Alt("data", BOX, null, List.of(B("wt")), av("wt")))); OptCtx c3 = new OptCtx(); Doc o3 = new DemandThunkElisionPass().apply(c3, thunkDoc(new TickE("scc", cap))); JstgVerify.verify(o3); ck(cnt(c3, DemandThunkElisionPass.NAME, "enclosing-case-collapse") == 0, "negative alt capture under ticks refuses"); }
  // ---- DemandProducerCloning: let-prefixed producer ----
  static Doc cloneDoc(Closure prod) { Ident mk = top("mkB"), a = loc("ca"), w = loc("cw"), f = loc("cf"); Expr demand = new CaseE(A(mk, new VarArg(a)), BT(w), new AltType("alg", 1, BOXTY, Rep.LIFTED), List.of(new Alt("data", BOX, null, List.of(BT(f)), A(f)))); return doc(List.of(grp(mk, prod), grp(top("useB"), fn(List.of(BT(a)), demand)))); }
  static void cloneLegs() { System.setProperty(DemandProducerCloningPass.PROPERTY, "true"); Ident v = loc("cv"); Closure bare = fn(List.of(BT(v)), new ConE(BOX, List.of(new VarArg(v)), List.of(List.of(Rep.LIFTED)))); OptCtx c1 = new OptCtx(true, 4); Doc o1 = new DemandProducerCloningPass().apply(c1, cloneDoc(bare)); JstgVerify.verify(o1); ck(cnt(c1, DemandProducerCloningPass.NAME, "producer-cloned") == 1 && cnt(c1, DemandProducerCloningPass.NAME, "callsite-retargeted") == 1, "regression bare producer clone"); Closure thY = new Closure("updatable", "none", List.of(v), List.of(), A(v), List.of(Rep.LIFTED), false); Expr letBody = new LetE(false, false, List.of(new Bind(B("cy"), thY)), new ConE(BOX, List.of(v("cy")), List.of(List.of(Rep.LIFTED)))); OptCtx c2 = new OptCtx(true, 4); Doc o2 = new DemandProducerCloningPass().apply(c2, cloneDoc(fn(List.of(BT(v)), letBody))); JstgVerify.verify(o2); ck(cnt(c2, DemandProducerCloningPass.NAME, "producer-cloned") == 1 && cnt(c2, DemandProducerCloningPass.NAME, "callsite-retargeted") == 1, "positive let-prefixed producer clone"); Closure thSelf = new Closure("updatable", "none", List.of(v), List.of(), A(top("mkB"), new VarArg(v)), List.of(Rep.LIFTED), false); Expr recBody = new LetE(false, false, List.of(new Bind(B("cy"), thSelf)), new ConE(BOX, List.of(v("cy")), List.of(List.of(Rep.LIFTED)))); OptCtx c3 = new OptCtx(true, 4); Doc o3 = new DemandProducerCloningPass().apply(c3, cloneDoc(fn(List.of(BT(v)), recBody))); JstgVerify.verify(o3); ck(cnt(c3, DemandProducerCloningPass.NAME, "producer-cloned") == 0, "negative recursive let producer refuses"); }
  // ---- EnumFoldFusion: tick-transparent seq spine ----
  static Closure goClosure(Expr step) { Expr elem = new CaseE(av("w"), B("eb"), ALG, List.of(new Alt("data", con("I#"), null, List.of(BI("vf")), step))); Expr body = new CaseE(av("zs"), B("sd"), ALG, List.of(new Alt("data", con("[]"), null, List.of(), av("acc")), new Alt("data", con(":"), null, List.of(B("w"), B("ws")), elem))); return fnf(List.of(loc("go")), List.of(BI("acc"), B("zs")), body, List.of(Rep.INT)); }
  static Closure goPlain() { return goClosure(pcase(op("+#", v("acc"), v("vf")), "accN", A(loc("go"), v("accN"), v("ws")))); }
  static Closure goTickTail() { return goClosure(pcase(op("+#", v("acc"), v("vf")), "accN", new TickE("scc", A(loc("go"), v("accN"), v("ws"))))); }
  static Closure goSeq(boolean seqCase) { Closure th = new Closure("updatable", "none", List.of(loc("acc"), loc("vf")), List.of(), op("+#", v("acc"), v("vf")), List.of(Rep.INT), false); Expr tail = new TickE("scc", A(loc("go"), v("s"), v("ws"))); Expr inner = seqCase ? new CaseE(new TickE("scc2", av("s")), BI("s2"), PRIMI, List.of(def(tail))) : tail; return goClosure(new LetE(false, false, List.of(new Bind(BI("s"), th)), inner)); }
  static Expr nest(String headVal) { Expr cons = new ConE(con(":"), List.of(v("h"), v("ds")), List.of()); Expr hd = new CaseE(new ConE(con("I#"), List.of(v(headVal)), List.of(List.of(Rep.INT))), BI("h"), ALG, List.of(new Alt("data", con("I#"), null, List.of(BI("hw")), cons))); Expr tl = pcase(op("+#", v("lo"), litA("1")), "nx", new CaseE(A(loc("prod"), v("nx"), v("hi")), B("ds"), ALG, List.of(def(hd)))); return tl; }
  static Closure directProd() { Expr body = new CaseE(op("<=#", v("lo"), v("hi")), BI("gd"), PRIMI, List.of(new Alt("lit", null, lit("1"), List.of(BI("gd1")), nest("lo")), new Alt("lit", null, lit("0"), List.of(BI("gd0")), new ConE(con("[]"), List.of(), List.of())))); return fnf(List.of(loc("prod")), List.of(BI("lo"), BI("hi")), body, List.of(Rep.LIFTED)); }
  static Doc pairDoc(Closure go) { Expr inner = pcase(A(loc("go"), v("acc0"), v("l")), "r", av("r")); Expr entry = new CaseE(A(loc("prod"), v("lo0"), v("hi0")), B("l"), ALG, List.of(def(inner))); LetE let = new LetE(true, true, List.of(new Bind(B("prod"), directProd()), new Bind(B("go"), go)), entry); return doc(List.of(grp(top("main"), fnf(List.of(), List.of(BI("lo0"), BI("hi0"), BI("acc0")), let, List.of(Rep.INT))))); }
  static void walk(Expr e, List<Closure> out) { if (e instanceof CaseE c) { walk(c.scrut(), out); c.alts().forEach(a -> walk(a.rhs(), out)); } else if (e instanceof LetE l) { for (Bind bd : l.binds()) { if (bd.rhs() instanceof Closure cl) { out.add(cl); walk(cl.body(), out); } } walk(l.body(), out); } else if (e instanceof TickE t) { walk(t.body(), out); } }
  static boolean hasOp(Expr e, String n) { if (e instanceof OpE o) return n.equals(o.op().name()); if (e instanceof CaseE c) return hasOp(c.scrut(), n) || c.alts().stream().anyMatch(a -> hasOp(a.rhs(), n)); if (e instanceof LetE l) { boolean inBind = l.binds().stream().anyMatch(x -> x.rhs() instanceof Closure cl && hasOp(cl.body(), n)); return inBind || hasOp(l.body(), n); } if (e instanceof TickE t) return hasOp(t.body(), n); return false; }
  static boolean hasCons(Expr e) { if (e instanceof ConE c) return ":".equals(c.con().name()); if (e instanceof CaseE c) return hasCons(c.scrut()) || c.alts().stream().anyMatch(a -> hasCons(a.rhs())); if (e instanceof LetE l) { boolean inBind = l.binds().stream().anyMatch(x -> x.rhs() instanceof Closure cl && hasCons(cl.body())); return inBind || hasCons(l.body()); } if (e instanceof TickE t) return hasCons(t.body()); return false; }
  static Closure loop(Doc d) { List<Closure> all = new ArrayList<>(); for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind bd : g.binds()) if (bd.rhs() instanceof Closure cl) { if (cl.body() != null) { all.add(cl); walk(cl.body(), all); } } for (Closure cl : all) if (cl.args().size() == 3 && cl.body() != null && hasOp(cl.body(), "<=#") && !hasCons(cl.body())) return cl; return null; }
  static boolean fused(Doc in, Doc out) { if (out == in) return false; if (loop(out) == null) return false; try { JstgVerify.verify(out); } catch (Throwable t) { System.out.println("verify-fail: " + t.getMessage()); return false; } return true; }
  static void enumLegs() { EnumFoldFusionPass ef = new EnumFoldFusionPass(); Doc e1 = pairDoc(goPlain()); ck(fused(e1, ef.apply(new OptCtx(), e1)), "regression plain enum fused"); Doc e2 = pairDoc(goTickTail()); ck(fused(e2, ef.apply(new OptCtx(), e2)), "positive ticked tail enum fused"); Doc e3 = pairDoc(goSeq(true)); ck(fused(e3, ef.apply(new OptCtx(), e3)), "positive ticked seq-let enum fused"); Doc e4 = pairDoc(goSeq(false)); ck(ef.apply(new OptCtx(), e4) == e4, "negative bare lazy let ticked tail refuses"); }
  public static void main(String[] x) { thunkLegs(); cloneLegs(); enumLegs(); System.out.println(bad == 0 ? "w288-probe ok" : "FAIL failures=" + bad); if (bad > 0) System.exit(1); }
}
'''
def _run() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w288-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W288Probe.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(p) for p in (classes, COMPILER, RTS)), "ghcjvm.compiler.W288Probe"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class DemandEnumTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_regression_and_positive(self) -> None:
        for leg in ("regression plain collapse", "positive ticked collapse preserves ticks", "regression bare producer clone", "positive let-prefixed producer clone", "regression plain enum fused", "positive ticked tail enum fused", "positive ticked seq-let enum fused"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("negative alt capture under ticks refuses", "negative recursive let producer refuses", "negative bare lazy let ticked tail refuses"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertIn("Tick-transparent enclosing-case collapse", (OPT / "DemandThunkElisionPass.java").read_text())
        self.assertIn("Let-prefixed producer bodies", (OPT / "DemandProducerCloningPass.java").read_text())
        self.assertIn("Tick-transparent enum spine", (OPT / "EnumFoldFusionPass.java").read_text())
if __name__ == "__main__": unittest.main()
