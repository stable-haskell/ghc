#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w293-e08: opt-pass throughput, decisions unchanged.

Regression: plain enum fold still fuses (verify-green), static UTF-8
unroll still fires, single rename substitution still lands, small-doc
spec budget still clears.
Positive (+): ticked seq-spine enum fold fuses through the capped
counter; 16-codepoint UTF-8 static unrolls; shadowed substitution keys
stay untouched while literal substitution lands under binders; 901-bind
doc trips the budget gate; named-spec pipeline runs.
Negative (-): bare lazy combining let and double-tail-use consumer
refused identically; overlong UTF-8 and 17-codepoint statics refused
identically; capture-veto substitution returns null.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
CB, EF, SB, JO = (OPT / n for n in ("CharBuilderSinkPass.java", "EnumFoldFusionPass.java", "Substitution.java", "JstgOpt.java"))
COMP = ROOT / ".build/jvm/compiler"; RTS = ROOT / ".build/jvm/rts"
POS = ("reg-enum-plain-fused", "pos-enum-seq-fused", "reg-char-utf8-unroll", "pos-char-utf8-16", "pos-subst-shadowed", "pos-subst-literal", "reg-subst-rename", "reg-jstgopt-budget-small", "pos-jstgopt-budget-large", "pos-jstgopt-none-identity", "pos-jstgopt-enum-spec")
NEG = ("neg-enum-lazy-let", "neg-enum-double-tail", "neg-char-utf8-malformed", "neg-char-utf8-17cp", "neg-subst-capture")
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*; import java.nio.charset.StandardCharsets; import java.util.*;
public final class W293Check {
  static int bad;
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad++; }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Ident top(String n) { return new Ident("top:" + n, "binding", "main", "Demo", "v", n, null, -1); }
  static Ident con(String n) { return new Ident("con:" + n, "constructor", "main", "Demo", "d", n, null, -1); }
  static Ident ty(String n) { return new Ident("ty:" + n, "tycon", "main", "Demo", "t", n, null, -1); }
  static final AltType ALG = new AltType("alg", 0, null, null), PRIMI = new AltType("prim", 0, null, Rep.INT);
  static Binder B(String k) { return new Binder(id(k), List.of(Rep.LIFTED), false); }
  static Binder BI(String k) { return new Binder(id(k), List.of(Rep.INT), false); }
  static Binder BT(Ident i) { return new Binder(i, List.of(Rep.LIFTED), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static LitArg litA(String x) { return new LitArg(lit(x)); }
  static OpE op(String n, Arg... as) { return new OpE(new Op("primop", n, null, null, null, null, null), List.of(as), List.of(Rep.INT), null); }
  static Closure fn(List<Binder> a, Expr b) { return new Closure("reentrant", "none", List.of(), a, b, List.of(Rep.LIFTED), false); }
  static Closure fnf(List<Ident> f, List<Binder> a, Expr b, List<Rep> r) { return new Closure("reentrant", "none", f, a, b, r, false); }
  static App A(Ident f, Arg... xs) { return new App(f, List.of(xs)); }
  static App av(String k) { return new App(id(k), List.of()); }
  static Alt def(Expr e) { return new Alt("default", null, null, List.of(), e); }
  static CaseE pcase(Expr s, String bn, Expr r) { return new CaseE(s, BI(bn), PRIMI, List.of(def(r))); }
  static Doc doc(List<Item> items) { Map<String, Constructor> cs = new LinkedHashMap<>(); cs.put(con("[]").key(), new Constructor(con("[]"), ty("List"), 0, 0, List.of(), null)); cs.put(con(":").key(), new Constructor(con(":"), ty("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null)); cs.put(con("I#").key(), new Constructor(con("I#"), ty("Int"), 0, 1, List.of(Rep.INT), null)); Map<String, TyConEntry> ts = new LinkedHashMap<>(); ts.put(ty("List").key(), new TyConEntry(ty("List"), List.of(con("[]"), con(":")), List.of(0, 2))); ts.put(ty("Int").key(), new TyConEntry(ty("Int"), List.of(con("I#")), List.of(1))); return new Doc("main", "Demo", List.of(), items, cs, ts, Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of())); }
  static BindGroup grp(Ident i, Closure c) { return new BindGroup(false, List.of(new Bind(BT(i), c))); }
  static Closure goClosure(Expr step) { Expr elem = new CaseE(av("w"), B("eb"), ALG, List.of(new Alt("data", con("I#"), null, List.of(BI("vf")), step))); Expr body = new CaseE(av("zs"), B("sd"), ALG, List.of(new Alt("data", con("[]"), null, List.of(), av("acc")), new Alt("data", con(":"), null, List.of(B("w"), B("ws")), elem))); return fnf(List.of(id("go")), List.of(BI("acc"), B("zs")), body, List.of(Rep.INT)); }
  static Closure goPlain() { return goClosure(pcase(op("+#", v("acc"), v("vf")), "accN", A(id("go"), v("accN"), v("ws")))); }
  static Closure goSeq(boolean seqCase) { Closure th = new Closure("updatable", "none", List.of(id("acc"), id("vf")), List.of(), op("+#", v("acc"), v("vf")), List.of(Rep.INT), false); Expr tail = A(id("go"), v("s"), v("ws")); Expr inner = seqCase ? new CaseE(av("s"), BI("s2"), PRIMI, List.of(def(tail))) : tail; return goClosure(new LetE(false, false, List.of(new Bind(BI("s"), th)), inner)); }
  static Closure goDouble() { Expr tail = new CaseE(A(id("go"), v("accN"), v("ws")), B("r1"), ALG, List.of(def(A(id("go"), v("r1"), v("ws"))))); return goClosure(pcase(op("+#", v("acc"), v("vf")), "accN", tail)); }
  static Expr nest(String hv) { Expr cons = new ConE(con(":"), List.of(v("h"), v("ds")), List.of()); Expr hd = new CaseE(new ConE(con("I#"), List.of(v(hv)), List.of(List.of(Rep.INT))), BI("h"), ALG, List.of(new Alt("data", con("I#"), null, List.of(BI("hw")), cons))); Expr tl = pcase(op("+#", v("lo"), litA("1")), "nx", new CaseE(A(id("prod"), v("nx"), v("hi")), B("ds"), ALG, List.of(def(hd)))); return tl; }
  static Closure directProd() { Expr body = new CaseE(op("<=#", v("lo"), v("hi")), BI("gd"), PRIMI, List.of(new Alt("lit", null, lit("1"), List.of(BI("gd1")), nest("lo")), new Alt("lit", null, lit("0"), List.of(BI("gd0")), new ConE(con("[]"), List.of(), List.of())))); return fnf(List.of(id("prod")), List.of(BI("lo"), BI("hi")), body, List.of(Rep.LIFTED)); }
  static Doc pairDoc(Closure go) { Expr inner = pcase(A(id("go"), v("acc0"), v("l")), "r", av("r")); Expr entry = new CaseE(A(id("prod"), v("lo0"), v("hi0")), B("l"), ALG, List.of(def(inner))); LetE let = new LetE(true, true, List.of(new Bind(B("prod"), directProd()), new Bind(B("go"), go)), entry); return doc(List.of(grp(top("main"), fnf(List.of(), List.of(BI("lo0"), BI("hi0"), BI("acc0")), let, List.of(Rep.INT))))); }
  static void walk(Expr e, List<Closure> out) { if (e instanceof CaseE c) { walk(c.scrut(), out); c.alts().forEach(a -> walk(a.rhs(), out)); } else if (e instanceof LetE l) { for (Bind bd : l.binds()) { if (bd.rhs() instanceof Closure cl) { out.add(cl); walk(cl.body(), out); } } walk(l.body(), out); } else if (e instanceof TickE t) { walk(t.body(), out); } }
  static boolean hasOp(Expr e, String n) { if (e instanceof OpE o) return n.equals(o.op().name()); if (e instanceof CaseE c) return hasOp(c.scrut(), n) || c.alts().stream().anyMatch(a -> hasOp(a.rhs(), n)); if (e instanceof LetE l) { boolean inBind = l.binds().stream().anyMatch(x -> x.rhs() instanceof Closure cl && hasOp(cl.body(), n)); return inBind || hasOp(l.body(), n); } if (e instanceof TickE t) return hasOp(t.body(), n); return false; }
  static boolean hasCons(Expr e) { if (e instanceof ConE c) return ":".equals(c.con().name()); if (e instanceof CaseE c) return hasCons(c.scrut()) || c.alts().stream().anyMatch(a -> hasCons(a.rhs())); if (e instanceof LetE l) { boolean inBind = l.binds().stream().anyMatch(x -> x.rhs() instanceof Closure cl && hasCons(cl.body())); return inBind || hasCons(l.body()); } if (e instanceof TickE t) return hasCons(t.body()); return false; }
  static Closure loop(Doc d) { List<Closure> all = new ArrayList<>(); for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind bd : g.binds()) if (bd.rhs() instanceof Closure cl && cl.body() != null) { all.add(cl); walk(cl.body(), all); } for (Closure cl : all) if (cl.args().size() == 3 && cl.body() != null && hasOp(cl.body(), "<=#") && !hasCons(cl.body())) return cl; return null; }
  static boolean fused(Doc in, Doc out) { if (out == in || loop(out) == null) return false; try { JstgVerify.verify(out); } catch (Throwable t) { System.out.println("verify-fail: " + t.getMessage()); return false; } return true; }
  static Doc utf8Doc(byte[] bs) { Map<String, Constructor> cs = Map.of(con(":").key(), new Constructor(con(":"), ty("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null), con("[]").key(), new Constructor(con("[]"), ty("List"), 0, 0, List.of(), null), con("C#").key(), new Constructor(con("C#"), ty("Char"), 0, 1, List.of(Rep.LIFTED), null)); Ident unpack = id("unpackCStringUtf8#"); Map<String, External> exts = Map.of(unpack.key(), new External(unpack, 1, null, null, null, false), "nilv", new External(new Ident("nilv", "binding", null, null, "v", "[]", null, 0), 0, null, null, null, false)); Bind t = new Bind(B("top"), new Closure("non-updatable", null, List.of(), List.of(), new App(unpack, List.of(v("s0"))), List.of(), false)); return new Doc("u", "M", List.of(), List.of(new StringItem(B("s0"), bs), new BindGroup(false, List.of(t))), cs, Map.of(), exts, null); }
  static Doc bigDoc(int n) { List<Item> its = new ArrayList<>(); for (int i = 0; i < n; i++) its.add(grp(top("b" + i), fn(List.of(), new LitE(lit("0"))))); return doc(its); }
  static void enumLegs() { EnumFoldFusionPass ef = new EnumFoldFusionPass(); Doc e1 = pairDoc(goPlain()); ck(fused(e1, ef.apply(new OptCtx(), e1)), "reg-enum-plain-fused"); Doc e2 = pairDoc(goSeq(true)); ck(fused(e2, ef.apply(new OptCtx(), e2)), "pos-enum-seq-fused"); Doc e3 = pairDoc(goSeq(false)); ck(ef.apply(new OptCtx(), e3) == e3, "neg-enum-lazy-let"); Doc e4 = pairDoc(goDouble()); ck(ef.apply(new OptCtx(), e4) == e4, "neg-enum-double-tail"); }
  static void charLegs() { CharBuilderSinkPass cb = new CharBuilderSinkPass(); Doc a = utf8Doc("h\u00e9\u2192\uD83D\uDE00".getBytes(StandardCharsets.UTF_8)); Doc o = cb.apply(new OptCtx(), a); ck(o != a && o.toString().contains("128512"), "reg-char-utf8-unroll"); Doc b = utf8Doc("abcdefghijklmnop".getBytes(StandardCharsets.UTF_8)); Doc ob = cb.apply(new OptCtx(), b); ck(ob != b && ob.toString().contains("97"), "pos-char-utf8-16"); Doc m = utf8Doc(new byte[]{(byte) 0xC0, (byte) 0xAF}); ck(cb.apply(new OptCtx(), m) == m, "neg-char-utf8-malformed"); Doc s17 = utf8Doc("abcdefghijklmnopq".getBytes(StandardCharsets.UTF_8)); ck(cb.apply(new OptCtx(), s17) == s17, "neg-char-utf8-17cp"); }
  static void substLegs() { Expr ren = A(id("sx"), v("sx")); Expr o1 = Substitution.apply(Map.of("sx", v("sy")), ren); ck(o1 instanceof App a1 && a1.fun().key().equals("sy") && a1.args().get(0) instanceof VarArg va && va.id().key().equals("sy"), "reg-subst-rename"); Expr sh = new CaseE(av("f"), B("sx"), ALG, List.of(def(av("sx")))); ck(Substitution.apply(Map.of("sx", v("sy")), sh) == sh, "pos-subst-shadowed"); Expr lt = new CaseE(av("f"), B("sy"), ALG, List.of(def(A(id("f"), v("sx"))))); Expr o3 = Substitution.apply(Map.of("sx", litA("7")), lt); ck(o3 != null && o3.toString().contains("7"), "pos-subst-literal"); Expr cap = new CaseE(av("f"), B("sy"), ALG, List.of(def(av("sx")))); ck(Substitution.apply(Map.of("sx", v("sy")), cap) == null, "neg-subst-capture"); }
  static void optLegs() { ck(!JstgOpt.exceedsModuleSpecBudget(pairDoc(goPlain())), "reg-jstgopt-budget-small"); ck(JstgOpt.exceedsModuleSpecBudget(bigDoc(901)), "pos-jstgopt-budget-large"); Doc pd = pairDoc(goPlain()); ck(JstgOpt.run(pd, "none", new OptCtx()) == pd, "pos-jstgopt-none-identity"); Doc o = JstgOpt.run(pairDoc(goPlain()), "enum-fold-fusion", new OptCtx()); ck(o != null && fused(pairDoc(goPlain()), o), "pos-jstgopt-enum-spec"); }
  public static void main(String[] x) { enumLegs(); charLegs(); substLegs(); optLegs(); System.out.println(bad == 0 ? "w293-probe ok" : "FAIL failures=" + bad); if (bad > 0) System.exit(1); }
}
"""
class SourcePins(unittest.TestCase):
    def test_notes_and_pins(self) -> None:
        self.assertIn("Note [Capped allocation-free free-use counts]", EF.read_text())
        self.assertIn("countFreeUsesAtMost", EF.read_text())
        self.assertIn("Note [Scoped-set free-variable walk]", CB.read_text())
        self.assertIn("conByNameFields", CB.read_text())
        self.assertIn("Note [Lazy scope and single-key bound tracker]", SB.read_text())
        self.assertIn("BoundTracker", SB.read_text())
        self.assertIn("pre-sized from the top-level bind count", JO.read_text())
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        srcs = [CB, EF, SB, JO]
        cf = COMP / "ghcjvm/compiler/opt/JstgOpt.class"
        stale = not cf.is_file() or any(s.stat().st_mtime > cf.stat().st_mtime_ns / 1e9 for s in srcs)
        if stale:
            p = subprocess.run(["javac", "-cp", f"{COMP}:{RTS}", "-d", str(COMP), *[str(s) for s in srcs]], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w293-e08-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W293Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.opt.W293Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-4000:] + p.stdout[-4000:])
        for m in POS + NEG: self.assertIn("ok " + m, p.stdout, "missing leg: " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
