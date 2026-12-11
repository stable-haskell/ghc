#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w284-s3a): singleton-target Case eval devirt in
GrinPointsToEvalDevirtPass + small monomorphic wrapper inline in
SmallWrapperInlinePass, both under hard site/node budgets.

Regression: `case (mk p q) of ...` (saturated eval whose singleton target
mk's body is a direct Con) previously stayed a call though the Con is
materializable by substitution; a wrapper whose body holds a nested
closure capturing a formal previously refused registration wholesale.
Positive (+): saturated/two-hop devirt fires with actuals substituted, nullary
devirt unchanged, nested-closure wrapper inlines with free list repaired to
the actual. Negative (-): scrutinizing/arity/$jvmDirect/unbound-free callees,
updatable/oversize/polymorphic wrappers, over-budget sites stay untouched.
"""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "jvm"
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
PROBE = r'''
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.opt.*; import java.util.*;
public class Probe {
  static int fails;
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) fails++; }
  static Ident top(String n) { return new Ident("k:" + n, "binding", "u", "T", "v", n, null, 1); }
  static Ident loc(String k, String n) { return new Ident("k:" + k, "binding", null, null, "v", n, null, 7); }
  static Binder bd(Ident i) { return new Binder(i, List.of(Rep.LIFTED), false); }
  static Binder bd2(Ident i) { return new Binder(i, List.of(Rep.LIFTED, Rep.LIFTED), false); }
  static VarArg va(Ident i) { return new VarArg(i); }
  static Closure cl(String up, List<Ident> fr, List<Binder> as, Expr b) { return new Closure(up, "none", fr, as, b, List.of(), false); }
  static Bind fn(String n, List<Binder> as, Expr b) { return new Bind(bd(top(n)), cl("reentrant", List.of(), as, b)); }
  static Doc doc(List<Bind> bs, Ident con) {
    var ctor = new Constructor(con, top("Ty"), 0, 2, List.of(Rep.LIFTED, Rep.LIFTED), "boxed");
    return new Doc("u", "T", List.of(), List.of(new BindGroup(false, bs)),
        Map.of(con.key(), ctor), Map.of(), Map.of(), new Interface("h", Map.of())); }
  static Expr bodyOf(Doc d, String n) {
    for (var it : d.bindings()) for (var b : ((BindGroup) it).binds())
      if (b.binder().id().name().equals(n)) return ((Closure) b.rhs()).body();
    throw new IllegalStateException(n); }
  static CaseE caseOf(Doc d, String n) { return (CaseE) bodyOf(d, n); }
  static boolean isCon(Expr e, Ident con, String... keys) {
    if (!(e instanceof ConE c) || !c.con().key().equals(con.key()) || c.args().size() != keys.length) return false;
    for (int i = 0; i < keys.length; i++) if (!(c.args().get(i) instanceof VarArg v) || !v.id().key().equals("k:" + keys[i])) return false;
    return true; }
  public static void main(String[] a) {
    Ident C = top("C"), x = loc("x", "x"), y = loc("y", "y"), p = loc("p", "p"), q = loc("q", "q");
    Ident s = loc("s", "s"), fx = loc("fx", "fx"), fy = loc("fy", "fy"), z = loc("z", "z");
    var alts = List.of(new Alt("data", C, null, List.of(bd(fx), bd(fy)), new ConE(C, List.of(va(fx), va(fy)), List.of())));
    var at = new AltType("data", 2, top("Ty"), Rep.LIFTED);
    var mk = fn("mk", List.of(bd(x), bd(y)), new ConE(C, List.of(va(x), va(y)), List.of()));
    var main1 = fn("main1", List.of(bd(p), bd(q)), new CaseE(new App(top("mk"), List.of(va(p), va(q))), bd(s), at, alts));
    var d1 = new GrinPointsToEvalDevirtPass().apply(new OptCtx(), doc(List.of(mk, main1), C));
    ck(isCon(caseOf(d1, "main1").scrut(), C, "p", "q"), "grin-saturated-devirt");
    // two-hop: mk2 a b = mk b a (saturated app body) -> case (mk2 p q) devirts to C(q,p)
    var mk2 = fn("mk2", List.of(bd(loc("a", "a")), bd(loc("b", "b"))),
        new App(top("mk"), List.of(va(loc("b", "b")), va(loc("a", "a")))));
    var main2 = fn("main2", List.of(bd(p), bd(q)), new CaseE(new App(top("mk2"), List.of(va(p), va(q))), bd(s), at, alts));
    var d2 = new GrinPointsToEvalDevirtPass().apply(new OptCtx(), doc(List.of(mk, mk2, main2), C));
    ck(isCon(caseOf(d2, "main2").scrut(), C, "q", "p"), "grin-twohop-devirt");
    // regression: nullary ConRhs thunk devirt unchanged
    var t = new Bind(bd(top("t")), new ConRhs("none", C, List.of(va(p), va(q)), List.of()));
    var main3 = fn("main3", List.of(bd(p), bd(q)), new CaseE(new App(top("t"), List.of()), bd(s), at, alts));
    var d3 = new GrinPointsToEvalDevirtPass().apply(new OptCtx(), doc(List.of(t, main3), C));
    ck(isCon(caseOf(d3, "main3").scrut(), C, "p", "q"), "grin-nullary-regression");
    // negatives: scrutinizing callee, arity mismatch, $jvmDirect, unbound free field
    var bad = fn("bad", List.of(bd(x)), new CaseE(new App(x, List.of()), bd(s), at, alts));
    var jd = fn("w$jvmDirect", List.of(bd(x), bd(y)), new ConE(C, List.of(va(x), va(y)), List.of()));
    var fr = fn("mkf", List.of(bd(x)), new ConE(C, List.of(va(z), va(x)), List.of()));
    var cm = fn("cmain", List.of(bd(p), bd(q)), new CaseE(new App(top("bad"), List.of(va(p))), bd(s), at, alts));
    var ca = fn("amain", List.of(bd(p), bd(q)), new CaseE(new App(top("mk"), List.of(va(p))), bd(s), at, alts));
    var cd = fn("dmain", List.of(bd(p), bd(q)), new CaseE(new App(top("w$jvmDirect"), List.of(va(p), va(q))), bd(s), at, alts));
    var cf = fn("fmain", List.of(bd(p), bd(q)), new CaseE(new App(top("mkf"), List.of(va(p))), bd(s), at, alts));
    var dn = new GrinPointsToEvalDevirtPass().apply(new OptCtx(), doc(List.of(mk, bad, jd, fr, cm, ca, cd, cf), C));
    ck(caseOf(dn, "cmain").scrut() instanceof App, "grin-scrutinizing-kept"); ck(caseOf(dn, "amain").scrut() instanceof App, "grin-arity-kept");
    ck(caseOf(dn, "dmain").scrut() instanceof App, "grin-jvmdirect-kept"); ck(caseOf(dn, "fmain").scrut() instanceof App, "grin-unbound-free-kept");
    // budget: 513 saturated sites, at most 512 devirtualize, the rest stay calls
    var many = new ArrayList<Bind>(List.of(mk));
    for (int i = 0; i < 513; i++) many.add(fn("m" + i, List.of(bd(p), bd(q)),
        new CaseE(new App(top("mk"), List.of(va(p), va(q))), bd(s), at, alts)));
    var db = new GrinPointsToEvalDevirtPass().apply(new OptCtx(), doc(many, C));
    int dev = 0; for (int i = 0; i < 513; i++) if (caseOf(db, "m" + i).scrut() instanceof ConE) dev++;
    ck(dev == 512 && caseOf(db, "m512").scrut() instanceof App, "grin-devirt-budget");
    // SmallWrapper: nested-closure monomorphic wrapper inlines, free repaired to actual
    Ident w = loc("w", "w"), f = loc("f", "f"), bB = loc("bb", "bb"), g = loc("g", "g");
    var inner = new Bind(bd(g), cl("reentrant", List.of(w), List.of(bd(bB)), new App(w, List.of(va(bB)))));
    var wrap = fn("wrap", List.of(bd(w)), new LetE(false, false, List.of(inner), new App(g, List.of(va(w)))));
    var smain = fn("smain", List.of(bd(f)), new App(top("wrap"), List.of(va(f))));
    var ds = new SmallWrapperInlinePass().apply(new OptCtx(), doc(List.of(wrap, smain), C));
    boolean nestedOk = bodyOf(ds, "smain") instanceof LetE le && le.binds().size() == 1
        && ((Closure) le.binds().get(0).rhs()).free().size() == 1
        && ((Closure) le.binds().get(0).rhs()).free().get(0).key().equals(f.key());
    ck(nestedOk, "swi-nested-closure-inline");
    // negatives: updatable wrapper, oversize body, polymorphic (2-rep) formal with nested closure
    var upd = new Bind(bd(top("upd")), cl("updatable", List.of(), List.of(bd(w)), new App(w, List.of())));
    var umain = fn("umain", List.of(bd(f)), new App(top("upd"), List.of(va(f))));
    Expr big = new App(w, List.of());
    for (int i = 0; i < 60; i++) big = new TickE("t", big);
    var bigW = new Bind(bd(top("big")), cl("reentrant", List.of(), List.of(bd(w)), big));
    var bmain = fn("bmain", List.of(bd(f)), new App(top("big"), List.of(va(f))));
    var poly = fn("poly", List.of(bd2(w)), new LetE(false, false, List.of(inner), new App(g, List.of(va(w)))));
    var pmain = fn("pmain", List.of(bd(f)), new App(top("poly"), List.of(va(f))));
    var dsn = new SmallWrapperInlinePass().apply(new OptCtx(), doc(List.of(upd, umain, bigW, bmain, poly, pmain), C));
    ck(bodyOf(dsn, "umain") instanceof App, "swi-updatable-kept"); ck(bodyOf(dsn, "bmain") instanceof App, "swi-oversize-kept");
    ck(bodyOf(dsn, "pmain") instanceof App, "swi-polymorphic-kept");
    if (fails > 0) System.exit(1);
  }
}
'''
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (BUILD / "compiler/ghcjvm/compiler/opt/GrinPointsToEvalDevirtPass.class").is_file():
            raise unittest.SkipTest("no built compiler classes; run make compiler-build-fast")
        d = ROOT / ".build/w284s3a"; d.mkdir(parents=True, exist_ok=True)
        src = d / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        cls.out = cached_javac([src], classpath=[BUILD / "compiler", BUILD / "rts"])
        cp = ":".join([str(cls.out), str(BUILD / "compiler"), str(BUILD / "rts")])
        java = shutil.which("java") or str(Path(shutil.which("javac")).parent / "java")
        cls.proc = subprocess.run([java, "-cp", cp, "Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=180)
    def test_regression_and_positive(self):
        self.assertEqual(self.proc.returncode, 0, self.proc.stdout[-2000:] + self.proc.stderr[-1000:])
        for n in ("ok grin-nullary-regression", "ok grin-saturated-devirt", "ok grin-twohop-devirt", "ok swi-nested-closure-inline"):
            self.assertIn(n, self.proc.stdout)
    def test_negative_fail_closed(self):
        for n in ("ok grin-scrutinizing-kept", "ok grin-arity-kept", "ok grin-jvmdirect-kept", "ok grin-unbound-free-kept",
                  "ok grin-devirt-budget", "ok swi-updatable-kept", "ok swi-oversize-kept", "ok swi-polymorphic-kept"):
            self.assertIn(n, self.proc.stdout)
        self.assertNotIn("FAIL ", self.proc.stdout)
    def test_static_pins(self):
        g = (OPT / "GrinPointsToEvalDevirtPass.java").read_text(encoding="utf-8")
        s = (OPT / "SmallWrapperInlinePass.java").read_text(encoding="utf-8")
        for n in ("MAX_DEVIRT_SITES", "resolveAppCon", "Note [Saturated singleton-target eval devirtualization]"): self.assertIn(n, g)
        for n in ("MAX_INLINE_NODES_PER_DOC", "nestedClosuresOk", "isMonomorphicFormal", "Note [Nested-closure monomorphic wrapper inline]"): self.assertIn(n, s)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
