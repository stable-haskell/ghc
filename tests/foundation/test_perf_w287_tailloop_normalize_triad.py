#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-e06): header normalization for tail loops.
Regression: direct case-of-case float still fires. Positive: an invariant
plain let in a loop header hoists above the rec loop (inner body keeps no
per-iteration thunk), and a header unboxed accumulator let feeding the
dispatch scrutinee (``let a1 = acc +# x in case a1 of ...``) substitutes
its primop into the scrutinee so the thunk allocation disappears.
Negative: a loop-variant header let, a join-point header let, and a
multi-bind accumulator let all keep their shape (fail closed)."""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac

ROOT = Path(__file__).resolve().parents[2]
WORK = ROOT / ".build" / "w287-e06"
JAVA = r'''
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.opt.*; import ghcjvm.rts.Json; import java.util.*;
public class Harness {
  static final List<Rep> INT = List.of(Rep.INT);
  static Ident lid(String n, int o) { Map<String,Object> m = new LinkedHashMap<>(); m.put("entity","binding"); m.put("name",n); m.put("ns","v"); m.put("ord",o); return new Ident(Json.render(m), "binding", null, null, "v", n, null, o); }
  static Ident gid(String mod, String n, String e) { Map<String,Object> m = new LinkedHashMap<>(); m.put("entity",e); m.put("module",mod); m.put("name",n); m.put("ns","d"); m.put("unit","w287e06"); return new Ident(Json.render(m), e, "w287e06", mod, "d", n, null, -1); }
  static Lit lit(String v) { return new Lit("number","int",v,null,null,null,null,null); }
  static Op op(String n) { return new Op("primop", n, null, null, null, null, null); }
  static AltType prim() { return new AltType("prim", 0, null, Rep.INT); }
  static void ck(String n, boolean c, String d) { if (!c) throw new AssertionError(n + ": " + d); }
  static long rw(OptCtx c, String p, String r) { return c.statsFor(p).counters().getOrDefault("rewrote/" + r, 0L); }
  static Closure topCl(Doc d) { return (Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs(); }
  static OpE add(Ident a, Ident b) { return new OpE(op("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null); }
  static Closure thunk(Expr b, List<Ident> f) { return new Closure("updatable", "none", f, List.of(), b, INT, false); }
  static Doc doc(String mod, List<Binder> formals, Expr body) { Bind top = new Bind(new Binder(gid(mod, "main", "binding"), INT, true), new Closure("reentrant", "none", List.of(), formals, body, INT, false)); return new Doc("w287e06", mod, List.of(), List.of(new BindGroup(false, List.of(top))), Map.of(), Map.of(), Map.of(), new Interface("cccccccccccccccccccccccccccccccc", Map.of())); }
  static CaseE primCase(Ident scr, Ident cb, Expr litRhs, Expr defRhs) { return new CaseE(new App(scr, List.of()), new Binder(cb, INT, false), prim(), List.of(new Alt("lit", null, lit("0"), List.of(), litRhs), new Alt("default", null, null, List.of(), defRhs))); }
  static boolean hasLet(Expr e, String k) { boolean[] f = {false}; walk(e, x -> { if (x instanceof LetE l) for (Bind b : l.binds()) if (b.binder().id().key().equals(k)) f[0] = true; }); return f[0]; }
  static void walk(Expr e, java.util.function.Consumer<Expr> f) { f.accept(e);
    if (e instanceof CaseE c) { walk(c.scrut(), f); for (Alt a : c.alts()) walk(a.rhs(), f); }
    else if (e instanceof LetE l) { for (Bind b : l.binds()) if (b.rhs() instanceof Closure cl && cl.body() != null) walk(cl.body(), f); walk(l.body(), f); }
    else if (e instanceof TickE t) walk(t.body(), f); }
  static Doc tlDoc(int kind) { // 0 direct float regression
    String mod = "W287E06";
    Ident d = lid("d",1), other = lid("other",2), ocb = lid("ocb",3), icb = lid("icb",4);
    CaseE inner = primCase(d, icb, add(icb, other), add(icb, other));
    Expr outer = new CaseE(inner, new Binder(ocb, INT, false), prim(), List.of(
        new Alt("lit", null, lit("0"), List.of(), new LitE(lit("0"))),
        new Alt("default", null, null, List.of(), new App(other, List.of()))));
    return doc(mod, List.of(new Binder(d, INT, false), new Binder(other, INT, false)), outer); }
  static Doc lbDoc(int kind) { // 0 invariant hoist, 1 neg variant, 2 neg join, 3 acc-subst, 4 neg multi-bind acc
    String mod = "W287E06";
    Ident inv = lid("inv",1), acc = lid("acc",2), i = lid("i",3), go = lid("go",4), cb = lid("cb",5), i1 = lid("i1",8), inv1 = lid("inv1",9), dum = lid("dum",10);
    Expr step = new CaseE(new OpE(op("-#"), List.of(new VarArg(i), new LitArg(lit("1"))), INT, null),
        new Binder(i1, INT, false), prim(),
        List.of(new Alt("default", null, null, List.of(), new App(go, List.of(new VarArg(acc), new VarArg(i1))))));
    boolean accKind = kind >= 3;
    Expr header = primCase(inv1, cb, kind == 1 ? new App(inv1, List.of()) : new App(acc, List.of()), step);
    Rhs rhs = thunk(add(kind == 1 ? i : accKind ? acc : inv, inv), kind == 1 ? List.of(i, inv) : accKind ? List.of(acc, inv) : List.of(inv));
    List<Bind> binds = new ArrayList<>(List.of(new Bind(new Binder(inv1, INT, false), rhs)));
    if (kind == 4) binds.add(new Bind(new Binder(dum, INT, false), thunk(add(acc, inv), List.of(acc, inv))));
    Expr body = new LetE(kind == 2, false, binds, header);
    Closure goCl = new Closure("jumped-to", "none", List.of(go, inv),
        List.of(new Binder(acc, INT, false), new Binder(i, INT, false)), body, INT, false);
    Expr let = new LetE(false, true, List.of(new Bind(new Binder(go, INT, false), goCl)),
        new App(go, List.of(new LitArg(lit("0")), new LitArg(lit("3")))));
    return doc(mod, List.of(new Binder(inv, INT, false)), let); }
  static Doc run(String pass, Doc pre) { JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4); Doc post = JstgOpt.run(pre, pass, ctx); JstgVerify.verify(post);
    ck(pass, post != pre, "no rewrite"); return post; }
  static Expr arm0(Doc d) { return ((CaseE) topCl(d).body()).alts().get(0).rhs(); }
  public static void main(String[] args) {
    switch (args[0]) {
      case "tl-direct" -> { Doc post = run("tail-loop", tlDoc(0));
        ck("tl-direct", arm0(post) instanceof CaseE c && c.scrut() instanceof OpE, "not floated"); }
      case "lb-acc-subst" -> { Doc pre = lbDoc(3); OptCtx ctx = new OptCtx(true, 4);
        JstgVerify.verify(pre); Doc post = JstgOpt.run(pre, "loop-body-normalize", ctx); JstgVerify.verify(post);
        ck("lb-acc-subst", rw(ctx, "loop-body-normalize", "loop-acc-subst") == 1, "no subst");
        Expr gb = ((Closure) ((LetE) topCl(post).body()).binds().get(0).rhs()).body();
        ck("lb-acc-subst", gb instanceof CaseE c && c.scrut() instanceof OpE, "acc let retained in header"); }
      case "lb-inv-hoist" -> { Doc pre = lbDoc(0); OptCtx ctx = new OptCtx(true, 4);
        JstgVerify.verify(pre); Doc post = JstgOpt.run(pre, "loop-body-normalize", ctx); JstgVerify.verify(post);
        ck("lb-inv-hoist", rw(ctx, "loop-body-normalize", "loop-invariant-let-hoist") == 1, "no inv hoist");
        Expr b = topCl(post).body();
        ck("lb-inv-hoist", b instanceof LetE l && !l.rec() && l.body() instanceof CaseE c
            && c.alts().stream().allMatch(a -> a.rhs() instanceof LetE lr && lr.rec()), "inv let not above loop");
        for (Alt a : ((CaseE) ((LetE) b).body()).alts()) {
          Expr gb = ((Closure) ((LetE) a.rhs()).binds().get(0).rhs()).body();
          ck("lb-inv-hoist", !hasLet(gb, lid("inv1",9).key()), "inv let still in loop body"); } }
      case "neg-lb-variant" -> { Doc pre = lbDoc(1); JstgVerify.verify(pre);
        ck("neg-lb-variant", JstgOpt.run(pre, "loop-body-normalize", new OptCtx(true, 4)) == pre, "variant hoisted"); }
      case "neg-lb-join" -> { Doc pre = lbDoc(2); JstgVerify.verify(pre);
        ck("neg-lb-join", JstgOpt.run(pre, "loop-body-normalize", new OptCtx(true, 4)) == pre, "join let hoisted"); }
      case "neg-lb-multibind" -> { Doc pre = lbDoc(4); JstgVerify.verify(pre);
        ck("neg-lb-multibind", JstgOpt.run(pre, "loop-body-normalize", new OptCtx(true, 4)) == pre, "multi-bind acc substituted"); }
      default -> throw new AssertionError("unknown case " + args[0]); }
    System.out.println("CASE-OK " + args[0]); }
}
'''


class W287E06Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = resolve_javac(); cls.java = str(Path(cls.javac).parent / "java")
        assert Path(cls.java).is_file(), "java sibling of javac not found"
        WORK.mkdir(parents=True, exist_ok=True); src = WORK / "Harness.java"
        src.write_text(JAVA, encoding="utf-8")
        prebuilt = [ROOT / ".build" / "jvm" / m for m in ("compiler", "rts")]
        assert all(p.is_dir() for p in prebuilt), "prebuilt .build/jvm classes required"
        opt = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "opt"
        cls.classes = cached_javac([opt / "TailLoopPass.java", opt / "LoopBodyNormalizePass.java", src], classpath=prebuilt, javac_bin=cls.javac, timeout_s=300)
        cls.cp = os.pathsep.join([str(cls.classes), *map(str, prebuilt)])
    def run_case(self, case: str) -> None:
        proc = subprocess.run([self.java, "-cp", self.cp, "Harness", case], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn(f"CASE-OK {case}", proc.stdout)
    def test_regression_direct_float_still_fires(self) -> None:
        self.run_case("tl-direct")
    def test_positive_normalize_headers(self) -> None:
        for case in ("lb-inv-hoist", "lb-acc-subst"):
            with self.subTest(case=case):
                self.run_case(case)
    def test_negative_guards_fail_closed(self) -> None:
        for case in ("neg-lb-variant", "neg-lb-join", "neg-lb-multibind"):
            with self.subTest(case=case):
                self.run_case(case)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
