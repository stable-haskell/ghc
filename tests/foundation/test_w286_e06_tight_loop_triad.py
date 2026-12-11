#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w286-e06): tight-loop wrappers around dispatch.
Regression: direct ``case``-of-``case`` still floats. Positive: tick/plain-let
wrappers float too (scalar ``let`` accumulator forwarded), and a prim
``lit``+``default`` guard hoists above the tail loop. Negative: join-point
let, recursive arm let, variant guard, entry-arg capture keep their shape."""
from __future__ import annotations

import os
import subprocess
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac

ROOT = Path(__file__).resolve().parents[2]
WORK = ROOT / ".build" / "w286-e06"
JAVA = r'''
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.opt.*; import ghcjvm.rts.Json; import java.util.*;
public class Harness {
  static final List<Rep> INT = List.of(Rep.INT), LIFTED = List.of(Rep.LIFTED);
  static Ident lid(String n, int o) { Map<String,Object> m = new LinkedHashMap<>(); m.put("entity","binding"); m.put("name",n); m.put("ns","v"); m.put("ord",o); return new Ident(Json.render(m), "binding", null, null, "v", n, null, o); }
  static Ident gid(String mod, String n, String e) { Map<String,Object> m = new LinkedHashMap<>(); m.put("entity",e); m.put("module",mod); m.put("name",n); m.put("ns","d"); m.put("unit","w286e06"); return new Ident(Json.render(m), e, "w286e06", mod, "d", n, null, -1); }
  static Lit lit(String v) { return new Lit("number","int",v,null,null,null,null,null); }
  static Op op(String n) { return new Op("primop", n, null, null, null, null, null); }
  static AltType prim() { return new AltType("prim", 0, null, Rep.INT); }
  static void ck(String n, boolean c, String d) { if (!c) throw new AssertionError(n + ": " + d); }
  static long rw(OptCtx c, String p, String r) { return c.statsFor(p).counters().getOrDefault("rewrote/" + r, 0L); }
  static Closure topCl(Doc d) { return (Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs(); }
  static OpE add(Ident a, Ident b) { return new OpE(op("+#"), List.of(new VarArg(a), new VarArg(b)), INT, null); }
  static Closure thunk(Expr b, List<Ident> f) { return new Closure("updatable", "none", f, List.of(), b, INT, false); }
  static Doc doc(String mod, List<Binder> formals, Expr body) { Bind top = new Bind(new Binder(gid(mod, "main", "binding"), INT, true), new Closure("reentrant", "none", List.of(), formals, body, INT, false)); return new Doc("w286e06", mod, List.of(), List.of(new BindGroup(false, List.of(top))), Map.of(), Map.of(), Map.of(), new Interface("cccccccccccccccccccccccccccccccc", Map.of())); }
  static CaseE primCase(Ident scr, Ident cb, Expr litRhs, Expr defRhs) { return new CaseE(new App(scr, List.of()), new Binder(cb, INT, false), prim(), List.of(new Alt("lit", null, lit("0"), List.of(), litRhs), new Alt("default", null, null, List.of(), defRhs))); }
  static Doc tlDoc(int kind) { // 0 direct, 1 tick, 2 let-scrut, 3 arm-let, 4 neg-join, 5 neg-rec-arm
    String mod = "W286E06";
    Ident d = lid("d",1), other = lid("other",2), ocb = lid("ocb",3), icb = lid("icb",4), acc1 = lid("acc1",7);
    Expr inLit = add(icb, other), inDef = add(icb, other);
    if (kind == 3 || kind == 5) {
      boolean rec = kind == 5;
      inLit = new LetE(false, rec, List.of(new Bind(new Binder(acc1, INT, false),
          thunk(rec ? add(acc1, other) : add(icb, other), rec ? List.of(acc1, other) : List.of(icb, other)))),
          new App(acc1, List.of()));
    }
    CaseE inner = primCase(kind == 2 || kind == 4 ? acc1 : d, icb, inLit, inDef);
    Expr scrut = inner;
    if (kind == 1) scrut = new TickE("w286.tick", inner);
    if (kind == 2) scrut = new LetE(false, false, List.of(new Bind(new Binder(acc1, INT, false),
        thunk(add(d, other), List.of(d, other)))), inner);
    if (kind == 4) scrut = new LetE(true, false, List.of(new Bind(new Binder(acc1, INT, false),
        thunk(add(d, other), List.of(d, other)))), inner);
    Expr outer = new CaseE(scrut, new Binder(ocb, INT, false), prim(), List.of(
        new Alt("lit", null, lit("0"), List.of(), new LitE(lit("0"))),
        new Alt("default", null, null, List.of(), new App(other, List.of()))));
    return doc(mod, List.of(new Binder(d, INT, false), new Binder(other, INT, false)), outer); }
  static Doc lbDoc(int kind) { // 0 prim hoist, 1 neg-variant, 2 neg-capture
    String mod = "W286E06";
    Ident inv = lid("inv",1), acc = lid("acc",2), i = lid("i",3), go = lid("go",4), cb = lid("cb",5), i1 = lid("i1",8);
    Expr step = new CaseE(new OpE(op("-#"), List.of(new VarArg(i), new LitArg(lit("1"))), INT, null),
        new Binder(i1, INT, false), prim(),
        List.of(new Alt("default", null, null, List.of(), new App(go, List.of(new VarArg(acc), new VarArg(i1))))));
    Expr header = primCase(kind == 1 ? i : inv, cb, new App(acc, List.of()), step);
    Closure goCl = new Closure("jumped-to", "none", List.of(go, inv),
        List.of(new Binder(acc, INT, false), new Binder(i, INT, false)), header, INT, false);
    List<Arg> entry = kind == 2 ? List.of(new VarArg(cb), new LitArg(lit("3")))
        : List.of(new LitArg(lit("0")), new LitArg(lit("3")));
    Expr let = new LetE(false, true, List.of(new Bind(new Binder(go, INT, false), goCl)), new App(go, entry));
    List<Binder> formals = kind == 2 ? List.of(new Binder(inv, INT, false), new Binder(cb, INT, false))
        : List.of(new Binder(inv, INT, false));
    return doc(mod, formals, let); }
  static Doc runTl(int kind) { Doc pre = tlDoc(kind); JstgVerify.verify(pre);
    OptCtx ctx = new OptCtx(true, 4); Doc post = JstgOpt.run(pre, "tail-loop", ctx); JstgVerify.verify(post);
    ck("tl" + kind, rw(ctx, "tail-loop", "case-of-case") >= 1, "no float"); return post; }
  public static void main(String[] args) {
    switch (args[0]) {
      case "tl-direct" -> { Expr b = topCl(runTl(0)).body();
        ck("tl-direct", b instanceof CaseE c && c.scrut() instanceof App, "not floated"); }
      case "tl-tick" -> { Expr b = topCl(runTl(1)).body();
        ck("tl-tick", b instanceof TickE t && t.body() instanceof CaseE c
            && c.scrut() instanceof App, "tick wrapper kept case buried"); }
      case "tl-let" -> { Expr b = topCl(runTl(2)).body();
        ck("tl-let", b instanceof LetE l && l.body() instanceof CaseE c
            && c.scrut() instanceof App s && s.fun().key().equals(lid("acc1",7).key()), "let not floated out"); }
      case "tl-armlet" -> { Expr b = topCl(runTl(3)).body();
        ck("tl-armlet", b instanceof CaseE c && c.alts().get(0).rhs() instanceof LetE l
            && l.body() instanceof CaseE, "scalar let not forwarded"); }
      case "lb-prim-hoist" -> { Doc pre = lbDoc(0); JstgVerify.verify(pre);
        OptCtx ctx = new OptCtx(true, 4); Doc post = JstgOpt.run(pre, "loop-body-normalize", ctx); JstgVerify.verify(post);
        ck("lb-prim-hoist", rw(ctx, "loop-body-normalize", "loop-prim-guard-hoist") == 1, "no hoist");
        CaseE c = (CaseE) topCl(post).body();
        ck("lb-prim-hoist", c.alts().size() == 2 && c.alts().stream().allMatch(a -> a.rhs() instanceof LetE), "arms lack loop let"); }
      case "neg-join-scrut" -> { Doc pre = tlDoc(4); JstgVerify.verify(pre);
        ck("neg-join-scrut", JstgOpt.run(pre, "tail-loop", new OptCtx(true, 4)) == pre, "join let floated"); }
      case "neg-rec-arm" -> { Doc pre = tlDoc(5); JstgVerify.verify(pre);
        ck("neg-rec-arm", JstgOpt.run(pre, "tail-loop", new OptCtx(true, 4)) == pre, "rec arm let floated"); }
      case "neg-lb-variant" -> { Doc pre = lbDoc(1); JstgVerify.verify(pre);
        ck("neg-lb-variant", JstgOpt.run(pre, "loop-body-normalize", new OptCtx(true, 4)) == pre, "variant guard hoisted"); }
      case "neg-lb-capture" -> { Doc pre = lbDoc(2); JstgVerify.verify(pre);
        ck("neg-lb-capture", JstgOpt.run(pre, "loop-body-normalize", new OptCtx(true, 4)) == pre, "capture hoisted"); }
      default -> throw new AssertionError("unknown case " + args[0]); }
    System.out.println("CASE-OK " + args[0]); }
}
'''


class W286E06Triad(unittest.TestCase):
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
    def test_positive_wrappers_and_prim_guard_hoist(self) -> None:
        for case in ("tl-tick", "tl-let", "tl-armlet", "lb-prim-hoist"):
            with self.subTest(case=case):
                self.run_case(case)
    def test_negative_guards_fail_closed(self) -> None:
        for case in ("neg-join-scrut", "neg-rec-arm", "neg-lb-variant", "neg-lb-capture"):
            with self.subTest(case=case):
                self.run_case(case)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
