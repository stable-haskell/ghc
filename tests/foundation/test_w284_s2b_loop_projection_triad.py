#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w284-s2b): loop-invariant projection hoisting.
Regression: tick-wrapped header case in an inner tail loop never hoisted.
Positive: ``loop-body-normalize`` hoists it (tick preserved inside) and
``peephole-licm`` collapses a redundant prim guard. Negative: loop-variant
scrutinee, entry-arg alt-binder capture, unseen inner literal stay put.
"""
from __future__ import annotations

import glob
import os
import shutil
import subprocess
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
WORK = ROOT / ".build" / "w284-s2b"
JAVA = r'''
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.opt.*; import ghcjvm.rts.Json; import java.util.*;
public class Harness {
  static final List<Rep> INT = List.of(Rep.INT), LIFTED = List.of(Rep.LIFTED);
  static Ident lid(String n, int o) { Map<String,Object> m = new LinkedHashMap<>();
    m.put("entity","binding"); m.put("name",n); m.put("ns","v"); m.put("ord",o);
    return new Ident(Json.render(m), "binding", null, null, "v", n, null, o); }
  static Ident gid(String mod, String n, String e) { Map<String,Object> m = new LinkedHashMap<>();
    m.put("entity",e); m.put("module",mod); m.put("name",n); m.put("ns","d"); m.put("unit","w284s2b");
    return new Ident(Json.render(m), e, "w284s2b", mod, "d", n, null, -1); }
  static Lit lit(String v) { return new Lit("number","int",v,null,null,null,null,null); }
  static Op op(String n) { return new Op("primop", n, null, null, null, null, null); }
  static AltType prim() { return new AltType("prim", 0, null, Rep.INT); }
  static void ck(String n, boolean c, String d) { if (!c) throw new AssertionError(n + ": " + d); }
  static long rw(OptCtx c, String p, String r) { return c.statsFor(p).counters().getOrDefault("rewrote/" + r, 0L); }
  static Closure topCl(Doc d) { return (Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs(); }
  static long countOn(Expr e, String k) { long n = 0;
    if (e instanceof CaseE c) { if (c.scrut() instanceof App s && s.args().isEmpty() && s.fun().key().equals(k)) n++;
      for (Alt a : c.alts()) n += countOn(a.rhs(), k); }
    else if (e instanceof LetE l) { for (Bind b : l.binds()) if (b.rhs() instanceof Closure cl && cl.body() != null) n += countOn(cl.body(), k); n += countOn(l.body(), k); }
    else if (e instanceof TickE t) n = countOn(t.body(), k); return n; }
  static Doc loopDoc(boolean variant, boolean capture) {
    String mod = "W284S2B"; Ident con = gid(mod, "Box", "constructor"), ty = gid(mod, "BoxTy", "tycon");
    Ident inv = lid("inv",1), acc = lid("acc",2), i = lid("i",3), go = lid("go",4), cb = lid("cb",5), a = lid("a",6), acc1 = lid("acc1",7);
    Expr step = new CaseE(new OpE(op("+#"), List.of(new VarArg(acc), new VarArg(a)), INT, null), new Binder(acc1, INT, false), prim(),
        List.of(new Alt("default", null, null, List.of(), new App(go, List.of(new VarArg(acc1), new VarArg(i))))));
    Expr header = new CaseE(new App(variant ? i : inv, List.of()), new Binder(cb, LIFTED, false), new AltType("alg", 0, ty, null),
        List.of(new Alt("data", con, null, List.of(new Binder(a, INT, false)), step)));
    Closure goCl = new Closure("jumped-to", "none", variant ? List.of(go) : List.of(go, inv),
        List.of(new Binder(acc, INT, false), new Binder(i, INT, false)), new TickE("w284.tick", header), INT, false);
    List<Arg> entry = capture ? List.of(new VarArg(a), new LitArg(lit("0"))) : List.of(new LitArg(lit("0")), new LitArg(lit("0")));
    Expr let = new LetE(false, true, List.of(new Bind(new Binder(go, INT, false), goCl)), new App(go, entry));
    Bind top = new Bind(new Binder(gid(mod, "main", "binding"), INT, true), new Closure("reentrant", "none", List.of(),
        List.of(new Binder(inv, LIFTED, false), new Binder(a, INT, false)), let, INT, false));
    return new Doc("w284s2b", mod, List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(con.key(), new Constructor(con, ty, 1, 1, INT, null)), Map.of(ty.key(), new TyConEntry(ty, List.of(con), List.of(1))),
        Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of())); }
  static Doc primDoc(boolean unseen) {
    String mod = "W284S2B"; Ident d = lid("d",1), other = lid("other",2), ocb = lid("ocb",3), icb = lid("icb",4), wb = lid("wb",5);
    Expr innerBody = new CaseE(new OpE(op("+#"), List.of(new VarArg(icb), new VarArg(other)), INT, null), new Binder(wb, INT, false), prim(),
        List.of(new Alt("default", null, null, List.of(), new App(wb, List.of()))));
    Expr inner = new CaseE(new App(d, List.of()), new Binder(icb, INT, false), prim(), List.of(
        new Alt("lit", null, lit(unseen ? "1" : "0"), List.of(), new App(other, List.of())), new Alt("default", null, null, List.of(), innerBody)));
    Expr outer = new CaseE(new App(d, List.of()), new Binder(ocb, INT, false), prim(), List.of(
        new Alt("lit", null, lit("0"), List.of(), new LitE(lit("0"))), new Alt("default", null, null, List.of(), inner)));
    Bind top = new Bind(new Binder(gid(mod, "main", "binding"), INT, true), new Closure("reentrant", "none", List.of(),
        List.of(new Binder(d, INT, false), new Binder(other, INT, false)), outer, INT, false));
    return new Doc("w284s2b", mod, List.of(), List.of(new BindGroup(false, List.of(top))), Map.of(), Map.of(), Map.of(),
        new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of())); }
  public static void main(String[] args) {
    switch (args[0]) {
      case "tick-header" -> { Doc pre = loopDoc(false, false); JstgVerify.verify(pre);
        OptCtx ctx = new OptCtx(true, 4); Doc post = JstgOpt.run(pre, "peephole-licm", ctx); JstgVerify.verify(post);
        ck("tick-header", rw(ctx, "peephole-licm", "licm-header-case") >= 1, "header hoist did not fire");
        ck("tick-header", topCl(post).body() instanceof CaseE, "projection not above loop"); }
      case "loopbody-hoist" -> { Doc pre = loopDoc(false, false); JstgVerify.verify(pre);
        OptCtx ctx = new OptCtx(true, 4); Doc post = JstgOpt.run(pre, "loop-body-normalize", ctx); JstgVerify.verify(post);
        ck("loopbody-hoist", rw(ctx, "loop-body-normalize", "loop-projection-hoist") == 1, "no hoist");
        LetE let = (LetE) ((CaseE) topCl(post).body()).alts().get(0).rhs();
        ck("loopbody-hoist", ((Closure) let.binds().get(0).rhs()).body() instanceof TickE, "tick lost"); }
      case "prim-collapse" -> { Doc pre = primDoc(false); JstgVerify.verify(pre);
        OptCtx ctx = new OptCtx(true, 4); Doc post = JstgOpt.run(pre, "peephole-licm", ctx); JstgVerify.verify(post);
        ck("prim-collapse", rw(ctx, "peephole-licm", "redundant-prim-guard") >= 1, "no collapse");
        ck("prim-collapse", countOn(topCl(post).body(), lid("d",1).key()) == 1, "inner guard remains"); }
      case "neg-variant" -> { Doc pre = loopDoc(true, false); JstgVerify.verify(pre);
        ck("neg-variant", JstgOpt.run(pre, "loop-body-normalize", new OptCtx(true, 4)) == pre, "variant hoisted"); }
      case "neg-capture" -> { Doc pre = loopDoc(false, true); JstgVerify.verify(pre);
        ck("neg-capture", JstgOpt.run(pre, "loop-body-normalize", new OptCtx(true, 4)) == pre, "capture hoisted"); }
      case "neg-unseen-lit" -> { Doc pre = primDoc(true); JstgVerify.verify(pre);
        OptCtx ctx = new OptCtx(true, 4); Doc post = JstgOpt.run(pre, "peephole-licm", ctx);
        ck("neg-unseen-lit", rw(ctx, "peephole-licm", "redundant-prim-guard") == 0, "unseen lit collapsed");
        ck("neg-unseen-lit", countOn(topCl(post).body(), lid("d",1).key()) == 2, "guard wrongly removed"); }
      default -> throw new AssertionError("unknown case " + args[0]); }
    System.out.println("CASE-OK " + args[0]); }
}
'''


def find_tool(name: str) -> str:
    hits = sorted(glob.glob(f"/nix/store/*temurin-bin-25*/bin/{name}"))
    if hits:
        return hits[-1]
    found = shutil.which(name)
    assert found, f"{name} not found"
    return found


class W284S2bTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.javac, cls.java = find_tool("javac"), find_tool("java")
        WORK.mkdir(parents=True, exist_ok=True)
        src = WORK / "Harness.java"
        src.write_text(JAVA, encoding="utf-8")
        prebuilt = [ROOT / ".build" / "jvm" / m for m in ("compiler", "rts")]
        assert all(p.is_dir() for p in prebuilt), "prebuilt .build/jvm classes required"
        opt = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "opt"
        cls.classes = cached_javac([opt / "PeepholeLicmPass.java", opt / "LoopBodyNormalizePass.java", src],
                                   classpath=prebuilt, javac_bin=cls.javac, timeout_s=300)
        cls.cp = os.pathsep.join([str(cls.classes), *map(str, prebuilt)])
    def run_case(self, case: str) -> None:
        proc = subprocess.run([self.java, "-cp", self.cp, "Harness", case],
                              cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn(f"CASE-OK {case}", proc.stdout)
    def test_regression_tick_wrapped_header_hoist(self) -> None:
        self.run_case("tick-header")
    def test_positive_projection_hoist_and_prim_guard_collapse(self) -> None:
        self.run_case("loopbody-hoist")
        self.run_case("prim-collapse")
    def test_negative_guards_fail_closed(self) -> None:
        for case in ("neg-variant", "neg-capture", "neg-unseen-lit"):
            with self.subTest(case=case):
                self.run_case(case)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
