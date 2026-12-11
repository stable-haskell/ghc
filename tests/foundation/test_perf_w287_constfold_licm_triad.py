#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-e11): Int#/Word# bitwise/shift algebraic identities
in int-word-const-fold + loop-invariant total primop float in peephole-licm.
Regression: x andI# 0 / x xorI# x / x <<# 0 stayed OpE; invariant andI# thunk
inside a rec loop recomputed every iteration. Positive: absorbent, identity,
self-compare, 0-x negate, commuted forms fold; invariant primop thunk floats
above loop. Negative: x andI# 255, shift by 64, quotInt# by 0, distinct-var
ops, type-mismatched lits, loop-variant/divisor primop thunks stay put."""
from __future__ import annotations

import os, subprocess, sys, unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac

ROOT = Path(__file__).resolve().parents[2]
WORK = ROOT / ".build" / "w287-e11"
OPT = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler" / "opt"
JAVA = r'''
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.opt.*; import ghcjvm.rts.Json; import java.util.*;
public class Harness {
  static final List<Rep> INT = List.of(Rep.INT), WORD = List.of(Rep.WORD);
  static Ident lid(String n, int o) { Map<String,Object> m = new LinkedHashMap<>();
    m.put("entity","binding"); m.put("name",n); m.put("ns","v"); m.put("ord",o);
    return new Ident(Json.render(m), "binding", null, null, "v", n, null, o); }
  static Ident gid(String n) { Map<String,Object> m = new LinkedHashMap<>();
    m.put("entity","binding"); m.put("module","W287E11"); m.put("name",n); m.put("ns","d"); m.put("unit","w287e11");
    return new Ident(Json.render(m), "binding", "w287e11", "W287E11", "d", n, null, -1); }
  static Lit ilit(String v) { return new Lit("number","int",v,null,null,null,null,null); }
  static Lit wlit(String v) { return new Lit("number","word",v,null,null,null,null,null); }
  static Op op(String n) { return new Op("primop", n, null, null, null, null, null); }
  static AltType prim() { return new AltType("prim", 0, null, Rep.INT); }
  static void ck(String n, boolean c, String d) { if (!c) throw new AssertionError(n + ": " + d); }
  static long rw(OptCtx c, String p, String r) { return c.statsFor(p).counters().getOrDefault("rewrote/" + r, 0L); }
  static Ident X = lid("x",1), Y = lid("y",2), W = lid("w",3);
  static OpE bin(String n, Arg a, Arg b, List<Rep> rr) { return new OpE(op(n), List.of(a,b), rr, null); }
  static Doc doc(Expr body) {
    Bind top = new Bind(new Binder(gid("main"), INT, true), new Closure("reentrant", "none", List.of(),
        List.of(new Binder(X, INT, false), new Binder(Y, INT, false), new Binder(W, WORD, false)), body, INT, false));
    return new Doc("w287e11", "W287E11", List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(), Map.of(), Map.of(), new Interface("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", Map.of())); }
  static Closure topCl(Doc d) { return (Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs(); }
  static Expr fold(Expr e, OptCtx ctx) { Doc pre = doc(e); JstgVerify.verify(pre);
    Doc post = JstgOpt.run(pre, "int-word-const-fold", ctx); JstgVerify.verify(post); return topCl(post).body(); }
  static void ckLit(String n, Expr e, String type, String val) {
    ck(n, e instanceof LitE l && l.lit().type().equals(type) && l.lit().value().equals(val), String.valueOf(e)); }
  static void ckVar(String n, Expr e, Ident id) {
    ck(n, e instanceof App a && a.args().isEmpty() && a.fun().key().equals(id.key()), String.valueOf(e)); }
  static Doc loopDoc(String prim, boolean variant) {
    Ident inv = lid("inv",1), a = lid("a",2), acc = lid("acc",3), i = lid("i",4), go = lid("go",5),
        m = lid("m",6), acc1 = lid("acc1",7);
    Expr primE = bin(prim, new VarArg(inv), new VarArg(variant ? i : a), INT);
    Closure thunk = new Closure("updatable", "none", List.of(inv, variant ? i : a), List.of(), primE, INT, false);
    Expr innerBody = new CaseE(bin("+#", new VarArg(m), new VarArg(acc), INT), new Binder(acc1, INT, false), prim(),
        List.of(new Alt("default", null, null, List.of(), new App(go, List.of(new VarArg(acc1), new VarArg(i))))));
    Closure goCl = new Closure("jumped-to", "none", List.of(go, inv, a),
        List.of(new Binder(acc, INT, false), new Binder(i, INT, false)),
        new LetE(false, false, List.of(new Bind(new Binder(m, INT, false), thunk)), innerBody), INT, false);
    Expr let = new LetE(false, true, List.of(new Bind(new Binder(go, INT, false), goCl)),
        new App(go, List.of(new LitArg(ilit("0")), new LitArg(ilit("0")))));
    Bind top = new Bind(new Binder(gid("main"), INT, true), new Closure("reentrant", "none", List.of(),
        List.of(new Binder(inv, INT, false), new Binder(a, INT, false)), let, INT, false));
    return new Doc("w287e11", "W287E11", List.of(), List.of(new BindGroup(false, List.of(top))),
        Map.of(), Map.of(), Map.of(), new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of())); }
  public static void main(String[] args) {
    switch (args[0]) {
      case "regression" -> {
        OptCtx c1 = new OptCtx(true, 4);
        ckLit("and0", fold(bin("andI#", new VarArg(X), new LitArg(ilit("0")), INT), c1), "int", "0");
        ck("and0", rw(c1, "int-word-const-fold", "var-op-identity") >= 1, "no identity rewrite");
        ckLit("xor-self", fold(bin("xorI#", new VarArg(X), new VarArg(X), INT), new OptCtx(true, 4)), "int", "0");
        ckVar("shl0", fold(bin("uncheckedIShiftL#", new VarArg(X), new LitArg(ilit("0")), INT), new OptCtx(true, 4)), X);
        ckLit("or-allones", fold(bin("orI#", new VarArg(X), new LitArg(ilit("-1")), INT), new OptCtx(true, 4)), "int", "-1");
        ckLit("const-still", fold(bin("+#", new LitArg(ilit("2")), new LitArg(ilit("3")), INT), new OptCtx(true, 4)), "int", "5"); }
      case "positive" -> {
        ckVar("or0-comm", fold(bin("orI#", new LitArg(ilit("0")), new VarArg(X), INT), new OptCtx(true, 4)), X);
        ckVar("and-allones-word", fold(bin("and#", new VarArg(W), new LitArg(wlit("18446744073709551615")), WORD), new OptCtx(true, 4)), W);
        ckVar("plusword0", fold(bin("plusWord#", new VarArg(W), new LitArg(wlit("0")), WORD), new OptCtx(true, 4)), W);
        ckLit("ltword-self", fold(bin("ltWord#", new VarArg(W), new VarArg(W), INT), new OptCtx(true, 4)), "int", "0");
        ckLit("leword-self", fold(bin("leWord#", new VarArg(W), new VarArg(W), INT), new OptCtx(true, 4)), "int", "1");
        ckLit("sub-self", fold(bin("-#", new VarArg(X), new VarArg(X), INT), new OptCtx(true, 4)), "int", "0");
        Expr neg = fold(bin("-#", new LitArg(ilit("0")), new VarArg(X), INT), new OptCtx(true, 4));
        ck("neg", neg instanceof OpE o && o.op().name().equals("negateInt#"), String.valueOf(neg));
        ckVar("mul1", fold(bin("*#", new VarArg(X), new LitArg(ilit("1")), INT), new OptCtx(true, 4)), X);
        ckVar("srl0", fold(bin("uncheckedShiftRL#", new VarArg(W), new LitArg(ilit("0")), WORD), new OptCtx(true, 4)), W); }
      case "licm-positive" -> {
        Doc pre = loopDoc("andI#", false); JstgVerify.verify(pre);
        OptCtx ctx = new OptCtx(true, 4); Doc post = JstgOpt.run(pre, "peephole-licm", ctx); JstgVerify.verify(post);
        ck("licm-primop", rw(ctx, "peephole-licm", "licm-primop-float") >= 1, "primop thunk not floated");
        ck("licm-primop", topCl(post).body() instanceof LetE outer && !outer.rec()
            && outer.binds().size() == 1 && outer.binds().get(0).binder().id().name().equals("m")
            && outer.body() instanceof LetE loop && loop.rec(), String.valueOf(topCl(post).body())); }
      case "negative" -> {
        Expr[] bad = { bin("andI#", new VarArg(X), new LitArg(ilit("255")), INT),
            bin("uncheckedIShiftL#", new VarArg(X), new LitArg(ilit("64")), INT),
            bin("quotInt#", new VarArg(X), new LitArg(ilit("0")), INT),
            bin("+#", new VarArg(X), new VarArg(Y), INT),
            bin("+#", new VarArg(X), new LitArg(wlit("0")), INT),
            bin("andI#", new VarArg(X), new LitArg(wlit("0")), INT) };
        for (Expr e : bad) { OptCtx ctx = new OptCtx(true, 4);
          ck("neg", fold(e, ctx) == e, "must stay put: " + e);
          ck("neg", rw(ctx, "int-word-const-fold", "var-op-identity") == 0, "identity wrongly fired"); }
        for (String[] cfg : new String[][]{{"andI#", "v"}, {"quotInt#", "i"}}) {
          Doc pre = loopDoc(cfg[0], cfg[1].equals("v")); JstgVerify.verify(pre);
          OptCtx ctx = new OptCtx(true, 4); Doc post = JstgOpt.run(pre, "peephole-licm", ctx);
          ck("neg-licm", rw(ctx, "peephole-licm", "licm-primop-float") == 0, cfg[0] + " wrongly floated");
          ck("neg-licm", topCl(post).body() instanceof LetE l && l.rec(), "loop shape changed"); } }
      default -> throw new AssertionError("unknown case " + args[0]); }
    System.out.println("CASE-OK " + args[0]); }
}
'''


class W287ConstfoldLicmTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = resolve_javac(); cls.java = str(Path(cls.javac).parent / "java")
        assert Path(cls.java).is_file(), "java sibling of javac not found"
        WORK.mkdir(parents=True, exist_ok=True); src = WORK / "Harness.java"; src.write_text(JAVA, encoding="utf-8")
        prebuilt = [ROOT / ".build" / "jvm" / m for m in ("compiler", "rts")]
        assert all(p.is_dir() for p in prebuilt), "prebuilt .build/jvm classes required"
        cls.classes = cached_javac([OPT / "IntWordConstFoldPass.java", OPT / "PeepholeLicmPass.java", src],
                                   classpath=prebuilt, javac_bin=cls.javac, timeout_s=300)
        cls.cp = os.pathsep.join([str(cls.classes), *map(str, prebuilt)])
    def run_case(self, case: str) -> None:
        p = subprocess.run([self.java, "-cp", self.cp, "Harness", case], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:]); self.assertIn(f"CASE-OK {case}", p.stdout)
    def test_regression_identities_and_existing_const_fold(self) -> None:
        self.run_case("regression")
    def test_positive_word_int_identities_and_licm_primop_float(self) -> None:
        self.run_case("positive"); self.run_case("licm-positive")
    def test_negative_fail_closed(self) -> None:
        self.run_case("negative"); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
