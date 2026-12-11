#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-e12): no intermediate box/thunk per iteration in
tight accumulator loops. ComprehensionSum filter reuses the head field
destructured on the producer spine; FoldShow peels every C# destructure to
the chr# lane (boxed escapes keep their one let box);
SpeculativeIsLoop add/sub is one fused addIntC#/subIntC# multi case.
Regression: plain filter, single destructure, bitwise outer. Negative:
wrong-rep field, case-binder capture, partial integerMod. After fast build."""
from __future__ import annotations
import shutil, subprocess, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W288Probe {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Types", "con", n, null, 0); }
  static Ident wk(String n) { return new Ident(n, "var", "u", "GHC.Internal.Bignum.Integer", "var", n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static LitArg litA(String x) { return new LitArg(lit(x)); }
  static OpE op(String n, List<Arg> a, Rep... r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, List.of(r), null); }
  static final AltType ALG = new AltType("alg", 0, null, null); static final AltType PRIMI = new AltType("prim", 0, null, Rep.INT); static final AltType POLY = new AltType("poly", 0, null, null);
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", List.of(), a, body, res, false); }
  static List<String> bad = new ArrayList<>();
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad.add(n); }
  static int cnt(String s, String sub) { int n = 0, i = 0; while ((i = s.indexOf(sub, i)) >= 0) { n++; i += sub.length(); } return n; }
  static Map<String, Constructor> ctors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put("[]", new Constructor(con("[]"), id("List"), 0, 0, List.of(), null)); m.put("(:)", new Constructor(con("(:)"), id("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put("I#", new Constructor(con("I#"), id("Int"), 0, 1, List.of(Rep.INT), null)); m.put("C#", new Constructor(con("C#"), id("Char"), 0, 1, List.of(Rep.INT), null)); m.put("IS", new Constructor(con("IS"), id("Integer"), 0, 1, List.of(Rep.INT), null));
    return m; }
  static Alt def(Expr e) { return new Alt("default", null, null, List.of(), e); }
  // ---- ComprehensionSum: sum closure + scope (w279 shape) ----
  static Closure sumClosure() {
    Expr step = new CaseE(op("+#", List.of(v("acc"), v("vf")), Rep.INT), b("accN", Rep.INT), PRIMI, List.of(def(new App(id("sum"), List.of(v("accN"), v("ws"))))));
    Expr elem = new CaseE(new App(id("w"), List.of()), b("eb", Rep.LIFTED), ALG, List.of(new Alt("data", con("I#"), null, List.of(b("vf", Rep.INT)), step)));
    Expr body = new CaseE(new App(id("zs"), List.of()), b("sd", Rep.LIFTED), ALG, List.of(new Alt("data", con("[]"), null, List.of(), new App(id("acc"), List.of())), new Alt("data", con("(:)"), null, List.of(b("w", Rep.LIFTED), b("ws", Rep.LIFTED)), elem)));
    return fn(List.of(b("acc", Rep.INT), b("zs", Rep.LIFTED)), body, List.of(Rep.INT)); }
  static Expr buildHole() {
    Expr cons = new ConE(con("(:)"), List.of(v("y"), v("t")), List.of());
    return new CaseE(new App(id("prod"), List.of(v("ys"))), b("t", Rep.LIFTED), POLY, List.of(def(cons))); }
  static LetE compLet(Expr consArm) {
    Expr prodBody = new CaseE(new App(id("xs"), List.of()), b("pd", Rep.LIFTED), ALG, List.of(new Alt("data", con("[]"), null, List.of(), new ConE(con("[]"), List.of(), List.of())), new Alt("data", con("(:)"), null, List.of(b("y", Rep.LIFTED), b("ys", Rep.LIFTED)), consArm)));
    Expr inner = new CaseE(new App(id("sum"), List.of(litA("0"), v("l"))), b("r", Rep.INT), PRIMI, List.of(def(new App(id("r"), List.of()))));
    Expr body = new CaseE(new App(id("prod"), List.of(v("xs0"))), b("l", Rep.LIFTED), ALG, List.of(def(inner)));
    return new LetE(true, true, List.of(new Bind(new Binder(id("prod"), List.of(Rep.LIFTED), false), fn(List.of(b("xs", Rep.LIFTED)), prodBody, List.of(Rep.LIFTED))), new Bind(new Binder(id("sum"), List.of(Rep.INT), false), sumClosure())), body); }
  static LetE compDestructured(Rep fieldRep) { Expr arm = new CaseE(new App(id("y"), List.of()), b("cd", Rep.LIFTED), ALG, List.of(new Alt("data", con("I#"), null, List.of(b("v", fieldRep)), buildHole()))); return compLet(arm); }
  // ---- FoldShow: foldl'-over-show site (w280 shape) ----
  static Expr charCase(String wk2, String cr, Rep fieldRep, boolean capture) {
    List<Arg> args = new ArrayList<>(List.of(v("acc"), v(wk2)));
    if (capture) { args.add(v(cr)); }
    return new CaseE(new App(id("c"), List.of()), b(cr, Rep.LIFTED), new AltType("alg", 0, con("Char"), null),
        List.of(new Alt("data", con("C#"), null, List.of(b(wk2, fieldRep)), new App(id("ext"), args)))); }
  static LetE foldLet(Rep chRep, Expr consBody) {
    Ident nilId = new Ident("nil-key", "const", "u", "GHC.Types", "const", "[]", null, 0);
    Closure showCl = fn(List.of(), new App(con("$fShowInteger_integerToString'"), List.of(v("n"), new VarArg(nilId))), List.of(Rep.LIFTED));
    Closure cons = fn(List.of(b("acc", Rep.INT), b("c", chRep)), consBody, List.of(Rep.INT));
    Ident f = new Ident("foldl'-key", "var", "u", "Data.List", "var", "foldl'", null, 0);
    App fold = new App(f, List.of(v("f"), litA("0"), v("xs")));
    return new LetE(false, false, List.of(
        new Bind(new Binder(id("n"), List.of(Rep.LIFTED), false), fn(List.of(), new LitE(lit("7")), List.of(Rep.LIFTED))),
        new Bind(new Binder(id("xs"), List.of(Rep.LIFTED), false), showCl),
        new Bind(new Binder(id("f"), List.of(Rep.LIFTED), false), cons)), fold); }
  static String fusedShow(Expr body) { return FoldShowLowering.rewriteLet(foldLet(Rep.LIFTED, body), ctors(), new HashSet<>()).toString(); }
  static Expr twoCases(Rep r1, Rep r2, boolean capture2) {
    List<Alt> alts = List.of(new Alt("lit", null, lit("1"), List.of(), charCase("w1", "cr1", r1, false)), def(charCase("w2", "cr2", r2, capture2)));
    return new CaseE(op("==#", List.of(v("acc"), litA("0")), Rep.INT), b("t", Rep.INT), PRIMI, alts); }
  // ---- SpeculativeIsLoop: -O2 case-spine tail loop ----
  static LetE specLet(String outerName) {
    Expr rec = new App(id("go"), List.of(v("nextAcc"), v("nextI")));
    Expr fCase = new CaseE(new ConE(con("IS"), List.of(v("i")), List.of()), b("f", Rep.LIFTED), ALG, List.of(def(rec)));
    Expr xCase = new CaseE(new App(wk("integerXor"), List.of(v("f"), v("s"))), b("x", Rep.LIFTED), POLY, List.of(def(fCase)));
    Expr accCase = new CaseE(new App(wk(outerName), List.of(v("acc"), v("x"))), b("nextAcc", Rep.LIFTED), POLY, List.of(def(xCase)));
    Expr recArm = new CaseE(op("+#", List.of(v("i"), litA("1")), Rep.INT), b("nextI", Rep.INT), PRIMI, List.of(def(accCase)));
    Expr exitCase = new CaseE(op(">#", List.of(v("i"), v("n")), Rep.INT), b("gd", Rep.INT), PRIMI,
        List.of(def(new App(id("acc"), List.of())), new Alt("lit", null, lit("0"), List.of(), recArm)));
    Expr seq = new CaseE(new App(id("acc"), List.of()), null, POLY, List.of(def(exitCase)));
    Closure goCl = new Closure("reentrant", "none", List.of(id("s")), List.of(b("acc", Rep.LIFTED), b("i", Rep.INT)), seq, List.of(Rep.LIFTED), false);
    return new LetE(true, true, List.of(new Bind(new Binder(id("go"), List.of(Rep.LIFTED), false), goCl)), new App(id("go"), List.of(v("a0"), v("i0")))); }
  public static void main(String[] x) {
    Map<String, Constructor> ct = ctors();
    LetE plain = compLet(buildHole()); LetE po = ComprehensionSumLowering.rewriteLet(plain, ct, new HashSet<>());
    ck(po != plain && po.toString().contains("id=vf#"), "regression plain filter re-cases head");
    LetE dest = compDestructured(Rep.INT); LetE do2 = ComprehensionSumLowering.rewriteLet(dest, ct, new HashSet<>());
    ck(do2 != dest && do2.toString().contains("id=v#") && !do2.toString().contains("id=vf#"), "destructured head field splices directly");
    LetE wrong = compDestructured(Rep.DOUBLE); LetE wo = ComprehensionSumLowering.rewriteLet(wrong, ct, new HashSet<>());
    ck(wo != wrong && wo.toString().contains("id=vf#"), "negative wrong-rep field keeps element case");
    String single = fusedShow(charCase("w", "cr", Rep.INT, false));
    ck(single.contains("chr#") && !single.contains("ConRhs") && !single.contains("ConE["), "regression single destructure box-free");
    String multi = fusedShow(twoCases(Rep.INT, Rep.INT, false));
    ck(multi.contains("chr#") && !multi.contains("ConRhs") && !multi.contains("ConE["), "multi destructure peels box-free");
    String esc = fusedShow(new App(id("ext"), List.of(v("acc"), v("c"))));
    ck(esc.contains("ConRhs"), "boxed escape keeps let box");
    ck(fusedShow(twoCases(Rep.INT, Rep.INT, true)).contains("ConE["), "negative case-binder capture keeps box");
    ck(fusedShow(twoCases(Rep.DOUBLE, Rep.INT, false)).contains("ConE["), "negative wrong-rep destructure keeps box");
    LetE sa = specLet("integerAdd"); LetE sao = SpeculativeIsLoopLowering.rewriteLet(sa, ct, new HashSet<>()); String sas = sao.toString();
    ck(sao != sa && sas.contains("addIntC#") && cnt(sas, "xorI#") == 1 && !sas.contains("andI#"), "add fuses via addIntC# only");
    LetE ss = specLet("integerSub"); LetE sso = SpeculativeIsLoopLowering.rewriteLet(ss, ct, new HashSet<>());
    ck(sso != ss && sso.toString().contains("subIntC#") && !sso.toString().contains("andI#"), "sub fuses via subIntC# only");
    LetE sx = specLet("integerXor"); LetE sxo = SpeculativeIsLoopLowering.rewriteLet(sx, ct, new HashSet<>()); ck(sxo != sx && !sxo.toString().contains("addIntC#"), "regression bitwise outer unchanged");
    LetE sm = specLet("integerMod"); ck(SpeculativeIsLoopLowering.rewriteLet(sm, ct, new HashSet<>()) == sm, "negative partial integerMod refused");
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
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
class SumFoldIsLoopTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive_and_regression(self) -> None:
        for leg in ("regression plain filter re-cases head", "destructured head field splices directly", "regression single destructure box-free", "multi destructure peels box-free", "boxed escape keeps let box", "add fuses via addIntC# only", "sub fuses via subIntC# only", "regression bitwise outer unchanged"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("negative wrong-rep field keeps element case", "negative case-binder capture keeps box", "negative wrong-rep destructure keeps box", "negative partial integerMod refused"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        self.assertIn("addIntC#", (base / "SpeculativeIsLoopLowering.java").read_text())
        self.assertIn("headField", (base / "ComprehensionSumLowering.java").read_text())
        self.assertIn("directFields", (base / "FoldShowLowering.java").read_text())
if __name__ == "__main__": unittest.main()
