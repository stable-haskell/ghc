#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w281-s3c): nested selector elision + lazy pipelines.
Regression: plain ref selector, scrutinee single-entry, plain list sum fuse.
Fix: SelectorThunkLowering.matchNested composes chained selectors into one
ref path (eliding intermediate links); SingleEntryThunkLowering collapses a
nested-selector scrutinee chain to its single base mention; Comprehension-
SumLowering matches lazily tick-wrapped producer/consumer/body shapes.
Positive: depth-2/3 nested paths, tick-wrapped chain, depth-2/3 scrutinee
chains, scc-tick-wrapped list fusion. Negative: plain/word/foreign/shadowed/
prof nested selectors, foreign/key-carrying chains, prof-tick fusion refuse.
"""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W281NestedSelCheck {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Types", "con", n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static App app(String k, VarArg... as) { return new App(id(k), List.of(as)); }
  static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static LitArg litA(String x) { return new LitArg(lit(x)); }
  static final AltType ALG = new AltType("alg", 0, null, null);
  static final AltType PRIMI = new AltType("prim", 0, null, Rep.INT);
  static final Rep L = Rep.LIFTED;
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", List.of(), a, body, res, false); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w281: " + leg); } else { bad.add(leg); } }
  static Constructor kc(String c, Rep... rs) { return new Constructor(id(c), id("T"), 0, rs.length, List.of(rs), null); }
  static Map<String, Constructor> ctors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put("[]", kc("[]")); m.put("(:)", kc("(:)", L, L)); m.put("I#", kc("I#", Rep.INT));
    m.put("P", kc("P", L, L)); m.put("Q", kc("Q", L, L)); m.put("R", kc("R", L, L)); return m; }
  static Alt dalt(String c, List<Binder> bs, Expr rhs) { return new Alt("data", id(c), null, bs, rhs); }
  static Alt defA(Expr e) { return new Alt("default", null, null, List.of(), e); }
  static String selN(Expr rhs) {
    try {
      Expr body = new CaseE(app("tgt"), null, ALG, List.of(dalt("P", List.of(b("a", L), b("bb", L)), rhs)));
      Bind bind = new Bind(b("sel", L), new Closure("updatable", "none", List.of(id("tgt")), List.of(), body, null, false));
      var o = SelectorThunkLowering.matchNested(bind, ctors());
      return o.isEmpty() ? "empty" : "present:" + o.get().targetKey() + ":" + o.get().refPath() + ":" + o.get().depth() + ":" + o.get().elidedIntermediates() + ":" + o.get().elidesIntermediate();
    } catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); } }
  static Expr nest2() { return new CaseE(app("bb"), b("ib", L), ALG, List.of(dalt("Q", List.of(b("c", L), b("d", L)), app("d")))); }
  static Expr nest3() {
    Expr inner = new CaseE(app("dd"), b("ic", L), ALG, List.of(dalt("R", List.of(b("e", L), b("f", L)), app("e"))));
    return new CaseE(app("bb"), b("ib", L), ALG, List.of(dalt("Q", List.of(b("c", L), b("dd", L)), inner))); }
  static String se(Expr body) {
    try {
      Bind xb = new Bind(b("x", L), new Closure("single-entry", "none", List.of(), List.of(), app("k"), null, false));
      return "" + SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(xb), body), xb);
    } catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); } }
  static CaseE caseOf(Expr s) { return new CaseE(s, null, null, List.of(defA(new LitE(lit("1"))))); }
  static CaseE chainCase(String scr, String bind, String ret) {
    return new CaseE(app(scr), b(bind, L), ALG, List.of(dalt("P", List.of(b("a", L), b("bb", L)), app(ret)))); }
  static Closure sumClosure() {
    OpE plus = new OpE(new Op("primop", "+#", null, null, null, null, null), List.of(v("acc"), v("vf")), List.of(Rep.INT), null);
    Expr step = new CaseE(plus, b("accN", Rep.INT), PRIMI, List.of(defA(app("sum", v("accN"), v("ws")))));
    Expr elem = new CaseE(app("w"), b("eb", L), ALG, List.of(new Alt("data", con("I#"), null, List.of(b("vf", Rep.INT)), step)));
    Expr body = new CaseE(app("zs"), b("sd", L), ALG, List.of(new Alt("data", con("[]"), null, List.of(), app("acc")), new Alt("data", con("(:)"), null, List.of(b("w", L), b("ws", L)), elem)));
    return fn(List.of(b("acc", Rep.INT), b("zs", L)), body, List.of(Rep.INT)); }
  static Expr tick(String t, Expr e) { return t == null ? e : new TickE(t, e); }
  static LetE listLet(String t) {
    Expr prodBody = new CaseE(tick(t, app("xs")), b("pd", L), ALG, List.of(new Alt("data", con("[]"), null, List.of(), new ConE(con("[]"), List.of(), List.of())),
        new Alt("data", con("(:)"), null, List.of(b("y", L), b("ys", L)), app("prod", v("ys")))));
    prodBody = tick(t, prodBody);
    Expr sumCall = new CaseE(new App(id("sum"), List.of(litA("0"), v("l"))), b("r", Rep.INT), PRIMI, List.of(defA(app("r"))));
    Expr scope = new CaseE(tick(t, app("prod", v("xs0"))), b("l", L), ALG, List.of(defA(sumCall)));
    return new LetE(true, true, List.of(new Bind(new Binder(id("prod"), List.of(L), false), fn(List.of(b("xs", L)), prodBody, List.of(L))),
        new Bind(new Binder(id("sum"), List.of(Rep.INT), false), sumClosure())), scope); }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    check(bad, "p-nested2", selN(nest2()).equals("present:tgt:[1, 1]:2:1:true"));
    check(bad, "p-nested3", selN(nest3()).equals("present:tgt:[1, 1, 0]:3:2:true"));
    check(bad, "p-nested-tick", selN(new TickE("scc", nest2())).equals("present:tgt:[1, 1]:2:1:true"));
    check(bad, "r-nested-plain", selN(app("bb")).equals("empty"));
    check(bad, "r-nested-word", selN(new CaseE(app("bb"), b("ib", L), ALG, List.of(dalt("Q", List.of(b("c", L), b("w", Rep.INT)), app("w"))))).equals("empty"));
    check(bad, "r-nested-foreign", selN(new CaseE(app("zz"), b("ib", L), ALG, List.of(dalt("Q", List.of(b("c", L), b("d", L)), app("d"))))).equals("empty"));
    check(bad, "r-nested-shadow", selN(new CaseE(app("bb"), b("ib", L), ALG, List.of(dalt("Q", List.of(b("tgt", L), b("d", L)), app("d"))))).equals("empty"));
    check(bad, "r-nested-prof", selN(new TickE("prof", nest2())).equals("empty"));
    check(bad, "r-nested-nulls", SelectorThunkLowering.matchNested(null, ctors()).isEmpty() && SelectorThunkLowering.matchNested(new Bind(null, null), null).isEmpty());
    Expr d2 = caseOf(chainCase("x", "ib", "a"));
    check(bad, "p-chain-depth2", SingleEntryThunkLowering.nestedSelectorChainDepth(d2, "x") == 2 && se(d2).equals("true"));
    Expr d3 = caseOf(new CaseE(chainCase("x", "ib", "a"), b("ob", L), ALG, List.of(defA(app("ob")))));
    check(bad, "p-chain-depth3", SingleEntryThunkLowering.nestedSelectorChainDepth(d3, "x") == 3 && se(d3).equals("true"));
    check(bad, "r-chain-foreign", SingleEntryThunkLowering.nestedSelectorChainDepth(caseOf(chainCase("x", "ib", "zz")), "x") == -1);
    Expr argKey = caseOf(new CaseE(new App(id("x"), List.of(v("x"))), b("ib", L), ALG, List.of(dalt("P", List.of(b("a", L), b("bb", L)), app("a")))));
    check(bad, "r-chain-argkey", SingleEntryThunkLowering.nestedSelectorChainDepth(argKey, "x") == -1 && se(argKey).equals("false"));
    check(bad, "regression-plain-scrutinee", se(caseOf(app("x"))).equals("true") && SingleEntryThunkLowering.nestedSelectorChainDepth(caseOf(app("x")), "x") == 1);
    Map<String, Constructor> ct = ctors();
    LetE plain = listLet(null);
    check(bad, "regression-list-fuses", ComprehensionSumLowering.rewriteLet(plain, ct, new HashSet<>()) != plain);
    LetE ticked = listLet("scc");
    check(bad, "p-tick-list-fuses", ComprehensionSumLowering.rewriteLet(ticked, ct, new HashSet<>()) != ticked);
    LetE prof = listLet("prof");
    check(bad, "r-prof-list-refused", ComprehensionSumLowering.rewriteLet(prof, ct, new HashSet<>()) == prof);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _run() -> str:
    if not (COMPILER / "ghcjvm/compiler/ComprehensionSumLowering.class").is_file():
        p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w281s3c-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W281NestedSelCheck.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(q) for q in (classes, COMPILER, RTS)), "ghcjvm.compiler.W281NestedSelCheck"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class W281NestedSelectorElisionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive(self) -> None:
        for leg in ("p-nested2", "p-nested3", "p-nested-tick", "p-chain-depth2", "p-chain-depth3", "p-tick-list-fuses", "regression-plain-scrutinee", "regression-list-fuses"):
            self.assertIn("ok w281: " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("r-nested-plain", "r-nested-word", "r-nested-foreign", "r-nested-shadow", "r-nested-prof", "r-nested-nulls", "r-chain-foreign", "r-chain-argkey", "r-prof-list-refused"):
            self.assertIn("ok w281: " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        self.assertIn("matchNested", (base / "SelectorThunkLowering.java").read_text())
        self.assertIn("nestedSelectorChainDepth", (base / "SingleEntryThunkLowering.java").read_text())
        self.assertIn("peelTick", (base / "ComprehensionSumLowering.java").read_text())
if __name__ == "__main__":
    unittest.main()
