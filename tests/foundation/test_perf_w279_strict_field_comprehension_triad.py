#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w279-s3c): strict-field selectors + enum fusion.
Regression: plain selector, bare scrutinee single-entry, list sum fusion.
Fix: identity-case chains with exact shadow check; applied tick scrutinee
as forcing use; unboxed enumFromTo producer fused to a direct Int# loop.
Negative legs refuse. Run after `make compiler-build-fast`."""
from __future__ import annotations
import shutil, subprocess, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W279Probe {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Types", "con", n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static LitArg litA(String x) { return new LitArg(lit(x)); }
  static final AltType ALG = new AltType("alg", 0, null, null);
  static final AltType PRIMI = new AltType("prim", 0, null, Rep.INT);
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", List.of(), a, body, res, false); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w279: " + leg); } else { bad.add(leg); } }
  static Map<String, Constructor> ctors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put("[]", new Constructor(con("[]"), id("List"), 0, 0, List.of(), null)); m.put("(:)", new Constructor(con("(:)"), id("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put("I#", new Constructor(con("I#"), id("Int"), 0, 1, List.of(Rep.INT), null)); m.put("A", new Constructor(id("A"), id("Rec"), 0, 2, List.of(Rep.LIFTED, Rep.LIFTED), null)); return m; }
  static String sel(Expr rhs, String caseB) {
    try {
      var alts = List.of(new Alt("data", id("A"), null, List.of(b("a", Rep.LIFTED), b("bb", Rep.LIFTED)), rhs));
      Expr body = new CaseE(new App(id("tgt"), List.of()), caseB == null ? null : b(caseB, Rep.LIFTED), ALG, alts);
      Bind bind = new Bind(b("sel", Rep.LIFTED), new Closure("updatable", "none", List.of(id("tgt")), List.of(), body, null, false));
      var o = SelectorThunkLowering.match(bind, ctors());
      return o.isPresent() ? "present:" + o.get().fieldRefIndex() : "empty";
    } catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); } }
  static Alt def(String r) { return new Alt("default", null, null, List.of(), new App(id(r), List.of())); }
  static Expr chain(String ret, boolean two) {
    return new CaseE(new App(id("bb"), List.of()), b("ib", Rep.LIFTED), ALG,
        two ? List.of(def(ret), def(ret)) : List.of(def(ret))); }
  static String se(Expr body) {
    try {
      Bind xb = new Bind(b("x", Rep.LIFTED), new Closure("single-entry", "none", List.of(), List.of(), new App(id("k"), List.of()), null, false));
      return "" + SingleEntryThunkLowering.isEligible(new LetE(false, false, List.of(xb), body), xb);
    } catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); } }
  static CaseE caseOf(Expr s) { return new CaseE(s, null, null, List.of(new Alt("default", null, null, List.of(), new LitE(lit("1"))))); }
  static Closure sumClosure() {
    OpE plus = new OpE(new Op("primop", "+#", null, null, null, null, null), List.of(v("acc"), v("vf")), List.of(Rep.INT), null);
    Expr step = new CaseE(plus, b("accN", Rep.INT), PRIMI, List.of(new Alt("default", null, null, List.of(), new App(id("sum"), List.of(v("accN"), v("ws"))))));
    Expr elem = new CaseE(new App(id("w"), List.of()), b("eb", Rep.LIFTED), ALG, List.of(new Alt("data", con("I#"), null, List.of(b("vf", Rep.INT)), step)));
    Expr body = new CaseE(new App(id("zs"), List.of()), b("sd", Rep.LIFTED), ALG, List.of(new Alt("data", con("[]"), null, List.of(), new App(id("acc"), List.of())),
        new Alt("data", con("(:)"), null, List.of(b("w", Rep.LIFTED), b("ws", Rep.LIFTED)), elem)));
    return fn(List.of(b("acc", Rep.INT), b("zs", Rep.LIFTED)), body, List.of(Rep.INT)); }
  static Expr scopeBody(App prodCall) {
    Expr inner = new CaseE(new App(id("sum"), List.of(litA("0"), v("l"))), b("r", Rep.INT), PRIMI,
        List.of(new Alt("default", null, null, List.of(), new App(id("r"), List.of()))));
    return new CaseE(prodCall, b("l", Rep.LIFTED), ALG, List.of(new Alt("default", null, null, List.of(), inner))); }
  static LetE listLet() {
    Expr prodBody = new CaseE(new App(id("xs"), List.of()), b("pd", Rep.LIFTED), ALG, List.of(new Alt("data", con("[]"), null, List.of(), new ConE(con("[]"), List.of(), List.of())),
        new Alt("data", con("(:)"), null, List.of(b("y", Rep.LIFTED), b("ys", Rep.LIFTED)), new App(id("prod"), List.of(v("ys"))))));
    return new LetE(true, true, List.of(new Bind(new Binder(id("prod"), List.of(Rep.LIFTED), false), fn(List.of(b("xs", Rep.LIFTED)), prodBody, List.of(Rep.LIFTED))),
        new Bind(new Binder(id("sum"), List.of(Rep.INT), false), sumClosure())), scopeBody(new App(id("prod"), List.of(v("xs0"))))); }
  static Expr enumCons(boolean swap, boolean headHi) {
    Expr cons = new ConE(con("(:)"), List.of(v("h"), v("ds")), List.of());
    Expr head = new CaseE(new ConE(con("I#"), List.of(v(headHi ? "hi" : "lo")), List.of(List.of(Rep.INT))), b("h", Rep.LIFTED), ALG, List.of(def2(cons)));
    Expr tail = new CaseE(new App(id("prod"), swap ? List.of(v("hi"), v("n")) : List.of(v("n"), v("hi"))), b("ds", Rep.LIFTED), ALG, List.of(def2(head)));
    OpE plus = new OpE(new Op("primop", "+#", null, null, null, null, null), List.of(v("lo"), litA("1")), List.of(Rep.INT), null);
    return new CaseE(plus, b("n", Rep.INT), PRIMI, List.of(def2(tail))); }
  static Alt def2(Expr e) { return new Alt("default", null, null, List.of(), e); }
  static LetE enumLet(String op, boolean swap, boolean headHi, boolean litBound) {
    boolean consOn1 = op.equals("<=#") || op.equals("<#");
    OpE guard = new OpE(new Op("primop", op, null, null, null, null, null), List.of(v("lo"), v("hi")), List.of(Rep.INT), null);
    Expr nilE = new ConE(con("[]"), List.of(), List.of());
    Alt a1 = new Alt("lit", null, lit("1"), List.of(b("gd", Rep.INT)), consOn1 ? enumCons(swap, headHi) : nilE);
    Alt a0 = new Alt("lit", null, lit("0"), List.of(b("gd", Rep.INT)), consOn1 ? nilE : enumCons(swap, headHi));
    Expr body = new CaseE(guard, b("gd", Rep.INT), PRIMI, List.of(a1, a0));
    Closure prod = fn(List.of(b("lo", Rep.INT), b("hi", Rep.INT)), body, List.of(Rep.LIFTED));
    App call = new App(id("prod"), litBound ? List.of(litA("1"), v("hi0")) : List.of(v("lo0"), v("hi0")));
    return new LetE(true, true, List.of(new Bind(new Binder(id("prod"), List.of(Rep.LIFTED), false), prod),
        new Bind(new Binder(id("sum"), List.of(Rep.INT), false), sumClosure())), scopeBody(call)); }
  static boolean enumFusedGuard(LetE out, String op) {
    if (out.binds().size() != 1) { return false; }
    Closure cl = (Closure) out.binds().get(0).rhs();
    return cl.body() instanceof CaseE c && c.scrut() instanceof OpE oe && op.equals(oe.op().name())
        && cl.args().size() == 3; }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    check(bad, "regression plain selector", sel(new App(id("bb"), List.of()), null).equals("present:1")); check(bad, "chain identity selector", sel(chain("bb", false), null).equals("present:1"));
    check(bad, "chain binder selector", sel(chain("ib", false), null).equals("present:1")); check(bad, "chain foreign refused", sel(chain("zz", false), null).equals("empty"));
    check(bad, "chain multi-alt refused", sel(chain("bb", true), null).equals("empty")); check(bad, "target shadow refused", sel(new App(id("bb"), List.of()), "tgt").equals("empty"));
    check(bad, "regression scrutinee single-entry", se(caseOf(new App(id("x"), List.of()))).equals("true")); check(bad, "applied scrutinee single-entry", se(caseOf(new App(id("x"), List.of(v("y"))))).equals("true"));
    check(bad, "applied tick scrutinee single-entry", se(caseOf(new TickE("scc", new App(id("x"), List.of(v("y")))))).equals("true")); check(bad, "applied plain refused", se(new App(id("x"), List.of(v("y")))).equals("false"));
    check(bad, "applied self-arg refused", se(caseOf(new App(id("x"), List.of(v("x"))))).equals("false"));
    Map<String, Constructor> ct = ctors();
    LetE listIn = listLet();
    check(bad, "regression list sum fuses", ComprehensionSumLowering.rewriteLet(listIn, ct, new HashSet<>()) != listIn);
    LetE e1 = enumLet("<=#", false, false, false); LetE o1 = ComprehensionSumLowering.rewriteLet(e1, ct, new HashSet<>());
    check(bad, "enum <=# fuses unboxed", o1 != e1 && enumFusedGuard(o1, "<=#"));
    LetE e2 = enumLet(">#", false, false, false); LetE o2 = ComprehensionSumLowering.rewriteLet(e2, ct, new HashSet<>());
    check(bad, "enum ># fuses unboxed", o2 != e2 && enumFusedGuard(o2, ">#"));
    LetE e3 = enumLet("<=#", true, false, false); check(bad, "enum swapped tail refused", ComprehensionSumLowering.rewriteLet(e3, ct, new HashSet<>()) == e3);
    LetE e4 = enumLet("<=#", false, true, false); check(bad, "enum wrong head refused", ComprehensionSumLowering.rewriteLet(e4, ct, new HashSet<>()) == e4);
    LetE e5 = enumLet("<=#", false, false, true); check(bad, "enum literal bound refused", ComprehensionSumLowering.rewriteLet(e5, ct, new HashSet<>()) == e5);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _run() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w279-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W279Probe.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(p) for p in (classes, COMPILER, RTS)), "ghcjvm.compiler.W279Probe"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class StrictFieldComprehensionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive(self) -> None:
        for leg in ("regression plain selector", "chain identity selector", "chain binder selector",
                    "regression scrutinee single-entry", "applied scrutinee single-entry",
                    "applied tick scrutinee single-entry", "regression list sum fuses",
                    "enum <=# fuses unboxed", "enum ># fuses unboxed"):
            self.assertIn("ok w279: " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("chain foreign refused", "chain multi-alt refused", "target shadow refused",
                    "applied plain refused", "applied self-arg refused", "enum swapped tail refused",
                    "enum wrong head refused", "enum literal bound refused"):
            self.assertIn("ok w279: " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        self.assertIn("identityCaseProjection", (base / "SelectorThunkLowering.java").read_text())
        self.assertIn("applied scrutinee", (base / "SingleEntryThunkLowering.java").read_text())
        self.assertIn("W279-s3c unboxed enum producer", (base / "ComprehensionSumLowering.java").read_text())
if __name__ == "__main__":
    unittest.main()
