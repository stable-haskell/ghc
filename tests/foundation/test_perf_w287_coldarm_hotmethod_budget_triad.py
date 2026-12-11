#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w287-e01: lane-aware tuple/unboxed-return byte budgets.

Regression: estimatedExprBytes charged a flat 12+4B/arg for every ConE (and
ConRhs) and 3B/result-lane for OpE, ignoring argReps/resultReps entirely.
A hot-loop arm ending in a boxed-tuple allocation ladder (let-bound tuples
then a wide-field ConE tail) or an unboxed multi-result primop ladder
(divMod#-style OpE packing into an UnboxedRet carrier) therefore estimated
far below its emitted $pure/$jvmDirect shape: a >=3-arm case could sit
under the 260B comfort target on paper, stay inline, and miss HotSpot
FreqInlineSize (325B) in the hot method. ColdArmOutlining.weight likewise
counted a ConE/OpE as 1+args regardless of lanes.
Fix: lane-aware charges (void lanes free; ref/scalar/wide lanes charged by
load+store width; multi-result OpE pays carrier pack; ConRhs pays boxed
allocation per field) in both the byte estimator and the AST weight, so
tuple ladders cold-split out of the hot method while small tuples stay
inline and $pure/$pureRec eligibility is retained.
(+): wide>ref>void lane ordering; small 2-field tuple case stays inline;
2-arm ladder stays inline. (-): null estimate IAE; void-only tuple lanes
cost the bare allocation and lift nothing; tiny cases lift nothing."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("HotMethodOutliner.java", "ColdArmOutlining.java")]
POS = ("pos-lane-ordering", "pos-small-tuple-stays", "pos-2arm-ladder-stays")
NEG = ("neg-null-estimate", "neg-void-lanes", "neg-tiny")
REG = ("reg-boxed-tuple-ladder", "reg-unboxed-return-ladder")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W287E01Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Ident gid(String n) { Map<String, Object> m = new LinkedHashMap<>(Map.of("entity", "binding", "module", "M", "name", n, "ns", "v", "unit", "u")); return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", "M", "v", n, null, -1); }
  static Lit lit(String v) { return new Lit("number", "int", v, null, null, null, null, null); }
  static final List<Rep> INT = List.of(Rep.INT);
  static Binder lb(Ident i) { return new Binder(i, INT, false); }
  static List<Arg> va(Ident who, int n) { List<Arg> a = new ArrayList<>(n); for (int i = 0; i < n; i++) a.add(new VarArg(who)); return List.copyOf(a); }
  static ConE conE(Ident who, List<List<Rep>> reps) { int n = reps.size(); return new ConE(id("C"), va(who, n), reps); }
  static OpE opMulti(Ident who) { return new OpE(new Op("primop", "quotRemWord#", null, null, null, null, null), List.of(new VarArg(who), new VarArg(who)), List.of(Rep.WORD, Rep.WORD), null); }
  static Bind conBind(String k, Ident who) { return new Bind(lb(id(k)), new ConRhs("none", id("C"), va(who, 2), List.of())); }
  static Expr tupleLadder(Ident who) { return new LetE(false, false, List.of(conBind("k0", who), conBind("k1", who)), conE(who, List.of(List.of(Rep.INT64), List.of(Rep.INT64)))); }
  static Expr unboxedLadder(Ident who) { return new LetE(false, false, List.of(conBind("k0", who)), opMulti(who)); }
  static Doc doc(Ident s, List<Expr> arms) { List<Alt> alts = new ArrayList<>();
    for (int k = 0; k < arms.size() - 1; k++) alts.add(new Alt("lit", null, lit("" + k), List.of(), arms.get(k)));
    alts.add(new Alt("default", null, null, List.of(), arms.get(arms.size() - 1)));
    CaseE c = new CaseE(new App(s, List.of()), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.copyOf(alts));
    Bind f = new Bind(new Binder(gid("dispatch"), INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(s)), c, INT, false));
    Ident cid = id("C");
    Map<String, Jstg.Constructor> ctors = Map.of(cid.key(), new Jstg.Constructor(cid, cid, 0, 2, List.of(Rep.INT64, Rep.INT64), "tuple"));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(f))), ctors, Map.of(), Map.of(), new Interface("a".repeat(64), Map.of())); }
  static CaseE dcase(Doc d) { return (CaseE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); }
  static ColdArmOutlining.Result rw(Doc d) { return ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false); }
  static String iae(Runnable r) { try { r.run(); return "none"; } catch (IllegalArgumentException e) { return "iae"; } catch (Throwable t) { return t.getClass().getSimpleName(); } }
  public static void main(String[] x) {
    Ident s = id("s"); Expr tiny = new App(s, List.of());
    leg("reg-boxed-tuple-ladder", () -> { // old est: head45+scrut10+2*(24+40+20)+10 = 233B <260, kept inline
      Doc d = doc(s, List.of(tupleLadder(s), tupleLadder(s), tiny));
      long est = HotMethodOutliner.estimatedExprBytes(dcase(d));
      yes(est >= 260 && est < 325, "tuple ladder est=" + est);
      yes(rw(d).added().size() == 1, "tuple ladder lifts=" + rw(d).added().size()); });
    leg("reg-unboxed-return-ladder", () -> { // old est: head45+scrut10+2*(12+20+38)+10 = 205B <260, kept inline
      Doc d = doc(s, List.of(unboxedLadder(s), unboxedLadder(s), tiny));
      long est = HotMethodOutliner.estimatedExprBytes(dcase(d));
      yes(est >= 260 && est < 325, "unboxed ladder est=" + est);
      yes(rw(d).added().size() == 1, "unboxed ladder lifts=" + rw(d).added().size()); });
    leg("pos-lane-ordering", () -> {
      long wide = HotMethodOutliner.estimatedExprBytes(conE(s, List.of(List.of(Rep.INT64), List.of(Rep.INT64))));
      long ref = HotMethodOutliner.estimatedExprBytes(conE(s, List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED))));
      long vd = HotMethodOutliner.estimatedExprBytes(conE(s, List.of(List.of(Rep.VOID), List.of(Rep.VOID))));
      yes(wide > ref && ref > vd, "lane order wide=" + wide + " ref=" + ref + " void=" + vd);
      long multi = HotMethodOutliner.estimatedExprBytes(opMulti(s));
      long single = HotMethodOutliner.estimatedExprBytes(new OpE(new Op("primop", "+#", null, null, null, null, null), List.of(new VarArg(s), new VarArg(s)), INT, null));
      yes(multi > single + 15, "multi pack multi=" + multi + " single=" + single); });
    leg("pos-small-tuple-stays", () -> { // one small boxed tuple per arm: hot loop keeps $pure shape inline
      Expr arm = conE(s, List.of(List.of(Rep.LIFTED), List.of(Rep.LIFTED)));
      Doc d = doc(s, List.of(arm, arm, arm));
      yes(HotMethodOutliner.estimatedExprBytes(dcase(d)) < 260, "small tuple est");
      yes(rw(d).added().isEmpty(), "small tuple lifted"); });
    leg("pos-2arm-ladder-stays", () -> { // 2-arm hot branch: bytes alone never cold-split it (w285/w286)
      Doc d = doc(s, List.of(tupleLadder(s), tupleLadder(s)));
      yes(HotMethodOutliner.estimatedExprBytes(dcase(d)) >= 260, "2arm ladder est small");
      yes(rw(d).added().isEmpty(), "2arm ladder lifted"); });
    leg("neg-null-estimate", () -> yes(iae(() -> HotMethodOutliner.estimatedExprBytes(null)).equals("iae") && iae(() -> HotMethodOutliner.fitsHotInlineExpr(null)).equals("iae"), "null accepted"));
    leg("neg-void-lanes", () -> { // State#-token lanes are zero-width: bare allocation only, nothing lifts
      Expr arm = conE(s, List.of(List.of(Rep.VOID), List.of(Rep.VOID)));
      yes(HotMethodOutliner.estimatedExprBytes(arm) == 14, "void con est=" + HotMethodOutliner.estimatedExprBytes(arm));
      Doc d = doc(s, List.of(arm, arm, arm));
      yes(rw(d).added().isEmpty(), "void tuple lifted"); });
    leg("neg-tiny", () -> { Doc d = doc(s, List.of(tiny, tiny, tiny)); yes(rw(d).added().isEmpty(), "tiny lifted"); });
    System.out.println(fails == 0 ? "W287E01 OK" : "W287E01 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        hot, cold = (p.read_text() for p in SRC)
        self.assertIn("laneStoreBytes", hot); self.assertIn("conBytes", hot)
        self.assertIn("argReps", hot); self.assertIn("resultReps", hot)
        self.assertIn("w287-e01", cold); self.assertIn("argReps", cold)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/ColdArmOutlining.class"
        stale = not cls_file.is_file() or any(src.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for src in SRC)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w287e01-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W287E01Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W287E01Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
