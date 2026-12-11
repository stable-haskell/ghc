#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w286-e01: hot $pure/$jvmDirect loops stay <325B C2 limit.
Regression: estimatedExprBytes undercounted $pure bodies (OpE 8+3/arg vs
~35-45B emitted primop tails; CaseE 10+5/alternative vs switch head plus
per-arm compare/branch and binder stores), and cold-split fired only at
exactly 325B, so a >=3-arm case estimating 260-324B (no margin for the
forwarder frame or estimator error) stayed inline and missed hot inlining.
Fix: conservative estimator (wide loads/stores, primop operand+result
lanes, switch+binder stores, allocation tails); comfortable target 260B
(80% of 325) drives the >=3-arm gate/tier-2 loop; 1-2 arms never split.
(+): 259 keeps / 260 splits (n>=3), 260B 4-arm lifts leaving residual <260B.
(-): null/negative inputs IAE; 2-arm fat-let and tiny cases lift nothing."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("HotMethodOutliner.java", "ColdArmOutlining.java")]
POS = ("pos-split-boundaries", "pos-margin-lift", "pos-small-fits", "pos-2arm-stays")
NEG = ("neg-null-estimate", "neg-negative-split", "neg-2arm-fatlet", "neg-tiny")
REG = ("reg-estimate-undercount", "reg-margin-gate")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W286E01Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Ident gid(String n) { Map<String, Object> m = new LinkedHashMap<>(Map.of("entity", "binding", "module", "M", "name", n, "ns", "v", "unit", "u")); return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", "M", "v", n, null, -1); }
  static Lit lit(String v) { return new Lit("number", "int", v, null, null, null, null, null); }
  static Op plus() { return new Op("primop", "+#", null, null, null, null, null); }
  static final List<Rep> INT = List.of(Rep.INT);
  static Binder lb(Ident i) { return new Binder(i, INT, false); }
  static List<Arg> va(Ident who, int n) { List<Arg> a = new ArrayList<>(n); for (int i = 0; i < n; i++) a.add(new VarArg(who)); return List.copyOf(a); }
  static OpE op2(Ident who) { return new OpE(plus(), List.of(new VarArg(who), new VarArg(who)), INT, null); }
  static Doc doc(Ident s, List<Expr> arms) { List<Alt> alts = new ArrayList<>();
    for (int k = 0; k < arms.size() - 1; k++) alts.add(new Alt("lit", null, lit("" + k), List.of(), arms.get(k)));
    alts.add(new Alt("default", null, null, List.of(), arms.get(arms.size() - 1)));
    CaseE c = new CaseE(new App(s, List.of()), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.copyOf(alts));
    Bind f = new Bind(new Binder(gid("dispatch"), INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(s)), c, INT, false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(f))), Map.of(), Map.of(), Map.of(), new Interface("a".repeat(64), Map.of())); }
  static CaseE dcase(Doc d) { return (CaseE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); }
  static String iae(Runnable r) { try { r.run(); return "none"; } catch (IllegalArgumentException e) { return "iae"; } catch (Throwable t) { return t.getClass().getSimpleName(); } }
  public static void main(String[] x) {
    Ident s = id("s");
    leg("reg-estimate-undercount", () -> { // 8 OpE arms: old est ~176B, emitted shape >>325B
      List<Alt> alts = new ArrayList<>();
      for (int k = 0; k < 8; k++) alts.add(new Alt("lit", null, lit("" + k), List.of(lb(id("b" + k))), op2(s)));
      CaseE c = new CaseE(op2(s), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.copyOf(alts));
      long est = HotMethodOutliner.estimatedExprBytes(c);
      yes(est >= HotMethodOutliner.FREQ_INLINE_SIZE, "op-heavy case est=" + est);
      yes(!HotMethodOutliner.fitsHotInlineExpr(c), "op-heavy case fits old budget"); });
    leg("reg-margin-gate", () -> { // 3 lit arms x App13 + tiny default: est 260B (target, <325 limit)
      Expr arm = new App(s, va(s, 13));
      Doc d = doc(s, List.of(arm, arm, arm, new App(s, List.of())));
      long est = HotMethodOutliner.estimatedExprBytes(dcase(d));
      yes(est >= 260 && est < 325, "margin case est=" + est);
      ColdArmOutlining.Result r = ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false);
      yes(r.added().size() == 1, "margin lifts=" + r.added().size()); });
    leg("pos-split-boundaries", () -> {
      yes(!HotMethodOutliner.shouldColdSplit(3, 259) && HotMethodOutliner.shouldColdSplit(3, 260), "n=3 boundary");
      yes(!HotMethodOutliner.shouldColdSplit(1, 100000) && !HotMethodOutliner.shouldColdSplit(2, 100000) && !HotMethodOutliner.shouldColdSplit(0, 100000), "1-2 arm split on bytes");
      yes(HotMethodOutliner.HOT_INLINE_TARGET_BYTES == 260 && HotMethodOutliner.FREQ_INLINE_SIZE == 325, "budget constants"); });
    leg("pos-margin-lift", () -> { // after the lift the residual case fits comfortably
      Expr arm = new App(s, va(s, 13));
      Doc d = doc(s, List.of(arm, arm, arm, new App(s, List.of())));
      ColdArmOutlining.Result r = ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false);
      long resid = HotMethodOutliner.estimatedExprBytes(dcase(r.doc()));
      yes(r.added().size() == 1 && resid < 260, "residual=" + resid); });
    leg("pos-small-fits", () -> yes(HotMethodOutliner.fitsHotInlineComfortablyExpr(new App(s, va(s, 1))) && HotMethodOutliner.fitsHotInlineComfortably(259) && !HotMethodOutliner.fitsHotInlineComfortably(260) && !HotMethodOutliner.fitsHotInlineComfortably(0), "small expr not comfortable")); 
    leg("pos-2arm-stays", () -> { // 2-arm binary branch: bytes alone never cold-split it
      Doc d = doc(s, List.of(new App(s, va(s, 12)), new App(s, va(s, 12))));
      yes(ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false).added().isEmpty(), "2-arm lifted"); });
    leg("neg-null-estimate", () -> yes(iae(() -> HotMethodOutliner.estimatedExprBytes(null)).equals("iae") && iae(() -> HotMethodOutliner.fitsHotInlineComfortablyExpr(null)).equals("iae"), "null accepted")); 
    leg("neg-negative-split", () -> yes(iae(() -> HotMethodOutliner.shouldColdSplit(-1, 300)).equals("iae") && iae(() -> HotMethodOutliner.shouldColdSplit(3, -1)).equals("iae"), "negative accepted")); 
    leg("neg-2arm-fatlet", () -> { // weight<24 arms (fat lets), est>=260: tier-2 byte loop must skip n=2
      List<Bind> bs = new ArrayList<>(); Ident tc = id("C");
      for (int i = 0; i < 19; i++) bs.add(new Bind(lb(id("k" + i)), new ConRhs("none", tc, List.of(), List.of())));
      Expr fat = new LetE(false, false, List.copyOf(bs), new App(s, List.of()));
      Doc d = doc(s, List.of(fat, fat));
      yes(HotMethodOutliner.estimatedExprBytes(dcase(d)) >= 260, "fatlet est small");
      yes(ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false).added().isEmpty(), "fatlet lifted"); });
    leg("neg-tiny", () -> { Doc d = doc(s, List.of(new App(s, List.of()), new App(s, List.of()), new App(s, List.of())));
      yes(ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false).added().isEmpty(), "tiny lifted"); }); 
    System.out.println(fails == 0 ? "W286E01 OK" : "W286E01 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        hot, cold = (p.read_text() for p in SRC)
        self.assertIn("HOT_INLINE_TARGET_BYTES", hot); self.assertIn("shouldColdSplit", hot)
        self.assertIn("shouldColdSplit", cold); self.assertNotIn("residualBytes >= HotMethodOutliner.FREQ_INLINE_SIZE", cold)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/ColdArmOutlining.class"
        stale = not cls_file.is_file() or any(src.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for src in SRC)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w286e01-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W286E01Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W286E01Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
