#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w290-e02: residual byte tracking keeps hot <325B.

Regression: (1) ColdArmOutlining tier-2 lifted only arms at weight>=6, so
a >=3-arm case over the 260B comfort target driven by byte-heavy/
weight-light lit arms (multi-result primop packs: weight 5, ~62 est.
bytes) lifted nothing and stayed inline in the hot $direct method past
HotSpot FreqInlineSize (325B); (2) estimatedExprBytes charged a flat 12B
for a let-bound closure regardless of captured free vars and a flat 4B
per case pattern binder regardless of rep width, so capture-heavy let
ladders and wide-binder destructures estimated far below their emitted
shape; (3) tier-2 residualBytes subtracted a flat coldCallBytes(nargs)
that ignores wide parameter loads, so the loop stopped while the true
residual was still over target. Fix: HotMethodOutliner charges closure
capture packs (allocation + boxed rate per free var), per-rep binder
stores (void free, wide widest), a rep-aware outlinedCallBytes for the
residual call site, and isTier2Liftable (weight floor OR cold byte leg)
as the tier-2 candidate gate in ColdArmOutlining.
(+): tier-2 policy boundaries, wide>scalar>void binder/call charges,
small cases stay. (-): negative/null policy inputs IAE, void binders
free, many light arms over budget by count alone lift nothing."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("HotMethodOutliner.java", "ColdArmOutlining.java")]
POS = ("pos-tier2-policy", "pos-binder-wide", "pos-outlined-call", "pos-small-stays")
NEG = ("neg-policy-iae", "neg-light-many", "neg-null-estimate", "neg-void-binder")
REG = ("reg-tier2-byteleg-lit-arms", "reg-closure-capture-ladder")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W290E02Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Ident gid(String n) { Map<String, Object> m = new LinkedHashMap<>(Map.of("entity", "binding", "module", "M", "name", n, "ns", "v", "unit", "u")); return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", "M", "v", n, null, -1); }
  static Lit lit(String v) { return new Lit("number", "int", v, null, null, null, null, null); }
  static final List<Rep> INT = List.of(Rep.INT);
  static Binder lb(Ident i) { return new Binder(i, INT, false); }
  static OpE opMulti(Ident who) { return new OpE(new Op("primop", "quotRemWord#", null, null, null, null, null), List.of(new VarArg(who), new VarArg(who)), List.of(Rep.WORD, Rep.WORD), null); }
  static Expr captureArm(Ident s) { List<Ident> free = new ArrayList<>(); for (int i = 0; i < 8; i++) free.add(id("f" + i));
    Bind kb = new Bind(lb(id("k0")), new Closure("updatable", "none", List.copyOf(free), List.of(), new App(s, List.of()), INT, false));
    return new LetE(false, false, List.of(kb), new App(s, List.of())); }
  static Doc doc(Ident s, List<Expr> arms) { List<Alt> alts = new ArrayList<>();
    for (int k = 0; k < arms.size() - 1; k++) alts.add(new Alt("lit", null, lit("" + k), List.of(), arms.get(k)));
    alts.add(new Alt("default", null, null, List.of(), arms.get(arms.size() - 1)));
    CaseE c = new CaseE(new App(s, List.of()), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.copyOf(alts));
    Bind f = new Bind(new Binder(gid("dispatch"), INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(s)), c, INT, false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(f))), Map.of(), Map.of(), Map.of(), new Interface("a".repeat(64), Map.of())); }
  static CaseE dcase(Doc d) { return (CaseE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); }
  static ColdArmOutlining.Result rw(Doc d) { return ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false); }
  static CaseE case1(Ident s, List<Binder> binders) { Alt a = new Alt("default", null, null, binders, new App(s, List.of()));
    return new CaseE(new App(s, List.of()), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.of(a)); }
  static String iae(Runnable r) { try { r.run(); return "none"; } catch (IllegalArgumentException e) { return "iae"; } catch (Throwable t) { return t.getClass().getSimpleName(); } }
  public static void main(String[] x) {
    Ident s = id("s"); Expr tiny = new App(s, List.of());
    leg("reg-tier2-byteleg-lit-arms", () -> { // 5 lit packs (w5/b62) + tiny default: old tier-2 weight floor lifted nothing
      List<Expr> arms = new ArrayList<>(); for (int i = 0; i < 5; i++) arms.add(opMulti(s)); arms.add(tiny);
      Doc d = doc(s, arms); ColdArmOutlining.Result r = rw(d);
      yes(HotMethodOutliner.estimatedExprBytes(dcase(d)) >= 325, "case est small");
      yes(r.added().size() >= 3, "byteleg lifts=" + r.added().size());
      yes(HotMethodOutliner.estimatedExprBytes(dcase(r.doc())) < 260, "resid est=" + HotMethodOutliner.estimatedExprBytes(dcase(r.doc()))); });
    leg("reg-closure-capture-ladder", () -> { // 8-capture closure arm: old est 44B, emitted Env pack >>; old case est 187B stayed inline
      Expr arm = captureArm(s);
      yes(HotMethodOutliner.estimatedExprBytes(arm) >= 100, "capture arm est=" + HotMethodOutliner.estimatedExprBytes(arm));
      Doc d = doc(s, List.of(arm, arm, arm)); ColdArmOutlining.Result r = rw(d);
      yes(r.added().size() >= 2, "capture lifts=" + r.added().size());
      yes(HotMethodOutliner.estimatedExprBytes(dcase(r.doc())) < 260, "resid est=" + HotMethodOutliner.estimatedExprBytes(dcase(r.doc()))); });
    leg("pos-tier2-policy", () -> {
      yes(HotMethodOutliner.isTier2Liftable(6, 0) && HotMethodOutliner.isTier2Liftable(5, 48), "liftable legs");
      yes(!HotMethodOutliner.isTier2Liftable(5, 47) && !HotMethodOutliner.isTier2Liftable(0, 0) && !HotMethodOutliner.isTier2Liftable(3, 10), "sub-floor liftable"); });
    leg("pos-binder-wide", () -> {
      long wide = HotMethodOutliner.estimatedExprBytes(case1(s, List.of(new Binder(id("b"), List.of(Rep.INT64), false))));
      long refr = HotMethodOutliner.estimatedExprBytes(case1(s, List.of(new Binder(id("b"), List.of(Rep.LIFTED), false))));
      yes(wide > refr + 1, "wide/ref binder wide=" + wide + " ref=" + refr); });
    leg("pos-outlined-call", () -> {
      long wide = HotMethodOutliner.outlinedCallBytes(List.of(Rep.INT64));
      long scal = HotMethodOutliner.outlinedCallBytes(List.of(Rep.INT));
      long vd = HotMethodOutliner.outlinedCallBytes(List.of(Rep.VOID));
      yes(wide > scal && scal > vd, "call order w=" + wide + " s=" + scal + " v=" + vd);
      yes(HotMethodOutliner.outlinedCallBytes(Arrays.asList(null, Rep.INT)) == 18, "null rep scalar"); });
    leg("pos-small-stays", () -> { Doc d = doc(s, List.of(tiny, tiny, tiny));
      yes(HotMethodOutliner.estimatedExprBytes(dcase(d)) < 260, "small est"); yes(rw(d).added().isEmpty(), "small lifted"); });
    leg("neg-policy-iae", () -> { yes(iae(() -> HotMethodOutliner.isTier2Liftable(-1, 0)).equals("iae"), "neg weight");
      yes(iae(() -> HotMethodOutliner.isTier2Liftable(0, -1)).equals("iae"), "neg bytes");
      yes(iae(() -> HotMethodOutliner.outlinedCallBytes(null)).equals("iae"), "null reps"); });
    leg("neg-light-many", () -> { // 21 tiny arms: over 260B by switch head alone, but no arm clears either tier-2 leg
      List<Expr> arms = new ArrayList<>(); for (int i = 0; i < 21; i++) arms.add(tiny);
      Doc d = doc(s, arms);
      yes(HotMethodOutliner.estimatedExprBytes(dcase(d)) >= 260, "light-many est small");
      yes(rw(d).added().isEmpty(), "light-many lifted=" + rw(d).added().size()); });
    leg("neg-null-estimate", () -> yes(iae(() -> HotMethodOutliner.estimatedExprBytes(null)).equals("iae"), "null accepted"));
    leg("neg-void-binder", () -> {
      long vd = HotMethodOutliner.estimatedExprBytes(case1(s, List.of(new Binder(id("b"), List.of(Rep.VOID), false))));
      long none = HotMethodOutliner.estimatedExprBytes(case1(s, List.of()));
      yes(vd == none, "void binder charged vd=" + vd + " none=" + none); });
    System.out.println(fails == 0 ? "W290E02 OK" : "W290E02 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        hot, cold = (p.read_text() for p in SRC)
        self.assertIn("isTier2Liftable", hot); self.assertIn("outlinedCallBytes", hot)
        self.assertIn("binderStoreBytes", hot); self.assertIn("closureCaptureBytes", hot)
        self.assertIn("w290-e02", cold); self.assertIn("isTier2Liftable", cold)
        self.assertIn("outlinedCallBytes", cold)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/ColdArmOutlining.class"
        stale = not cls_file.is_file() or any(src.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for src in SRC)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290e02-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W290E02Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W290E02Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
