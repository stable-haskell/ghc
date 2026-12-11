#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w285: preserve 1-arm/2-arm hot paths in ColdArmOutlining.

Regression: coldDefault and the <325B FreqInlineSize byte check in
ColdArmOutlining ran even when a CaseE had n < 3 alternatives (1-arm seqs and
2-arm binary comparisons like <=#), outlining hot fallback arms across
boot-archive/tak/tail-sum and dropping PureWorkerLowering methods_pure_rec to 0.
Fix: gate both coldDefault and the byte-budget lift checks on n >= 3 so 1-arm
seqs and 2-arm comparisons remain inline while >=3-way switches still outline.
(+): 1-arm default seqs and 2-arm binary cases stay inline; 2-arm overweight
Tier-2 stops once residual <= 400 even when bytes >= 325; 3-arm heavy default
still outlines. (-): null doc fails closed; tiny cases lift nothing."""
from __future__ import annotations

import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
COLD = ROOT / "jvm/compiler/src/ghcjvm/compiler/ColdArmOutlining.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
LEGS = (
    "reg-1arm-default-inline",
    "reg-2arm-cmp-inline",
    "pos-2arm-tier2-stops",
    "pos-3arm-cold-default-lifts",
    "neg-null-doc",
    "neg-tiny-2arm",
)

JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W285ColdArmCheck {
  static int fails;
  static void leg(String n, Runnable r) {
    try { r.run(); System.out.println("ok " + n); }
    catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); }
  }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Ident gid(String n) {
    Map<String, Object> m = new LinkedHashMap<>(Map.of("entity", "binding", "module", "M", "name", n, "ns", "v", "unit", "u"));
    return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", "M", "v", n, null, -1);
  }
  static Lit lit(String v) { return new Lit("number", "int", v, null, null, null, null, null); }
  static Binder lb(Ident i) { return new Binder(i, List.of(Rep.INT), false); }
  static Expr bigBody(Ident s, int depth) { return weightChain(s, depth); }
  static Expr bigCall(Ident s, int nargs) {
    List<Arg> args = new ArrayList<>(nargs); for (int i = 0; i < nargs; i++) args.add(new VarArg(s));
    return new App(s, List.copyOf(args));
  }
  static Expr weightChain(Ident who, int depth) {
    Op plus = new Op("primop", "+#", null, null, null, null, null); Expr e = new App(who, List.of());
    for (int i = depth; i >= 1; i--) {
      Ident prev = i == 1 ? who : id("t" + (i - 1)), cur = id("t" + i);
      e = new CaseE(new OpE(plus, List.of(new VarArg(prev), new LitArg(lit("" + i))), List.of(Rep.INT), null),
          lb(cur), new AltType("prim", 0, null, Rep.INT), List.of(new Alt("default", null, null, List.of(), e)));
    }
    return e;
  }
  static Doc doc(int nlits, Expr litRhs, Expr dflt) {
    Ident s = id("s"); List<Alt> alts = new ArrayList<>();
    for (int k = 0; k < nlits; k++) alts.add(new Alt("lit", null, lit("" + k), List.of(), litRhs));
    alts.add(new Alt("default", null, null, List.of(), dflt));
    CaseE c = new CaseE(new App(s, List.of()), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.copyOf(alts));
    Bind f = new Bind(new Binder(gid("f"), List.of(Rep.INT), true), new Closure("reentrant", "none", List.of(), List.of(lb(s)), c, List.of(Rep.INT), false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(f))), Map.of(), Map.of(), Map.of(), new Interface("a".repeat(64), Map.of()));
  }
  static CaseE dcase(Doc d) { return (CaseE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); }
  public static void main(String[] x) {
    Ident s = id("s"); Expr heavy = bigBody(s, 45);
    leg("reg-1arm-default-inline", () -> {
      Doc d = doc(0, new App(s, List.of()), heavy);
      yes(HotMethodOutliner.estimatedExprBytes(dcase(d)) >= HotMethodOutliner.FREQ_INLINE_SIZE, "bytes");
      ColdArmOutlining.Result r = ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false);
      yes(r.added().isEmpty(), "outlined 1-arm default: " + r.added().size());
    });
    leg("reg-2arm-cmp-inline", () -> {
      Doc d = doc(1, new App(s, List.of()), heavy);
      ColdArmOutlining.Result r = ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false);
      yes(r.added().isEmpty(), "outlined 2-arm cmp default: " + r.added().size());
    });
    leg("pos-2arm-tier2-stops", () -> {
      List<Bind> bs = new ArrayList<>(); Ident tc = id("C");
      for (int i = 0; i < 19; i++) bs.add(new Bind(lb(id("k" + i)), new ConRhs("none", tc, List.of(), List.of())));
      Expr fatLight = new LetE(false, false, List.copyOf(bs), new App(s, List.of()));
      Doc d = doc(1, bigCall(s, 390), fatLight);
      ColdArmOutlining.Result r = ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false);
      yes(r.added().size() == 1 && dcase(r.doc()).alts().get(1).rhs() == fatLight, "added=" + r.added().size());
    });
    leg("pos-3arm-cold-default-lifts", () -> {
      Doc d = doc(2, new App(s, List.of()), heavy);
      ColdArmOutlining.Result r = ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false);
      yes(r.added().size() == 1 && dcase(r.doc()).alts().get(2).rhs() instanceof App, "3-arm skipped coldDefault");
    });
    leg("neg-null-doc", () -> { boolean f = false; try { ColdArmOutlining.rewrite(null, new Admission(Map.of()), i -> false); } catch (Throwable expected) { f = true; } yes(f, "null"); });
    leg("neg-tiny-2arm", () -> { Doc d = doc(1, new App(s, List.of()), new App(s, List.of())); yes(ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false).added().isEmpty(), "tiny"); });
    System.exit(fails == 0 ? 0 : 1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        src = COLD.read_text(encoding="utf-8")
        self.assertIn("if (n >= 3)", src)
        self.assertIn("!HotMethodOutliner.shouldColdSplit(n, HotMethodOutliner.estimatedExprBytes(c))", src)
        self.assertIn("HotMethodOutliner.shouldColdSplit(n, Math.max(0L, residualBytes))", src)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 135)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        if not (COMP.is_dir() and RTS.is_dir()): raise unittest.SkipTest("missing .build classes")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w285coldarm-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W285ColdArmCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_behavior(self) -> None:
        java = shutil.which("java") or ""
        if not java: self.skipTest("no JDK")
        p = subprocess.run([java, "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W285ColdArmCheck"], cwd=str(ROOT), capture_output=True, text=True, timeout=180)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in LEGS: self.assertIn("ok " + m, p.stdout)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
