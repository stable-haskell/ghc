#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w291-e01: Graal RCA for w286-e01/w289-e02 outline regressions.
Regression: (1) no recursion guard: a >=3-arm case's recursive hot arm
(tak else-branch, nqueens recursion arm, rb-tree Node arm; often the
`default`) lifted at tier 1 (weight>=24) / tier 2 cold-first / tier 3
(byte leg 48B), putting a generic $arm call on every recursive iteration
and defeating $direct/Graal inlining (nqueens 1.04x->11.2x, tak 4.2x->6.5x,
rb-tree-map 3.9x->8.0x). (2) cold-only cascade: a small case qualifying
only via its cold/error arm (divmod zero-divisor error) ran ordinary
tier 1, outlining the hot arm beside it too (integer-divmod 3.1x->10.4x).
Fix: shouldKeepInlineRecursive keeps self/group-recursive arms inline in
every tier (diverging deadEnd tails still lift); coldOnly small cases
lift only diverging error arms in tier 1 (tier 3 still lifts the cold
default). (+): policy table, non-recursive heavy default still lifts,
error arm still lifts. (-): ghost callee, mutual-recursion arm, single-arm
recursive, null estimate refusal."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("HotMethodOutliner.java", "ColdArmOutlining.java")]
POS = ("pos-recursive-policy", "pos-nonrec-lifts", "pos-error-still-lifts")
NEG = ("neg-ghost", "neg-mutual-stays", "neg-single-recursive", "neg-null-estimate")
REG = ("reg-recursive-default", "reg-cold-cascade")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W291E01Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Ident gid(String n) { Map<String, Object> m = new LinkedHashMap<>(Map.of("entity", "binding", "module", "M", "name", n, "ns", "v", "unit", "u")); return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", "M", "v", n, null, -1); }
  static Lit lit(String v) { return new Lit("number", "int", v, null, null, null, null, null); }
  static final List<Rep> INT = List.of(Rep.INT);
  static Binder lb(Ident i) { return new Binder(i, INT, false); }
  static List<Arg> va(Ident who, int n) { List<Arg> a = new ArrayList<>(n); for (int i = 0; i < n; i++) a.add(new VarArg(who)); return List.copyOf(a); }
  static Ident ERR;
  static Doc doc(Ident fun, Ident s, List<Alt> alts, boolean rec, List<Bind> extra) {
    CaseE c = new CaseE(new App(s, List.of()), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.copyOf(alts));
    Bind f = new Bind(new Binder(fun, INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(s)), c, INT, false));
    Bind err = new Bind(new Binder(ERR, INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(id("ea"))), new App(s, List.of()), INT, true));
    List<Bind> binds = new ArrayList<>(List.of(f)); binds.addAll(extra); binds.add(err);
    Map<String, External> ext = Map.of(ERR.key(), new External(ERR, 1, null, null, List.of(Rep.LIFTED), true));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(rec, List.copyOf(binds))), Map.of(), Map.of(), ext, new Interface("a".repeat(64), Map.of())); }
  static Alt litAlt(int k, Expr r) { return new Alt("lit", null, lit("" + k), List.of(), r); }
  static Alt dflt(Expr r) { return new Alt("default", null, null, List.of(), r); }
  static CaseE dcase(Doc d, int funIdx) { return (CaseE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(funIdx).rhs()).body(); }
  static ColdArmOutlining.Result rw(Doc d) { return ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false); }
  static boolean lifted(CaseE c, int i, ColdArmOutlining.Result r) { return c.alts().get(i).rhs() instanceof App a && r.added().stream().anyMatch(b -> b.binder().id().key().equals(a.fun().key()) && b.binder().id().name().contains("$arm")); }
  static String iae(Runnable r) { try { r.run(); return "none"; } catch (IllegalArgumentException e) { return "iae"; } catch (Throwable t) { return t.getClass().getSimpleName(); } }
  public static void main(String[] x) {
    Ident s = id("s"); ERR = gid("error"); Expr tiny = new App(s, List.of()); Expr errApp = new App(ERR, List.of(new VarArg(s)));
    leg("reg-recursive-default", () -> { // tak shape: heavy default arm tail-calls enclosing fun (arity-correct fat-let wrapper)
      Ident tak = gid("tak");
      List<Bind> bs = new ArrayList<>();
      for (int i = 0; i < 24; i++) bs.add(new Bind(lb(id("k" + i)), new Closure("updatable", "none", List.of(), List.of(), new App(s, List.of()), INT, false)));
      Expr rec = new LetE(false, false, List.copyOf(bs), new App(tak, List.of(new VarArg(s))));
      yes(ColdArmOutlining.weight(rec) >= 24, "rec weight " + ColdArmOutlining.weight(rec));
      Doc d = doc(tak, s, List.of(litAlt(0, tiny), litAlt(1, tiny), dflt(rec)), false, List.of());
      ColdArmOutlining.Result r = rw(d);
      yes(r.added().isEmpty(), "recursive default lifted=" + r.added().size());
      yes(dcase(r.doc(), 0).alts().get(2).rhs() == rec, "recursive arm replaced"); });
    leg("reg-cold-cascade", () -> { // divmod shape: 2-arm, hot lit pack + tiny deadEnd default; only error lifts
      Expr hot = new App(s, va(s, 25));
      yes(ColdArmOutlining.weight(hot) >= 24, "hot weight");
      Doc d = doc(gid("dispatch"), s, List.of(litAlt(0, hot), dflt(errApp)), false, List.of());
      ColdArmOutlining.Result r = rw(d);
      yes(r.added().size() == 1 && lifted(dcase(r.doc(), 0), 1, r) && !lifted(dcase(r.doc(), 0), 0, r), "cascade lifts=" + r.added().size()); });
    leg("pos-recursive-policy", () -> {
      yes(HotMethodOutliner.shouldKeepInlineRecursive(true, false) && !HotMethodOutliner.shouldKeepInlineRecursive(true, true)
          && !HotMethodOutliner.shouldKeepInlineRecursive(false, false) && !HotMethodOutliner.shouldKeepInlineRecursive(false, true), "policy table"); });
    leg("pos-nonrec-lifts", () -> { // same shape, arm calls a local: tier-3 cold default still lifts
      Doc d = doc(gid("dispatch"), s, List.of(litAlt(0, tiny), litAlt(1, tiny), dflt(new App(s, va(s, 25)))), false, List.of());
      ColdArmOutlining.Result r = rw(d);
      yes(r.added().size() == 1 && lifted(dcase(r.doc(), 0), 2, r), "nonrec lifts=" + r.added().size()); });
    leg("pos-error-still-lifts", () -> { // w289 behaviour preserved: tiny deadEnd default in 2-arm case lifts
      Doc d = doc(gid("dispatch"), s, List.of(litAlt(0, tiny), dflt(errApp)), false, List.of());
      ColdArmOutlining.Result r = rw(d);
      yes(r.added().size() == 1 && lifted(dcase(r.doc(), 0), 1, r), "error lifts=" + r.added().size()); });
    leg("neg-ghost", () -> { // heavy default calls unresolvable ghost: fail-closed, stays inline
      Doc d = doc(gid("dispatch"), s, List.of(litAlt(0, tiny), litAlt(1, tiny), dflt(new App(gid("ghost"), va(s, 25)))), false, List.of());
      yes(rw(d).added().isEmpty(), "ghost lifted"); });
    leg("neg-mutual-stays", () -> { // nqueens shape: rec group {dispatch, helper}; arm calls helper
      Ident helper = gid("helper");
      Bind hb = new Bind(new Binder(helper, INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(s)), new App(s, List.of()), INT, false));
      Doc d = doc(gid("dispatch"), s, List.of(litAlt(0, tiny), litAlt(1, tiny), dflt(new App(helper, va(s, 25)))), true, List.of(hb));
      ColdArmOutlining.Result r = rw(d);
      yes(r.added().isEmpty() && !lifted(dcase(r.doc(), 0), 2, r), "mutual arm lifted=" + r.added().size()); });
    leg("neg-single-recursive", () -> { // 1-arm seq: sole recursive arm is the body, never outlined
      Ident tak = gid("tak");
      Doc d = doc(tak, s, List.of(dflt(new App(tak, va(tak, 25)))), false, List.of());
      yes(rw(d).added().isEmpty(), "single-arm lifted"); });
    leg("neg-null-estimate", () -> yes(iae(() -> HotMethodOutliner.estimatedExprBytes(null)).equals("iae"), "null accepted"));
    System.out.println(fails == 0 ? "W291E01 OK" : "W291E01 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        hot, cold = (p.read_text() for p in SRC)
        self.assertIn("shouldKeepInlineRecursive", hot); self.assertIn("w291-e01", hot)
        self.assertIn("shouldKeepInlineRecursive", cold); self.assertIn("callsEnclosingFun", cold)
        self.assertIn("w291-e01", cold); self.assertIn("coldOnly", cold)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/ColdArmOutlining.class"
        stale = not cls_file.is_file() or any(src.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for src in SRC)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w291e01-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W291E01Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W291E01Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
