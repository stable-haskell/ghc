#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w294-e04: recursive hot arms stay inline cleanly in
Codegen/HotMethodOutliner/ColdArmOutlining while genuine cold/throw arms
outline under Graal's 35B MaxInlineSize budget. Regression: (1) w291's
recursive guard keyed only on the enclosing TOP-LEVEL function/group, so a
heavy arm inside a local `let rec` closure tail-calling that local function
still lifted at tier 3, putting a generic $arm call on every local-loop
iteration; (2) a throw arm whose tail is a nested all-error case (not a bare
deadEnd App) was not classified diverging, so a tiny throw default stayed
inline in the hot method. Fix: enclosing-function keys now include local
closure/rec-group binders for the arm scan; isErrorArm descends through
all-error CaseE tails; a recursive default never qualifies a case cold;
HotMethodOutliner names the Graal 35B budget and the bounce-tail policy
Codegen's recursive backedge uses. (+): non-recursive local arm still
lifts, policy tables. (-): ghost callee, mixed (not all-error) case tail,
single-arm local recursive, negative budget / null estimate refusal."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("Codegen.java", "HotMethodOutliner.java", "ColdArmOutlining.java")]
POS = ("pos-policy", "pos-nonrec-local-lifts")
NEG = ("neg-ghost", "neg-mixed-case-throw", "neg-single-local-recursive", "neg-bad-budget")
REG = ("reg-local-recursive", "reg-case-throw")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W294E04Check {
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
  static Bind errBind() { return new Bind(new Binder(ERR, INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(id("ea"))), new App(id("s"), List.of()), INT, true)); }
  static Doc finish(List<Bind> binds) { Map<String, External> ext = Map.of(ERR.key(), new External(ERR, 1, null, null, List.of(Rep.LIFTED), true)); return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.copyOf(binds))), Map.of(), Map.of(), ext, new Interface("a".repeat(64), Map.of())); }
  static Doc doc(Ident fun, Ident s, List<Alt> alts) { CaseE c = new CaseE(new App(s, List.of()), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.copyOf(alts)); Bind f = new Bind(new Binder(fun, INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(s)), c, INT, false)); List<Bind> bs = new ArrayList<>(List.of(f)); bs.add(errBind()); return finish(bs); }
  static Doc docLocal(Ident s, List<Alt> alts) { CaseE c = new CaseE(new App(s, List.of()), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.copyOf(alts)); Ident go = id("go"); Bind gob = new Bind(lb(go), new Closure("reentrant", "none", List.of(), List.of(lb(s)), c, INT, false)); Expr body = new LetE(false, true, List.of(gob), new App(go, List.of(new VarArg(s)))); Bind f = new Bind(new Binder(gid("dispatch"), INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(s)), body, INT, false)); List<Bind> bs = new ArrayList<>(List.of(f)); bs.add(errBind()); return finish(bs); }
  static Alt litAlt(int k, Expr r) { return new Alt("lit", null, lit("" + k), List.of(), r); }
  static Alt dflt(Expr r) { return new Alt("default", null, null, List.of(), r); }
  static CaseE dcase(Doc d, int funIdx) { return (CaseE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(funIdx).rhs()).body(); }
  static CaseE localCase(Doc d) { LetE let = (LetE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); return (CaseE) ((Closure) let.binds().get(0).rhs()).body(); }
  static ColdArmOutlining.Result rw(Doc d) { return ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false); }
  static boolean lifted(CaseE c, int i, ColdArmOutlining.Result r) { return c.alts().get(i).rhs() instanceof App a && r.added().stream().anyMatch(b -> b.binder().id().key().equals(a.fun().key()) && b.binder().id().name().contains("$arm")); }
  static String iae(Runnable r) { try { r.run(); return "none"; } catch (IllegalArgumentException e) { return "iae"; } catch (Throwable t) { return t.getClass().getSimpleName(); } }
  static Expr fatRec(Ident who, Ident s) { List<Bind> bs = new ArrayList<>(); for (int i = 0; i < 24; i++) bs.add(new Bind(lb(id("k" + i)), new Closure("updatable", "none", List.of(), List.of(), new App(s, List.of()), INT, false))); return new LetE(false, false, List.copyOf(bs), new App(who, List.of(new VarArg(s)))); }
  public static void main(String[] x) {
    Ident s = id("s"); ERR = gid("error"); Expr tiny = new App(s, List.of()); Expr errApp = new App(ERR, List.of(new VarArg(s)));
    leg("reg-local-recursive", () -> { // local let-rec go: heavy default tail-calls go itself; must stay inline
      Expr rec = fatRec(id("go"), s); yes(ColdArmOutlining.weight(rec) >= 24, "rec weight " + ColdArmOutlining.weight(rec));
      Doc d = docLocal(s, List.of(litAlt(0, tiny), litAlt(1, tiny), dflt(rec))); ColdArmOutlining.Result r = rw(d);
      yes(r.added().isEmpty(), "local recursive lifted=" + r.added().size()); yes(localCase(r.doc()).alts().get(2).rhs() == rec, "arm replaced"); });
    leg("reg-case-throw", () -> { // 2-arm: default tail is a nested all-error case; only it lifts
      CaseE inner = new CaseE(new App(s, List.of()), lb(id("ds2")), new AltType("prim", 0, null, Rep.INT), List.of(dflt(errApp)));
      Doc d = doc(gid("dispatch"), s, List.of(litAlt(0, tiny), dflt(inner))); ColdArmOutlining.Result r = rw(d);
      yes(r.added().size() == 1 && lifted(dcase(r.doc(), 0), 1, r) && !lifted(dcase(r.doc(), 0), 0, r), "case-throw lifts=" + r.added().size()); });
    leg("pos-nonrec-local-lifts", () -> { // same local shape, heavy default calls plain local s: tier-3 cold default lifts
      Doc d = docLocal(s, List.of(litAlt(0, tiny), litAlt(1, tiny), dflt(new App(s, va(s, 25))))); ColdArmOutlining.Result r = rw(d);
      yes(r.added().size() == 1 && lifted(localCase(r.doc()), 2, r), "nonrec local lifts=" + r.added().size()); });
    leg("pos-policy", () -> {
      yes(HotMethodOutliner.shouldKeepInlineRecursive(true, false) && !HotMethodOutliner.shouldKeepInlineRecursive(true, true) && !HotMethodOutliner.shouldKeepInlineRecursive(false, false), "recursive policy");
      yes(HotMethodOutliner.GRAAL_MAX_INLINE_BYTES == 35 && HotMethodOutliner.fitsGraalInlineBudget(0) && HotMethodOutliner.fitsGraalInlineBudget(35) && !HotMethodOutliner.fitsGraalInlineBudget(36), "graal budget");
      yes(HotMethodOutliner.shouldOutlineBounceTail(true, false) && !HotMethodOutliner.shouldOutlineBounceTail(true, true) && !HotMethodOutliner.shouldOutlineBounceTail(false, false), "bounce tail"); });
    leg("neg-ghost", () -> { Doc d = doc(gid("dispatch"), s, List.of(litAlt(0, tiny), litAlt(1, tiny), dflt(new App(gid("ghost"), va(s, 25))))); yes(rw(d).added().isEmpty(), "ghost lifted"); });
    leg("neg-mixed-case-throw", () -> { // nested case tail is NOT all-error: tiny default stays inline
      CaseE inner = new CaseE(new App(s, List.of()), lb(id("ds2")), new AltType("prim", 0, null, Rep.INT), List.of(dflt(tiny)));
      Doc d = doc(gid("dispatch"), s, List.of(litAlt(0, tiny), dflt(inner))); yes(rw(d).added().isEmpty(), "mixed case lifted"); });
    leg("neg-single-local-recursive", () -> { Doc d = docLocal(s, List.of(dflt(fatRec(id("go"), s)))); yes(rw(d).added().isEmpty(), "single-arm local lifted"); });
    leg("neg-bad-budget", () -> yes(iae(() -> HotMethodOutliner.fitsGraalInlineBudget(-1)).equals("iae") && iae(() -> HotMethodOutliner.estimatedExprBytes(null)).equals("iae"), "bad input accepted"));
    System.out.println(fails == 0 ? "W294E04 OK" : "W294E04 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        gen, hot, cold = (p.read_text() for p in SRC)
        self.assertIn("GRAAL_MAX_INLINE_BYTES", hot); self.assertIn("fitsGraalInlineBudget", hot)
        self.assertIn("shouldOutlineBounceTail", hot); self.assertIn("w294-e04", hot)
        self.assertIn("w294-e04", cold); self.assertIn("localFunKeys", cold); self.assertIn("CaseE", cold)
        self.assertIn("shouldOutlineBounceTail", gen); self.assertIn("w294-e04", gen)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/ColdArmOutlining.class"
        stale = not cls_file.is_file() or any(src.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for src in SRC)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w294e04-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W294E04Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W294E04Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
