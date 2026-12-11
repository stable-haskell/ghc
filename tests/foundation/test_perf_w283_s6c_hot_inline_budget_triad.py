#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w283-s6c: hot bytecode <325B via cold outlining + PAP coalesce.

Regression: (1) ColdArmOutlining's gate was AST-weight only (400 nodes):
a 4-arm case under the weight budget kept three depth-5 chain arms inline
in the hot $direct method even though its byte estimate exceeds the
325B FreqInlineSize budget, and PapCoalesce dropped a deeper non-fused
let when a shallower level fused (dangling binder in fused args).
Fix: HotMethodOutliner.estimatedExprBytes (conservative per-shape byte
cost, saturating) drives ColdArmOutlining's case gate and tier-2 residual
loop (lift largest medium arm while residual >=325B, cold call cost via
coldCallBytes); PapCoalesce rebuilds every non-fused spine let and fuses
through TickE wrappers, coalescing multi-level identical PAP frames.
(+): App-heavy small case lifts lit arms, 8-arm medium case byte-lifts
arms, tick-wrapped and 3-level same-fun PAP spines fuse to one
App, small expr fits hot inline. (-): known-fun / null-predicate PAP
refuse, null/negative estimator inputs IAE, tiny and ghost-ref cases
lift nothing. Default-arm tier-3 lift unchanged."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("HotMethodOutliner.java", "ColdArmOutlining.java", "PapCoalesce.java")]
POS = ("pos-pap-tick-fuse", "pos-pap-spine3", "pos-hot-estimate", "pos-cold-byte-tier2", "pos-cold-default")
NEG = ("neg-pap-known", "neg-pap-null", "neg-hot-null", "neg-cold-tiny", "neg-cold-ghost")
REG = ("reg-pap-dangling", "reg-cold-byte-gate")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W283S6cCheck {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Ident gid(String n) { Map<String, Object> m = new LinkedHashMap<>(Map.of("entity", "binding", "module", "M", "name", n, "ns", "v", "unit", "u")); return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", "M", "v", n, null, -1); }
  static Lit lit(String v) { return new Lit("number", "int", v, null, null, null, null, null); }
  static Op plus() { return new Op("primop", "+#", null, null, null, null, null); }
  static final List<Rep> INT = List.of(Rep.INT);
  static Binder lb(Ident i) { return new Binder(i, INT, false); }
  static Binder vb(String k) { return new Binder(id(k), List.of(Rep.LIFTED), false); }
  static List<Arg> va(String... ks) { List<Arg> a = new ArrayList<>(ks.length); for (String k : ks) a.add(new VarArg(id(k))); return List.copyOf(a); }
  static Expr chain(Ident who, int depth) { Expr e = new App(who, List.of());
    for (int i = depth; i >= 1; i--) { Ident prev = i == 1 ? who : id("t" + (i - 1)), cur = id("t" + i);
      e = new CaseE(new OpE(plus(), List.of(new VarArg(prev), new LitArg(lit("" + i))), INT, null), lb(cur), new AltType("prim", 0, null, Rep.INT), List.of(new Alt("default", null, null, List.of(), e))); } return e; }
  static Doc doc(int nlits, Expr litRhs, Expr dflt) { Ident s = id("s"); List<Alt> alts = new ArrayList<>();
    for (int k = 0; k < nlits; k++) alts.add(new Alt("lit", null, lit("" + k), List.of(), litRhs));
    alts.add(new Alt("default", null, null, List.of(), dflt));
    CaseE c = new CaseE(new App(s, List.of()), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.copyOf(alts));
    Bind f = new Bind(new Binder(gid("dispatch"), INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(s)), c, INT, false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(f))), Map.of(), Map.of(), Map.of(), new Interface("a".repeat(64), Map.of())); }
  static CaseE dcase(Doc d) { return (CaseE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); }
  static Bind pap(String name, String fun, String... as) { return new Bind(vb(name), new Closure("non-updatable", null, List.of(), List.of(), new App(id(fun), va(as)), List.of(), false)); }
  static LetE let(Bind b, Expr body) { return new LetE(false, false, List.of(b), body); }
  static boolean liftedTo(CaseE c, int i, ColdArmOutlining.Result r) { return c.alts().get(i).rhs() instanceof App a && r.added().stream().anyMatch(b -> b.binder().id().key().equals(a.fun().key()) && b.binder().id().name().contains("$arm")); }
  static String iae(Runnable r) { try { r.run(); return "none"; } catch (IllegalArgumentException e) { return "iae"; } catch (Throwable t) { return t.getClass().getSimpleName(); } }
  public static void main(String[] x) {
    Ident s = id("s");
    leg("reg-pap-dangling", () -> { // q (deeper, unfused) must survive p's fusion
      Expr body = new App(id("p"), va("q"));
      Expr out = PapCoalesce.coalesceLets(let(pap("p", "f", "x"), let(pap("q", "g", "x"), body)), k -> false);
      yes(out instanceof LetE l && l.binds().get(0).binder().id().key().equals("q") && l.body() instanceof App a && a.fun().key().equals("f") && a.args().size() == 2, "q let dropped: " + out); });
    leg("pos-pap-tick-fuse", () -> { Expr out = PapCoalesce.coalesceLets(let(pap("p", "f", "x"), new TickE("tk", new App(id("p"), va("y")))), k -> false);
      yes(out instanceof TickE t && t.body() instanceof App a && a.fun().key().equals("f") && a.args().size() == 2, "tick fuse: " + out); });
    leg("pos-pap-spine3", () -> { // identical f/p1/p2 frames coalesce to one App
      Expr out = PapCoalesce.coalesceLets(let(pap("p1", "f", "a"), let(pap("p2", "p1", "b"), let(pap("p3", "p2", "c"), new App(id("p3"), va("d"))))), k -> false);
      yes(out instanceof App a && a.fun().key().equals("f") && a.args().size() == 4, "spine3: " + out); });
    leg("neg-pap-known", () -> { LetE l = let(pap("p", "f", "x"), new App(id("p"), va("y")));
      yes(PapCoalesce.coalesceLets(l, k -> k.equals("f")) == l, "known fun fused"); });
    leg("neg-pap-null", () -> yes(iae(() -> PapCoalesce.coalesceLets(let(pap("p", "f", "x"), new App(id("p"), va("y"))), null)).equals("iae"), "null pred accepted"));
    leg("pos-hot-estimate", () -> { yes(HotMethodOutliner.fitsHotInlineExpr(new App(s, va("s"))), "small over budget");
      Doc d = doc(3, chain(s, 5), new App(s, List.of()));
      yes(HotMethodOutliner.estimatedExprBytes(dcase(d)) >= 325 && !HotMethodOutliner.fitsHotInlineExpr(dcase(d)), "big case fits");
      yes(HotMethodOutliner.coldCallBytes(2) < HotMethodOutliner.estimatedExprBytes(chain(s, 3)), "cold call not cheaper"); });
    leg("neg-hot-null", () -> { yes(iae(() -> HotMethodOutliner.estimatedExprBytes(null)).equals("iae"), "null expr accepted");
      yes(iae(() -> HotMethodOutliner.coldCallBytes(-1)).equals("iae"), "neg args accepted"); });
    leg("reg-cold-byte-gate", () -> { // 4 arms <8, weight<<400, but bytes>=325: lit arms lift
      List<Arg> many = new ArrayList<>(); for (int i = 0; i < 40; i++) many.add(new VarArg(s));
      Expr dflt = new App(s, List.of()); Doc d = doc(3, new App(s, List.copyOf(many)), dflt);
      ColdArmOutlining.Result r = ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false);
      yes(liftedTo(dcase(r.doc()), 0, r), "arm0=" + dcase(r.doc()).alts().get(0).rhs() + " added=" + r.added().size());
      yes(dcase(r.doc()).alts().get(3).rhs() == dflt, "tiny default rewritten"); });
    leg("pos-cold-byte-tier2", () -> { // 8 medium lit arms (weight 15): byte residual lifts several
      List<Arg> med = new ArrayList<>(); for (int i = 0; i < 14; i++) med.add(new VarArg(s));
      Doc d = doc(8, new App(s, List.copyOf(med)), new App(s, List.of()));
      ColdArmOutlining.Result r = ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false);
      yes(r.added().size() >= 3 && liftedTo(dcase(r.doc()), 0, r), "tier2 byte lifts=" + r.added().size()); });
    leg("pos-cold-default", () -> { Doc d = doc(3, new App(s, List.of()), chain(s, 2));
      ColdArmOutlining.Result r = ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false);
      yes(liftedTo(dcase(r.doc()), 3, r), "tier3 default not lifted"); });
    leg("neg-cold-tiny", () -> { Doc d = doc(3, new App(s, List.of()), new App(s, List.of()));
      yes(ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false).added().isEmpty(), "tiny lifted"); });
    leg("neg-cold-ghost", () -> { Doc d = doc(3, chain(id("ghost"), 5), new App(s, List.of()));
      yes(ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false).added().isEmpty(), "ghost lifted"); });
    System.out.println(fails == 0 ? "W283S6C OK" : "W283S6C failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        hot, cold, pap = (p.read_text() for p in SRC)
        self.assertIn("estimatedExprBytes", hot); self.assertIn("coldCallBytes", hot)
        self.assertIn("FREQ_INLINE_SIZE", cold); self.assertIn("armBytes", cold)
        self.assertIn("TickE", pap); self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/ColdArmOutlining.class"
        stale = not cls_file.is_file() or any(s.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for s in SRC)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w283s6c-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W283S6cCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W283S6cCheck"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
