#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w289-e02: cold exception/error arms never inflate hot frames.

Regression: ColdArmOutlining tier-3 lifted a default arm only at weight>=6
and only in >=3-arm cases, and the case gate early-returned otherwise, so
(1) a tiny diverging error arm (App to a deadEnd global, weight 2) in a
2-arm case stayed inline in the hot $direct/$pure worker frame, and (2) a
byte-heavy but weight-light default (multi-result primop carrier pack:
5 weight / 68 est. bytes) stayed inline under the 260B comfort target.
Tier 2 also spent its first lifts on the largest hot arms, leaving the
cold default for last. Fix: HotMethodOutliner cold-arm policy
(COLD_ARM_MIN_BYTES=48 byte leg, shouldOutlineErrorArm for diverging
deadEnd tails at n>=2, shouldOutlineColdDefault weight-or-bytes at n>=3)
drives ColdArmOutlining qualification, tier 1 (error arms lift at any
weight), tier 2 (cold arms lift before hot arms), and tier 3 (byte leg);
shadowed/single-arm/hot-binary arms stay inline fail-closed.
(+): let-wrapped error tail lifts, policy boundaries, tier-2 cold
first. (-): null/negative policy inputs IAE, shadowed error stays,
ghost callee, single-arm seq, and 2-arm hot default stay inline."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = [CB / n for n in ("HotMethodOutliner.java", "ColdArmOutlining.java")]
POS = ("pos-error-let-tail", "pos-error-policy", "pos-tier2-cold-first")
NEG = ("neg-policy-iae", "neg-shadowed-error", "neg-ghost", "neg-single-arm", "neg-2arm-hot")
REG = ("reg-error-tiny-2arm", "reg-default-byte-heavy")
JAVA = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W289E02Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Ident gid(String n) { Map<String, Object> m = new LinkedHashMap<>(Map.of("entity", "binding", "module", "M", "name", n, "ns", "v", "unit", "u")); return new Ident(ghcjvm.rts.Json.render(m), "binding", "u", "M", "v", n, null, -1); }
  static Lit lit(String v) { return new Lit("number", "int", v, null, null, null, null, null); }
  static final List<Rep> INT = List.of(Rep.INT);
  static Binder lb(Ident i) { return new Binder(i, INT, false); }
  static List<Arg> va(Ident who, int n) { List<Arg> a = new ArrayList<>(n); for (int i = 0; i < n; i++) a.add(new VarArg(who)); return List.copyOf(a); }
  static OpE opMulti(Ident who) { return new OpE(new Op("primop", "quotRemWord#", null, null, null, null, null), List.of(new VarArg(who), new VarArg(who)), List.of(Rep.WORD, Rep.WORD), null); }
  static Ident ERR;
  static Doc doc(Ident s, List<Alt> alts) {
    CaseE c = new CaseE(new App(s, List.of()), lb(id("ds")), new AltType("prim", 0, null, Rep.INT), List.copyOf(alts));
    Bind f = new Bind(new Binder(gid("dispatch"), INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(s)), c, INT, false));
    Bind err = new Bind(new Binder(ERR, INT, true), new Closure("reentrant", "none", List.of(), List.of(lb(id("ea"))), new App(s, List.of()), INT, true));
    Map<String, External> ext = Map.of(ERR.key(), new External(ERR, 1, null, null, List.of(Rep.LIFTED), true));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(f, err))), Map.of(), Map.of(), ext, new Interface("a".repeat(64), Map.of())); }
  static Alt litAlt(int k, Expr r) { return new Alt("lit", null, lit("" + k), List.of(), r); }
  static Alt dflt(Expr r) { return new Alt("default", null, null, List.of(), r); }
  static CaseE dcase(Doc d) { return (CaseE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); }
  static ColdArmOutlining.Result rw(Doc d) { return ColdArmOutlining.rewrite(d, new Admission(Map.of("M", d)), i -> false); }
  static boolean lifted(CaseE c, int i, ColdArmOutlining.Result r) { return c.alts().get(i).rhs() instanceof App a && r.added().stream().anyMatch(b -> b.binder().id().key().equals(a.fun().key()) && b.binder().id().name().contains("$arm")); }
  static String iae(Runnable r) { try { r.run(); return "none"; } catch (IllegalArgumentException e) { return "iae"; } catch (Throwable t) { return t.getClass().getSimpleName(); } }
  public static void main(String[] x) {
    Ident s = id("s"); ERR = gid("error"); Expr tiny = new App(s, List.of()); Expr errApp = new App(ERR, List.of(new VarArg(s)));
    leg("reg-error-tiny-2arm", () -> { // weight 2 / 14B default error arm in a 2-arm case must still outline
      Doc d = doc(s, List.of(litAlt(0, tiny), dflt(errApp)));
      yes(ColdArmOutlining.weight(errApp) < 6, "err weight");
      ColdArmOutlining.Result r = rw(d);
      yes(r.added().size() == 1 && lifted(dcase(r.doc()), 1, r), "error arm lifts=" + r.added().size() + " alt=" + dcase(r.doc()).alts().get(1).rhs()); });
    leg("reg-default-byte-heavy", () -> { // multi-result pack: weight 5 < floor 6 but 68 est. bytes >= cold byte leg
      Expr heavy = opMulti(s);
      yes(ColdArmOutlining.weight(heavy) == 5 && HotMethodOutliner.estimatedExprBytes(heavy) >= 48, "w=" + ColdArmOutlining.weight(heavy) + " b=" + HotMethodOutliner.estimatedExprBytes(heavy));
      Doc d = doc(s, List.of(litAlt(0, tiny), litAlt(1, tiny), dflt(heavy)));
      ColdArmOutlining.Result r = rw(d);
      yes(r.added().size() == 1 && lifted(dcase(r.doc()), 2, r), "byte-heavy default lifts=" + r.added().size()); });
    leg("pos-error-let-tail", () -> { // let-wrapped diverging tail in a lit arm lifts at any weight (lit arm 1)
      Bind kb = new Bind(lb(id("k9")), new Closure("updatable", "none", List.of(s), List.of(), new App(s, List.of()), INT, false));
      Expr wrapped = new LetE(false, false, List.of(kb), errApp);
      Doc d = doc(s, List.of(litAlt(0, tiny), litAlt(1, wrapped), litAlt(2, tiny), dflt(tiny)));
      ColdArmOutlining.Result r = rw(d);
      yes(lifted(dcase(r.doc()), 1, r), "wrapped error arm not lifted, added=" + r.added().size()); });
    leg("pos-error-policy", () -> {
      yes(!HotMethodOutliner.isColdArmBytes(47) && HotMethodOutliner.isColdArmBytes(48), "byte leg boundary");
      yes(HotMethodOutliner.shouldOutlineErrorArm(2, true) && !HotMethodOutliner.shouldOutlineErrorArm(1, true) && !HotMethodOutliner.shouldOutlineErrorArm(5, false), "error leg");
      yes(HotMethodOutliner.shouldOutlineColdDefault(3, 6, 0) && HotMethodOutliner.shouldOutlineColdDefault(3, 5, 48) && !HotMethodOutliner.shouldOutlineColdDefault(3, 5, 47) && !HotMethodOutliner.shouldOutlineColdDefault(2, 99, 999), "default leg"); });
    leg("pos-tier2-cold-first", () -> { // 8-arm residual over budget: cold default must lift before larger hot lit arms
      List<Alt> alts = new ArrayList<>();
      for (int k = 0; k < 7; k++) alts.add(litAlt(k, new App(s, va(s, 14))));
      alts.add(dflt(new App(s, va(s, 8))));
      ColdArmOutlining.Result r = rw(doc(s, alts));
      yes(!r.added().isEmpty() && r.added().get(0).binder().id().name().endsWith("_7"), "first lift=" + (r.added().isEmpty() ? "none" : r.added().get(0).binder().id().name())); });
    leg("neg-policy-iae", () -> { yes(iae(() -> HotMethodOutliner.isColdArmBytes(-1)).equals("iae"), "neg bytes");
      yes(iae(() -> HotMethodOutliner.shouldOutlineErrorArm(-1, true)).equals("iae"), "neg alts");
      yes(iae(() -> HotMethodOutliner.shouldOutlineColdDefault(-1, 0, 0)).equals("iae"), "neg default alts");
      yes(iae(() -> HotMethodOutliner.shouldOutlineColdDefault(3, -1, 0)).equals("iae"), "neg weight");
      yes(iae(() -> HotMethodOutliner.shouldOutlineColdDefault(3, 0, -1)).equals("iae"), "neg default bytes"); });
    leg("neg-shadowed-error", () -> { // first of two defaults is shadowed (Codegen keeps the last): never outlined
      Doc d = doc(s, List.of(litAlt(0, tiny), dflt(errApp), dflt(tiny)));
      yes(rw(d).added().isEmpty(), "shadowed error lifted"); });
    leg("neg-ghost", () -> { Doc d = doc(s, List.of(litAlt(0, tiny), dflt(new App(gid("ghost"), List.of(new VarArg(s))))));
      yes(rw(d).added().isEmpty(), "ghost tail lifted"); });
    leg("neg-single-arm", () -> { Doc d = doc(s, List.of(dflt(errApp))); yes(rw(d).added().isEmpty(), "single-arm error lifted"); });
    leg("neg-2arm-hot", () -> { Doc d = doc(s, List.of(litAlt(0, tiny), dflt(tiny))); // binary hot branch: default stays inline
      yes(rw(d).added().isEmpty(), "2-arm hot default lifted"); });
    System.out.println(fails == 0 ? "W289E02 OK" : "W289E02 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        hot, cold = (p.read_text() for p in SRC)
        self.assertIn("COLD_ARM_MIN_BYTES", hot); self.assertIn("shouldOutlineErrorArm", hot)
        self.assertIn("shouldOutlineColdDefault", hot); self.assertIn("isColdArmBytes", hot)
        self.assertIn("w289-e02", cold); self.assertIn("errorArm", cold); self.assertIn("deadEnd", cold)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        cls_file = COMP / "ghcjvm/compiler/ColdArmOutlining.class"
        stale = not cls_file.is_file() or any(src.stat().st_mtime > cls_file.stat().st_mtime_ns / 1e9 for src in SRC)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289e02-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W289E02Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.W289E02Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for m in POS + NEG + REG: self.assertIn("ok " + m, p.stdout, "missing leg " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
