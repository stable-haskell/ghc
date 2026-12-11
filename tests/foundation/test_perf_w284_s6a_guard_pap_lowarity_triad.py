#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w284-s6a: guard canonicalization + low-arity PAP.

Defect/gap: guarded eager trees carried guards in discovery order with
WHNF+Con duplicates on one var (two emitted branch groups for one check),
and low-arity PAP sites allocated a fresh decision/descriptor per site.
Fix: OptimisticEval.canonicalRuntimeGuards merges WHNF into Con on the
same var, caps distinct vars at MAX_RUNTIME_GUARDS, orders cheap WHNF
first, and classifyGuardedTier1 emits only that plan; PapSpecializer
precomputes arities 0..2 (cached identity, int-only saturation test) and
fast-paths low-arity non-closure saturated sites.
Regression: dup whnf+con -> single con guard; saturated 1/1,2/2 inline
Pap-free from cache. Positive: two distinct guards kept in cheap-first
deterministic order; partial low-arity keeps exact remainder.
Negative: 3 vars, conflicting cons, null coords, oversaturated/unknown/
out-of-low-range arities fail closed (empty plan / allocating fallback).
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
SRC = ROOT / "jvm/compiler/src/ghcjvm/compiler"
JAVA_C = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.OptimisticEval.*; import java.lang.constant.*; import java.util.*;
public final class W284S6aCheck {
  static int bad;
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad++; }
  static Ident loc(String k) { return new Ident(k, "binding", null, null, "v", k, null, 1); }
  static Ident top(String k, String u) { return new Ident(k, "binding", u, "M", "v", k, null, 0); }
  static RuntimeGuard g(String v, String c) { return new RuntimeGuard(loc(v), c == null ? null : loc(c)); }
  static List<String> keys(List<RuntimeGuard> gs) { List<String> o = new ArrayList<>(); for (var x : gs) o.add(x.var().key() + ":" + (x.conOrNull() == null ? "-" : x.conOrNull().key())); return o; }
  public static void main(String[] z) {
    ck(keys(OptimisticEval.canonicalRuntimeGuards(List.of(g("x", null), g("x", "C1")))).equals(List.of("x:C1")), "reg-guard-dup-whnf-con-merged");
    ck(keys(OptimisticEval.canonicalRuntimeGuards(List.of(g("x", "C1"), g("x", null), g("x", "C1")))).equals(List.of("x:C1")), "reg-guard-dup-exact-collapsed");
    ck(keys(OptimisticEval.canonicalRuntimeGuards(List.of(g("b", "C1"), g("a", null)))).equals(List.of("a:-", "b:C1")), "pos-guard-whnf-first-deterministic");
    ck(keys(OptimisticEval.canonicalRuntimeGuards(List.of(g("a", null), g("b", null)))).equals(List.of("a:-", "b:-")), "pos-guard-two-distinct-kept");
    ck(OptimisticEval.canonicalRuntimeGuards(List.of(g("a", null), g("b", null), g("c", null))).isEmpty(), "neg-guard-three-vars-empty");
    ck(OptimisticEval.canonicalRuntimeGuards(List.of(g("x", "C1"), g("x", "C2"))).isEmpty(), "neg-guard-conflicting-cons-empty");
    ck(OptimisticEval.canonicalRuntimeGuards(null).isEmpty()
        && OptimisticEval.canonicalRuntimeGuards(Arrays.asList(g("a", null), null)).isEmpty()
        && OptimisticEval.canonicalRuntimeGuards(List.of(new RuntimeGuard(null, null))).isEmpty()
        && OptimisticEval.canonicalRuntimeGuards(List.of()).isEmpty(), "neg-guard-null-coords-empty");
    var d1 = PapSpecializer.decideLowArityPap(1, 1, true); var d2 = PapSpecializer.decideLowArityPap(2, 2, true);
    ck(d1 == PapSpecializer.decideLowArityPap(1, 1, true) && d2 == PapSpecializer.decideLowArityPap(2, 2, true)
        && d1.inlineSaturated() && !d1.allocatesHeapPap() && d1.remainingArity() == 0 && d2.inlineSaturated(), "reg-pap-lowarity-cached-saturated");
    ck(PapSpecializer.decideLowArityPap(0, 0, true).inlineSaturated() && PapSpecializer.isLowAritySaturated(2, 2, true)
        && PapSpecializer.isLowAritySaturated(1, 1, true) && !PapSpecializer.isLowAritySaturated(3, 3, true), "pos-pap-lowarity-0-1-2");
    var part = PapSpecializer.decideLowArityPap(1, 2, true);
    ck(part.relation() == PapSpecializer.Relation.PARTIAL && part.allocatesHeapPap() && part.remainingArity() == 1, "pos-pap-lowarity-partial-remainder");
    var fb = PapSpecializer.decideLowArityPap(3, 3, true);
    ck(fb == PapSpecializer.decideLowArityPap(-1, 1, true) && fb.relation() == PapSpecializer.Relation.UNKNOWN
        && fb.allocatesHeapPap() && fb.remainingArity() == -1, "neg-pap-out-of-low-range-fallback");
    ck(PapSpecializer.decideLowArityPap(2, 1, true).relation() == PapSpecializer.Relation.OVERSATURATED
        && !PapSpecializer.decideLowArityPap(1, 1, false).inlineSaturated()
        && PapSpecializer.decideLowArityPap(1, 1, false).allocatesHeapPap()
        && !PapSpecializer.isLowAritySaturated(1, 2, true) && !PapSpecializer.isLowAritySaturated(-1, -1, true), "neg-pap-oversat-unknownfun-neg");
    MethodTypeDesc mt1 = MethodTypeDesc.of(ClassDesc.of("java.lang.Object"), ClassDesc.of("ghcjvm.rts.Fiber"), ClassDesc.of("java.lang.Object"));
    ck(PapSpecializer.canInlineSaturatedSite(top("f", "base"), true, 1, mt1)
        && !PapSpecializer.canInlineSaturatedSite(top("f", "base"), true, 2, mt1), "pos-site-nonclosure-lowarity");
    ck(PapSpecializer.canInlineSaturatedSite(top("f", "containers-0.8"), true, 1, mt1)
        && !PapSpecializer.canInlineSaturatedSite(top("f", "containers-0.8"), true, 0, mt1)
        && !PapSpecializer.canInlineSaturatedSite(top("f", "base"), false, 1, mt1), "posneg-site-closure-audit-kept");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1); } }
"""
def _ensure() -> None:
    for cls, src in ((COMP / "ghcjvm/compiler/OptimisticEval.class", SRC / "OptimisticEval.java"),
                     (COMP / "ghcjvm/compiler/PapSpecializer.class", SRC / "PapSpecializer.java")):
        if not cls.is_file() or cls.stat().st_mtime < src.stat().st_mtime:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
            return
class W284S6aTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure()
        cls.tmp = tempfile.TemporaryDirectory(prefix="w284-s6a-"); cls.addClassCleanup(cls.tmp.cleanup)
        c = Path(cls.tmp.name) / "W284S6aCheck.java"; c.write_text(JAVA_C, encoding="utf-8")
        cls.cp = cached_javac([c], classpath=[COMP, RTS])
    def test_source_guards(self) -> None:
        oe = (SRC / "OptimisticEval.java").read_text(encoding="utf-8")
        ps = (SRC / "PapSpecializer.java").read_text(encoding="utf-8")
        for m in ("canonicalRuntimeGuards", "MAX_RUNTIME_GUARDS"): self.assertIn(m, oe)
        self.assertIn("canonicalRuntimeGuards(new ArrayList<>(guards.values()))", oe)
        for m in ("decideLowArityPap", "MAX_LOW_ARITY_SPECIALIZATION", "isLowAritySaturated"): self.assertIn(m, ps)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_probe_legs(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{COMP}{os.pathsep}{RTS}",
                            "ghcjvm.compiler.W284S6aCheck"], capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("ALL OK", p.stdout)
        for leg in ("ok reg-guard-dup-whnf-con-merged", "ok reg-pap-lowarity-cached-saturated",
                    "ok pos-guard-whnf-first-deterministic", "ok pos-pap-lowarity-partial-remainder",
                    "ok neg-guard-conflicting-cons-empty", "ok neg-pap-out-of-low-range-fallback",
                    "ok pos-site-nonclosure-lowarity", "ok posneg-site-closure-audit-kept"):
            self.assertIn(leg, p.stdout)
if __name__ == "__main__":
    unittest.main()
