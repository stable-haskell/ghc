#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w279-s2b nested-helper scalarization.

Phase-2 perf: nested pure numeric helpers (spectral-norm wrappers,
n-body force helpers, fannkuch perm helpers) got no scalar worker:
``$pure`` leaves have zero calls, ``$pureRec``/``$jvmDirect`` required a
cycle, Tier-2 stopped at two head levels. Repair (general, lane/depth
keyed): acyclic pure chains admit as depth-bounded ``$pureRec`` (chain
<= 8, fellow calls depth-1, INV-STACK-004) and seed ``$jvmDirect`` from
pure-leaf targets; Tier-2 inlines 4 distinct callees + let-peel.
Triad: regression = wrappers/chains refused pre-fix; (+) = 2-deep
wrappers, chain<=8, 3-4 callee chains, let-peel eager; (-) = depth>8,
ref-result, unknown target, 5-chain, self-recursive, leaking let.
Run after ``make compiler-build-fast``. """
from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
COMPILER = ROOT / ".build" / "jvm" / "compiler"
RTS = ROOT / ".build" / "jvm" / "rts"

JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W279Check {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static LitArg lit(String x) { return new LitArg(new Lit("number", "int", x, null, null, null, null, null)); }
  static OpE op(String n, List<Arg> a, Rep r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, List.of(r), null); }
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("none", "", List.of(), a, body, res, false); }
  static App app(String f, Arg... a) { return new App(id(f), List.of(a)); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w279: " + leg); } else { bad.add(leg); } }
  static Closure wrap(String name, String target) {
    return fn(List.of(b("x", Rep.INT)), app(target, v("x")), List.of(Rep.INT));
  }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    Map<String, Closure> fns = new LinkedHashMap<>();
    fns.put(id("calc").key(), fn(List.of(b("x", Rep.INT)), op("+#", List.<Arg>of(v("x"), lit("1")), Rep.INT), List.of(Rep.INT)));
    fns.put(id("w1").key(), wrap("w1", "calc"));
    fns.put(id("w2").key(), wrap("w2", "w1"));
    fns.put(id("main").key(), fn(List.of(), app("w2", lit("5")), List.of(Rep.INT)));
    String prev = "calc";
    for (int i = 1; i <= 10; i++) {
      fns.put(id("c" + i).key(), wrap("c" + i, prev));
      prev = "c" + i;
    }
    fns.put(id("main2").key(), fn(List.of(), app("c10", lit("5")), List.of(Rep.INT)));
    fns.put(id("reff").key(), fn(List.of(b("x", Rep.LIFTED)), app("x"), List.of(Rep.LIFTED)));
    fns.put(id("refNest").key(), fn(List.of(b("x", Rep.LIFTED)), app("reff", v("x")), List.of(Rep.LIFTED)));
    fns.put(id("unkNest").key(), wrap("unkNest", "nope"));
    var pv = PureWorkerLowering.analyze(fns, fns, k -> List.of(), k -> false);
    check(bad, "pure wrapper over leaf admitted", pv.get(id("w1").key()).pureRec());
    check(bad, "pure two-deep wrapper admitted", pv.get(id("w2").key()).pureRec());
    check(bad, "pure depth8 chain admitted", pv.get(id("c8").key()).pureRec());
    check(bad, "pure depth9 chain refused", !pv.get(id("c9").key()).pureRec());
    check(bad, "pure ref-result wrapper refused", !pv.get(id("refNest").key()).pureRec());
    check(bad, "pure unknown-target wrapper refused", !pv.get(id("unkNest").key()).pureRec());
    Map<String, Closure> dfns = new LinkedHashMap<>();
    for (String k : List.of("calc", "w1", "w2", "main", "c1", "c2", "c3", "c4", "c5", "c6", "c7", "c8", "c9", "c10", "main2", "unkNest")) {
      dfns.put(id(k).key(), fns.get(id(k).key()));
    }
    var dv = JvmDirectWorkerLowering.analyze(dfns, dfns, k -> List.of(), k -> false, k -> false,
        k -> false, new HashMap<>(pv), new HashSet<>(dfns.keySet()), Map.of()).verdicts();
    check(bad, "jvmDirect wrapper over leaf admitted", dv.get(id("w1").key()).jvmDirect());
    check(bad, "jvmDirect two-deep wrapper admitted", dv.get(id("w2").key()).jvmDirect());
    check(bad, "jvmDirect depth8 chain admitted", dv.get(id("c8").key()).jvmDirect());
    check(bad, "jvmDirect depth9 chain refused", !dv.get(id("c9").key()).jvmDirect());
    check(bad, "jvmDirect unknown-target wrapper refused", !dv.get(id("unkNest").key()).jvmDirect());
    // OptimisticEval: helpers f1->f2->f3->total (+#), all lifted-result.
    Expr leafOp = op("+#", List.<Arg>of(v("a"), lit("1")), Rep.INT);
    Expr leafCase = new CaseE(leafOp, b("s", Rep.INT), new AltType("prim", 0, null, Rep.INT), List.of(new Alt("default", null, null, List.of(), app("r"))));
    Map<String, Closure> callees = new HashMap<>();
    callees.put(id("f3").key(), fn(List.of(b("a", Rep.INT)), leafCase, List.of(Rep.LIFTED)));
    callees.put(id("g3").key(), fn(List.of(b("a", Rep.INT)), leafOp, List.of(Rep.LIFTED)));
    for (int i = 2; i >= 1; i--) {
      callees.put(id("f" + i).key(), fn(List.of(b("a", Rep.INT)), app("f" + (i + 1), v("a")), List.of(Rep.LIFTED)));
      callees.put(id("g" + i).key(), fn(List.of(b("a", Rep.INT)), app("g" + (i + 1), v("a")), List.of(Rep.LIFTED)));
    }
    callees.put(id("f4").key(), fn(List.of(b("a", Rep.INT)), app("f1", v("a")), List.of(Rep.LIFTED)));
    callees.put(id("f5").key(), fn(List.of(b("a", Rep.INT)), app("f4", v("a")), List.of(Rep.LIFTED)));
    callees.put(id("fself").key(), fn(List.of(b("a", Rep.INT)), app("fself", v("a")), List.of(Rep.LIFTED)));
    var ctx = new OptimisticEval.Ctx("self", Set.of("x", "r"), Set.of("r"),
        Map.of("x", false, "r", true), k -> null, Map.of(), k -> callees.get(k), Set.of(), "site");
    check(bad, "tier2 three-callee chain eager", OptimisticEval.classify(app("f4", v("x")), ctx).eager());
    check(bad, "tier2 five-chain stays lazy", !OptimisticEval.classify(app("f5", v("x")), ctx).eager());
    check(bad, "tier2 self-recursive callee stays lazy", !OptimisticEval.classify(app("fself", v("x")), ctx).eager());
    Closure thunk = fn(List.of(), app("g1", v("x")), List.of(Rep.LIFTED));
    Expr letBody = new CaseE(app("t"), b("s", Rep.INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), app("r"))));
    Expr letCall = new LetE(false, false, List.of(new Bind(b("t", Rep.LIFTED), thunk)), letBody);
    check(bad, "tier2 let-bound scrutinee peel eager", OptimisticEval.classify(letCall, ctx).eager());
    Expr leakBody = new CaseE(app("t"), b("s", Rep.INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), app("t"))));
    Expr leakCall = new LetE(false, false, List.of(new Bind(b("t", Rep.LIFTED), thunk)), leakBody);
    check(bad, "tier2 leaking let variable stays lazy", !OptimisticEval.classify(leakCall, ctx).eager());
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w279-s2b-src"
    src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W279Check.java"
    java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    java = shutil.which("java") or "java"
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([java, "-cp", cp, "ghcjvm.compiler.W279Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr
class ScalarDirectWorkerDepth(unittest.TestCase):
    """Regression (+)/(-) legs over the shared w279-s2b harness run."""
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _harness_out()
    def test_positive_wrappers_and_chains(self) -> None:
        for leg in ("pure wrapper over leaf admitted", "pure two-deep wrapper admitted",
                    "pure depth8 chain admitted", "jvmDirect wrapper over leaf admitted",
                    "jvmDirect two-deep wrapper admitted", "jvmDirect depth8 chain admitted"):
            self.assertIn("ok w279: " + leg, self.out, "positive leg missing: " + leg)
    def test_positive_tier2_chains(self) -> None:
        for leg in ("tier2 three-callee chain eager", "tier2 let-bound scrutinee peel eager"):
            self.assertIn("ok w279: " + leg, self.out, "positive leg missing: " + leg)
    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("pure depth9 chain refused", "pure ref-result wrapper refused",
                    "pure unknown-target wrapper refused", "jvmDirect depth9 chain refused",
                    "jvmDirect unknown-target wrapper refused", "tier2 five-chain stays lazy",
                    "tier2 self-recursive callee stays lazy", "tier2 leaking let variable stays lazy"):
            self.assertIn("ok w279: " + leg, self.out, "negative leg missing: " + leg)
    def test_triage_loc_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
if __name__ == "__main__":
    unittest.main()
