#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w278-s2b zero-bounce scalar workers.

Phase-2 perf kernels (multi-arg numeric/Char/Bool tail loops) kept
bouncing to the heap path: ``PureWorkerLowering`` refused narrow
scalar lanes (``Int8/16/32#``, ``Word8/16/32#`` formals/results and
their sized primops) and ``OptimisticEval`` refused total FP division,
``sqrt`` and Char ordering primops, so eager lets allocated thunks.

Repair (general, lane-keyed only): admit narrow kinds on the canonical
long lane with sign/zero re-narrowing at sized primop sites, sized primops
in ``$pure``, and missing total primops in optimistic evaluation.
Triad: regression = harness legs fail pre-fix; positive (+) = ``leaf+
pureSig`` / ``pureRec`` / ``unboxed`` verdicts and eager Tier-1 decisions;
negative (-) = lane mismatches and zero divisors stay refused/lazy.
Run after ``make compiler-build-fast``.
"""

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
public final class W278Check {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "M", "con", n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static LitArg lit(String t, String x) { return new LitArg(new Lit("number", t, x, null, null, null, null, null)); }
  static OpE op(String n, List<Arg> a, Rep... r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, List.of(r), null); }
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("none", "", List.of(), a, body, res, false); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w278: " + leg); } else { bad.add(leg); } }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    Closure mix = fn(List.of(b("a", Rep.INT32), b("bb", Rep.INT32), b("d", Rep.DOUBLE), b("c", Rep.WORD), b("t", Rep.LIFTED)), op("plusInt32#", List.of(v("a"), v("bb")), Rep.INT32), List.of(Rep.INT32));
    Closure qd = fn(List.of(b("a", Rep.WORD32), b("bb", Rep.WORD32)), op("quotWord32#", List.of(v("a"), v("bb")), Rep.WORD32), List.of(Rep.WORD32));
    Expr inc = new CaseE(op("plusInt32#", List.of(v("acc"), v("n")), Rep.INT32), b("acc2", Rep.INT32), new AltType("prim", 0, null, Rep.INT32), List.of(new Alt("default", null, null, List.of(), new App(id("g"), List.of(v("n2"), v("acc2"), v("d"), v("c"))))));
    Expr dec = new CaseE(op("subInt32#", List.<Arg>of(v("n"), lit("int32", "1")), Rep.INT32), b("n2", Rep.INT32), new AltType("prim", 0, null, Rep.INT32), List.of(new Alt("default", null, null, List.of(), inc)));
    Closure g = fn(List.of(b("n", Rep.INT32), b("acc", Rep.INT32), b("d", Rep.DOUBLE), b("c", Rep.WORD)), new CaseE(new App(id("n"), List.of()), b("s", Rep.INT32), new AltType("prim", 0, null, Rep.INT32), List.of(new Alt("lit", null, new Lit("number", "int32", "0", null, null, null, null, null), List.of(), new App(id("acc"), List.of())), new Alt("default", null, null, List.of(), dec))), List.of(Rep.INT32));
    Ident tup = new Ident("tup", "data", "u", "GHC.Prim", "con", "(#,#)", null, 0);
    Closure pair = fn(List.of(b("a", Rep.INT32), b("bb", Rep.WORD32)), new ConE(tup, List.of(v("a"), v("bb")), List.of(List.of(Rep.INT32), List.of(Rep.WORD32))), List.of(Rep.INT32, Rep.WORD32));
    Closure badMix = fn(List.of(b("a", Rep.WORD32), b("bb", Rep.WORD32)), op("plusInt32#", List.of(v("a"), v("bb")), Rep.INT32), List.of(Rep.INT32));
    Closure run = fn(List.of(b("x", Rep.INT32), b("d", Rep.DOUBLE), b("c", Rep.WORD)), new App(id("g"), List.of(v("x"), v("x"), v("d"), v("c"))), List.of(Rep.INT32));
    Map<String, Closure> fns = new LinkedHashMap<>(); fns.put("mix", mix); fns.put("qd", qd); fns.put("g", g); fns.put("pair", pair); fns.put("badMix", badMix); fns.put("run", run);
    var verdicts = PureWorkerLowering.analyze(fns, fns, k -> k.equals("Cons") ? List.of(Rep.LIFTED, Rep.LIFTED) : k.equals("Nil") ? List.of() : null, k -> false);
    check(bad, "leaf narrow mix pureSig", verdicts.get("mix").leaf() && verdicts.get("mix").pureSig());
    check(bad, "guarded quotWord32# leaf pureGuarded", verdicts.get("qd").leaf() && verdicts.get("qd").pureSig() && verdicts.get("qd").pureGuarded());
    check(bad, "tail-recursive narrow loop pureRec", verdicts.get("g").pureRec());
    check(bad, "narrow multi-result unboxed carrier", verdicts.get("pair").unboxed());
    check(bad, "lane mismatch refused", !verdicts.get("badMix").leaf() || !verdicts.get("badMix").pureSig());
    var ctx = new OptimisticEval.Ctx("self", Set.of("x", "y", "c1", "c2", "r"), Set.of("r"), Map.of("x", false, "y", false, "c1", false, "c2", false, "r", true), k -> null, Map.of(), k -> null, Set.of(), "site");
    java.util.function.Function<OpE, Expr> prim = o -> new CaseE(o, b("s", o.resultReps().get(0)), new AltType("prim", 0, null, o.resultReps().get(0)), List.of(new Alt("default", null, null, List.of(), new App(id("r"), List.of()))));
    check(bad, "double division eager", OptimisticEval.classify(prim.apply(op("/##", List.of(v("x"), v("y")), Rep.DOUBLE)), ctx).eager());
    check(bad, "float division eager", OptimisticEval.classify(prim.apply(op("divideFloat#", List.of(v("x"), v("y")), Rep.FLOAT)), ctx).eager());
    check(bad, "sqrtDouble eager", OptimisticEval.classify(prim.apply(op("sqrtDouble#", List.of(v("x")), Rep.DOUBLE)), ctx).eager());
    check(bad, "ltChar eager", OptimisticEval.classify(prim.apply(op("ltChar#", List.of(v("c1"), v("c2")), Rep.INT)), ctx).eager());
    check(bad, "zero divisor stays lazy", !OptimisticEval.classify(op("quotInt#", List.<Arg>of(lit("int", "1"), lit("int", "0")), Rep.INT), ctx).eager());
    check(bad, "raise# stays lazy", !OptimisticEval.isTotalPrimop("raise#"));
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''


def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w278-src"
    src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W278Check.java"
    java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    java = shutil.which("java") or "java"
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([java, "-cp", cp, "ghcjvm.compiler.W278Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr


class PureWorkerUnboxedLoops(unittest.TestCase):
    """Regression (+)/(-) legs over the shared w278 harness run."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _harness_out()

    def test_positive_narrow_workers_admitted(self) -> None:
        for leg in ("leaf narrow mix pureSig", "guarded quotWord32# leaf pureGuarded",
                    "tail-recursive narrow loop pureRec",
                    "narrow multi-result unboxed carrier"):
            self.assertIn("ok w278: " + leg, self.out, "positive leg missing: " + leg)

    def test_positive_optimistic_fp_char_eager(self) -> None:
        for leg in ("double division eager", "float division eager",
                    "sqrtDouble eager", "ltChar eager"):
            self.assertIn("ok w278: " + leg, self.out, "positive leg missing: " + leg)

    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("lane mismatch refused", "zero divisor stays lazy",
                    "raise# stays lazy"):
            self.assertIn("ok w278: " + leg, self.out, "negative leg missing: " + leg)

    def test_triage_loc_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)


if __name__ == "__main__":
    unittest.main()
