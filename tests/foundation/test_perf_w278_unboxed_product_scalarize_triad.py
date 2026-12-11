#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w278-s2c scalarized product returns.

Phase-2 perf: strict 2-3 field ``DataCon``/``(# ... #)`` workers were
refused by ``$jvmDirect`` (single-lane ``resultRep`` is null for a
multi-lane product), so recursive product loops stayed on the eager
path allocating a boxed carrier per round. Repair (general,
lane-keyed only): admit 2-3 all-word-lane results, return them in the
escape-analysis-scalarized ``UnboxedRet`` carrier, and extract the
lanes at consuming ``multi`` cases / the entry bridge.
Triad: regression = multi-lane verdicts fail pre-fix; positive (+) =
2/3-lane recursive workers and a multi-case consumer admitted, carrier
descriptors; negative (-) = ref/double/4-lane products stay refused.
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
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Prim", "con", n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static LitArg lit(String t, String x) { return new LitArg(new Lit("number", t, x, null, null, null, null, null)); }
  static OpE op(String n, List<Arg> a, Rep... r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, List.of(r), null); }
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("none", "", List.of(), a, body, res, false); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w278: " + leg); } else { bad.add(leg); } }
  static Closure loop(String name, List<Rep> res) {
    List<Arg> targs = new ArrayList<>(); List<List<Rep>> treps = new ArrayList<>();
    for (Rep r : res) { targs.add(v("acc")); treps.add(List.of(r)); }
    String tn = res.size() == 2 ? "(#,#)" : res.size() == 3 ? "(#,,#)" : "(#,,,#)";
    Expr litArm = res.size() == 1 ? new App(id("acc"), List.of()) : new ConE(con(tn), targs, treps);
    Alt lit = new Alt("lit", null, new Lit("number", "int", "0", null, null, null, null, null), List.of(), litArm);
    Alt dflt = new Alt("default", null, null, List.of(), new App(id(name), List.of(v("n"), v("acc"))));
    Expr body = new CaseE(op("==#", List.of(v("n"), lit("int", "0")), Rep.INT), b("s", Rep.INT), new AltType("prim", 0, null, Rep.INT), List.of(lit, dflt));
    return fn(List.of(b("n", Rep.INT), b("acc", Rep.INT)), body, res);
  }
  static Closure caller(String target, List<Rep> res) { return fn(List.of(), new App(id(target), List.of(lit("int", "1"), lit("int", "2"))), res); }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    Closure pair2 = loop("pair2", List.of(Rep.INT, Rep.WORD));
    Closure pair3 = loop("pair3", List.of(Rep.INT, Rep.WORD, Rep.INT));
    Closure badRef = loop("badRef", List.of(Rep.INT, Rep.LIFTED));
    Closure badDbl = loop("badDbl", List.of(Rep.DOUBLE, Rep.INT));
    Closure bad4 = loop("bad4", List.of(Rep.INT, Rep.WORD, Rep.INT, Rep.WORD));
    Closure single = loop("single", List.of(Rep.INT));
    Alt arm = new Alt("data", con("(#,#)"), null, List.of(b("x", Rep.INT), b("y", Rep.WORD)), new App(id("consumer"), List.of(v("n"), v("x"))));
    Expr multi = new CaseE(new App(id("pair2"), List.of(v("n"), v("acc"))), new Binder(id("tup"), List.of(Rep.INT, Rep.WORD), false), new AltType("multi", 2, null, null), List.of(arm));
    Alt cLit = new Alt("lit", null, new Lit("number", "int", "0", null, null, null, null, null), List.of(), new App(id("acc"), List.of()));
    Expr cbody = new CaseE(op("==#", List.of(v("n"), lit("int", "0")), Rep.INT), b("s", Rep.INT), new AltType("prim", 0, null, Rep.INT), List.of(cLit, new Alt("default", null, null, List.of(), multi)));
    Closure consumer = fn(List.of(b("n", Rep.INT), b("acc", Rep.INT)), cbody, List.of(Rep.INT));
    Map<String, Closure> fns = new LinkedHashMap<>();
    fns.put("pair2", pair2); fns.put("pair3", pair3); fns.put("badRef", badRef);
    fns.put("badDbl", badDbl); fns.put("bad4", bad4); fns.put("single", single); fns.put("consumer", consumer);
    fns.put("e2", caller("pair2", List.of(Rep.INT, Rep.WORD))); fns.put("e3", caller("pair3", List.of(Rep.INT, Rep.WORD, Rep.INT)));
    fns.put("es", caller("single", List.of(Rep.INT))); fns.put("ec", caller("consumer", List.of(Rep.INT)));
    var verdicts = JvmDirectWorkerLowering.analyze(fns, fns, k -> k.contains("(#") ? null : List.of(), k -> k.contains("(#"), k -> false, k -> false, Map.of(), Set.of(), Map.of()).verdicts();
    check(bad, "two-lane product worker admitted", verdicts.get("pair2").jvmDirect());
    check(bad, "three-lane product worker admitted", verdicts.get("pair3").jvmDirect());
    check(bad, "multi-case consumer admitted", verdicts.get("consumer").jvmDirect());
    check(bad, "single-lane worker unchanged", verdicts.get("single").jvmDirect());
    check(bad, "ref-lane product refused", !verdicts.get("badRef").jvmDirect());
    check(bad, "double-lane product refused", !verdicts.get("badDbl").jvmDirect());
    check(bad, "four-lane product refused", !verdicts.get("bad4").jvmDirect());
    var mt2 = JvmDirectWorkerLowering.jvmDirectMt(List.of(Rep.INT), Rep.INT, List.of(Rep.INT, Rep.WORD));
    check(bad, "two-lane descriptor returns RetWW", mt2.returnType().descriptorString().contains("RetWW"));
    var mt3 = JvmDirectWorkerLowering.jvmDirectMt(List.of(Rep.INT), Rep.INT, List.of(Rep.INT, Rep.WORD, Rep.INT));
    check(bad, "three-lane descriptor returns RetWWW", mt3.returnType().descriptorString().contains("RetWWW"));
    var mt1 = JvmDirectWorkerLowering.jvmDirectMt(List.of(Rep.INT), Rep.INT);
    check(bad, "single-lane descriptor unchanged", mt1.returnType().descriptorString().equals("J"));
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''


def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w278-s2c-src"
    src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W278Check.java"
    java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    java = shutil.which("java") or "java"
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([java, "-cp", cp, "ghcjvm.compiler.W278Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr


class UnboxedProductScalarize(unittest.TestCase):
    """Regression (+)/(-) legs over the shared w278-s2c harness run."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _harness_out()

    def test_positive_lambda_workers_admitted(self) -> None:
        for leg in ("two-lane product worker admitted", "three-lane product worker admitted",
                    "multi-case consumer admitted", "single-lane worker unchanged"):
            self.assertIn("ok w278: " + leg, self.out, "positive leg missing: " + leg)

    def test_positive_carrier_descriptors(self) -> None:
        for leg in ("two-lane descriptor returns RetWW", "three-lane descriptor returns RetWWW",
                    "single-lane descriptor unchanged"):
            self.assertIn("ok w278: " + leg, self.out, "descriptor leg missing: " + leg)

    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("ref-lane product refused", "double-lane product refused",
                    "four-lane product refused"):
            self.assertIn("ok w278: " + leg, self.out, "negative leg missing: " + leg)

    def test_triage_loc_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)


if __name__ == "__main__":
    unittest.main()
