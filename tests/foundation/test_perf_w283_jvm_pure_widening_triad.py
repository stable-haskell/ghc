#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w283-s4a $pure/$jvmDirect eligibility widening.

Phase-2 perf: unboxed scalar helpers with 7-8 formals kept the eager
path in ``$jvmDirect`` (cap 6, counting erased state formals), and
``Addr#``-lane pure leaves got no ``$pure`` worker (ADDR was not a
``$pure`` ref lane) even though the emitter/descriptors already carry
ADDR on the one-slot Object lane. Repair (general, lane/arity keyed):
``$jvmDirect`` admits <=8 non-void formals (the $pure cap; void state
formals erased), ``$pure`` admits ADDR formals/results as ref lanes.
Budgets held: one worker per closure (METHODS_SAFE/POOL_SAFE census in
Codegen unchanged per closure), depth/quantum bounds untouched
(INV-STACK-004), addrToWord#/wordToAddr# stay refused, carriers stay
ADDR-free. Triad: regression = 8-formal/ADDR helpers refused pre-fix;
(+) = 8-formal wrappers (incl. void-erased), ADDR leaf/scalar, strict
ConE projection leaf; (-) = 9 formals, BOXED lane, ptr-word primop,
lazy-scrutinee projection, depth-9 chain. Run after
``make compiler-build-fast``. """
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
public final class W283Check {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static LitArg lit(String x) { return new LitArg(new Lit("number", "int", x, null, null, null, null, null)); }
  static OpE op(String n, List<Arg> a, Rep r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, List.of(r), null); }
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("none", "", List.of(), a, body, res, false); }
  static App app(String f, Arg... a) { return new App(id(f), List.of(a)); }
  static App app0(String f) { return new App(id(f), List.of()); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w283: " + leg); } else { bad.add(leg); } }
  static List<Binder> binders(int n) { List<Binder> out = new ArrayList<>(); for (int i = 1; i <= n; i++) out.add(b("x" + i, Rep.INT)); return out; }
  static Arg[] args(int n) { Arg[] out = new Arg[n]; for (int i = 1; i <= n; i++) out[i - 1] = v("x" + i); return out; }
  static List<Binder> binders8v() { List<Binder> out = binders(8); out.add(b("st", Rep.VOID)); return out; }
  static Arg[] args8v() { Arg[] out = new Arg[9]; System.arraycopy(args(8), 0, out, 0, 8); out[8] = v("st"); return out; }
  static Closure leafN(int n) { return fn(binders(n), op("+#", List.<Arg>of(v("x1"), lit("1")), Rep.INT), List.of(Rep.INT)); }
  static Closure wrapN(int n, String t) { return fn(binders(n), app(t, args(n)), List.of(Rep.INT)); }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    Map<String, Closure> fns = new LinkedHashMap<>();
    fns.put(id("leaf8").key(), leafN(8));
    fns.put(id("wrap8").key(), wrapN(8, "leaf8"));
    fns.put(id("main8").key(), fn(List.of(), app("wrap8", lit("1"), lit("2"), lit("3"), lit("4"), lit("5"), lit("6"), lit("7"), lit("8")), List.of(Rep.INT)));
    fns.put(id("leaf9").key(), leafN(9));
    fns.put(id("wrap9").key(), wrapN(9, "leaf9"));
    fns.put(id("leaf8v").key(), fn(binders8v(), op("+#", List.<Arg>of(v("x1"), lit("1")), Rep.INT), List.of(Rep.INT)));
    fns.put(id("wrap8v").key(), fn(binders8v(), app("leaf8v", args8v()), List.of(Rep.INT)));
    fns.put(id("addrId").key(), fn(List.of(b("a", Rep.ADDR)), app0("a"), List.of(Rep.ADDR)));
    fns.put(id("addrScalar").key(), fn(List.of(b("a", Rep.ADDR), b("x", Rep.INT)), op("+#", List.<Arg>of(v("x"), lit("1")), Rep.INT), List.of(Rep.INT)));
    fns.put(id("addrPtrWord").key(), fn(List.of(b("a", Rep.ADDR)), op("addrToWord#", List.<Arg>of(v("a")), Rep.WORD), List.of(Rep.WORD)));
    fns.put(id("boxedId").key(), fn(List.of(b("x", Rep.BOXED)), app0("x"), List.of(Rep.BOXED)));
    Expr conScrut = new ConE(id("MkPair"), List.<Arg>of(v("x1"), lit("2")), List.of(List.of(Rep.INT), List.of(Rep.INT)));
    Expr projBody = new CaseE(conScrut, b("s", Rep.LIFTED), new AltType("alg", 2, null, null),
        List.of(new Alt("data", id("MkPair"), null, List.of(b("pa", Rep.INT), b("pb", Rep.INT)), app0("pa"))));
    fns.put(id("projStrict").key(), fn(binders(1), projBody, List.of(Rep.INT)));
    Expr lazyBody = new CaseE(app0("p"), b("s", Rep.LIFTED), new AltType("alg", 2, null, null),
        List.of(new Alt("data", id("MkPair"), null, List.of(b("pa", Rep.INT), b("pb", Rep.INT)), app0("pa"))));
    fns.put(id("projLazy").key(), fn(List.of(b("p", Rep.LIFTED)), lazyBody, List.of(Rep.INT)));
    String prev = "leaf8";
    for (int i = 1; i <= 10; i++) { fns.put(id("c" + i).key(), wrapN(8, prev)); prev = "c" + i; }
    var pv = PureWorkerLowering.analyze(fns, fns, k -> List.of(Rep.INT, Rep.INT), k -> false);
    check(bad, "pure addr-identity leaf admitted", pv.get(id("addrId").key()).leaf() && pv.get(id("addrId").key()).pureSig());
    check(bad, "pure addr-scalar leaf admitted", pv.get(id("addrScalar").key()).leaf() && pv.get(id("addrScalar").key()).pureSig());
    check(bad, "pure strict projection leaf admitted", pv.get(id("projStrict").key()).leaf() && pv.get(id("projStrict").key()).pureSig());
    check(bad, "pure 8-formal wrapper admitted", pv.get(id("wrap8").key()).pureRec());
    check(bad, "pure depth8 8-formal chain admitted", pv.get(id("c8").key()).pureRec());
    check(bad, "pure addrToWord leaf refused", !pv.get(id("addrPtrWord").key()).leaf());
    check(bad, "pure boxed lane refused", !pv.get(id("boxedId").key()).pureSig());
    check(bad, "pure 9-formal leaf refused", !pv.get(id("leaf9").key()).pureSig());
    check(bad, "pure lazy projection refused", !pv.get(id("projLazy").key()).leaf());
    check(bad, "pure depth9 chain refused", !pv.get(id("c9").key()).pureRec());
    Map<String, Closure> dfns = new LinkedHashMap<>();
    for (String k : List.of("leaf8", "wrap8", "main8", "leaf9", "wrap9", "leaf8v", "wrap8v", "c1", "c2", "c3", "c4", "c5", "c6", "c7", "c8", "c9", "c10")) dfns.put(id(k).key(), fns.get(id(k).key()));
    var dv = JvmDirectWorkerLowering.analyze(dfns, dfns, k -> List.of(Rep.INT, Rep.INT), k -> false, k -> false, k -> false, new HashMap<>(pv), new HashSet<>(dfns.keySet()), Map.of()).verdicts();
    check(bad, "jvmDirect 8-formal wrapper admitted", dv.get(id("wrap8").key()).jvmDirect());
    check(bad, "jvmDirect 8-formal void-erased sig admitted", JvmDirectWorkerLowering.jvmDirectSig(fns.get(id("wrap8v").key())));
    check(bad, "jvmDirect depth8 8-formal chain admitted", dv.get(id("c8").key()).jvmDirect());
    check(bad, "jvmDirect 9-formal wrapper refused", !dv.get(id("wrap9").key()).jvmDirect());
    check(bad, "jvmDirect depth9 chain refused", !dv.get(id("c9").key()).jvmDirect());
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w283-s4a-src"
    src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W283Check.java"
    java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    java = shutil.which("java") or "java"
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([java, "-cp", cp, "ghcjvm.compiler.W283Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr
class JvmPureWidening(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _harness_out()
    def test_positive_pure_widened(self) -> None:
        for leg in ("pure addr-identity leaf admitted", "pure addr-scalar leaf admitted",
                    "pure strict projection leaf admitted", "pure 8-formal wrapper admitted",
                    "pure depth8 8-formal chain admitted"):
            self.assertIn("ok w283: " + leg, self.out, "positive leg missing: " + leg)
    def test_positive_jvmdirect_widened(self) -> None:
        for leg in ("jvmDirect 8-formal wrapper admitted",
                    "jvmDirect 8-formal void-erased sig admitted",
                    "jvmDirect depth8 8-formal chain admitted"):
            self.assertIn("ok w283: " + leg, self.out, "positive leg missing: " + leg)
    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("pure addrToWord leaf refused", "pure boxed lane refused",
                    "pure 9-formal leaf refused", "pure lazy projection refused",
                    "pure depth9 chain refused", "jvmDirect 9-formal wrapper refused",
                    "jvmDirect depth9 chain refused"):
            self.assertIn("ok w283: " + leg, self.out, "negative leg missing: " + leg)
    def test_triage_loc_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
if __name__ == "__main__":
    unittest.main()
