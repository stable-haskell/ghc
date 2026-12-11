#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w280-s2b strict multi-field scalarization.

Phase-2 perf: strict multi-field numeric helpers returning ``(#,#)``
stayed lazy / allocated across nested calls: ``OptimisticEval`` refused
multi results (single-rep ``matchFormals``, no ``multi`` proof),
``$jvmDirect`` refused acyclic multi leaves/wrappers (no seed), and
``Codegen`` had no eager ``multi`` emission. Repair: Tier-2 inlines 2-3
word-lane helpers into a scalar-total consuming ``multi`` case, acyclic
strict multi-lane nodes seed ``$jvmDirect``, eager ``multi`` binds fields
into locals with zero ``Con`` allocation. Triad: regression = leaves/
chains/cases refused pre-fix; (+) = leaf/wraps admitted, direct/nested/
let-peel/literal cases eager; (-) = ref/4-lane/unknown/unavailable/
partial-division stay refused/lazy. """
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
public final class W280Check {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Prim", "con", n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static LitArg lit(String t, String x) { return new LitArg(new Lit("number", t, x, null, null, null, null, null)); }
  static OpE op(String n, List<Arg> a, Rep... r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, List.of(r), null); }
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("none", "", List.of(), a, body, res, false); }
  static App app(String f, Arg... a) { return new App(id(f), List.of(a)); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w280: " + leg); } else { bad.add(leg); } }
  static Closure loop(String name, List<Rep> res) {
    List<Arg> ta = new ArrayList<>(); List<List<Rep>> tr = new ArrayList<>();
    for (Rep r : res) { ta.add(v("acc")); tr.add(List.of(r)); }
    Expr litArm = new ConE(con("(#,#)"), ta, tr);
    Alt la = new Alt("lit", null, new Lit("number", "int", "0", null, null, null, null, null), List.of(), litArm);
    Alt df = new Alt("default", null, null, List.of(), new App(id(name), List.of(v("n"), v("acc"))));
    Expr body = new CaseE(op("==#", List.of(v("n"), lit("int", "0")), Rep.INT), b("s", Rep.INT), new AltType("prim", 0, null, Rep.INT), List.of(la, df));
    return fn(List.of(b("n", Rep.INT), b("acc", Rep.INT)), body, res);
  }
  static Closure wrap(String t, List<Rep> res) { return fn(List.of(b("n", Rep.INT), b("acc", Rep.INT)), app(t, v("n"), v("acc")), res); }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    Map<String, Closure> fns = new LinkedHashMap<>();
    fns.put("pair2", loop("pair2", List.of(Rep.INT, Rep.WORD)));
    fns.put("pairLeaf", fn(List.of(b("n", Rep.INT), b("acc", Rep.INT)),
        new ConE(con("(#,#)"), List.<Arg>of(v("n"), v("acc")), List.of(List.of(Rep.INT), List.of(Rep.INT))), List.of(Rep.INT, Rep.WORD)));
    fns.put("mwrap1", wrap("pairLeaf", List.of(Rep.INT, Rep.WORD)));
    fns.put("mwrap2", wrap("mwrap1", List.of(Rep.INT, Rep.WORD)));
    fns.put("badRef", wrap("mwrap2", List.of(Rep.INT, Rep.LIFTED)));
    fns.put("bad4", wrap("pairLeaf", List.of(Rep.INT, Rep.WORD, Rep.INT, Rep.WORD)));
    fns.put("unk", wrap("nope", List.of(Rep.INT, Rep.WORD)));
    fns.put("ecall", fn(List.of(), app("pair2", lit("int", "1"), lit("int", "2")), List.of(Rep.INT, Rep.WORD)));
    var pv = PureWorkerLowering.analyze(fns, fns, k -> List.of(), k -> false);
    var dv = JvmDirectWorkerLowering.analyze(fns, fns, k -> k.contains("(#") ? null : List.of(), k -> k.contains("(#"), k -> false, k -> false, new HashMap<>(pv), new HashSet<>(fns.keySet()), Map.of()).verdicts();
    check(bad, "multi leaf worker admitted", dv.get("pairLeaf").jvmDirect());
    check(bad, "multi wrapper over leaf admitted", dv.get("mwrap1").jvmDirect());
    check(bad, "multi two-deep wrapper admitted", dv.get("mwrap2").jvmDirect());
    check(bad, "cyclic multi worker unchanged", dv.get("pair2").jvmDirect());
    check(bad, "ref-lane multi wrapper refused", !dv.get("badRef").jvmDirect());
    check(bad, "four-lane multi wrapper refused", !dv.get("bad4").jvmDirect());
    check(bad, "unknown-target multi wrapper refused", !dv.get("unk").jvmDirect());
    var mt = JvmDirectWorkerLowering.jvmDirectMt(List.of(Rep.INT), Rep.INT, List.of(Rep.INT, Rep.WORD));
    check(bad, "multi wrapper descriptor RetWW", mt.returnType().descriptorString().contains("RetWW"));
    Ident tup = con("(#,#)");
    Map<String, Constructor> ctors = new HashMap<>();
    ctors.put(tup.key(), new Constructor(tup, id("Tup"), 0, 2, List.of(Rep.INT, Rep.INT), "tuple"));
    Expr pairBody = new ConE(tup, List.<Arg>of(v("a"), lit("int", "1")), List.of(List.of(Rep.INT), List.of(Rep.INT)));
    Map<String, Closure> callees = new HashMap<>();
    callees.put(id("h2").key(), fn(List.of(b("a", Rep.INT)), pairBody, List.of(Rep.INT, Rep.INT)));
    callees.put(id("h1").key(), fn(List.of(b("a", Rep.INT)), app("h2", v("a")), List.of(Rep.INT, Rep.INT)));
    callees.put(id("hbad").key(), fn(List.of(b("a", Rep.INT)), new ConE(tup, List.<Arg>of(v("a"), v("z")), List.of(List.of(Rep.INT), List.of(Rep.INT))), List.of(Rep.INT, Rep.INT)));
    callees.put(id("href").key(), fn(List.of(b("a", Rep.INT)), pairBody, List.of(Rep.INT, Rep.LIFTED)));
    callees.put(id("h4").key(), fn(List.of(b("a", Rep.INT)), pairBody, List.of(Rep.INT, Rep.INT, Rep.INT, Rep.INT)));
    Expr divScrut = op("quotInt#", List.<Arg>of(v("a"), lit("int", "0")), Rep.INT);
    Expr divBody = new CaseE(divScrut, b("s", Rep.INT), new AltType("prim", 0, null, Rep.INT), List.of(new Alt("default", null, null, List.of(), pairBody)));
    callees.put(id("hdiv").key(), fn(List.of(b("a", Rep.INT)), divBody, List.of(Rep.INT, Rep.INT)));
    var ctx = new OptimisticEval.Ctx("self", Set.of("x", "r"), Set.of("r"),
        Map.of("x", false, "r", true), k -> null, ctors, k -> callees.get(k), Set.of(), "site");
    Alt marm = new Alt("data", tup, null, List.of(b("p", Rep.INT), b("q", Rep.INT)), app("r"));
    check(bad, "opt nested multi helper eager", OptimisticEval.classify(mc2("h1", marm), ctx).eager());
    Expr direct = new CaseE(app("h2", v("x")), new Binder(id("tup"), List.of(Rep.INT, Rep.INT), false), new AltType("multi", 2, null, null), List.of(marm));
    check(bad, "opt direct multi helper eager", OptimisticEval.classify(direct, ctx).eager());
    check(bad, "opt literal tuple multi eager", OptimisticEval.classify(litBody(), ctx).eager());
    Closure thunk = fn(List.of(), app("h1", v("x")), List.of(Rep.LIFTED));
    Expr letBody = new CaseE(app("t"), new Binder(id("tup"), List.of(Rep.INT, Rep.INT), false), new AltType("multi", 2, null, null), List.of(marm));
    Expr letCall = new LetE(false, false, List.of(new Bind(b("t", Rep.LIFTED), thunk)), letBody);
    check(bad, "opt let-peel multi eager", OptimisticEval.classify(letCall, ctx).eager());
    check(bad, "opt unavailable field stays lazy", !OptimisticEval.classify(mc2("hbad", marm), ctx).eager());
    check(bad, "opt ref-lane helper stays lazy", !OptimisticEval.classify(mc2("href", marm), ctx).eager());
    check(bad, "opt four-lane helper stays lazy", !OptimisticEval.classify(mc2("h4", marm), ctx).eager());
    check(bad, "opt partial division field stays lazy", !OptimisticEval.classify(mc2("hdiv", marm), ctx).eager());
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
  static Expr litBody() {
    Ident tup = con("(#,#)");
    Alt marm = new Alt("data", tup, null, List.of(b("p", Rep.INT), b("q", Rep.INT)), app("r"));
    Expr scrut = new ConE(tup, List.<Arg>of(v("x"), lit("int", "1")), List.of(List.of(Rep.INT), List.of(Rep.INT)));
    return new CaseE(scrut, new Binder(id("tup"), List.of(Rep.INT, Rep.INT), false), new AltType("multi", 2, null, null), List.of(marm));
  }
  static Expr mc2(String h, Alt marm) { return new CaseE(app(h, v("x")), new Binder(id("tup"), List.of(Rep.INT, Rep.INT), false), new AltType("multi", 2, null, null), List.of(marm)); }
}
'''
def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w280-s2b-src"
    src.mkdir(parents=True, exist_ok=True)
    jf = src / "W280Check.java"; jf.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([jf], classpath=[COMPILER, RTS])
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([shutil.which("java") or "java", "-cp", cp, "ghcjvm.compiler.W280Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr
class OptimisticTupleScalar(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _harness_out()
    def test_positive_workers_and_eager(self) -> None:
        for leg in ("multi leaf worker admitted", "multi wrapper over leaf admitted",
                    "multi two-deep wrapper admitted", "cyclic multi worker unchanged",
                    "multi wrapper descriptor RetWW", "opt nested multi helper eager",
                    "opt direct multi helper eager", "opt literal tuple multi eager",
                    "opt let-peel multi eager"):
            self.assertIn("ok w280: " + leg, self.out, "positive leg missing: " + leg)
    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("ref-lane multi wrapper refused", "four-lane multi wrapper refused",
                    "unknown-target multi wrapper refused", "opt unavailable field stays lazy",
                    "opt ref-lane helper stays lazy", "opt four-lane helper stays lazy",
                    "opt partial division field stays lazy"):
            self.assertIn("ok w280: " + leg, self.out, "negative leg missing: " + leg)
    def test_triage_loc_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
if __name__ == "__main__": unittest.main()
