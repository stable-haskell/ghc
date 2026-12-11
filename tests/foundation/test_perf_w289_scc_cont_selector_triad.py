#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w289-e13): flatten mutual tail jumps + selector loads.
Regression: tick/let mutual tails recursed per wrapper; word selectors rescanned
the binder spine; continuation gates rescanned results up to 3x per site. Fix:
iterative tail-chain peel + packed lanes (Scc), one-pass ResultShape + flattened
tail spine (ImmediateCont), single-scan laneIndicesAt + cached field names
(Selector). (+): packed lanes, mixed projections, shape. (-): multi-lane formal,
void projection, prof tick, negative field index refuse."""
from __future__ import annotations
import os, shutil, subprocess, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "jvm"
CB = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W289E13Probe {
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Binder bd(String k, Rep... r) { return new Binder(id(k), List.of(r), false); }
  static Binder bdE(String k) { return new Binder(id(k), List.of(), false); }
  static Closure fun(List<Binder> a, Expr b) { return new Closure("reentrant", "none", List.of(), a, b, List.of(Rep.LIFTED), false); }
  static App app(String f, Arg... a) { return new App(id(f), List.of(a)); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static List<String> bad = new ArrayList<>();
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad.add(n); }
  static CaseE selCase(Expr scrut, String con, List<Binder> bs, Expr rhs) {
    return new CaseE(scrut, bd("cs", Rep.LIFTED), new AltType("data", bs.size(), id("T"), null),
        List.of(new Alt("data", id(con), null, bs, rhs))); }
  public static void main(String[] z) {
    // SCC: tick/let-wrapped mutual tail edges flatten to one SCC.
    Closure fc = fun(List.of(bd("x", Rep.INT)),
        new TickE("scc", new LetE(false, false, List.of(), app("g", v("x")))));
    Closure gc = fun(List.of(bd("y", Rep.INT)), app("f", v("y")));
    Map<String, Closure> cand = Map.of("f", fc, "g", gc);
    Map<String, Set<String>> edges = SccSupermethodLowering.tailEdges(null, cand);
    ck(edges.get("f").contains("g") && edges.get("g").contains("f") && SccSupermethodLowering.tarjan(edges).equals(List.of(List.of("f", "g"))), "reg-scc-tick-let-mutual-edge");
    // SCC: packed lanes agree with the array shape, no allocation per member.
    Closure mixed = fun(List.of(bd("a", Rep.INT), bd("b", Rep.LIFTED), bd("c", Rep.VOID), bdE("d")),
        app("f", v("a")));
    long packed = SccSupermethodLowering.memberLanesPacked(mixed);
    ck(packed == ((1L << 32) | 1L) && Arrays.equals(SccSupermethodLowering.memberLanes(mixed), new int[] {1, 1}), "pos-scc-packed-lanes");
    // SCC negative: a multi-lane formal refuses (packed -1, array null).
    Closure multi = fun(List.of(bd("a", Rep.INT, Rep.LIFTED)), app("f", v("a")));
    ck(SccSupermethodLowering.memberLanesPacked(multi) == -1L && SccSupermethodLowering.memberLanes(multi) == null, "neg-scc-multi-lane-refused");
    // Continuation: one-pass result shape + charged budget, old verdicts.
    var shape = ImmediateContAndTailLowering.resultShape(
        Arrays.asList(Rep.LIFTED, Rep.INT, Rep.VOID, null));
    ck(shape.refs() == 1 && shape.nonVoid() == 2 && ImmediateContAndTailLowering.continuationBudget(12, Arrays.asList(Rep.LIFTED, Rep.INT, Rep.VOID, null)) == 11, "reg-cont-result-shape");
    // Continuation: flattened tick/let tail spine still sees non-tail calls.
    Expr scrutApp = new CaseE(app("f"), bd("cs", Rep.LIFTED), new AltType("data", 0, id("T"), null),
        List.of(new Alt("default", null, null, List.of(), app("f"))));
    Expr wrapped = new TickE("scc", new LetE(false, false, List.of(), scrutApp));
    Expr tailWrapped = new TickE("scc", new LetE(false, false, List.of(), app("f")));
    ck(ImmediateContAndTailLowering.hasSelfNonTailApp(wrapped, false, Set.of("f")) && !ImmediateContAndTailLowering.hasSelfNonTailApp(tailWrapped, true, Set.of("f")), "reg-cont-tick-let-nontail");
    ck(ImmediateContAndTailLowering.resultShape(null).refs() == 0 && ImmediateContAndTailLowering.resultShape(null).nonVoid() == 0 && ImmediateContAndTailLowering.continuationBudget(8, null) == 8 && !ImmediateContAndTailLowering.hasSelfNonTailApp(null, true, Set.of("f")) && !ImmediateContAndTailLowering.hasSelfNonTailApp(wrapped, false, Set.of()), "neg-cont-null-shape");
    // Selector: single-scan lane indices over a mixed word/ref spine.
    List<Binder> spine = List.of(bd("w0", Rep.INT), bd("r0", Rep.LIFTED), bd("w1", Rep.INT), bd("r1", Rep.LIFTED));
    var lanes = SelectorThunkLowering.laneIndicesAt(spine, 3);
    ck(lanes.refIndex() == 1 && lanes.wordIndex() == 2, "pos-selector-lane-indices");
    ConE conE = new ConE(id("Mk"), List.of(v("w0"), v("r0"), v("w1"), v("r1")),
        List.of(List.of(Rep.INT), List.of(Rep.LIFTED), List.of(Rep.INT), List.of(Rep.LIFTED)));
    var refSpec = SelectorThunkLowering.matchDirectWhnf(conE, selCase(conE, "Mk", spine, app("r1")), Set.of(), Map.of());
    var wordSpec = SelectorThunkLowering.matchDirectWhnf(conE, selCase(conE, "Mk", spine, app("w1")), Set.of(), Map.of());
    ck(refSpec.isPresent() && refSpec.get().fieldRefIndex() == 1 && !refSpec.get().wordProjection()
        && wordSpec.isPresent() && wordSpec.get().fieldWordIndex() == 1 && wordSpec.get().fieldRefIndex() == -1,
        "reg-selector-mixed-lanes");
    // Selector: cached field names, flat for the common lane indices.
    ck(SelectorThunkLowering.fieldName(false, 3) == SelectorThunkLowering.fieldName(false, 3) && "r3".equals(SelectorThunkLowering.fieldName(false, 3)) && "w17".equals(SelectorThunkLowering.fieldName(true, 17)), "pos-selector-field-name-cache");
    // Selector negatives: void projection, prof tick, negative field index, bad pos.
    List<Binder> voidSpine = List.of(bd("a", Rep.LIFTED), bd("b", Rep.VOID));
    ConE conV = new ConE(id("Mk"), List.of(v("a"), v("b")), List.of(List.of(Rep.LIFTED), List.of(Rep.VOID)));
    boolean negField = false;
    try { SelectorThunkLowering.fieldName(false, -1); } catch (IllegalArgumentException e) { negField = true; }
    ck(SelectorThunkLowering.matchDirectWhnf(conV, selCase(conV, "Mk", voidSpine, app("b")), Set.of(), Map.of()).isEmpty() && SelectorThunkLowering.matchDirectWhnf(conE, selCase(conE, "Mk", spine, new TickE("prof", app("r1"))), Set.of(), Map.of()).isEmpty() && SelectorThunkLowering.laneIndicesAt(spine, 9).refIndex() == -1 && SelectorThunkLowering.laneIndicesAt(spine, 9).wordIndex() == -1 && negField, "neg-selector-void-prof-field");
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
    System.out.println("w289-e13-probe ok");
  }
}
'''
def _run() -> str:
    if not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w289-e13-src"
    src.mkdir(parents=True, exist_ok=True)
    f = src / "W289E13Probe.java"
    f.write_text(PROBE, encoding="utf-8")
    cp = [str(BUILD / "compiler"), str(BUILD / "rts"), str(BUILD / "validator")]
    names = ("SccSupermethodLowering.java", "ImmediateContAndTailLowering.java", "SelectorThunkLowering.java")
    classes = cached_javac([f] + [CB / n for n in names], classpath=cp)
    env = {k: v for k, v in os.environ.items()
           if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
    p = subprocess.run([shutil.which("java") or "java", "-cp", os.pathsep.join([str(classes)] + cp), "ghcjvm.compiler.W289E13Probe"], capture_output=True, text=True, timeout=120, cwd=str(ROOT), env=env)
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class SccContSelectorTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive_and_regression(self) -> None:
        for leg in ("reg-scc-tick-let-mutual-edge", "pos-scc-packed-lanes",
                    "reg-cont-result-shape", "reg-cont-tick-let-nontail",
                    "pos-selector-lane-indices", "reg-selector-mixed-lanes",
                    "pos-selector-field-name-cache"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("neg-scc-multi-lane-refused", "neg-cont-null-shape",
                    "neg-selector-void-prof-field"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        p = Path(__file__)
        self.assertLessEqual(len(p.read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([p]), [])
        txt = "".join((CB / n).read_text() for n in
                      ("SccSupermethodLowering.java", "ImmediateContAndTailLowering.java",
                       "SelectorThunkLowering.java"))
        for m in ("flattenTailChain", "memberLanesPacked", "ResultShape",
                  "resultShape", "laneIndicesAt", "fieldName"):
            self.assertIn(m, txt)
if __name__ == "__main__":
    unittest.main()
