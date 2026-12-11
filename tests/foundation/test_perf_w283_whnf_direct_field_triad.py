#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w283-s4b): direct WHNF fields + redundant frame push.
Regression: SelectorThunkLowering.match still matches plain selectors;
immediateReturnEligible pins unchanged. Fix: matchDirectWhnf lowers an
already-WHNF single-constructor field selection directly (ConE scrutinee,
or proven-WHNF var of a singleton-constructor type) with no thunk/case
frame; redundantFramePushEligible omits push/pop when a synchronous
$direct epilogue provably inlines the tiny tail continuation and no
non-tail loop call hides inside it. Positive: ConE ref/word lanes, WHNF-var
ref/word lanes, scc ticks, scalar+single-ref no-push. Negative: unknown
WHNF, multi-constructor WHNF, missing/mismatched descriptor, constructor
mismatch, out-of-range ConE arg, prof tick, shadowed target, no direct
guarantee, non-tail/loop-call/null continuations all fail closed."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W283WhnfCheck {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Types", "con", n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static App app(String k, VarArg... as) { return new App(id(k), List.of(as)); }
  static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static final AltType ALG = new AltType("alg", 0, null, null);
  static final AltType PRIMI = new AltType("prim", 0, null, Rep.INT);
  static final Rep L = Rep.LIFTED;
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w283: " + leg); } else { bad.add(leg); } }
  static Constructor kc(String c, String t, Rep... rs) { return new Constructor(id(c), id(t), 0, rs.length, List.of(rs), null); }
  static Map<String, Constructor> singleP() { return Map.of("P", kc("P", "T1", L, L)); }
  static Map<String, Constructor> multiPQ() { return Map.of("P", kc("P", "T2", L, L), "Q", kc("Q", "T2", L, L)); }
  static Map<String, Constructor> singleW() { return Map.of("W", kc("W", "T3", Rep.INT, L)); }
  static String dw(Expr scrut, String con, List<Binder> bs, Expr rhs, Set<String> whnf, Map<String, Constructor> ctors) {
    try {
      CaseE c = new CaseE(scrut, null, ALG, List.of(new Alt("data", con(con), null, bs, rhs)));
      var o = SelectorThunkLowering.matchDirectWhnf(scrut, c, whnf, ctors);
      return o.isEmpty() ? "empty" : "present:" + o.get().conKey() + ":" + o.get().binderPos() + ":" + o.get().fieldRefIndex() + ":" + o.get().fieldWordIndex() + ":" + o.get().wordProjection() + ":" + o.get().scrutIsConstructor();
    } catch (Throwable t) { return "THROW:" + t.getClass().getSimpleName(); } }
  static ConE cone(String c, String... ks) { List<Arg> as = new ArrayList<>(); for (String k : ks) { as.add(v(k)); } return new ConE(con(c), as, List.of()); }
  static List<Binder> pBind() { return List.of(b("x", L), b("y", L)); }
  static List<Binder> wBind() { return List.of(b("w", Rep.INT), b("r", L)); }
  static CaseE tiny(Expr rhs) { return new CaseE(new LitE(lit("0")), b("s", Rep.INT), PRIMI, List.of(new Alt("default", null, null, List.of(), rhs))); }
  static boolean noPush(CaseE c, boolean tail, List<Rep> res, boolean guar, Set<String> loop) {
    try { return ImmediateContAndTailLowering.redundantFramePushEligible(c, tail, res, guar, loop); } catch (Throwable t) { return false; } }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    check(bad, "p-cone-ref-multi", dw(cone("P", "a", "z"), "P", pBind(), app("y"), null, multiPQ()).equals("present:P:1:1:-1:false:true"));
    check(bad, "p-cone-word", dw(cone("W", "a", "z"), "W", wBind(), app("w"), null, singleW()).equals("present:W:0:-1:0:true:true"));
    check(bad, "p-whnf-ref-single", dw(app("tgt"), "P", pBind(), app("x"), Set.of("tgt"), singleP()).equals("present:P:0:0:-1:false:false"));
    check(bad, "p-whnf-word-single", dw(app("tgt"), "W", wBind(), app("w"), Set.of("tgt"), singleW()).equals("present:W:0:-1:0:true:false"));
    check(bad, "p-whnf-scc-tick", dw(new TickE("scc", app("tgt")), "P", pBind(), new TickE("scc", app("y")), Set.of("tgt"), singleP()).equals("present:P:1:1:-1:false:false"));
    check(bad, "r-cone-mismatch", dw(cone("Q", "a", "z"), "P", pBind(), app("y"), null, multiPQ()).equals("empty"));
    check(bad, "r-cone-oob", dw(cone("P", "a"), "P", pBind(), app("y"), null, multiPQ()).equals("empty"));
    check(bad, "r-whnf-unknown-var", dw(app("tgt"), "P", pBind(), app("x"), Set.of("other"), singleP()).equals("empty") && dw(app("tgt"), "P", pBind(), app("x"), null, singleP()).equals("empty"));
    check(bad, "r-whnf-multi-ctor", dw(app("tgt"), "P", pBind(), app("x"), Set.of("tgt"), multiPQ()).equals("empty"));
    check(bad, "r-whnf-no-desc", dw(app("tgt"), "P", pBind(), app("x"), Set.of("tgt"), null).equals("empty") && dw(app("tgt"), "P", pBind(), app("x"), Set.of("tgt"), Map.of()).equals("empty"));
    check(bad, "r-whnf-desc-lane-mismatch", dw(app("tgt"), "P", List.of(b("x", Rep.INT), b("y", L)), app("y"), Set.of("tgt"), singleP()).equals("empty"));
    check(bad, "r-prof-tick", dw(app("tgt"), "P", pBind(), new TickE("prof", app("x")), Set.of("tgt"), singleP()).equals("empty"));
    check(bad, "r-shadow-target", dw(app("tgt"), "P", List.of(b("tgt", L), b("y", L)), app("y"), Set.of("tgt"), singleP()).equals("empty"));
    boolean nullsOk;
    try { nullsOk = SelectorThunkLowering.matchDirectWhnf(null, null, null, null).isEmpty(); } catch (Throwable t) { nullsOk = false; }
    check(bad, "r-nulls", nullsOk);
    Expr selBody = new CaseE(app("tgt"), null, ALG, List.of(new Alt("data", con("P"), null, pBind(), app("y"))));
    Bind sel = new Bind(b("sel", L), new Closure("updatable", "none", List.of(id("tgt")), List.of(), selBody, null, false));
    check(bad, "regression-match-plain-selector", SelectorThunkLowering.match(sel, multiPQ()).isPresent() && SelectorThunkLowering.matchNested(sel, multiPQ()).isEmpty());
    CaseE t = tiny(app("g"));
    check(bad, "p-noframe-scalar", noPush(t, true, List.of(Rep.INT), true, Set.of("g")));
    check(bad, "p-noframe-single-ref", noPush(t, true, List.of(L), true, Set.of("g")));
    check(bad, "p-noframe-scc-tick", noPush(tiny(new TickE("scc", app("g"))), true, List.of(Rep.INT), true, Set.of("g")));
    check(bad, "r-noframe-no-guarantee", !noPush(t, true, List.of(Rep.INT), false, Set.of("g")));
    check(bad, "r-noframe-non-tail", !noPush(t, false, List.of(Rep.INT), true, Set.of("g")));
    CaseE loopNt = tiny(new CaseE(app("g"), b("q", L), ALG, List.of(new Alt("default", null, null, List.of(), app("h")))));
    check(bad, "r-noframe-loop-non-tail-app", !noPush(loopNt, true, List.of(Rep.INT), true, Set.of("g")));
    check(bad, "r-noframe-nulls", !noPush(null, true, List.of(Rep.INT), true, Set.of()) && !noPush(t, true, null, true, Set.of()) && !noPush(t, true, Arrays.asList((Rep) null), true, Set.of()));
    check(bad, "regression-immediate-pins", ImmediateContAndTailLowering.immediateReturnEligible(t, true, List.of(Rep.INT)) && !ImmediateContAndTailLowering.immediateReturnEligible(t, true, List.of(L)) && ImmediateContAndTailLowering.unknownReturnInlineEligible(t, true, List.of(L)));
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _run() -> str:
    if not (COMPILER / "ghcjvm/compiler/SelectorThunkLowering.class").is_file():
        p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w283s4b-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W283WhnfCheck.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(q) for q in (classes, COMPILER, RTS)), "ghcjvm.compiler.W283WhnfCheck"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class WhnfDirectFieldTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive(self) -> None:
        for leg in ("p-cone-ref-multi", "p-cone-word", "p-whnf-ref-single", "p-whnf-word-single", "p-whnf-scc-tick", "p-noframe-scalar", "p-noframe-single-ref", "p-noframe-scc-tick"):
            self.assertIn("ok w283: " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("r-cone-mismatch", "r-cone-oob", "r-whnf-unknown-var", "r-whnf-multi-ctor", "r-whnf-no-desc", "r-whnf-desc-lane-mismatch", "r-prof-tick", "r-shadow-target", "r-nulls", "r-noframe-no-guarantee", "r-noframe-non-tail", "r-noframe-loop-non-tail-app", "r-noframe-nulls"):
            self.assertIn("ok w283: " + leg, self.out, leg)
    def test_regression_and_loc(self) -> None:
        for leg in ("regression-match-plain-selector", "regression-immediate-pins"):
            self.assertIn("ok w283: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        self.assertIn("matchDirectWhnf", (base / "SelectorThunkLowering.java").read_text())
        self.assertIn("redundantFramePushEligible", (base / "ImmediateContAndTailLowering.java").read_text())
if __name__ == "__main__":
    unittest.main()
