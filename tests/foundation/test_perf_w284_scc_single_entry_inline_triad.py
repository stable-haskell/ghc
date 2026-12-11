#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w284-s4c): single-entry force inlining + SCC inline tier.
Regression: proven-eligible forces allocated SingleEntry + enter dispatch at
any body size; SCC admission knew only the 6000B C2 cliff (8000B huge-method),
never HotSpot's 325B FreqInlineSize, so oversized supermethods were presented
to callers as if inlineable.
Fix: SingleEntryThunkLowering.canInlineForce admits only isEligible bodies
estimated <=260B (80% of 325B, Wave9Region node count x16B + 32B base);
SccSupermethodLowering.withinInlineLimit/Plan.inlineable classify plans
<=260B inlineable while 261..6000B plans stay compile-admitted, not inlineable.
Positive: small scrutinee/seq#/dead forces inline; tiny SCC plan inlineable.
Negative: eligible-but-large force, escaping/multi-use, nulls refuse; SCC
est 261/negative not inlineable. Regression: plain scrutinee stays eligible.
"""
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
public final class W284InlineCheck {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static App app(String k, VarArg... as) { return new App(id(k), List.of(as)); }
  static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static final AltType ALG = new AltType("alg", 0, null, null);
  static final Rep L = Rep.LIFTED;
  static void ck(List<String> bad, String leg, boolean ok) {
    if (ok) { System.out.println("ok w284: " + leg); } else { bad.add(leg); } }
  static Alt defA(Expr e) { return new Alt("default", null, null, List.of(), e); }
  static CaseE caseOf(Expr s) { return new CaseE(s, null, null, List.of(defA(new LitE(lit("1"))))); }
  static Bind xb(Expr thunkBody) {
    return new Bind(b("x", L), new Closure("single-entry", "none", List.of(), List.of(), thunkBody, null, false)); }
  static LetE letOf(Bind xb, Expr body) { return new LetE(false, false, List.of(xb), body); }
  static boolean elig(Bind xb, Expr body) { return SingleEntryThunkLowering.isEligible(letOf(xb, body), xb); }
  static boolean inl(Bind xb, Expr body) { return SingleEntryThunkLowering.canInlineForce(letOf(xb, body), xb); }
  static Expr largeBody(int depth) {
    Expr e = app("k");
    for (int i = 0; i < depth; i++) { e = caseOf(e); }
    return e; }
  static SccSupermethodLowering.Plan plan(long est) {
    var mem = new SccSupermethodLowering.Member(id("f"),
        new Closure(null, null, List.of(), List.of(), null, List.of(), false), 0, 0, 0);
    return new SccSupermethodLowering.Plan("scc$0", List.of(mem), 0, 0, est, 0); }
  public static void main(String[] z) {
    List<String> bad = new ArrayList<>();
    Bind small = xb(app("k"));
    ck(bad, "regression-plain-scrutinee", elig(small, caseOf(app("x"))) && inl(small, caseOf(app("x"))));
    ck(bad, "p-small-force-est", SingleEntryThunkLowering.estimateForceBytes(app("k")) == 48);
    ck(bad, "p-dead-inline", inl(small, new LitE(lit("1"))));
    OpE seq = new OpE(new Op("primop", "seq#", null, null, null, null, null),
        List.<Arg>of(v("x"), v("k")), List.of(L), null);
    ck(bad, "p-seq-force-inline", elig(small, seq) && inl(small, seq));
    Bind big = xb(largeBody(12));
    ck(bad, "r-large-eligible-not-inline", elig(big, caseOf(app("x"))) && !inl(big, caseOf(app("x"))));
    ck(bad, "r-large-est-over", SingleEntryThunkLowering.estimateForceBytes(largeBody(12)) > 260);
    ck(bad, "r-escape-not-inline", !elig(small, app("k", v("x"))) && !inl(small, app("k", v("x"))));
    ck(bad, "r-two-uses-not-inline", !inl(small, new CaseE(app("x"), null, null,
        List.of(defA(caseOf(app("x")))))));
    ck(bad, "r-nulls-fail-closed", !SingleEntryThunkLowering.canInlineForce(null, small)
        && !SingleEntryThunkLowering.canInlineForce(letOf(small, caseOf(app("x"))), null)
        && SingleEntryThunkLowering.estimateForceBytes(null) == 261);
    ck(bad, "p-scc-tiny-inlineable", plan(256).inlineable() && plan(0).inlineable());
    ck(bad, "r-scc-261-not-inlineable", !plan(261).inlineable() && !SccSupermethodLowering.withinInlineLimit(261));
    ck(bad, "r-scc-negative-not-inlineable", !SccSupermethodLowering.withinInlineLimit(-1));
    ck(bad, "regression-scc-compile-tier", SccSupermethodLowering.estimateBytes(2, 4) == 320
        && SccSupermethodLowering.estimateBytes(2, 4) <= SccSupermethodLowering.MAX_EST_BYTES
        && !plan(SccSupermethodLowering.estimateBytes(2, 4)).inlineable());
    ck(bad, "p-scc-budgets-ordered", SccSupermethodLowering.MAX_INLINE_EST_BYTES == 260
        && SccSupermethodLowering.HOTSPOT_FREQ_INLINE_BYTES == 325
        && SccSupermethodLowering.MAX_EST_BYTES < 8000);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _run() -> str:
    srcs = [ROOT / "jvm/compiler/src/ghcjvm/compiler/SccSupermethodLowering.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/SingleEntryThunkLowering.java"]
    cls_file = COMPILER / "ghcjvm/compiler/SingleEntryThunkLowering.class"
    if not cls_file.is_file() or any(cls_file.stat().st_mtime < s.stat().st_mtime for s in srcs):
        p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w284s4c-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W284InlineCheck.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(q) for q in (classes, COMPILER, RTS)), "ghcjvm.compiler.W284InlineCheck"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class W284SccSingleEntryInlineTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive(self) -> None:
        for leg in ("p-small-force-est", "p-dead-inline", "p-seq-force-inline", "p-scc-tiny-inlineable", "p-scc-budgets-ordered"):
            self.assertIn("ok w284: " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("r-large-eligible-not-inline", "r-large-est-over", "r-escape-not-inline", "r-two-uses-not-inline", "r-nulls-fail-closed", "r-scc-261-not-inlineable", "r-scc-negative-not-inlineable"):
            self.assertIn("ok w284: " + leg, self.out, leg)
    def test_regression_and_loc(self) -> None:
        for leg in ("regression-plain-scrutinee", "regression-scc-compile-tier"):
            self.assertIn("ok w284: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        self.assertIn("canInlineForce", (base / "SingleEntryThunkLowering.java").read_text())
        self.assertIn("withinInlineLimit", (base / "SccSupermethodLowering.java").read_text())
if __name__ == "__main__":
    unittest.main()
