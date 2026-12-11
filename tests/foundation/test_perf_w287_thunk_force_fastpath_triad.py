#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-e12): single-read evaluated-thunk fastpaths.
Regression: scalar payload() overrides re-read the slot via super.payload()
(second poll+fence), static unwrapWhnf dispatched trimorphically,
unwrapWhnfDeep/unwrapIfCon re-acquired slots just read, ThunkUpdate
polled isEnabledFast twice per update, and canonicalRuntimeGuards
allocated a map+sort for <=2-guard plans. Fix (Note [W287 Single-Read
Evaluated Fastpath]): one slotAcquire/plain read per hop decoded locally
(marker, blackhole, payload), UNTRACKED-identity telemetry skip, identity
isEnabled/mentions/tag hits, and a zero-map small-guard canonicalizer.
JMM: the one acquire still pairs with the publisher's release store.
Positive: settled base/W1/Prim peeks, evaluated checks, guard ordering
and merges, dynamic isEnabled toggles. Negative: unevaluated/blackhole
peeks stay null/false, unsettled PrimResult never boxes, and null /
conflicting / over-budget guard plans fail closed to empty."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
BC = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
JAVA = r'''
package ghcjvm.rts;
import ghcjvm.compiler.Jstg.Ident;
import ghcjvm.compiler.OptimisticEval;
import java.util.*;
public final class W287FastpathCheck {
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n) { self = Info.block(this, 0, Abi.FUNCTION, n, 0, 0, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  private static Thunk claimed(Fiber f, String n) {
    Thunk t = Thunk.of0(Info.thunk(new DoneCode(n), 0, n));
    if (!t.tryClaimUnevaluated(f)) throw new AssertionError("claim " + n); return t; }
  private static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  private static OptimisticEval.RuntimeGuard g(String v, String c) {
    return new OptimisticEval.RuntimeGuard(id(v), c == null ? null : id(c)); }
  private static void ok(List<String> bad, String n, boolean b) {
    System.out.println((b ? "ok w287: " : "FAIL ") + n); if (!b) bad.add(n); }
  public static void main(String[] a) {
    List<String> bad = new ArrayList<>();
    Info fun8 = Info.blockWithFormal(new DoneCode("f8"), 0, Abi.FUNCTION, "f8", 0, 0, 8, 0, 0);
    Info box = Info.constructor("Int", 0, new byte[] {Abi.REP_INT});
    Pap pap = new Pap.W1(fun8, 7L, 4); Fiber f = new Fiber(100000L, 100000, false);
    Thunk tp = claimed(f, "tp"); tp.publish(pap);
    Thunk.ThunkW1 w1 = Thunk.ThunkW1.ofW1(Info.thunk(new DoneCode("w1t"), 0, "w1t"), box);
    if (!w1.tryClaimUnevaluated(f)) throw new AssertionError("w1claim");
    w1.updateW1(42L);
    Info pi = Info.thunk(new DoneCode("prt"), 0, "prt").withPrimResult(box, Info.BOX_CON_W1);
    Thunk.PrimResult pr = Thunk.PrimResult.of(pi);
    if (!pr.tryClaimUnevaluated(f)) throw new AssertionError("prclaim");
    pr.updatePrim(7L);
    Thunk tu = Thunk.of0(Info.thunk(new DoneCode("tu"), 0, "tu")), tbh = claimed(f, "tbh");
    Thunk.ThunkW1 w1u = Thunk.ThunkW1.ofW1(Info.thunk(new DoneCode("w1u"), 0, "w1u"), box);
    Thunk.PrimResult pru = Thunk.PrimResult.of(Info.thunk(new DoneCode("pru"), 0, "pru").withPrimResult(box, Info.BOX_CON_W1));
    // Positive: one-read peeks/decodes on every settled shape.
    ok(bad, "p-base-peek", Thunk.unwrapWhnf(tp) == pap && Thunk.unwrapWhnf(pap) == pap
        && Thunk.unwrapWhnf(null) == null && tp.isEvaluatedAcquire());
    ok(bad, "p-w1-peek", w1.payload() instanceof Con.W1 cw && cw.w0 == 42L
        && Thunk.unwrapWhnf(w1) == w1.payload() && w1.isEvaluatedAcquire());
    ok(bad, "p-prim-peek", pr.payload() instanceof Con.W1 cp && cp.w0 == 7L
        && Thunk.unwrapWhnf(pr) instanceof Con.W1 cq && cq.w0 == 7L && pr.isEvaluatedAcquire()
        && Thunk.unwrapIfCon(pr) instanceof Con.W1 cr && cr.w0 == 7L);
    ok(bad, "p-guard-order", OptimisticEval.canonicalRuntimeGuards(List.of(g("b", null), g("a", null)))
        .equals(List.of(g("a", null), g("b", null)))
        && OptimisticEval.canonicalRuntimeGuards(List.of(g("a", "C"), g("b", null)))
        .equals(List.of(g("b", null), g("a", "C"))));
    ok(bad, "p-guard-merge", OptimisticEval.canonicalRuntimeGuards(List.of(g("x", null), g("x", "C")))
        .equals(List.of(g("x", "C")))
        && OptimisticEval.canonicalRuntimeGuards(List.of(g("x", "C"), g("x", "C"))).size() == 1
        && OptimisticEval.canonicalRuntimeGuards(List.of(g("x", "C"))).size() == 1);
    System.setProperty("ghcjvm.optimisticEval", "false");
    boolean off = !OptimisticEval.isEnabled();
    System.setProperty("ghcjvm.optimisticEval", new String("true"));
    boolean on = OptimisticEval.isEnabled();
    System.clearProperty("ghcjvm.optimisticEval");
    ok(bad, "p-enabled-toggle", off && on && OptimisticEval.isEnabled());
    // Negative: unsettled shapes never peek/box; bad guard plans empty.
    ok(bad, "n-peeks-null", tu.unwrapWhnfOrNull() == null && tbh.unwrapWhnfOrNull() == null
        && Thunk.unwrapWhnf(tu) == null && Thunk.unwrapWhnf(w1u) == null
        && Thunk.unwrapWhnf(pru) == null && !tu.isEvaluatedAcquire() && !tbh.isEvaluatedAcquire()
        && !w1u.isEvaluatedAcquire() && !pru.isEvaluatedAcquire());
    ok(bad, "n-scalar-payload-null", w1u.payload() == null && pru.payload() == null
        && Thunk.unwrapIfCon(pru) == pru && Thunk.unwrapIfCon(tu) == tu);
    ok(bad, "n-guard-nulls", OptimisticEval.canonicalRuntimeGuards(null).isEmpty()
        && OptimisticEval.canonicalRuntimeGuards(Arrays.asList((OptimisticEval.RuntimeGuard) null)).isEmpty()
        && OptimisticEval.canonicalRuntimeGuards(
            List.of(new OptimisticEval.RuntimeGuard(null, null))).isEmpty());
    ok(bad, "n-guard-conflict-over", OptimisticEval.canonicalRuntimeGuards(
            List.of(g("x", "C1"), g("x", "C2"))).isEmpty()
        && OptimisticEval.canonicalRuntimeGuards(
            List.of(g("a", null), g("b", null), g("c", null))).isEmpty());
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
    System.out.println("w287 all cases passed");
  }
}
'''
def _run() -> str:
    if not (RTS / "ghcjvm/rts/ThunkUpdate.class").is_file():
        p = subprocess.run(["make", "rts-build-fast", "compiler-build-fast"], cwd=str(ROOT),
                           capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w287e12-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W287FastpathCheck.java"; f.write_text(JAVA, encoding="utf-8")
    cp = [COMPILER, RTS] + ([BC] if BC.is_file() else [])
    classes = cached_javac([f], classpath=cp)
    p = subprocess.run([shutil.which("java") or "java", "-cp",
                        ":".join(str(q) for q in (classes, *cp)), "ghcjvm.rts.W287FastpathCheck"],
                       capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class ThunkForceFastpathTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_regression_single_read(self) -> None:
        self.assertIn("ok w287: p-w1-peek", self.out); self.assertIn("ok w287: p-prim-peek", self.out)
        t = (ROOT / "jvm/rts/src/ghcjvm/rts/Thunk.java").read_text()
        self.assertIn("Note [W287 Single-Read Evaluated Fastpath]", t)
        self.assertGreaterEqual(t.count("unboxIfIndirect(cur)"), 2)
        self.assertGreaterEqual(t.count("decodeState(s) != INDIRECTION"), 5)
        oe = (ROOT / "jvm/compiler/src/ghcjvm/compiler/OptimisticEval.java").read_text()
        self.assertIn("canonicalSmallGuards", oe); self.assertIn('v == "true"', oe)
        tu = (ROOT / "jvm/rts/src/ghcjvm/rts/ThunkUpdate.java").read_text()
        self.assertNotIn("CausalJfrTelemetry.isEnabledFast()", tu)
        self.assertIn("ForceAttribution.UNTRACKED", tu)
    def test_positive(self) -> None:
        for leg in ("p-base-peek", "p-guard-order", "p-guard-merge", "p-enabled-toggle"):
            self.assertIn("ok w287: " + leg, self.out, leg)
    def test_negative_and_loc(self) -> None:
        for leg in ("n-peeks-null", "n-scalar-payload-null", "n-guard-nulls", "n-guard-conflict-over"):
            self.assertIn("ok w287: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
