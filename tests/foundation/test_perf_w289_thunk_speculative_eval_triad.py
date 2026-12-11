#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""
INV-QUAL-007 triad (w289-e07): fused scalar publish/enter + settled-Con peek.
Regression: ThunkW1/PrimResult publish re-polled/re-read in updateW1/updatePrim,
scalar enter re-read via super.enter, speculative peek ran the unwrapIfCon chase
(aborting on evaluated ThunkW1), peekAll re-scanned, ThunkUpdate virtual-published
into no-store SingleEntry updatees. Fix (Note [W289 Fused Scalar Publish-Enter and
Settled-Con Peek]): one poll+read per scalar publish/enter, settledConPeek decoded
locally, single-pass peekAll, SingleEntry elision. JMM: one acquire pairs with the
publisher's release store. Positive: enter-claim->update publish, Prim forceLong,
base/W1/Prim peeks, elision. Negative: double/non-scalar/unclaimed publishes,
unevaluated/black-hole aborts, self-update raises, forceLong incomplete.
"""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS = ROOT / ".build" / "jvm" / "rts"
BC = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
JAVA = r'''
package ghcjvm.rts;
import java.util.*;
public final class W289ThunkSpecCheck {
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n) { self = Info.block(this, 0, Abi.FUNCTION, n, 0, 0, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  private static Info thunk(String n) { return Info.thunk(new DoneCode(n), 0, n); }
  private static Thunk claimed(Fiber f, String n) {
    Thunk t = Thunk.of0(thunk(n));
    if (!t.tryClaimUnevaluated(f)) throw new AssertionError("claim " + n); return t; }
  private static void ok(List<String> bad, String n, boolean b) {
    System.out.println((b ? "ok w289: " : "FAIL ") + n); if (!b) bad.add(n); }
  private static boolean ise(Runnable r) {
    try { r.run(); return false; } catch (IllegalStateException e) { return true; } }
  private static boolean aborted(Runnable r) {
    try { r.run(); return false; }
    catch (SpeculationProfiler.SpeculativeAbort e) { return true; } }
  public static void main(String[] a) {
    List<String> bad = new ArrayList<>();
    Info box = Info.constructor("Int", 0, new byte[] {Abi.REP_INT});
    // Positive: W1 enter-claim (snapshot dispatch) -> update frame -> fused publish.
    Fiber f1 = new Fiber(100000L, 100000, false);
    Thunk.ThunkW1 w1 = Thunk.ThunkW1.ofW1(thunk("w1"), box);
    int cst = w1.enter(f1); Con.W1 r45 = new Con.W1(box, 45L); f1.r[0] = r45;
    int ust = ThunkUpdate.frame().code.run(0, f1);
    ok(bad, "p-w1-enter-publish", cst == Abi.CONTINUE && ust == Abi.RETURN && f1.r[0] == r45
        && w1.isW1Evaluated() && w1.readW1IfEvaluated() == 45L
        && w1.payload() instanceof Con.W1 cw && cw.w0 == 45L && w1.stateAcquire() == Thunk.INDIRECTION);
    // Positive: PrimResult fused publish + forceLong fast check.
    Fiber f2 = new Fiber(100000L, 100000, false); Thunk.PrimResult pr2 = Thunk.PrimResult.of(thunk("pr2").withPrimResult(box, Info.BOX_CON_W1));
    if (!pr2.tryClaimUnevaluated(f2)) throw new AssertionError("pr2claim"); pr2.publish(new Con.W1(box, 7L));
    ok(bad, "p-prim-publish-forcelong", pr2.isPrimEvaluated() && pr2.readPrimIfEvaluated() == 7L
        && pr2.forceLong(f2) == 7L && pr2.payload() instanceof Con.W1 cp && cp.w0 == 7L);
    // Positive: speculative settled-Con peeks (base, W1 NEW arm, Prim) + peekAll fusion.
    Thunk tp = claimed(f2, "tp"); Con.W1 r9 = new Con.W1(box, 9L); tp.publish(r9);
    Object[] all3 = {new Con.W1(box, 1L), w1, new Con.W1(box, 2L)}; Object[] peeked = SpeculativeEvalBootstrap.peekAll(all3);
    ok(bad, "p-spec-peek", SpeculativeEvalBootstrap.peekOrAbort(w1) instanceof Con.W1 wp && wp.w0 == 45L
        && SpeculativeEvalBootstrap.peekOrAbort(pr2) instanceof Con.W1 pp && pp.w0 == 7L
        && SpeculativeEvalBootstrap.peekOrAbort(tp) == r9 && SpeculativeEvalBootstrap.peekOrAbort(r9) == r9);
    ok(bad, "p-peekall-fused", peeked != all3 && peeked[0] == all3[0] && peeked[2] == all3[2]
        && peeked[1] instanceof Con.W1 pw && pw.w0 == 45L && all3[1] == w1
        && SpeculativeEvalBootstrap.peekAll(new Object[] {r9})[0] == r9);
    Object[] plain = {r9, r45}; ok(bad, "p-peekall-no-thunk-identity", SpeculativeEvalBootstrap.peekAll(plain) == plain);
    // Positive: SingleEntry update elision (run) + generic update still publishes.
    Fiber f3 = new Fiber(100000L, 100000, false); Thunk.SingleEntry se = new Thunk.SingleEntry(thunk("se"));
    f3.pushRefFrame(se, ThunkUpdate.frame()); f3.r[0] = r9; int sst = ThunkUpdate.frame().code.run(0, f3);
    Thunk tb = claimed(new Fiber(100000L, 100000, false), "tb"); Fiber f4 = new Fiber(100000L, 100000, false);
    f4.pushRefFrame(tb, ThunkUpdate.frame()); f4.r[0] = r45; int bst = ThunkUpdate.frame().code.run(0, f4);
    ok(bad, "p-singleentry-elision", sst == Abi.RETURN && f3.r[0] == r9
        && se.stateAcquire() == Thunk.UNEVALUATED && bst == Abi.RETURN && tb.payload() == r45);
    // Negative: scalar publish refusals fail closed (double word, non-scalar, unclaimed).
    Thunk.ThunkW1 w1u = Thunk.ThunkW1.ofW1(thunk("w1u"), box); Thunk.PrimResult pru = Thunk.PrimResult.of(thunk("pru").withPrimResult(box, Info.BOX_CON_W1));
    ok(bad, "n-scalar-publish-refusals", ise(() -> w1.publish(new Con.W1(box, 46L)))
        && ise(() -> pr2.publish(new Con.W1(box, 8L))) && ise(() -> w1u.updateW1(1L))
        && ise(() -> pru.updatePrim(1L)));
    Fiber f5 = new Fiber(100000L, 100000, false); Thunk.ThunkW1 w1c = Thunk.ThunkW1.ofW1(thunk("w1c"), box);
    if (!w1c.tryClaimUnevaluated(f5)) throw new AssertionError("w1cclaim");
    ok(bad, "n-nonscalar-publish", ise(() -> w1c.publish("nope")) && ise(() -> w1c.publish(null)));
    // Negative: unevaluated / black-hole captures abort speculation; peekAll aborts mid-array.
    Thunk tu = Thunk.of0(thunk("tu")); Thunk tbh = claimed(f5, "tbh"); Thunk.ThunkW1 w1uneval = Thunk.ThunkW1.ofW1(thunk("w1n"), box);
    ok(bad, "n-spec-aborts", aborted(() -> SpeculativeEvalBootstrap.peekOrAbort(tu))
        && aborted(() -> SpeculativeEvalBootstrap.peekOrAbort(tbh))
        && aborted(() -> SpeculativeEvalBootstrap.peekOrAbort(w1uneval))
        && aborted(() -> SpeculativeEvalBootstrap.peekAll(new Object[] {r9, tu}))
        && aborted(() -> SpeculativeEvalBootstrap.peekOrAbort(w1c)));
    // Negative: self-update still raises <<loop>> even for SingleEntry (check precedes elision).
    Fiber f6 = new Fiber(100000L, 100000, false); Thunk.SingleEntry se2 = new Thunk.SingleEntry(thunk("se2")); f6.pushRefFrame(se2, ThunkUpdate.frame()); f6.r[0] = se2;
    ok(bad, "n-self-update-raises", ThunkUpdate.frame().code.run(0, f6) == Abi.RAISE);
    // Negative: forceLong on unevaluated PrimResult claims then fails closed incomplete.
    Fiber f7 = new Fiber(100000L, 100000, false); Thunk.PrimResult pr7 = Thunk.PrimResult.of(thunk("pr7").withPrimResult(box, Info.BOX_CON_W1));
    ok(bad, "n-forcelong-uneval", ise(() -> pr7.forceLong(f7)) && pr7.stateAcquire() == Thunk.BLACKHOLE);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); } System.out.println("w289 all cases passed");
  }
}
'''
def _run() -> str:
    if not (RTS / "ghcjvm/rts/ThunkUpdate.class").is_file():
        p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                           capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w289e07-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W289ThunkSpecCheck.java"; f.write_text(JAVA, encoding="utf-8")
    cp = [RTS] + ([BC] if BC.is_file() else [])
    classes = cached_javac([f], classpath=cp)
    p = subprocess.run([shutil.which("java") or "java", "-cp",
                        ":".join(str(q) for q in (classes, *cp)), "ghcjvm.rts.W289ThunkSpecCheck"],
                       capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class ThunkSpecEvalTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_regression_fused_paths(self) -> None:
        self.assertIn("ok w289: p-w1-enter-publish", self.out)
        self.assertIn("ok w289: p-prim-publish-forcelong", self.out)
        t = (ROOT / "jvm/rts/src/ghcjvm/rts/Thunk.java").read_text()
        self.assertIn("Note [W289 Fused Scalar Publish-Enter and Settled-Con Peek]", t)
        self.assertIn("updateW1From", t); self.assertIn("updatePrimFrom", t)
        self.assertIn("settledConPeek", t)
        tu = (ROOT / "jvm/rts/src/ghcjvm/rts/ThunkUpdate.java").read_text()
        self.assertIn("instanceof Thunk.SingleEntry", tu)
        sb = (ROOT / "jvm/rts/src/ghcjvm/rts/SpeculativeEvalBootstrap.java").read_text()
        self.assertIn("settledConPeek", sb); self.assertNotIn("peekAllSlow", sb)
    def test_positive(self) -> None:
        for leg in ("p-spec-peek", "p-peekall-fused", "p-singleentry-elision"):
            self.assertIn("ok w289: " + leg, self.out, leg)
    def test_negative_and_loc(self) -> None:
        for leg in ("n-scalar-publish-refusals", "n-nonscalar-publish", "n-spec-aborts",
                    "n-self-update-raises", "n-forcelong-uneval"):
            self.assertIn("ok w289: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
