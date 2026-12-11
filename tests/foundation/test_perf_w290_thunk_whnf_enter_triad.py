#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""
INV-QUAL-007 triad (w290-e07): fused enter claim + settled-peek chain.
Regression: every enter site paid slotAcquire (poll+read) then claimUnevaluated
paid a second poll+re-read; settledConPeek re-entered unwrapIfCon on a Thunk
first hop (second poll + first-hop re-read); peekAll polled per Thunk capture;
isEvaluatedAcquire round-tripped decodeState. Fix (Note [W290 Fused Enter Claim
and Settled-Peek Chain]): one poll+read per enter, claimUnevaluatedFrom reuses
snapshot+lane (CAS/plain-store linearization unchanged, INV-RTS-004),
settledConPeekLane walks hops 2..4 from its snapshot preserving unwrapIfCon's
PrimResult first-hop stop, peekAll hoists one lane poll, isEvaluatedAcquire
decodes locally. Positive: base/W1/Prim fused claims, multi-hop peek, lane
peekAll, evaluated checks. Negative: self-blackhole loop, unevaluated/blackhole
checks and aborts, PrimResult first-hop stop, double-claim ENTER retry.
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
public final class W290ThunkWhnfCheck {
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
    System.out.println((b ? "ok w290: " : "FAIL ") + n); if (!b) bad.add(n); }
  private static boolean aborted(Runnable r) {
    try { r.run(); return false; }
    catch (SpeculationProfiler.SpeculativeAbort e) { return true; } }
  private static boolean ise(Runnable r) {
    try { r.run(); return false; } catch (IllegalStateException e) { return true; } }
  public static void main(String[] a) {
    List<String> bad = new ArrayList<>();
    Info box = Info.constructor("Int", 0, new byte[] {Abi.REP_INT});
    // Positive (regression): base enter fused claim -> UPDATE publish; evaluated re-enter.
    Fiber f1 = new Fiber(100000L, 100000, false); Thunk tb = Thunk.of0(thunk("tb"));
    int cst = tb.enter(f1); Con.W1 r45 = new Con.W1(box, 45L); f1.r[0] = r45;
    int ust = ThunkUpdate.frame().code.run(0, f1); int rst = tb.enter(f1);
    ok(bad, "p-base-enter-claim", cst == Abi.CONTINUE && ust == Abi.RETURN && rst == Abi.RETURN
        && f1.r[0] == r45 && tb.isEvaluatedAcquire() && tb.payload() == r45
        && tb.stateAcquire() == Thunk.INDIRECTION);
    // Positive: W1 evalW1 + enter fused claims; PrimResult forceLong fused claim.
    Fiber f2 = new Fiber(100000L, 100000, false); Thunk.ThunkW1 w1 = Thunk.ThunkW1.ofW1(thunk("w1"), box);
    int wst = w1.evalW1(f2); w1.updateW1(11L);
    Fiber f3 = new Fiber(100000L, 100000, false); Thunk.PrimResult pr = Thunk.PrimResult.of(thunk("pr").withPrimResult(box, Info.BOX_CON_W1));
    ok(bad, "p-scalar-fused-claims", wst == Abi.CONTINUE && w1.isW1Evaluated() && w1.isEvaluatedAcquire()
        && w1.readW1IfEvaluated() == 11L && ise(() -> pr.forceLong(f3)) && pr.stateAcquire() == Thunk.BLACKHOLE);
    pr.updatePrim(7L);
    ok(bad, "p-prim-forcelong", pr.forceLong(f3) == 7L && pr.isPrimEvaluated() && pr.isEvaluatedAcquire());
    // Positive (regression): settled peek walks a Thunk-valued first hop from its snapshot.
    Fiber f4 = new Fiber(100000L, 100000, false); Thunk hop = claimed(f4, "hop");
    Thunk outer = claimed(f4, "outer"); outer.publish(hop); // unevaluated hop: slow-publish stores it
    Con.W1 r9 = new Con.W1(box, 9L); hop.publish(r9);
    ok(bad, "p-peek-chain", Thunk.settledConPeek(outer) == r9
        && SpeculativeEvalBootstrap.peekOrAbort(outer) == r9 && outer.isEvaluatedAcquire());
    // Positive: peekAll lane-hoisted peek over several thunk captures (one poll).
    Thunk tp = claimed(f4, "tp"); tp.publish(new Con.W1(box, 3L));
    Object[] caps = {r45, w1, r9, tp, pr};
    Object[] peeked = SpeculativeEvalBootstrap.peekAll(caps);
    ok(bad, "p-peekall-lane", peeked != caps && peeked[0] == r45 && peeked[2] == r9
        && peeked[1] instanceof Con.W1 c1 && c1.w0 == 11L && peeked[3] instanceof Con.W1 c3 && c3.w0 == 3L
        && peeked[4] instanceof Con.W1 c7 && c7.w0 == 7L && caps[1] == w1 && caps[3] == tp);
    // Negative: self-enter of own black hole raises <<loop>> (fused claim never bypasses park).
    Fiber f5 = new Fiber(100000L, 100000, false); Thunk self = claimed(f5, "self");
    ok(bad, "n-self-loop", self.enter(f5) == Abi.RAISE && !self.isEvaluatedAcquire()
        && self.stateAcquire() == Thunk.BLACKHOLE);
    // Negative: unevaluated/blackhole evaluated checks false; speculative peeks abort.
    Thunk tu = Thunk.of0(thunk("tu"));
    ok(bad, "n-uneval-checks", !tu.isEvaluatedAcquire() && tu.stateAcquire() == Thunk.UNEVALUATED
        && aborted(() -> SpeculativeEvalBootstrap.peekOrAbort(tu))
        && aborted(() -> SpeculativeEvalBootstrap.peekAll(new Object[] {r9, self})));
    // Negative (regression guard): PrimResult first-hop Thunk payload stops the peek
    // (unwrapIfCon verdict preserved by the fused chain) while a base owner chains.
    Thunk.PrimResult prp = Thunk.PrimResult.of(thunk("prp").withPrimResult(box, Info.BOX_CON_W1));
    prp.plantPublishStateBeforePayload(hop);
    ok(bad, "n-prim-firsthop-stop", Thunk.settledConPeek(prp) == null
        && aborted(() -> SpeculativeEvalBootstrap.peekOrAbort(prp))
        && SpeculativeEvalBootstrap.peekOrAbort(outer) == r9);
    // Negative: second claimant loses the fused CAS claim and retries via ENTER.
    Fiber f6 = new Fiber(100000L, 100000, false);
    Thunk tc = Thunk.of0(thunk("tc")); if (!tc.tryClaimUnevaluated(f5)) throw new AssertionError("tc");
    ok(bad, "n-double-claim", !tc.tryClaimUnevaluated(f6) && tc.claimUnevaluatedFrom(f6, tc.slotPlain(), false) == Abi.ENTER
        && tc.stateAcquire() == Thunk.BLACKHOLE);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); } System.out.println("w290 all cases passed");
  }
}
'''
def _run() -> str:
    if not (RTS / "ghcjvm/rts/ThunkUpdate.class").is_file():
        p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                           capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w290e07-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W290ThunkWhnfCheck.java"; f.write_text(JAVA, encoding="utf-8")
    cp = [RTS] + ([BC] if BC.is_file() else [])
    classes = cached_javac([f], classpath=cp)
    p = subprocess.run([shutil.which("java") or "java", "-cp",
                        ":".join(str(q) for q in (classes, *cp)), "ghcjvm.rts.W290ThunkWhnfCheck"],
                       capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class ThunkWhnfEnterTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_regression_fused_claim_and_chain(self) -> None:
        self.assertIn("ok w290: p-base-enter-claim", self.out)
        self.assertIn("ok w290: p-peek-chain", self.out)
        t = (ROOT / "jvm/rts/src/ghcjvm/rts/Thunk.java").read_text()
        self.assertIn("Note [W290 Fused Enter Claim and Settled-Peek Chain]", t)
        self.assertIn("claimUnevaluatedFrom", t); self.assertIn("settledConPeekLane", t)
        sb = (ROOT / "jvm/rts/src/ghcjvm/rts/SpeculativeEvalBootstrap.java").read_text()
        self.assertIn("peekOrAbortLane", sb)
    def test_positive(self) -> None:
        for leg in ("p-scalar-fused-claims", "p-prim-forcelong", "p-peekall-lane"):
            self.assertIn("ok w290: " + leg, self.out, leg)
    def test_negative_and_loc(self) -> None:
        for leg in ("n-self-loop", "n-uneval-checks", "n-prim-firsthop-stop", "n-double-claim"):
            self.assertIn("ok w290: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
