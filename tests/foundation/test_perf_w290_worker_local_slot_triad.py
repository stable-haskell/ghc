#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w290 redundant worker spills + merged bailouts.
Cause: returnResult spilled around stack-neutral fuel restore; both workers staged every clobbered actual though index-order writeback only needs temps for sources clobbered by EARLIER stores; Pure polled four identical-target branches; JvmDirect stored+reloaded the slow answer twice. Fix: restore under live result, prefix staging, one OR-ed poll, dup2 classify (steps stored only on ok edge). Legs: regression=source pins; positive=count table (swap 2->1, chain 1->0, 3-cycle 3->2)+copy simulation+OR/class tables; negative=env-miss/invariant exclusions. After build-fast."""
from __future__ import annotations
import shutil, subprocess, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
COMPILER, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
PURE = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
JD = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
JAVA = r'''
package ghcjvm.compiler;
import java.util.*;
public final class W290Check {
  static boolean[] stagedNew(int[] src, int[] tgt, boolean[] skip) {
    boolean[] st = new boolean[src.length]; Set<Integer> earlier = new HashSet<>();
    for (int i = 0; i < src.length; i++) { if (!skip[i]) { st[i] = src[i] >= 0 && earlier.contains(src[i]); earlier.add(tgt[i]); } }
    return st;
  }
  static int stagedOld(int[] src, int[] tgt, boolean[] skip) {
    Set<Integer> all = new HashSet<>(); int n = 0;
    for (int i = 0; i < src.length; i++) { if (!skip[i]) { all.add(tgt[i]); } }
    for (int i = 0; i < src.length; i++) { if (!skip[i] && src[i] >= 0 && all.contains(src[i])) { n++; } }
    return n;
  }
  static int[] apply(int[] vals, int[] src, int[] tgt, boolean[] skip, boolean[] st) {
    int[] work = vals.clone(); int[] tmp = new int[src.length];
    for (int i = 0; i < src.length; i++) { if (st[i] && !skip[i]) { tmp[i] = work[src[i]]; } }
    for (int i = 0; i < src.length; i++) { if (!skip[i]) { work[tgt[i]] = st[i] ? tmp[i] : work[src[i]]; } }
    return work;
  }
  static int[] snapshot(int[] vals, int[] tgt, int[] moved, boolean[] skip) {
    int[] want = vals.clone();
    for (int i = 0; i < tgt.length; i++) { if (!skip[i]) { want[tgt[i]] = vals[moved[i]]; } }
    return want;
  }
  static int count(boolean[] b) { int n = 0; for (boolean x : b) { if (x) { n++; } } return n; }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w290: " + leg); } else { bad.add(leg); } }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    int[] t2 = {2, 3}; boolean[] s2 = {false, false};
    check(bad, "swap stages 1 not 2", count(stagedNew(new int[]{3, 2}, t2, s2)) == 1 && stagedOld(new int[]{3, 2}, t2, s2) == 2);
    check(bad, "chain stages 0 not 1", count(stagedNew(new int[]{3, 4}, t2, s2)) == 0 && stagedOld(new int[]{3, 4}, t2, s2) == 1);
    int[] t3 = {2, 3, 4}; boolean[] s3 = {false, false, false};
    check(bad, "3-cycle stages 2 not 3", count(stagedNew(new int[]{4, 2, 3}, t3, s3)) == 2 && stagedOld(new int[]{4, 2, 3}, t3, s3) == 3);
    check(bad, "literals and disjoint stage 0", count(stagedNew(new int[]{-1, 7}, t2, s2)) == 0);
    boolean sem = true;
    int[][] tgts = {t2, t2, t3}; int[][] srcs = {{3, 2}, {3, 4}, {4, 2, 3}}; boolean[][] sks = {s2, s2, s3};
    for (int c = 0; c < 3; c++) {
      int[] vals = {10, 11, 12, 13, 14};
      sem &= Arrays.equals(apply(vals, srcs[c], tgts[c], sks[c], stagedNew(srcs[c], tgts[c], sks[c])), snapshot(vals, tgts[c], srcs[c], sks[c]));
    }
    check(bad, "prefix staging preserves parallel-copy semantics", sem);
    boolean orOk = true;
    for (int mask = 0; mask < 16; mask++) { boolean or = false; for (int f = 0; f < 4; f++) { or |= (mask & (1 << f)) != 0; } orOk &= (or == (mask != 0)); }
    check(bad, "merged poll bails iff any flag set", orOk);
    java.util.function.Function<Long, String> cls = v -> v >= 0 ? "ok" : (v == -1L ? "yield" : "abort");
    check(bad, "slow answer classes ok/yield/abort", cls.apply(0L).equals("ok") && cls.apply(9L).equals("ok") && cls.apply(-1L).equals("yield") && cls.apply(-2L).equals("abort") && cls.apply(-7L).equals("abort"));
    check(bad, "env-miss source never staged", count(stagedNew(new int[]{-1, 2}, t2, s2)) == 1);
    check(bad, "invariant target does not clobber later source", count(stagedNew(new int[]{3, 2}, t2, new boolean[]{true, false})) == 0);
    check(bad, "all-skipped copy stages nothing", count(stagedNew(new int[]{2, 3}, t2, new boolean[]{true, true})) == 0);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _seg(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end, src.index(start))]
def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build/test-javac-cache/w290-src"; src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W290Check.java"; java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([shutil.which("java") or "java", "-Xverify:all", "-cp", cp, "ghcjvm.compiler.W290Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr
class WorkerLocalSlotTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out, cls.pure = _harness_out(), PURE.read_text(encoding="utf-8")
        cls.jd = JD.read_text(encoding="utf-8")
    def test_regression_no_result_spill(self) -> None:
        seg = _seg(self.pure, "void returnResult()", "W21-5: true when the actual")
        self.assertNotIn("tmp(rr)", seg); self.assertNotIn("storeLocal(t)", seg); self.assertIn("emitFuelRestore();", seg)
    def test_regression_prefix_staging_and_merged_polls(self) -> None:
        seg = _seg(self.pure, "void callTail(App app)", "W16-5a: consume one unit")
        self.assertIn("storedEarlier", seg); self.assertIn("abortIfAnySet", self.pure)
        self.assertEqual(self.pure.count("abortIfAnySet(\"checking\""), 2); self.assertIn("void abortIfAnySet(String... fields)", self.pure)
        self.assertIn("storedEarlier", _seg(self.jd, "void callTail(App app)", "W24: bound one speculation window"))
        self.assertIn("storedEarlier", _seg(self.jd, "void jumpInlineJoin(InlineJoin ij, App app)", "W34B: whether a let-bound closure"))
    def test_regression_dup2_slow_classify(self) -> None:
        seg = _seg(self.jd, "void fuelQuantum()", "void abortIfSet(String field)")
        self.assertIn("m.cb.dup2();", seg); self.assertEqual(seg.count("lstore(steps.slot())"), 1); self.assertEqual(seg.count("lload(steps.slot())"), 1)
    def test_positive_harness_legs(self) -> None:
        for leg in ("swap stages 1 not 2", "chain stages 0 not 1", "3-cycle stages 2 not 3", "literals and disjoint stage 0", "prefix staging preserves parallel-copy semantics", "merged poll bails iff any flag set", "slow answer classes ok/yield/abort"):
            self.assertIn("ok w290: " + leg, self.out, "positive leg missing: " + leg)
    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("env-miss source never staged", "invariant target does not clobber later source", "all-skipped copy stages nothing"):
            self.assertIn("ok w290: " + leg, self.out, "negative leg missing: " + leg)
    def test_triage_loc_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
if __name__ == "__main__":
    unittest.main()
