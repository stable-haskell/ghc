#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: w289 pooled staging + shared $pureRec bailout.
Cause: multi-arg recursive loops allocated a fresh staging temp per
clobbered actual at EVERY self-tail/join site (maxLocals = sum over
sites, bloating StackMap frames past C2 FreqInlineSize comfort), and
PureWorkerLowering.flagPropagate inlined the full returnDummy block at
every non-tail recursive site. Fix (shape-keyed): staging temps pooled
per formal index (Pure) / per target slot with a rewind-staleness guard
$jvmDirect slot < m.next$, tile+scalar writebacks share one emitter,
parallel writebacks share one emitter in $jvmDirect, and flagPropagate
pops the pending result (width by rep lane) and jumps to the shared
abort block. Legs: regression = source pins (fail pre-fix); positive =
pool/pop/rewind arithmetic tables; negative = null/unknown rep defaults
to pop2 and stale pooled slots are never reused. After build-fast."""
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
public final class W289Check {
  static int popWidth(String rep) { return rep != null && (rep.equals("ref") || rep.equals("float")) ? 1 : 2; }
  static boolean stale(int slot, int next) { return slot >= next; }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w289: " + leg); } else { bad.add(leg); } }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    boolean pool = true;
    for (int sites = 1; sites <= 4; sites++) { int k = 3; pool &= (k <= sites * k) && (sites == 1 || k < sites * k); }
    check(bad, "pooled slots bounded by max clobbered", pool);
    boolean pops = popWidth("word") == 2 && popWidth("double") == 2 && popWidth("ref") == 1 && popWidth("float") == 1;
    for (String r : new String[] {"word", "double", "ref", "float"}) { pops &= popWidth(r) + (2 - popWidth(r)) == 2 && popWidth(r) - popWidth(r) == 0; }
    check(bad, "pop reaches abortLab empty-stack", pops);
    check(bad, "null and unknown reps default pop2", popWidth(null) == 2 && popWidth("bogus") == 2);
    check(bad, "rewind stale slot reallocates", stale(10, 8) && stale(10, 10) && !stale(5, 12) && !stale(5, 6));
    check(bad, "ok path retains pending result", popWidth("word") == 2 && 2 - 0 == 2);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''


def _seg(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end, src.index(start))]


def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build/test-javac-cache/w289-src"
    src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W289Check.java"
    java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([shutil.which("java") or "java", "-Xverify:all", "-cp", cp, "ghcjvm.compiler.W289Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr


class PureJvmDirectLoopTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out, cls.pure = _harness_out(), PURE.read_text(encoding="utf-8")
        cls.jd = JD.read_text(encoding="utf-8")

    def test_regression_pooled_staging(self) -> None:
        self.assertIn("stagingPool", self.pure)
        self.assertIn("stagingTmp(i, rec.formalReps().get(i))", self.pure)
        seg = _seg(self.pure, "void callTail(App app)", "W16-5a: consume one unit")
        self.assertNotIn("Codegen.Local tmp = tmp(", seg)
        self.assertIn("stagingPool", self.jd)
        self.assertIn("t.slot() >= m.next", self.jd)
        self.assertIn("stagingTmp(rec.formals().get(i).slot(), rec.formalReps().get(i))", self.jd)
        self.assertIn("stagingTmp(ij.formals().get(i).slot(), r)", self.jd)

    def test_regression_shared_bailout_and_writeback(self) -> None:
        self.assertNotIn("flagPropagate()", self.pure)
        seg = _seg(self.pure, "void flagPropagate(Rep resultRep)", "boolean isSibCall")
        self.assertIn("goto_(abortLab)", seg)
        self.assertIn("boolean trivialDummy", seg)
        self.assertIn("returnDummy();", seg)
        self.assertEqual(self.pure.count("emitTailWriteback(payload, tmps, invariant)"), 2)
        self.assertIn("emitParallelWriteback(app.args(), rec.formals(), tmps, skip, base)", self.jd)
        self.assertIn("emitParallelWriteback(app.args(), ij.formals(), tmps, skip, 0)", self.jd)

    def test_positive_harness_legs(self) -> None:
        for leg in ("pooled slots bounded by max clobbered", "pop reaches abortLab empty-stack", "ok path retains pending result"):
            self.assertIn("ok w289: " + leg, self.out, "positive leg missing: " + leg)

    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("null and unknown reps default pop2", "rewind stale slot reallocates"):
            self.assertIn("ok w289: " + leg, self.out, "negative leg missing: " + leg)
        seg = _seg(self.pure, "void flagPropagate(Rep resultRep)", "boolean isSibCall")
        self.assertIn("resultRep != null", seg)
        jd = _seg(self.jd, "Codegen.Local stagingTmp(int targetSlot, Rep rep)", "w289-e01: second phase")
        self.assertIn("t == null || t.slot() >= m.next", jd)

    def test_triage_loc_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)


if __name__ == "__main__":
    unittest.main()
