#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w290-e08): tight spine helpers, no scratch churn.
Regression: duplicated yieldNow polls in indexEvaluatedSlow, per-resolve
MethodType/Class[]/toMethodDescriptorString churn in resolveHo, Object[n]
staging in bindHoCaptures, eager snap.info.name + instanceof chain in
ApStackValOps. Fix: single periodic poll + resolveCell, cached MethodType
keyed by (name, MethodType), scalar bind, lazy frame name, type switch.
(+): reverseFull 5000, reverse small, unwrap direct/1-hop, HO caps x3,
ApStack multi-frame hits. (-): foreign tail untouched, unevaluated/null
unwrap, index neg/null abort, HO misses, mustBail depth/poll, byte-exact
ApStack faults (header/info-kind/OOB/negative).
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"; BC = ROOT / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
JAVA = r'''package ghcjvm.rts;
import java.util.*;
public final class W290E08Check {
  static int bad;
  static void ok(String n, boolean b) { System.out.println((b ? "ok w290e08: " : "FAIL ") + n); if (!b) bad++; }
  static Fiber nf() { return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false); }
  static String flat(Object xs, Info hs, Object nil) { StringBuilder sb = new StringBuilder();
    while (xs instanceof Con.R2 c && c.info == hs) { sb.append(c.r0).append(','); xs = c.r1; }
    return xs == nil ? sb.toString() : "BAD"; }
  public static final class HoCode extends Code {
    public long b7$jvmDirect(Fiber f, long a, long b, int d) { return a + b; }
    public long b8$jvmDirect(Fiber f, long a, long b, long c, int d) { return a + b + c; }
    @Override public int run(int l, Fiber f2) { return Abi.DONE; }
    @Override public Info info(int l) { return null; } }
  static final class DoneCode extends Code {
    @Override public int run(int l, Fiber f2) { return Abi.DONE; }
    @Override public Info info(int l) { return null; } }
  public static void main(String[] z) {
    Info hsI = Info.constructor(":", 0, new byte[0]), nilI = Info.constructor("[]", 1, new byte[0]);
    Info chI = Info.constructor("C#", 0, new byte[] {Abi.REP_INT}); Object nilV = Con.of0(nilI.tag);
    Object big = nilV; StringBuilder exp = new StringBuilder();
    for (int i = 0; i < 5000; i++) big = new Con.R2(hsI, "e" + i, big);
    for (int i = 0; i < 5000; i++) exp.append("e").append(i).append(',');
    Fiber f = nf();
    ok("revfull-big", ListOps.reverseFullEvaluated(f, big, hsI, nilI, nilV) == 2 && flat(f.r[0], hsI, nilV).equals(exp.toString()));
    Object small = new Con.R2(hsI, "a", new Con.R2(hsI, "b", new Con.R2(hsI, "c", nilV))); f = nf();
    ok("rev-small", ListOps.reverseEvaluated(f, small, hsI, nilI, nilV) == 2 && flat(f.r[0], hsI, nilV).equals("c,b,a,"));
    Object badTail = new Con.R2(hsI, "x", "foreign"); f = nf(); f.r[0] = "sentinel";
    ok("rev-neg", ListOps.reverseFullEvaluated(f, badTail, hsI, nilI, nilV) == 0 && "sentinel".equals(f.r[0]));
    Con.W1 box = new Con.W1(chI, 45L);
    Thunk w1 = Thunk.of0(Info.thunk(new DoneCode(), 0, "w1"));
    if (!w1.tryClaimUnevaluated(nf())) throw new AssertionError("w1claim"); w1.publish(box);
    Thunk unev = Thunk.of0(Info.thunk(new DoneCode(), 0, "u"));
    ok("unwrap", ListOps.unwrapIndirection(box) == box && ListOps.unwrapIndirection(w1) instanceof Con.W1 cw && cw.w0 == 45L
        && ListOps.unwrapIndirection(unev) == null && ListOps.unwrapIndirection(null) == null);
    f = nf();
    boolean idxNeg = ListOps.indexEvaluatedDirect(f, small, -1L) == null && f.jvmDirectAbort
        && f.jvmDirectCooldown == JvmDirectSupport.ABORT_COOLDOWN;
    f = nf();
    ok("index-neg", idxNeg && ListOps.indexEvaluatedDirect(f, null, 0L) == null && f.jvmDirectAbort);
    HoCode code = new HoCode();
    Info fun7 = Info.block(code, 7, Abi.FUNCTION, "ho7", 2, 0, 2, 0);
    Pap p7 = Pap.ofW1(Pap.derivedInfo(fun7), fun7, 40L, new byte[] {Abi.REP_INT}, 1);
    Info fun8 = Info.block(code, 8, Abi.FUNCTION, "ho8", 3, 0, 3, 0);
    Pap p8 = Pap.ofW2(Pap.derivedInfo(fun8), fun8, 30L, 10L, new byte[] {Abi.REP_INT, Abi.REP_INT}, 1);
    boolean ho = true;
    for (int i = 0; i < 3; i++) { Object t7 = JvmDirectSupport.resolveHo(p7, 1, 0, true);
      Object t8 = JvmDirectSupport.resolveHo(p8, 1, 0, true);
      ho &= t7 != null && JvmDirectSupport.hoCallW(t7, nf(), 2L, 8) == 42L
          && t8 != null && JvmDirectSupport.hoCallW(t8, nf(), 2L, 8) == 42L; }
    ok("ho-caps-x3", ho);
    ok("ho-neg", JvmDirectSupport.resolveHo("str", 1, 0, true) == null && JvmDirectSupport.resolveHo(p7, 1, 1, true) == null);
    f = nf(); long fuel0 = f.fuel;
    ok("mustbail", JvmDirectSupport.mustBail(f, 0) && f.fuel == fuel0 && JvmDirectSupport.shouldEnter(f));
    f.pollFlags = 1;
    ok("mustbail-neg", JvmDirectSupport.mustBail(f, 5) && !JvmDirectSupport.shouldEnter(f));
    Con.W1 vT = new Con.W1(chI, 1L), vB = new Con.W1(chI, 2L);
    Info frT = Info.constructor("frT", 0, new byte[0]), frB = Info.constructor("frB", 0, new byte[0]);
    ApStack ap = new ApStack(List.of(
        new ApStack.FrameSnap(frB, new long[] {9}, new Object[] {vB}),
        new ApStack.FrameSnap(frT, new long[] {7, 8}, new Object[] {vT, chI})));
    f = nf();
    ok("ap-multi-hit", ApStackValOps.get(f, ap, 3) == Abi.RETURN && f.w[0] == 1 && f.r[0] == vT
        && ApStackValOps.get(f, ap, 7) == Abi.RETURN && f.w[0] == 1 && f.r[0] == vB
        && ApStackValOps.get(f, "echo", 9) == Abi.RETURN && f.w[0] == 0 && "echo".equals(f.r[0]));
    String[] want = {
      "REFUSED: getApStackVal# header slot offset 0 in frame frT (Info metadata never leaks as a value)",
      "REFUSED: getApStackVal# Info ref slot offset 4 in frame frT (constructor metadata never leaks as a value)",
      "REFUSED: getApStackVal# offset 8 out of bounds (capture extent 8 slots)",
      "REFUSED: getApStackVal# offset -1 is negative (flat index space starts at 0)"};
    boolean faults = true; long[] offs = {0, 4, 8, -1};
    for (int i = 0; i < offs.length; i++) { Fiber ff = nf(); faults &= ApStackValOps.get(ff, ap, offs[i]) == Abi.FAULT && want[i].equals(ff.faultMessage()); }
    ok("ap-faults-byteexact", faults);
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1);
  }
}
'''
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS / "ghcjvm/rts/ListOps.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290e08-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W290E08Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS] + ([BC] if BC.is_file() else []))
        cls.out = subprocess.run([shutil.which("java") or "java", "-cp", str(cls.cp) + os.pathsep + str(RTS), "ghcjvm.rts.W290E08Check"],
                                 capture_output=True, text=True, timeout=300, cwd=str(ROOT))
    def test_regression(self) -> None:
        jd = (ROOT / "jvm/rts/src/ghcjvm/rts/JvmDirectSupport.java").read_text()
        lo = (ROOT / "jvm/rts/src/ghcjvm/rts/ListOps.java").read_text()
        ap = (ROOT / "jvm/rts/src/ghcjvm/rts/ApStackValOps.java").read_text()
        seg = lo[lo.index("indexEvaluatedSlow"):]
        seg = seg[: seg.index("NO_PROGRESS")]
        self.assertLessEqual(seg.count("yieldNow(f)"), 1)
        self.assertIn("resolveCell", lo); self.assertIn("HO_METHOD_TYPES", jd)
        self.assertNotIn("toMethodDescriptorString", jd); self.assertNotIn("new Object[n]", jd)
        self.assertNotIn("String frame = snap.info.name", ap)
        self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr); self.assertIn("ok w290e08: revfull-big", self.out.stdout)
    def test_positive(self) -> None:
        for leg in ("rev-small", "unwrap", "ho-caps-x3", "mustbail", "ap-multi-hit"): self.assertIn("ok w290e08: " + leg, self.out.stdout, leg)
    def test_negative_and_loc(self) -> None:
        for leg in ("rev-neg", "index-neg", "ho-neg", "mustbail-neg", "ap-faults-byteexact"): self.assertIn("ok w290e08: " + leg, self.out.stdout, leg)
        self.assertIn("ALL OK", self.out.stdout); self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
