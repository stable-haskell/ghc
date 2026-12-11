#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w289-e08): no intermediate allocation in spine builders.
Regression: TmcSlab[] chain staging, Con.W1[256] Arrays.copyOf growth, replBoxes
Object[16] copyOf growth + int[endLast] prefixCps mirror, Object[] caps staging in
bindHoCaptures, .concat-chain fault strings. Fix: direct prev-link walk, exact-size
arrays after count passes, boxed-head rescan, scalar insertArguments, single-expr
faults (byte-identical). (+): slab order/identity, escape incl >260 overflow,
replace multi/suffix-share/zero/long, HO 1+2 caps, ApStack hit/miss. (-): foreign
slab, bad spec/head/ctl, needle mismatch/bad tail, HO refusals, byte-exact faults.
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
public final class W289E08Check {
  static int bad;
  static void ok(String n, boolean b) { System.out.println((b ? "ok w289e08: " : "FAIL ") + n); if (!b) bad++; }
  static Fiber nf() { return new Fiber(Abi.DEFAULT_FUEL, Abi.DEFAULT_STACK_LIMIT, false); }
  static Object cspine(Info hs, Object nil, Info ch, String s) { Object cur = nil;
    for (int i = s.length() - 1; i >= 0; i--) cur = new Con.R2(hs, new Con.W1(ch, s.charAt(i)), cur); return cur; }
  static String flat(Object xs, Info hs, Object nil, boolean chars) { StringBuilder sb = new StringBuilder();
    while (xs instanceof Con.R2 c && c.info == hs) { sb.append(chars ? String.valueOf((char) ((Con.W1) c.r0).w0) : c.r0 + ","); xs = c.r1; }
    return xs == nil ? sb.toString() : "BAD:" + sb; }
  public static final class HoCode extends Code {
    public long b7$jvmDirect(Fiber f, long a, long b, int d) { return a + b; }
    public long b8$jvmDirect(Fiber f, long a, long b, long c, int d) { return a + b + c; }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return null; } }
  public static void main(String[] z) {
    Info hsI = Info.constructor(":", 0, new byte[0]), nilI = Info.constructor("[]", 1, new byte[0]);
    Info chI = Info.constructor("C#", 0, new byte[] {Abi.REP_INT}); Object nilV = Con.of0(nilI.tag);
    Object acc = nilV; for (int i = 0; i < 50; i++) acc = Con.tmcSlabPrepend(hsI, "e" + i, acc);
    StringBuilder exp = new StringBuilder(); for (int i = 0; i < 50; i++) exp.append("e").append(i).append(',');
    Fiber f = nf();
    ok("slab50", ListOps.materializeTmcSlab(f, acc, hsI, nilI, nilV) == 2 && flat(f.r[0], hsI, nilV, false).equals(exp.toString()));
    ok("slab0-1-foreign", ListOps.materializeTmcSlab(nf(), nilV, hsI, nilI, nilV) == 2
        && ListOps.materializeTmcSlab(nf(), Con.tmcSlabPrepend(hsI, "x", nilV), hsI, nilI, nilV) == 2
        && ListOps.materializeTmcSlab(nf(), "foreign", hsI, nilI, nilV) == 0);
    String spec = "v1;min=32;34=5c22;92=5c5c;"; f = nf();
    ok("esc-short", ListOps.charEscapeSinkEvaluated(f, cspine(hsI, nilV, chI, "a\"b\\c"), nilV, spec, hsI, nilI, nilV, chI) == 2
        && flat(f.r[0], hsI, nilV, true).equals("a\\\"b\\\\c"));
    f = nf(); String big = "a".repeat(299) + "\"";
    ok("esc-overflow", ListOps.charEscapeSinkEvaluated(f, cspine(hsI, nilV, chI, big), nilV, spec, hsI, nilI, nilV, chI) == 2
        && flat(f.r[0], hsI, nilV, true).equals("a".repeat(299) + "\\\""));
    ok("esc-neg", ListOps.charEscapeSinkEvaluated(nf(), cspine(hsI, nilV, chI, "ab"), nilV, "v9;min=32;", hsI, nilI, nilV, chI) == 0
        && ListOps.charEscapeSinkEvaluated(nf(), cspine(hsI, nilV, chI, "\n"), nilV, spec, hsI, nilI, nilV, chI) == 0
        && ListOps.charEscapeSinkEvaluated(nf(), new Con.R2(hsI, "notchar", nilV), nilV, spec, hsI, nilI, nilV, chI) == 0);
    Object ds = cspine(hsI, nilV, chI, "abxyabxycd"); f = nf();
    boolean rok = ListOps.replacePrefixEvaluated(f, 2, cspine(hsI, nilV, chI, "xy"), cspine(hsI, nilV, chI, "ZZ"), ds, hsI, nilI, nilV, chI) == 2
        && flat(f.r[0], hsI, nilV, true).equals("abZZabZZcd");
    Object rc = f.r[0], dc = ds;
    for (int i = 0; i < 8; i++) { rc = ((Con.R2) rc).r1; dc = ((Con.R2) dc).r1; }
    ok("repl-multi-suffix", rok && rc == dc);
    f = nf(); Object dz = cspine(hsI, nilV, chI, "hello");
    ok("repl-zero", ListOps.replacePrefixEvaluated(f, 2, cspine(hsI, nilV, chI, "xy"), cspine(hsI, nilV, chI, "ZZ"), dz, hsI, nilI, nilV, chI) == 2 && f.r[0] == dz);
    f = nf();
    ok("repl-long", ListOps.replacePrefixEvaluated(f, 1, cspine(hsI, nilV, chI, "x"), cspine(hsI, nilV, chI, "Z".repeat(40)), cspine(hsI, nilV, chI, "axb"), hsI, nilI, nilV, chI) == 2
        && flat(f.r[0], hsI, nilV, true).equals("a" + "Z".repeat(40) + "b"));
    Object badDs = new Con.R2(hsI, new Con.W1(chI, 'a'), new Con.R2(hsI, new Con.W1(chI, 'b'), "no-tail"));
    ok("repl-neg", ListOps.replacePrefixEvaluated(nf(), 3, cspine(hsI, nilV, chI, "xy"), cspine(hsI, nilV, chI, "ZZ"), ds, hsI, nilI, nilV, chI) == 0
        && ListOps.replacePrefixEvaluated(nf(), 2, cspine(hsI, nilV, chI, "xy"), cspine(hsI, nilV, chI, "ZZ"), badDs, hsI, nilI, nilV, chI) == 0);
    HoCode code = new HoCode();
    Info fun7 = Info.block(code, 7, Abi.FUNCTION, "ho7", 2, 0, 2, 0);
    Pap p7 = Pap.ofW1(Pap.derivedInfo(fun7), fun7, 40L, new byte[] {Abi.REP_INT}, 1);
    Object t7 = JvmDirectSupport.resolveHo(p7, 1, 0, true);
    Info fun8 = Info.block(code, 8, Abi.FUNCTION, "ho8", 3, 0, 3, 0);
    Pap p8 = Pap.ofW2(Pap.derivedInfo(fun8), fun8, 30L, 10L, new byte[] {Abi.REP_INT, Abi.REP_INT}, 1);
    Object t8 = JvmDirectSupport.resolveHo(p8, 1, 0, true);
    ok("ho-caps", t7 != null && JvmDirectSupport.hoCallW(t7, nf(), 2L, 8) == 42L && t8 != null && JvmDirectSupport.hoCallW(t8, nf(), 2L, 8) == 42L);
    ok("ho-neg", JvmDirectSupport.resolveHo("str", 1, 0, true) == null && JvmDirectSupport.resolveHo(p7, 1, 1, true) == null);
    Con.W1 val = new Con.W1(chI, 65L); Info frI = Info.constructor("fr", 0, new byte[0]);
    ApStack ap = new ApStack(List.of(new ApStack.FrameSnap(frI, new long[] {7}, new Object[] {val, null})));
    f = nf();
    ok("ap-hit-miss", ApStackValOps.get(f, ap, 2) == Abi.RETURN && f.w[0] == 1 && f.r[0] == val
        && ApStackValOps.get(f, "echo", 9) == Abi.RETURN && f.w[0] == 0 && f.r[0] == "echo");
    String[] want = {
      "REFUSED: getApStackVal# header slot offset 0 in frame fr (Info metadata never leaks as a value)",
      "REFUSED: getApStackVal# word-lane slot offset 1 in frame fr (longs never fabricate references)",
      "REFUSED: getApStackVal# null ref slot offset 3 in frame fr (dead register/slot has no lifted value)",
      "REFUSED: getApStackVal# offset -1 is negative (flat index space starts at 0)",
      "REFUSED: getApStackVal# offset 4 out of bounds (capture extent 4 slots)"};
    boolean faults = true;
    long[] offs = {0, 1, 3, -1, 4};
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
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289e08-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W289E08Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS] + ([BC] if BC.is_file() else []))
        cls.out = subprocess.run([shutil.which("java") or "java", "-cp", str(cls.cp) + os.pathsep + str(RTS), "ghcjvm.rts.W289E08Check"],
                                 capture_output=True, text=True, timeout=300, cwd=str(ROOT))
    def test_regression(self) -> None:
        lo = (ROOT / "jvm/rts/src/ghcjvm/rts/ListOps.java").read_text(); jd = (ROOT / "jvm/rts/src/ghcjvm/rts/JvmDirectSupport.java").read_text()
        ap = (ROOT / "jvm/rts/src/ghcjvm/rts/ApStackValOps.java").read_text()
        for gone in ("new Con.TmcSlab[slabs]", "prefixCps", "new Object[16]", "Arrays.copyOf(overflow"): self.assertNotIn(gone, lo, gone)
        self.assertNotIn("new Object[capReps.length]", jd); self.assertNotIn(".concat(", ap)
        self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr); self.assertIn("ok w289e08: slab50", self.out.stdout)
    def test_positive(self) -> None:
        for leg in ("esc-short", "esc-overflow", "repl-multi-suffix", "repl-zero", "repl-long", "ho-caps", "ap-hit-miss"): self.assertIn("ok w289e08: " + leg, self.out.stdout, leg)
    def test_negative_and_loc(self) -> None:
        for leg in ("slab0-1-foreign", "esc-neg", "repl-neg", "ho-neg", "ap-faults-byteexact"): self.assertIn("ok w289e08: " + leg, self.out.stdout, leg)
        self.assertIn("ALL OK", self.out.stdout); self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__": unittest.main()
