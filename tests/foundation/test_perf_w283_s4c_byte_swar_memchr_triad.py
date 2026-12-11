#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w283-s4c): SWAR/memchr scan gates + strict lengths.

Regression: MemchrIntrinsic admitted statically-known oversize (>int)
scan lengths to memchrOffset/memcmpCrossSpace (helpers narrow lengths),
ByteArrayFamily slot guard had no oversize arm, and no compiler-side
predicate mirrored the RTS pack/range bounds. Fix: scanLenClass refuses
negative/oversize and classifies zero (direct nullAddr/0 emission, no
helper call); firstByteInWord pins the SWAR word-scan contract;
requireSlot refuses slots >65535; bulkRangeRefused is overflow-safe;
packDemandRefused mirrors ByteStringPackOps.MAX_PACK.
Positive: valid lengths/ranges/slots pass, SWAR matches a naive oracle.
Negative: negative/oversize/overflow inputs refuse fail-closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
COMP = REPO / "jvm/compiler/src/ghcjvm/compiler"
JDK = Path(os.environ.get("JAVA_HOME", ""))
def _bin(n):
    p = JDK / "bin" / n
    return str(p) if p.is_file() else shutil.which(n)
PROBE = r"""
package ghcjvm.compiler;
public final class W283Probe {
  private W283Probe() {}
  static int naive(long w, int needle) {
    for (int i = 0; i < 8; i++) {
      if (((w >>> (8 * i)) & 0xFFL) == (needle & 0xFFL)) { return i; }
    }
    return -1;
  }
  static String slot(String op, int s) {
    try { ByteArrayFamily.requireSlot(op, s); return "ok"; }
    catch (IllegalArgumentException e) { return "IAE"; }
  }
  public static void main(String[] x) throws Exception {
    long mx = MemchrIntrinsic.MAX_SCAN_LEN;
    System.out.println("r-scan-neg " + MemchrIntrinsic.scanLenClass(-1L));
    System.out.println("r-scan-oversize " + MemchrIntrinsic.scanLenClass(mx + 1L));
    System.out.println("r-scan-min " + MemchrIntrinsic.scanLenClass(Long.MIN_VALUE));
    System.out.println("r-range-overflow " + ByteArrayFamily.bulkRangeRefused(Long.MAX_VALUE - 1L, 2L, Long.MAX_VALUE - 1L));
    System.out.println("r-slot-oversize " + slot("probe", 65536));
    System.out.println("r-pack-neg " + BytePackIntrinsic.packDemandRefused(-1L));
    System.out.println("r-pack-oversize " + BytePackIntrinsic.packDemandRefused(513L));
    System.out.println("p-scan-zero " + MemchrIntrinsic.scanLenClass(0L));
    System.out.println("p-scan-one " + MemchrIntrinsic.scanLenClass(1L));
    System.out.println("p-scan-max " + MemchrIntrinsic.scanLenClass(mx));
    System.out.println("p-range-valid " + ByteArrayFamily.bulkRangeRefused(2L, 3L, 5L) + "," + ByteArrayFamily.bulkRangeRefused(5L, 0L, 5L));
    System.out.println("p-slot-ok " + slot("probe", 0) + "," + slot("probe", 65535));
    System.out.println("p-pack-ok " + BytePackIntrinsic.packDemandRefused(0L) + "," + BytePackIntrinsic.packDemandRefused(512L));
    System.out.println("n-range-neg " + ByteArrayFamily.bulkRangeRefused(-1L, 0L, 5L) + "," + ByteArrayFamily.bulkRangeRefused(0L, -1L, 5L) + "," + ByteArrayFamily.bulkRangeRefused(0L, 0L, -1L));
    System.out.println("n-range-over " + ByteArrayFamily.bulkRangeRefused(6L, 0L, 5L) + "," + ByteArrayFamily.bulkRangeRefused(3L, 3L, 5L));
    System.out.println("n-slot-neg " + slot("probe", -1));
    System.out.println("n-pack-min " + BytePackIntrinsic.packDemandRefused(Long.MIN_VALUE));
    System.out.println("n-matches-null " + MemchrIntrinsic.matches(null) + "," + MemchrIntrinsic.matchesMemcmp(null));
    System.out.println("n-pack-null " + BytePackIntrinsic.emitFastPathIfApplicable(null, null, null, null));
    long seed = 0x2545F4914F6CDD1DL; boolean ok = true;
    for (int i = 0; i < 512; i++) {
      seed = seed * 6364136223846793005L + 1442695040888963407L;
      int needle = (int) ((seed >>> 33) & 0xFFL);
      long w = (i % 3 == 0) ? (seed ^ (needle * 0x0101010101010101L)) : seed;
      if (MemchrIntrinsic.firstByteInWord(w, needle) != naive(w, needle)) { ok = false; }
    }
    System.out.println("p-swar-oracle " + ok);
    System.out.println("p-swar-edges " + MemchrIntrinsic.firstByteInWord(0x11223344556677L, 0x11) + "," + MemchrIntrinsic.firstByteInWord(0x11223344556677L, 0x88) + "," + MemchrIntrinsic.firstByteInWord(-1L, 0));
    System.out.println("p-needle " + MemchrIntrinsic.needleByte(0x1FFL) + "," + MemchrIntrinsic.needleByte(-1L));
  }
}
"""
EXPECTED = {"r-scan-neg": "-1", "r-scan-oversize": "-1", "r-scan-min": "-1",
"r-range-overflow": "true", "r-slot-oversize": "IAE", "r-pack-neg": "true",
"r-pack-oversize": "true", "p-scan-zero": "0", "p-scan-one": "1", "p-scan-max": "1",
"p-range-valid": "false,false", "p-slot-ok": "ok,ok", "p-pack-ok": "false,false",
"n-range-neg": "true,true,true", "n-range-over": "true,true", "n-slot-neg": "IAE",
"n-pack-min": "true", "n-matches-null": "false,false", "n-pack-null": "false",
"p-swar-oracle": "true", "p-swar-edges": "6,-1,-1", "p-needle": "255,255"}
class W283ByteSwARMemchrTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _bin("javac") or not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built compiler/rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w283-", dir="/tmp") as td:
            src = Path(td) / "W283Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "compiler"), str(BUILD / "rts")]
            classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([_bin("java"), "-cp", os.pathsep.join([str(classes)] + cp),
                                  "ghcjvm.compiler.W283Probe"], capture_output=True, text=True, timeout=120, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        return dict(l.split(" ", 1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got = self._run()
        for k, w in EXPECTED.items():
            self.assertEqual(got.get(k), w, f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for f, marks in (("MemchrIntrinsic.java", ("scanLenClass", "firstByteInWord", "MAX_SCAN_LEN")),
                         ("ByteArrayFamily.java", ("requireSlot", "bulkRangeRefused", "MAX_SLOT")),
                         ("BytePackIntrinsic.java", ("packDemandRefused", "MAX_PACK_DEMAND"))):
            t = (COMP / f).read_text(encoding="utf-8")
            for m in marks:
                self.assertIn(m, t)
if __name__ == "__main__":
    unittest.main()
