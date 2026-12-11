#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w286-e11): SWAR long-word copy/compare/memchr tails.

Regression: SimdVectorOps.indexOfByteScalar rechecked every SWAR hit and
every head/tail byte with per-byte shift loops, and
ByteStringOps.tryIndexOfAnyByte heap-allocated a fresh ``byte[]`` needle
array (plus MemchrIntrinsic's ``long[]`` repeated-word array) per call.
Fix: masked SWAR head/tail with a ``numberOfTrailingZeros`` hit decode
(zero allocation), and a fused zero-allocation ``indexOfAny2`` lane.
Positive: seeded oracle sweeps over all head/tail alignments, lengths
0..130, plus ByteArrayOps copy/compare/set/elemIndex end to end.
Negative: null/negative/out-of-range spans refuse fail-closed.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
REPO = Path(__file__).resolve().parents[2]
BUILD = REPO / ".build" / "jvm"
RTS_SRC = REPO / "jvm/rts/src/ghcjvm/rts"
JDK = Path(os.environ.get("JAVA_HOME", ""))
def _bin(n):
    p = JDK / "bin" / n
    return str(p) if p.is_file() else shutil.which(n)
PROBE = r"""
package ghcjvm.rts;
import java.lang.foreign.MemorySegment;
import java.util.Arrays;
public final class W286Probe {
  private W286Probe() {}
  static int naive(long[] words, int off, int len, byte needle) {
    for (int i = 0; i < len; i++) {
      if ((byte) (words[(off + i) >>> 3] >>> ((off + i & 7) * 8)) == needle) { return off + i; }
    }
    return -1;
  }
  static int naive2(byte[] a, int off, int len, byte n1, byte n2) {
    for (int i = 0; i < len; i++) { if (a[off + i] == n1 || a[off + i] == n2) { return i; } }
    return -1;
  }
  static String ex(Runnable r) {
    try { r.run(); return "none"; } catch (Throwable t) { return t.getClass().getSimpleName(); }
  }
  public static void main(String[] x) {
    long seed = 0x2545F4914F6CDD1DL; boolean ok = true;
    for (int trial = 0; trial < 400 && ok; trial++) {
      seed = seed * 6364136223846793005L + 1442695040888963407L;
      int len = (int) ((seed >>> 33) % 131);
      int off = trial % 9;
      byte needle = (byte) (seed >>> 8);
      long[] words = new long[(off + len + 7) / 8 + 1];
      for (int i = 0; i < words.length; i++) {
        seed = seed * 6364136223846793005L + 1442695040888963407L; words[i] = seed;
      }
      if (len > 0 && (trial & 1) == 0) {
        int at = off + (int) ((seed >>> 40) % len);
        words[at >>> 3] |= (long) needle << ((at & 7) * 8);
        words[at >>> 3] &= ~((long) 0xFF << ((at & 7) * 8));
        words[at >>> 3] |= ((long) needle & 0xFFL) << ((at & 7) * 8);
      }
      ok = SimdVectorOps.indexOfByte(words, off, len, needle) == naive(words, off, len, needle);
    }
    System.out.println("p-swar-oracle " + ok);
    ok = true;
    for (int len = 0; len <= 130 && ok; len += 7) {
      byte[] a = new byte[len + 3];
      Arrays.fill(a, (byte) 0x41);
      if (len > 2) { a[1] = 0x22; }
      if (len > 9) { a[len - 1] = 0x5C; }
      MemorySegment seg = MemorySegment.ofArray(a);
      ok = MemchrIntrinsic.indexOfAny2(a, 0, len, (byte) 0x22, (byte) 0x5C) == naive2(a, 0, len, (byte) 0x22, (byte) 0x5C)
          && MemchrIntrinsic.indexOfAny2(seg, 0L, len, (byte) 0x22, (byte) 0x5C) == naive2(a, 0, len, (byte) 0x22, (byte) 0x5C)
          && MemchrIntrinsic.indexOf(a, 0, len, (byte) 0x41) == (len == 0 ? -1 : 0);
    }
    System.out.println("p-any2-oracle " + ok);
    ByteArray src = ByteArrayOps.newByteArray(64);
    ByteArray dst = ByteArrayOps.newByteArray(64);
    for (int i = 0; i < 64; i++) { ByteArrayOps.writeWord8(src, i, i * 3 + 1); }
    ByteArrayOps.copy(src, 3, dst, 5, 37);
    long cmp = ByteArrayOps.compare(dst, 5, src, 3, 37);
    ByteArrayOps.set(dst, 40, 9, 0xAB);
    int hit = dst.elemIndex(40, 9, (byte) 0xAB);
    int miss = dst.elemIndex(40, 9, (byte) 0xCD);
    System.out.println("p-bulk " + cmp + "," + hit + "," + miss + "," + (ByteArrayOps.indexWord8(dst, 44) == 0xABL));
    System.out.println("n-any2-null " + ex(() -> MemchrIntrinsic.indexOfAny2((byte[]) null, 0, 1, (byte) 1, (byte) 2)));
    System.out.println("n-any2-neg " + ex(() -> MemchrIntrinsic.indexOfAny2(new byte[4], 0, -1, (byte) 1, (byte) 2)));
    System.out.println("n-swar-range " + ex(() -> SimdVectorOps.indexOfByte(new long[2], 9, 8, (byte) 1)));
    System.out.println("n-copy-past " + ex(() -> ByteArrayOps.copy(src, 60, dst, 0, 9)));
    System.out.println("n-cmp-neg " + ex(() -> ByteArrayOps.compare(src, 0, dst, 0, -1)));
  }
}
"""
EXPECTED = {"p-swar-oracle": "true", "p-any2-oracle": "true",
            "p-bulk": "0,0,-1,true",
            "n-any2-null": "IllegalArgumentException",
            "n-any2-neg": "IllegalArgumentException",
            "n-swar-range": "IndexOutOfBoundsException",
            "n-copy-past": "IndexOutOfBoundsException",
            "n-cmp-neg": "IndexOutOfBoundsException"}
class W286SwarTailMemchrTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not _bin("javac") or not (BUILD / "rts").is_dir():
            raise unittest.SkipTest("needs javac and built rts classes")
    def _run(self):
        with tempfile.TemporaryDirectory(prefix="w286-", dir="/tmp") as td:
            src = Path(td) / "W286Probe.java"; src.write_text(PROBE, encoding="utf-8")
            cp = [str(BUILD / "rts")]
            classes = cached_javac([src], classpath=cp)
            env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
            out = subprocess.run([_bin("java"), "-cp", os.pathsep.join([str(classes)] + cp),
                                  "ghcjvm.rts.W286Probe"], capture_output=True, text=True, timeout=120, env=env, check=False)
        self.assertEqual(out.returncode, 0, out.stderr[-1000:])
        return dict(l.split(" ", 1) for l in out.stdout.splitlines() if " " in l)
    def test_triad_legs(self):
        got = self._run()
        for k, w in EXPECTED.items():
            self.assertEqual(got.get(k), w, f"{k}: want {w}, legs={got}")
    def test_guards_present(self):
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertIn("indexOfAny2", (RTS_SRC / "MemchrIntrinsic.java").read_text(encoding="utf-8"))
        bs = (RTS_SRC / "ByteStringOps.java").read_text(encoding="utf-8")
        self.assertIn("indexOfAny2", bs)
        self.assertNotIn("byte[] needles", bs)
        self.assertIn("numberOfTrailingZeros", (RTS_SRC / "SimdVectorOps.java").read_text(encoding="utf-8"))
if __name__ == "__main__":
    unittest.main()
