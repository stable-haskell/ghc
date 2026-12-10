#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w277-s3d): mblock/zero-on-GC/compact limits reporting.

Regression (pre-fix): no MemoryOps reporting surface existed, over-cap
malloc/calloc/realloc fell through to the raw segment-envelope OOM text,
and CompactRegionOps exposed only size() (no group/inventory/autosize or
owned-storage counters). Fix: MemoryOps caps + live host-heap stats +
pinned mblock delegates, a deterministic over-cap refusal in the three
MallocOps legs (old segment untouched), and CompactRegionOps.stats.
Positive (+): fresh malloc/calloc/realloc-growth and compact reservations
are zero-filled (freshAllocationsZeroed), host stats are live MXBean
readings, compact stats agree with size() and owned storage through the
252-block clamp. Negative (-): negative/overflow sizes, over-cap sizes,
zero/HS_INT32_MAX mblock counts, and null/non-carrier regions refuse
loudly; freed memory is honestly NOT zeroed on GC (no stub claim).
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
BUILD = ROOT / ".build" / "jvm" / "rts"
PROBE = r'''
package ghcjvm.rts;
public final class W277S3dProbe {
  static void ok(String n, boolean c) { if (!c) throw new AssertionError(n); System.out.println("PASS " + n); }
  static boolean refused(Runnable r) { try { r.run(); return false; } catch (RuntimeException e) { return true; } }
  static String oomMsg(Runnable r) { try { r.run(); return null; } catch (OutOfMemoryError e) { return String.valueOf(e.getMessage()); } }
  static boolean allZero(Addr p, long n) { for (long i = 0; i < n; i++) if (p.readInt8Off(i) != 0) return false; return true; }
  public static void main(String[] a) {
    long cap = Long.MAX_VALUE - 3;
    // Regression: deterministic over-cap refusal naming the cap, in all three legs.
    ok("R-cap-value", MallocOps.maxMallocBytes() == cap && MemoryOps.MAX_MALLOC_BYTES == cap);
    String m1 = oomMsg(() -> MallocOps.malloc(Long.MAX_VALUE));
    ok("R-malloc-overcap", m1 != null && m1.contains("exceeds max malloc cap"));
    Addr keep = MallocOps.malloc(16); keep.writeInt8Off(0, (byte) 0x41);
    String m2 = oomMsg(() -> MallocOps.realloc(keep, Long.MAX_VALUE));
    ok("R-realloc-overcap-keeps", m2 != null && m2.contains("realloc")
        && keep.readInt8Off(0) == 0x41 && !((NativeSegment) keep.owner).isClosed());
    String m3 = oomMsg(() -> MallocOps.calloc(1, Long.MAX_VALUE));
    ok("R-calloc-overcap", m3 != null && m3.contains("exceeds max malloc cap"));
    // Positive: fresh storage zeroed; honest zero-on-GC answer.
    Addr f = MallocOps.malloc(64); ok("+malloc-fresh-zero", allZero(f, 64));
    Addr g = MallocOps.realloc(f, 128); ok("+realloc-tail-zero", allZero(g, 128)); MallocOps.free(g);
    Addr z = MallocOps.calloc(4, 16); ok("+calloc-zero", allZero(z, 64)); MallocOps.free(z);
    ok("+zeroing-honesty", MemoryOps.freshAllocationsZeroed() && !MemoryOps.freedMemoryZeroedOnGc());
    // Positive: pinned constants + mblock delegates (testmblockalloc analogue).
    ok("+consts", MemoryOps.blockSize() == 4096 && MemoryOps.mblockSize() == 1048576
        && MemoryOps.blocksPerMblock() == 252 && MemoryOps.maxCompactGroupBlocks() == 252
        && MemoryOps.maxCompactGroupBytes() == 1032192 && MemoryOps.maxCompactAutoBlockWords() == 129024
        && CompactRegionOps.maxGroupBytes() == 1032192 && CompactRegionOps.maxGroupBlocks() == 252
        && CompactRegionOps.maxAutoBlockWords() == 129024);
    ok("+mblocks", MemoryOps.mblocksForBlocks(252) == 1 && MemoryOps.mblocksForBlocks(253) == 2
        && MemoryOps.allocatedGroupBlocks(253) == 508 && MemoryOps.inventoryBlocks(253) == 504);
    long hu = MemoryOps.heapUsedBytes(), hc = MemoryOps.heapCommittedBytes(), hm = MemoryOps.heapMaxBytes();
    long nu = MemoryOps.nonHeapUsedBytes(), nc = MemoryOps.nonHeapCommittedBytes(), nm = MemoryOps.nonHeapMaxBytes();
    ok("+host-stats", hu >= 0 && hc >= hu && (hm == -1 || hm >= hc) && nu >= 0 && nc >= nu && (nm == -1 || nm >= nc));
    // Positive: compact stats agree with size() and real owned storage through the clamp.
    Object r = CompactRegionOps.newRegion(0);
    var s0 = CompactRegionOps.stats(r);
    ok("+compact-new0", s0.allocatorBytes() == 4096 && s0.ownedBytes() == 4096 && s0.groupBlocks() == 1
        && s0.inventoryBlocks() == 1 && s0.autoBlockWords() == 512 && s0.groupCount() == 1
        && CompactRegionOps.size(r) == 4096);
    CompactRegionOps.resize(r, 0);
    var s1 = CompactRegionOps.stats(r);
    ok("+compact-resize0", s1.allocatorBytes() == 8192 && s1.ownedBytes() == 8192 && s1.groupCount() == 2);
    CompactRegionOps.resize(r, Long.MAX_VALUE);
    var s2 = CompactRegionOps.stats(r);
    ok("+compact-clamp", s2.allocatorBytes() == 1040384 && s2.ownedBytes() == 1040384
        && s2.groupCount() == 3 && s2.autoBlockWords() == 129024 && CompactRegionOps.size(r) == 1040384);
    // Negative: size/carrier/mblock refusals stay loud; old segment survives bad realloc.
    ok("-malloc-negative", refused(() -> MallocOps.malloc(-1)));
    ok("-calloc-overflow", refused(() -> MallocOps.calloc(Long.MAX_VALUE / 2 + 1, 4)));
    ok("-realloc-negative", refused(() -> MallocOps.realloc(keep, -5)) && keep.readInt8Off(0) == 0x41);
    ok("-mblock-zero", refused(() -> MemoryOps.mblocksForBlocks(0)));
    ok("-mblock-negative", refused(() -> MemoryOps.mblocksForBlocks(-5)));
    ok("-mblock-overflow", refused(() -> MemoryOps.mblocksForBlocks(2147483647L)));
    ok("-stats-null", refused(() -> CompactRegionOps.stats(null)));
    ok("-stats-noncarrier", refused(() -> CompactRegionOps.stats("x")));
    ok("-size-null", refused(() -> CompactRegionOps.size(null)));
    ok("-compact-zeroblock", refused(() -> CompactRegionOps.newRegion(-104)));
    MallocOps.free(keep);
    System.out.println("ALL-OK");
  }
}
'''
class MblockZerongcCompactTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        find_banned_git_log_s(__file__)
        if not shutil.which("javac") or not (BUILD / "ghcjvm").is_dir():
            raise unittest.SkipTest("javac or built RTS classes unavailable")
        cls.tmp = tempfile.mkdtemp(prefix="w277s3d-")
        src = Path(cls.tmp) / "W277S3dProbe.java"
        src.write_text(PROBE)
        cls.classes = cached_javac([src], classpath=[BUILD])
    @classmethod
    def tearDownClass(cls):
        shutil.rmtree(getattr(cls, "tmp", ""), ignore_errors=True)
    def _run(self):
        return subprocess.run(
            ["java", "--enable-native-access=ALL-UNNAMED", "-cp",
             f"{self.classes}:{BUILD}", "ghcjvm.rts.W277S3dProbe"],
            capture_output=True, text=True, timeout=120)
    def test_regression_overcap_refusals_name_the_cap(self):
        p = self._run()
        self.assertIn("PASS R-cap-value", p.stdout, p.stderr)
        self.assertIn("PASS R-malloc-overcap", p.stdout, p.stderr)
        self.assertIn("PASS R-realloc-overcap-keeps", p.stdout, p.stderr)
        self.assertIn("PASS R-calloc-overcap", p.stdout, p.stderr)
    def test_positive_zeroing_mblock_host_and_compact_stats(self):
        p = self._run()
        for tag in ("+malloc-fresh-zero", "+realloc-tail-zero", "+calloc-zero",
                    "+zeroing-honesty", "+consts", "+mblocks", "+host-stats",
                    "+compact-new0", "+compact-resize0", "+compact-clamp"):
            self.assertIn(f"PASS {tag}", p.stdout, p.stderr)
    def test_negative_refusals_fail_closed(self):
        p = self._run()
        for tag in ("-malloc-negative", "-calloc-overflow", "-realloc-negative",
                    "-mblock-zero", "-mblock-negative", "-mblock-overflow",
                    "-stats-null", "-stats-noncarrier", "-size-null", "-compact-zeroblock"):
            self.assertIn(f"PASS {tag}", p.stdout, p.stderr)
        self.assertEqual(p.returncode, 0, p.stderr)
        self.assertIn("ALL-OK", p.stdout)
if __name__ == "__main__":
    unittest.main()
