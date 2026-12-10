#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w278-s4c: HsArray/ByteArrayOps/VecArithOps bulk paths.

Pre-fix: VecArithOps dispatched every lane through a BinaryLane/UnaryLane
interface call and re-ran VecCarrier.canonical's elemBits/signed switch per
lane; ByteArrayOps.checkSize carried a try/catch around Math.toIntExact on
every bulk entry (3x per copy); HsArray.cloneArray paid Arrays.copyOf
generic machinery and copyTo built its refusal inline. Post-fix: direct
per-category loops with mask/shift hoisted out of the lane loop, a branch
checkSize with cold failSize helper (identical exception types/messages),
payload.clone() for cloneArray, cloneSlice-shaped freezeCopy, and an
outlined copyTo refusal. Behavior, refusal order/classes, and JMM
discipline (INV-RTS-004) unchanged.
Regression: structural legs fail pre-fix. Positive (+): overlap copy,
fill/compare/elemIndex, int-wrap/float/double vec lanes. Negative (-):
past-end/empty-past-end copies, negative/huge sizes, kind mismatch,
int divide#, unsigned negate#, null/non-carrier operands.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
HA = ROOT / "jvm/rts/src/ghcjvm/rts/HsArray.java"
BAO = ROOT / "jvm/rts/src/ghcjvm/rts/ByteArrayOps.java"
VAO = ROOT / "jvm/rts/src/ghcjvm/rts/VecArithOps.java"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class W278ArrVecCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  private static void refuses(String n, Class<?> want, Runnable r) {
    try { r.run(); } catch (RuntimeException e) {
      ok(n, want.isInstance(e)); return;
    }
    ok(n, false);
  }
  public static void main(String[] a) {
    HsArray src = HsArray.newFilled(6, "x");
    for (int i = 0; i < 6; i++) src.write(i, "v" + i);
    HsArray dst = new HsArray(6);
    src.copyTo(dst, 1, 2, 3);
    ok("w278.copyTo", "v1".equals(dst.read(2)) && "v3".equals(dst.read(4)) && dst.read(0) == null);
    src.copyTo(src, 0, 1, 4); // overlap memmove
    ok("w278.copyOverlap", "v0".equals(src.read(1)) && "v3".equals(src.read(4)));
    HsArray fr = src.freezeSlice(1, 2);
    ok("w278.freezeSlice", fr.isFrozen() && fr.length() == 2 && "v0".equals(fr.read(0)));
    HsArray fc = src.freezeCopy();
    HsArray cl = src.cloneArray();
    cl.write(0, "mut");
    ok("w278.freezeClone", fc.isFrozen() && "v0".equals(fc.read(0)) && "mut".equals(cl.read(0)));
    src.copyTo(dst, 6, 0, 0); // empty end-exact: silent no-op
    refuses("w278.neg-empty-past-end", IndexOutOfBoundsException.class, () -> src.copyTo(dst, 7, 0, 0));
    refuses("w278.neg-copy-past-end", IndexOutOfBoundsException.class, () -> src.copyTo(dst, 0, 5, 2));
    refuses("w278.neg-copy-neg", IndexOutOfBoundsException.class, () -> src.copyTo(dst, -1, 0, 1));
    ByteArray ba = ByteArrayOps.newByteArray(8), bb = ByteArrayOps.newByteArray(8);
    ByteArrayOps.set(ba, 2L, 3L, 65L);
    ByteArrayOps.copy(ba, 2L, bb, 0L, 3L);
    ok("w278.fillCopy", ByteArrayOps.indexWord8(bb, 0L) == 65L && ByteArrayOps.indexWord8(bb, 3L) == 0L);
    ok("w278.compare", ByteArrayOps.compare(ba, 2L, bb, 0L, 3L) == 0L
        && ByteArrayOps.compare(ba, 0L, bb, 0L, 8L) < 0L);
    ok("w278.elemIndex", ByteArrayOps.elemIndex(ba, 0L, 8L, 65L) == 2L
        && ByteArrayOps.elemIndex(ba, 0L, 8L, 66L) == -1L);
    ByteArrayOps.copy(bb, 0L, bb, 1L, 3L); // self-overlap memmove
    ok("w278.baOverlap", ByteArrayOps.indexWord8(bb, 3L) == 65L);
    refuses("w278.neg-size-neg", IndexOutOfBoundsException.class, () -> ByteArrayOps.indexWord8(ba, -1L));
    refuses("w278.neg-size-huge", ArithmeticException.class,
        () -> ByteArrayOps.compare(ba, 0L, ba, 0L, Long.MAX_VALUE));
    refuses("w278.neg-ba-copy-past-end", IndexOutOfBoundsException.class,
        () -> ByteArrayOps.copy(ba, 7L, bb, 0L, 2L));
    VecCarrier.Kind i16 = VecCarrier.Kind.I16x8, w8 = VecCarrier.Kind.W8x16;
    VecCarrier va = VecCarrier.of(i16, new long[]{30000, -30000, 7, 0, 0, 0, 0, 0});
    VecCarrier vb = VecCarrier.of(i16, new long[]{10000, -10000, 5, 0, 0, 0, 0, 0});
    VecCarrier sum = VecArithOps.add(i16, va, vb);
    ok("w278.vecAddWrap", sum.lane(0) == -25536L && sum.lane(1) == 25536L && sum.lane(2) == 12L);
    ok("w278.vecSubMul", VecArithOps.sub(i16, va, vb).lane(0) == 20000L
        && VecArithOps.mul(w8, VecCarrier.broadcast(w8, 16), VecCarrier.broadcast(w8, 16)).lane(0) == 0L);
    ok("w278.vecNeg", VecArithOps.neg(i16, va).lane(0) == -30000L && va.lane(0) == 30000L);
    VecCarrier.Kind f64 = VecCarrier.Kind.F64x2, f32 = VecCarrier.Kind.F32x4;
    VecCarrier fd = VecArithOps.div(f64, VecCarrier.of(f64, new long[]{0x3FF0000000000000L, 0x4000000000000000L}),
        VecCarrier.of(f64, new long[]{0L, 0x4000000000000000L}));
    ok("w278.vecDiv", fd.lane(0) == 0x7FF0000000000000L && fd.lane(1) == 0x3FF0000000000000L);
    VecCarrier fs = VecArithOps.add(f32, VecCarrier.broadcast(f32, 0x3F800000L),
        VecCarrier.broadcast(f32, 0x3F800000L));
    ok("w278.vecF32", fs.lane(0) == 0x40000000L && VecArithOps.neg(f32, fs).lane(0) == 0xC0000000L);
    refuses("w278.neg-kind", IllegalArgumentException.class, () -> VecArithOps.add(i16, va, VecCarrier.broadcast(w8, 1)));
    refuses("w278.neg-intdiv", IllegalArgumentException.class, () -> VecArithOps.div(i16, va, vb));
    refuses("w278.neg-unsigned-neg", IllegalArgumentException.class, () -> VecArithOps.neg(w8, VecCarrier.broadcast(w8, 1)));
    refuses("w278.neg-null-kind", IllegalArgumentException.class, () -> VecArithOps.add(null, va, vb));
    refuses("w278.neg-noncarrier", IllegalArgumentException.class, () -> VecArithOps.add(i16, "x", vb));
    System.out.println("w278 all cases passed");
  }
}
"""


class W278ArrVecTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/ByteArrayOps.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w278-av-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W278ArrVecCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_shape(self) -> None:
        ha, bao, vao = (p.read_text(encoding="utf-8") for p in (HA, BAO, VAO))
        self.assertNotIn("lane.apply(", vao)
        self.assertNotIn("BinaryLane", vao)
        self.assertIn("Note [W278 Hoisted Vec Lane Canonicalization]", vao)
        self.assertNotIn("Math.toIntExact(n)", bao)
        self.assertIn("failSize(n)", bao)
        self.assertIn("payload.clone()", ha)
        self.assertNotIn("Arrays.copyOf(payload, payload.length)", ha)
        self.assertIn("copyToFailure()", ha)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}",
                            "ghcjvm.rts.W278ArrVecCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode == 0, True, p.stdout + p.stderr)
        for m in ("ok w278.copyTo", "ok w278.copyOverlap", "ok w278.freezeSlice",
                  "ok w278.freezeClone", "ok w278.fillCopy", "ok w278.compare",
                  "ok w278.elemIndex", "ok w278.baOverlap", "ok w278.vecAddWrap",
                  "ok w278.vecSubMul", "ok w278.vecNeg", "ok w278.vecDiv",
                  "ok w278.vecF32", "ok w278.neg-empty-past-end", "ok w278.neg-copy-past-end",
                  "ok w278.neg-copy-neg", "ok w278.neg-size-neg", "ok w278.neg-size-huge",
                  "ok w278.neg-ba-copy-past-end", "ok w278.neg-kind", "ok w278.neg-intdiv",
                  "ok w278.neg-unsigned-neg", "ok w278.neg-null-kind",
                  "ok w278.neg-noncarrier", "w278 all cases passed"):
            self.assertIn(m, p.stdout)


if __name__ == "__main__":
    unittest.main()
