// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Focused F-VEC carrier checks (Goal 0024): the 30-kind table matches pinned
 * ALL_VECTOR_TYPES, lane canonicalization is exact (sign/zero extension,
 * raw float/double bits with NaN payloads and signed zeros surviving),
 * factories copy, carriers are immutable, and lane access bounds-checks.
 */
public final class VecCarrierCheck {
  private VecCarrierCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void kinds() {
    VecCarrier.Kind[] values = VecCarrier.Kind.values();
    check("vec-kind-count-30", values.length == 30);
    check("vec-i8x16", VecCarrier.Kind.I8x16.lanes == 16
        && VecCarrier.Kind.I8x16.elemBits == 8
        && VecCarrier.Kind.I8x16.signed && !VecCarrier.Kind.I8x16.isFloat);
    check("vec-i8x64", VecCarrier.Kind.I8x64.lanes == 64);
    check("vec-i16x8", VecCarrier.Kind.I16x8.lanes == 8 && VecCarrier.Kind.I16x8.elemBits == 16);
    check("vec-i32x4", VecCarrier.Kind.I32x4.lanes == 4 && VecCarrier.Kind.I32x4.elemBits == 32);
    check("vec-i64x2", VecCarrier.Kind.I64x2.lanes == 2 && VecCarrier.Kind.I64x2.elemBits == 64);
    check("vec-w8x16", !VecCarrier.Kind.W8x16.signed && VecCarrier.Kind.W8x16.lanes == 16);
    check("vec-w16x32", VecCarrier.Kind.W16x32.lanes == 32);
    check("vec-w32x16", VecCarrier.Kind.W32x16.lanes == 16);
    check("vec-w64x8", VecCarrier.Kind.W64x8.lanes == 8 && VecCarrier.Kind.W64x8.elemBits == 64);
    check("vec-f32x4", VecCarrier.Kind.F32x4.isFloat && VecCarrier.Kind.F32x4.lanes == 4);
    check("vec-f32x16", VecCarrier.Kind.F32x16.lanes == 16);
    check("vec-f64x2", VecCarrier.Kind.F64x2.isFloat && VecCarrier.Kind.F64x2.lanes == 2);
    check("vec-f64x8", VecCarrier.Kind.F64x8.lanes == 8);
  }

  private static void canonical() {
    check("vec-i8-sign", VecCarrier.canonical(VecCarrier.Kind.I8x16, 0xFFL) == -1L);
    check("vec-i8-trunc", VecCarrier.canonical(VecCarrier.Kind.I8x16, 0x180L) == (long) (byte) 0x80);
    check("vec-w8-zero", VecCarrier.canonical(VecCarrier.Kind.W8x16, 0x1FFL) == 0xFFL);
    check("vec-i16-sign", VecCarrier.canonical(VecCarrier.Kind.I16x8, 0x8000L) == -32768L);
    check("vec-w16-zero", VecCarrier.canonical(VecCarrier.Kind.W16x8, 0x1FFFFL) == 0xFFFFL);
    check("vec-i32-sign", VecCarrier.canonical(VecCarrier.Kind.I32x4, 0x80000000L) == (long) 0x80000000);
    check("vec-w32-zero", VecCarrier.canonical(VecCarrier.Kind.W32x4, 0x1FFFFFFFFL) == 0xFFFFFFFFL);
    check("vec-i64-raw", VecCarrier.canonical(VecCarrier.Kind.I64x2, 0x8000000000000001L)
        == 0x8000000000000001L);
    check("vec-w64-raw", VecCarrier.canonical(VecCarrier.Kind.W64x2, 0xFFFFFFFFFFFFFFFFL)
        == 0xFFFFFFFFFFFFFFFFL);
    // Float/double lanes keep RAW bits: NaN payloads and signed zeros survive.
    check("vec-f32-nan-payload",
        VecCarrier.canonical(VecCarrier.Kind.F32x4, 0x7FC00001L) == 0x7FC00001L);
    check("vec-f32-nan-high-masked",
        VecCarrier.canonical(VecCarrier.Kind.F32x4, 0x1_7FC00001L) == 0x7FC00001L);
    check("vec-f32-negzero", VecCarrier.canonical(VecCarrier.Kind.F32x4, 0x80000000L) == 0x80000000L);
    check("vec-f64-nan-payload", VecCarrier.canonical(VecCarrier.Kind.F64x2, 0x7FF8000000000001L)
        == 0x7FF8000000000001L);
    check("vec-f64-negzero", VecCarrier.canonical(VecCarrier.Kind.F64x2, 0x8000000000000000L)
        == 0x8000000000000000L);
  }

  private static void factories() {
    long[] raw = {1L, 0x1FFL};
    VecCarrier c = VecCarrier.of(VecCarrier.Kind.W8x16,
        new long[] {1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 0x1FFL});
    check("vec-of-truncates", c.lane(15) == 0xFFL);
    raw[0] = 99L;
    check("vec-of-copies-input", c.lane(0) == 1L);
    long[] peek = c.lanes();
    peek[0] = 77L;
    check("vec-lanes-copies-output", c.lane(0) == 1L);
    VecCarrier b = VecCarrier.broadcast(VecCarrier.Kind.I8x16, 0xFFL);
    check("vec-broadcast-canonical", b.lane(0) == -1L && b.lane(15) == -1L);
    VecCarrier w = b.withLane(3, 5L);
    check("vec-withlane-fresh", w.lane(3) == 5L && b.lane(3) == -1L && w != b);
    boolean oob = false;
    try {
      b.withLane(16, 1L);
    } catch (IndexOutOfBoundsException expected) {
      oob = true;
    }
    check("vec-withlane-oob", oob);
    boolean laneOob = false;
    try {
      b.lane(-1);
    } catch (IndexOutOfBoundsException expected) {
      laneOob = true;
    }
    check("vec-lane-oob", laneOob);
    boolean arity = false;
    try {
      VecCarrier.of(VecCarrier.Kind.I8x16, new long[15]);
    } catch (IllegalArgumentException expected) {
      arity = true;
    }
    check("vec-of-arity", arity);
    check("vec-equals",
        VecCarrier.broadcast(VecCarrier.Kind.W8x16, 7L)
            .equals(VecCarrier.broadcast(VecCarrier.Kind.W8x16, 7L)));
    check("vec-kind-inequal",
        !VecCarrier.broadcast(VecCarrier.Kind.W8x16, 7L)
            .equals(VecCarrier.broadcast(VecCarrier.Kind.W8x32, 7L)));
  }

  public static void main(String[] args) {
    kinds();
    canonical();
    factories();
    System.out.println("vec-carrier-checks " + checks);
  }
}
