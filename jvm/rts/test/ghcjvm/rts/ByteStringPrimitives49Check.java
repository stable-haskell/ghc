// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Triad for {@link ByteStringPrimitives}: regression (in-place/shape cases),
 * positive (all seven pinned ops, offsets, static sources), negative
 * (bounds/mutability/overflow refusals leave destinations untouched). */
public final class ByteStringPrimitives49Check {
  private ByteStringPrimitives49Check() {}
  private static int passed, total;

  private static void ok(boolean c, String name) {
    total++;
    if (c) passed++; else System.out.println("FAIL: " + name);
  }

  private static void refuses(Class<?> type, String name, Runnable r) {
    total++;
    try {
      r.run();
      System.out.println("FAIL(no throw): " + name);
    } catch (Throwable t) {
      if (type.isInstance(t)) passed++; else System.out.println("FAIL(wrong throw " + t + "): " + name);
    }
  }

  private static Addr filled(NativeSegment seg, long off, int... vals) {
    Addr a = seg.addr(off);
    for (int i = 0; i < vals.length; i++) a.writeInt8Off(i, (byte) vals[i]);
    return a;
  }

  private static boolean bytesEq(Addr a, int... vals) {
    for (int i = 0; i < vals.length; i++) if ((a.readInt8Off(i) & 0xFF) != vals[i]) return false;
    return true;
  }

  public static void main(String[] args) {
    // Positive + regression: reverse into fresh dst, and in-place (q==p, C loop).
    try (NativeSegment seg = new NativeSegment(64)) {
      Addr src = filled(seg, 0, 1, 2, 3, 4);
      Addr dst = filled(seg, 8, 9, 9, 9, 9);
      ByteStringPrimitives.reverse(dst, src, 4);
      ok(bytesEq(dst, 4, 3, 2, 1), "reverse fresh dst");
      ByteStringPrimitives.reverse(src, src, 4);
      // cbits/fpstring.c uses *q++ = *p--. With q == p initially,
      // the second half reads the already overwritten first half.
      ok(bytesEq(src, 4, 3, 3, 4), "fps_reverse alias follows the C loop");
      // Intersperse: n=0,1,4 (output 0,1,7), separator between only.
      Addr d2 = filled(seg, 16, 7, 7, 7, 7, 7, 7, 7);
      ByteStringPrimitives.intersperse(d2, src, 0, 0xFF);
      ok(bytesEq(d2, 7, 7, 7, 7, 7, 7, 7), "intersperse empty writes nothing");
      ByteStringPrimitives.intersperse(d2, Addr.staticBytes(new byte[]{5}), 1, 0xFF);
      ok(bytesEq(d2, 5, 7, 7, 7, 7, 7, 7), "intersperse single");
      ByteStringPrimitives.intersperse(d2, Addr.staticBytes(new byte[]{1, 2, 3, 4}), 4, 0);
      ok(bytesEq(d2, 1, 0, 2, 0, 3, 0, 4), "intersperse four from static");
      // Maximum/minimum unsigned (0xFF beats 0x80 beats negative-signed confusion).
      Addr hi = Addr.staticBytes(new byte[]{(byte) 0x80, (byte) 0xFF, 0x01});
      ok(ByteStringPrimitives.maximum(hi, 3) == 0xFFL, "maximum unsigned");
      ok(ByteStringPrimitives.minimum(hi, 3) == 0x01L, "minimum unsigned");
      // Count over Addr and ByteArray; elemIndex hit/miss.
      ok(ByteStringPrimitives.count(hi, 3, 0xFF) == 1L, "count Addr");
      ByteArray ba = new ByteArray(5);
      int[] bv = {9, 1, 9, 9, 2};
      for (int i = 0; i < bv.length; i++) ba.writeInt8(i, (byte) bv[i]);
      ok(ByteStringPrimitives.count(ba, 5, 9) == 3L, "count ByteArray");
      ok(ByteStringPrimitives.count(ba, 3, 9) == 2L, "count ByteArray prefix len");
      ok(ByteStringPrimitives.elemIndex(ba, 9, 5) == 0L, "elemIndex first");
      ok(ByteStringPrimitives.elemIndex(ba, 2, 5) == 4L, "elemIndex last");
      ok(ByteStringPrimitives.elemIndex(ba, 7, 5) == -1L, "elemIndex absent -1");
      ok(ByteStringPrimitives.elemIndex(ba, 9, 0) == -1L, "elemIndex empty -1");
      // Sort ascending unsigned, empty, all-equal.
      Addr s = filled(seg, 32, 200, 1, 200, 0, 128);
      ByteStringPrimitives.sort(s, 5);
      ok(bytesEq(s, 0, 1, 128, 200, 200), "sort unsigned");
      ByteStringPrimitives.sort(s, 0);
      ok(bytesEq(s, 0, 1, 128, 200, 200), "sort empty no-op");
      // Offset Addr source (plusAddr# token honoured, span from token).
      Addr off = Addr.staticBytes(new byte[]{9, 9, 3, 1, 9}).plus(2);
      ok(ByteStringPrimitives.maximum(off, 2) == 3L, "static offset maximum");
      ok(ByteStringPrimitives.count(off, 2, 9) == 0L, "static offset count");

      // Negative: refusals before any write (sentinel dst preserved).
      Addr sentinel = filled(seg, 48, 7, 7, 7, 7, 7, 7, 7);
      refuses(IndexOutOfBoundsException.class, "reverse over-long src",
          () -> ByteStringPrimitives.reverse(sentinel, seg.addr(62), 5));
      ok(bytesEq(sentinel, 7, 7, 7, 7, 7, 7, 7), "reverse refusal no partial write");
      refuses(IndexOutOfBoundsException.class, "intersperse dst too small",
          () -> ByteStringPrimitives.intersperse(seg.addr(60), src, 4, 0));
      refuses(IndexOutOfBoundsException.class, "intersperse len overflow",
          () -> ByteStringPrimitives.intersperse(sentinel, src, Long.MAX_VALUE, 0));
      refuses(IndexOutOfBoundsException.class, "negative len",
          () -> ByteStringPrimitives.maximum(src, -1));
      refuses(IllegalArgumentException.class, "maximum empty",
          () -> ByteStringPrimitives.maximum(src, 0));
      refuses(IllegalArgumentException.class, "minimum empty",
          () -> ByteStringPrimitives.minimum(src, 0));
      refuses(IllegalArgumentException.class, "needle 256",
          () -> ByteStringPrimitives.elemIndex(ba, 256, 5));
      refuses(IllegalArgumentException.class, "count needle -1",
          () -> ByteStringPrimitives.count(ba, 5, -1));
      refuses(IndexOutOfBoundsException.class, "elemIndex len>length",
          () -> ByteStringPrimitives.elemIndex(ba, 9, 6));
      refuses(IndexOutOfBoundsException.class, "count len>length",
          () -> ByteStringPrimitives.count(ba, 6, 9));
      refuses(IllegalStateException.class, "count wrong carrier",
          () -> ByteStringPrimitives.count("x", 1, 9));
      refuses(IllegalStateException.class, "reverse to static dst",
          () -> ByteStringPrimitives.reverse(Addr.staticBytes(new byte[4]), src, 4));
      refuses(IllegalStateException.class, "sort static dst",
          () -> ByteStringPrimitives.sort(Addr.staticBytes(new byte[4]), 4));
      refuses(IllegalStateException.class, "reverse from pure addr",
          () -> ByteStringPrimitives.reverse(sentinel, Addr.pure(0), 4));
      refuses(IllegalStateException.class, "maximum managed addr",
          () -> ByteStringPrimitives.maximum(Addr.managedAddr(new Object()), 1));
      refuses(NullPointerException.class, "elemIndex null ByteArray",
          () -> ByteStringPrimitives.elemIndex(null, 9, 1));
      NativeSegment closedSeg = new NativeSegment(8);
      Addr ca = closedSeg.addr(0);
      closedSeg.close();
      refuses(IllegalStateException.class, "count closed segment",
          () -> ByteStringPrimitives.count(ca, 1, 9));
      // Overflow-shaped span: token near MAX on static owner refuses, no wrap-fit.
      refuses(IndexOutOfBoundsException.class, "static token overflow span",
          () -> ByteStringPrimitives.maximum(Addr.staticBytes(new byte[]{1}).plus(Long.MAX_VALUE), 1));
    } catch (Throwable t) {
      t.printStackTrace(System.out);
      total++; System.out.println("FAIL(threw): " + t);
    }
    System.out.println("ByteStringPrimitives49Check: " + passed + "/" + total + " assertions passed");
    if (passed != total) System.exit(1);
  }
}
