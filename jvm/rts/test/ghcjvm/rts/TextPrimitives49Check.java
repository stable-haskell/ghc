// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * TextPrimitives49Check: regression + positive + negative triad for
 * {@link TextPrimitives} (pinned text-2.1.3 cbits measured through the
 * public Java signatures only).
 *
 * <p>Regression pins the byte-vs-codepoint and signed-count distinctions
 * a naive port gets wrong, plus fail-before-mutation on reverse:
 * {@code measureOff} past the end returns the negated code-point total
 * (-5), never a byte count; a continuation byte is not a code point for
 * {@code measureOff} but is a findable byte for {@code memchr};
 * {@code memchr} answers relative to {@code off}; a malformed reverse
 * source refuses with the destination byte-identical.
 *
 * <p>Positives cover 1/2/3/4-byte sequences, offset slices, empty spans,
 * ASCII prefixes on ByteArray/STATIC/NATIVE spans, and multi-byte
 * reversal including an aliased in-place reversal. Negatives cover
 * bounds overflow, unsigned counts, out-of-range needles, truncated and
 * stray/bad continuations, frozen or short destinations, nulls, and
 * unsupported/cross-profile/reversed {@code isAscii} addresses.
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.TextPrimitives49Check}
 */
public final class TextPrimitives49Check {
  private TextPrimitives49Check() {}

  private static int checks;

  // "a" + U+00E9 (2B) + U+20AC (3B) + U+1F600 (4B) + "b": 11 bytes, 5 code points.
  private static final byte[] MIXED = {
    0x61, (byte) 0xC3, (byte) 0xA9, (byte) 0xE2, (byte) 0x82, (byte) 0xAC,
    (byte) 0xF0, (byte) 0x9F, (byte) 0x98, (byte) 0x80, 0x62,
  };

  public static void main(String[] args) {
    measureOffCases();
    memchrCases();
    isAsciiCases();
    reverseCases();
    System.out.println("ok TextPrimitives49Check (" + checks + " checks)");
  }

  private static void measureOffCases() {
    ByteArray arr = array(MIXED);
    eq("measure-cnt0", 0, TextPrimitives.measureOff(arr, 0, 11, 0));
    eq("measure-cnt1-ascii", 1, TextPrimitives.measureOff(arr, 0, 11, 1));
    eq("measure-cnt2-multibyte", 3, TextPrimitives.measureOff(arr, 0, 11, 2));
    eq("measure-cnt3-multibyte", 6, TextPrimitives.measureOff(arr, 0, 11, 3));
    eq("measure-cnt4-multibyte", 10, TextPrimitives.measureOff(arr, 0, 11, 4));
    eq("measure-cnt5-exact-end", 11, TextPrimitives.measureOff(arr, 0, 11, 5));
    // Regression: short span returns -codepoints, not -bytes, not -lacking.
    eq("measure-cnt6-negative-total", -5, TextPrimitives.measureOff(arr, 0, 11, 6));
    eq("measure-cnt100-negative-total", -5, TextPrimitives.measureOff(arr, 0, 11, 100));
    eq("measure-slice-cnt2", 5, TextPrimitives.measureOff(arr, 1, 10, 2));
    eq("measure-slice-short", -4, TextPrimitives.measureOff(arr, 1, 10, 99));
    eq("measure-empty-cnt3", 0, TextPrimitives.measureOff(arr, 0, 0, 3));
    eq("measure-empty-cnt0", 0, TextPrimitives.measureOff(arr, 11, 0, 0));
    // A satisfied count stops before a later malformed tail (C consumption).
    ByteArray tailBad = array(new byte[] {0x61, (byte) 0xC3});
    eq("measure-stops-before-tail", 1, TextPrimitives.measureOff(tailBad, 0, 2, 1));

    eq("measure-max-csize", -5, TextPrimitives.measureOff(arr, 0, 11, -1L));
    bounds("measure-negative-off", () -> TextPrimitives.measureOff(arr, -1, 11, 1));
    bounds("measure-negative-len", () -> TextPrimitives.measureOff(arr, 0, -1, 1));
    bounds("measure-span-past-end", () -> TextPrimitives.measureOff(arr, 1, 11, 1));
    bounds("measure-off-past-end", () -> TextPrimitives.measureOff(arr, 12, 0, 0));
    refused("measure-null", () -> TextPrimitives.measureOff(null, 0, 0, 0));
    refused("measure-truncated", () -> TextPrimitives.measureOff(tailBad, 0, 2, 2));
    refused("measure-stray-continuation",
        () -> TextPrimitives.measureOff(array(new byte[] {(byte) 0x80}), 0, 1, 1));
    refused("measure-bad-continuation",
        () -> TextPrimitives.measureOff(array(new byte[] {(byte) 0xC3, 0x28}), 0, 2, 1));
  }

  private static void memchrCases() {
    ByteArray arr = array(MIXED);
    // Regression: continuation bytes are findable bytes; result is off-relative.
    eq("memchr-continuation-byte", 9, TextPrimitives.memchr(arr, 0, 11, 0x80));
    eq("memchr-relative-to-off", 6, TextPrimitives.memchr(arr, 3, 8, 0x80));
    eq("memchr-first-byte", 0, TextPrimitives.memchr(arr, 0, 11, 0x61));
    eq("memchr-lead-byte", 6, TextPrimitives.memchr(arr, 0, 11, 0xF0));
    eq("memchr-absent", -1, TextPrimitives.memchr(arr, 0, 11, 0xFF));
    eq("memchr-before-slice-missed", -1, TextPrimitives.memchr(arr, 3, 3, 0xC3));
    eq("memchr-empty", -1, TextPrimitives.memchr(arr, 0, 0, 0x61));

    bounds("memchr-needle-256", () -> TextPrimitives.memchr(arr, 0, 11, 256));
    bounds("memchr-needle-negative", () -> TextPrimitives.memchr(arr, 0, 11, -1));
    bounds("memchr-span-past-end", () -> TextPrimitives.memchr(arr, 0, 12, 0x61));
    bounds("memchr-negative-off", () -> TextPrimitives.memchr(arr, -1, 1, 0x61));
    refused("memchr-null", () -> TextPrimitives.memchr(null, 0, 0, 0x61));
  }

  private static void isAsciiCases() {
    ByteArray mixed = array(MIXED);
    eq("ascii-offset-mixed", 1, TextPrimitives.isAsciiOffset(mixed, 0, 11));
    eq("ascii-offset-at-lead", 0, TextPrimitives.isAsciiOffset(mixed, 1, 10));
    eq("ascii-offset-all", 4,
        TextPrimitives.isAsciiOffset(array(new byte[] {0x61, 0x62, 0x00, 0x7F}), 0, 4));
    eq("ascii-offset-empty", 0, TextPrimitives.isAsciiOffset(mixed, 11, 0));
    eq("ascii-offset-stops-at-continuation", 1,
        TextPrimitives.isAsciiOffset(array(new byte[] {0x61, (byte) 0x80}), 0, 2));

    Addr statik = Addr.staticBytes(new byte[] {0x61, 0x62, (byte) 0xC3, 0x63});
    eq("ascii-static-prefix", 2, TextPrimitives.isAscii(statik, statik.plus(4)));
    eq("ascii-static-slice", 1, TextPrimitives.isAscii(statik.plus(1), statik.plus(4)));
    eq("ascii-static-empty", 0, TextPrimitives.isAscii(statik.plus(2), statik.plus(2)));

    try (NativeSegment seg = new NativeSegment(4)) {
      seg.setByte(0, (byte) 'a');
      seg.setByte(1, (byte) 'b');
      seg.setByte(2, (byte) 0xC3);
      seg.setByte(3, (byte) 'c');
      eq("ascii-native-prefix", 2, TextPrimitives.isAscii(seg.addr(0), seg.addr(4)));
      eq("ascii-native-slice", 0, TextPrimitives.isAscii(seg.addr(2), seg.addr(4)));
      bounds("ascii-native-end-past-owner",
          () -> TextPrimitives.isAscii(seg.addr(0), seg.addr(5)));
      bounds("ascii-native-reversed",
          () -> TextPrimitives.isAscii(seg.addr(3), seg.addr(1)));
    }

    bounds("ascii-offset-span-past-end", () -> TextPrimitives.isAsciiOffset(mixed, 0, 12));
    bounds("ascii-offset-negative-off", () -> TextPrimitives.isAsciiOffset(mixed, -1, 1));
    refused("ascii-offset-null", () -> TextPrimitives.isAsciiOffset(null, 0, 0));
    refused("ascii-null-start", () -> TextPrimitives.isAscii(null, statik));
    refused("ascii-null-end", () -> TextPrimitives.isAscii(statik, null));
    refused("ascii-pure", () -> TextPrimitives.isAscii(Addr.pure(0), Addr.pure(4)));
    refused("ascii-managed",
        () -> TextPrimitives.isAscii(Addr.managedAddr(new Object()),
            Addr.managedAddr(new Object())));
    refused("ascii-cross-profile", () -> TextPrimitives.isAscii(statik, Addr.pure(4)));
    refused("ascii-distinct-static-owners",
        () -> TextPrimitives.isAscii(statik,
            Addr.staticBytes(new byte[] {0x61}).plus(1)));
    bounds("ascii-static-end-past-owner",
        () -> TextPrimitives.isAscii(statik, statik.plus(5)));
    bounds("ascii-static-reversed",
        () -> TextPrimitives.isAscii(statik.plus(3), statik.plus(1)));

    NativeSegment closed = new NativeSegment(2);
    Addr closedStart = closed.addr(0);
    Addr closedEnd = closed.addr(2);
    closed.close();
    refused("ascii-native-closed", () -> TextPrimitives.isAscii(closedStart, closedEnd));
  }

  private static void reverseCases() {
    ByteArray src = array(MIXED);
    ByteArray dst = new ByteArray(11);
    TextPrimitives.reverse(dst, src, 0, 11);
    bytes("reverse-mixed",
        new byte[] {0x62, (byte) 0xF0, (byte) 0x9F, (byte) 0x98, (byte) 0x80,
          (byte) 0xE2, (byte) 0x82, (byte) 0xAC, (byte) 0xC3, (byte) 0xA9, 0x61},
        payload(dst));

    ByteArray sliceDst = new ByteArray(5);
    TextPrimitives.reverse(sliceDst, src, 1, 5);
    bytes("reverse-slice",
        new byte[] {(byte) 0xE2, (byte) 0x82, (byte) 0xAC, (byte) 0xC3, (byte) 0xA9},
        payload(sliceDst));

    ByteArray emptyDst = array(new byte[] {0x55});
    TextPrimitives.reverse(emptyDst, src, 4, 0);
    bytes("reverse-empty-noop", new byte[] {0x55}, payload(emptyDst));

    ByteArray self = array(new byte[] {0x61, (byte) 0xC3, (byte) 0xA9, 0x62});
    TextPrimitives.reverse(self, self, 0, 4);
    bytes("reverse-in-place",
        new byte[] {0x62, (byte) 0xC3, (byte) 0xA9, 0x61}, payload(self));

    // Regression: malformed sources refuse before any store.
    byte[] sentinel = {0x11, 0x22, 0x33, 0x44};
    ByteArray guarded = array(sentinel.clone());
    refused("reverse-truncated",
        () -> TextPrimitives.reverse(guarded, array(new byte[] {(byte) 0xC3}), 0, 1));
    bytes("reverse-truncated-preserves", sentinel, payload(guarded));
    refused("reverse-stray-continuation",
        () -> TextPrimitives.reverse(guarded, array(new byte[] {(byte) 0x80}), 0, 1));
    bytes("reverse-stray-preserves", sentinel, payload(guarded));
    refused("reverse-bad-continuation",
        () -> TextPrimitives.reverse(guarded,
            array(new byte[] {(byte) 0xE2, (byte) 0x82, 0x28}), 0, 3));
    bytes("reverse-bad-continuation-preserves", sentinel, payload(guarded));

    refused("reverse-frozen-dst",
        () -> TextPrimitives.reverse(new ByteArray(4).freeze(), src, 0, 4));
    bounds("reverse-dst-short",
        () -> TextPrimitives.reverse(new ByteArray(3), src, 0, 4));
    bounds("reverse-src-span-past-end",
        () -> TextPrimitives.reverse(new ByteArray(11), src, 1, 11));
    bounds("reverse-negative-len",
        () -> TextPrimitives.reverse(new ByteArray(4), src, 0, -1));
    refused("reverse-null-dst", () -> TextPrimitives.reverse(null, src, 0, 1));
    refused("reverse-null-src", () -> TextPrimitives.reverse(new ByteArray(1), null, 0, 1));
  }

  private static ByteArray array(byte[] bytes) {
    ByteArray arr = new ByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      arr.writeInt8(i, bytes[i]);
    }
    return arr;
  }

  private static byte[] payload(ByteArray arr) {
    byte[] out = new byte[arr.length()];
    for (int i = 0; i < out.length; i++) {
      out[i] = arr.readInt8(i);
    }
    return out;
  }

  private static void eq(String name, long want, long got) {
    checks++;
    if (want != got) {
      throw new AssertionError(name + ": want " + want + ", got " + got);
    }
    System.out.println("ok " + name);
  }

  private static void bytes(String name, byte[] want, byte[] got) {
    checks++;
    if (!java.util.Arrays.equals(want, got)) {
      throw new AssertionError(name + ": want " + java.util.Arrays.toString(want)
          + ", got " + java.util.Arrays.toString(got));
    }
    System.out.println("ok " + name);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void bounds(String name, ThrowingRunnable action) {
    expect(name, IndexOutOfBoundsException.class, action);
  }

  private static void refused(String name, ThrowingRunnable action) {
    expect(name, IllegalStateException.class, action);
  }

  private static void expect(String name, Class<? extends Throwable> type,
      ThrowingRunnable action) {
    checks++;
    try {
      action.run();
    } catch (Throwable t) {
      if (type.isInstance(t)) {
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": wrong refusal " + t, t);
    }
    throw new AssertionError(name + ": no refusal");
  }
}
