// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Triad for {@link Utf8Primitives#isValidUtf8(Object, long)} (pinned
 * bytestring-0.12.2.0 {@code bytestring_is_valid_utf8}).
 *
 * <p>Regression: the {@code ByteArray#} import ({@code cIsValidUtf8BA}) had
 * no RTS entry accepting a {@code ByteArray} carrier — only raw
 * {@code Addr} spans validated. A genuine {@code ByteArray} holding a
 * surrogate half must answer {@code 0} (invalid), never refuse, and a
 * genuine 4-byte sequence must answer {@code 1}.
 *
 * <p>Positive: empty spans, ASCII incl. NUL/DEL, and the exact boundary
 * sequences of every UTF-8 width (min/max per width, U+D7FF, U+10FFFF) on
 * ByteArray, STATIC Addr, and NATIVE Addr carriers, incl. sub-spans whose
 * length cuts before trailing junk.
 *
 * <p>Negative: stray continuations, overlong forms, surrogates,
 * above-U+10FFFF and illegal leads, truncations (incl. by length), bad
 * continuation bytes answer {@code 0}; null/other carriers, negative or
 * over-span lengths, pure/managed/closed addresses refuse before returning a C verdict.
 *
 * <p>Run: {@code java -cp <rts-classes>:<test-classes>
 * ghcjvm.rts.Utf8Primitives49Check}.
 */
public final class Utf8Primitives49Check {
  private Utf8Primitives49Check() {}

  private static int checks;

  private static void check(String name, int want, int got) {
    if (want != got) {
      throw new AssertionError(name + ": want " + want + " got " + got);
    }
    checks++;
    System.out.println("ok utf49: " + name);
  }

  private static byte[] b(int... xs) {
    byte[] out = new byte[xs.length];
    for (int i = 0; i < xs.length; i++) {
      out[i] = (byte) xs[i];
    }
    return out;
  }

  private static ByteArray ba(byte[] bytes) {
    ByteArray arr = new ByteArray(bytes.length);
    for (int i = 0; i < bytes.length; i++) {
      arr.writeInt8(i, bytes[i]);
    }
    return arr;
  }

  private static void regression() {
    check("regression-ba-surrogate", 0,
        Utf8Primitives.isValidUtf8(ba(b(0xED, 0xA0, 0x80)), 3));
    check("regression-ba-4byte", 1,
        Utf8Primitives.isValidUtf8(ba(b(0xF0, 0x9F, 0x98, 0x80)), 4));
    ByteArray pinned = ByteArrayOps.newPinnedByteArray(3);
    pinned.writeInt8(0, (byte) 0xE2);
    pinned.writeInt8(1, (byte) 0x82);
    pinned.writeInt8(2, (byte) 0xAC);
    check("regression-pinned-ba", 1, Utf8Primitives.isValidUtf8(pinned, 3));
  }

  private static void positive() {
    byte[][] valid = {
      b(),
      b(0x00, 0x41, 0x7F),
      b(0xC3, 0xA9), b(0xDF, 0xBF),
      b(0xE0, 0xA0, 0x80), b(0xE2, 0x82, 0xAC), b(0xED, 0x9F, 0xBF),
      b(0xEE, 0x80, 0x80), b(0xEF, 0xBF, 0xBF),
      b(0xF0, 0x90, 0x80, 0x80), b(0xF4, 0x8F, 0xBF, 0xBF),
      b(0x61, 0xC3, 0xA9, 0xE2, 0x82, 0xAC, 0xF0, 0x9F, 0x98, 0x80, 0x7A),
    };
    for (int i = 0; i < valid.length; i++) {
      check("valid-ba-" + i, 1, Utf8Primitives.isValidUtf8(ba(valid[i]), valid[i].length));
      check("valid-static-" + i, 1,
          Utf8Primitives.isValidUtf8(Addr.staticBytes(valid[i]), valid[i].length));
    }
    // Length cuts before trailing junk: span stays valid.
    check("valid-ba-prefix", 1, Utf8Primitives.isValidUtf8(ba(b(0xC3, 0xA9, 0xFF)), 2));
    // Interior Addr span starting mid-buffer.
    Addr mid = Addr.staticBytes(b(0x58, 0x58, 0xC3, 0xA9, 0x59)).plus(2);
    check("valid-static-mid", 1, Utf8Primitives.isValidUtf8(mid, 2));
    // NATIVE carrier, interior offset.
    try (NativeSegment seg = new NativeSegment(6)) {
      byte[] data = b(0x58, 0xE0, 0xA0, 0x80, 0x59, 0x80);
      for (int i = 0; i < data.length; i++) {
        seg.setByte(i, data[i]);
      }
      check("valid-native-mid", 1,
          Utf8Primitives.isValidUtf8(Addr.nativeAddr(seg, 1), 3));
      check("valid-native-end0", 1,
          Utf8Primitives.isValidUtf8(Addr.nativeAddr(seg, 6), 0));
    }
    check("valid-ba-zero-len", 1, Utf8Primitives.isValidUtf8(ba(b(0xFF)), 0));
  }

  private static void negativeInvalid() {
    byte[][] invalid = {
      b(0x80), b(0xBF), b(0x61, 0x80),
      b(0xC0, 0x80), b(0xC1, 0xBF), b(0xE0, 0x9F, 0xBF), b(0xF0, 0x8F, 0xBF, 0xBF),
      b(0xED, 0xA0, 0x80), b(0xED, 0xBF, 0xBF),
      b(0xF4, 0x90, 0x80, 0x80), b(0xF5, 0x88, 0x98, 0xA0), b(0xFE), b(0xFF),
      b(0xC3), b(0xE2, 0x82), b(0xF0, 0x9F, 0x98),
      b(0xC3, 0x28), b(0xE2, 0x28, 0xAC), b(0xF0, 0x9F, 0x28, 0x80),
    };
    for (int i = 0; i < invalid.length; i++) {
      check("invalid-ba-" + i, 0, Utf8Primitives.isValidUtf8(ba(invalid[i]), invalid[i].length));
      check("invalid-static-" + i, 0,
          Utf8Primitives.isValidUtf8(Addr.staticBytes(invalid[i]), invalid[i].length));
    }
    // Truncation by the claimed length, not by the carrier end.
    check("invalid-ba-trunc-by-len", 0, Utf8Primitives.isValidUtf8(ba(b(0xE2, 0x82, 0xAC)), 2));
    try (NativeSegment seg = new NativeSegment(2)) {
      seg.setByte(0, (byte) 0xF5);
      seg.setByte(1, (byte) 0x80);
      check("invalid-native", 0,
          Utf8Primitives.isValidUtf8(Addr.nativeAddr(seg, 0), 2));
    }
  }

  private static void refuse(String label, Object carrier, long len) {
    try {
      int value = Utf8Primitives.isValidUtf8(carrier, len);
      throw new AssertionError(label + " returned " + value);
    } catch (IllegalArgumentException | IllegalStateException | IndexOutOfBoundsException expected) {
      // A nonzero C return value, including -1, would admit invalid data.
    }
  }

  private static void negativeRefused() {
    refuse("refuse-null", null, 0);
    refuse("refuse-byte-array", b(0x41), 1);
    refuse("refuse-string", "A", 1);
    refuse("refuse-ba-neg-len", ba(b(0x41)), -1);
    refuse("refuse-ba-over-len", ba(b(0x41)), 2);
    refuse("refuse-ba-max-len", ba(b(0x41)), Long.MAX_VALUE);
    refuse("refuse-addr-neg-len", Addr.staticBytes(b(0x41)), -1);
    refuse("refuse-addr-over-len", Addr.staticBytes(b(0x41)), 2);
    refuse("refuse-addr-base-past-end", Addr.staticBytes(b(0x41)).plus(2), 0);
    refuse("refuse-addr-neg-base", Addr.staticBytes(b(0x41)).plus(-1), 1);
    refuse("refuse-pure", Addr.pure(0), 0);
    refuse("refuse-managed", Addr.managedAddr(new Object()), 0);
    NativeSegment seg = new NativeSegment(2);
    Addr closed = Addr.nativeAddr(seg, 0);
    seg.close();
    refuse("refuse-closed-native", closed, 0);
    try (NativeSegment raw = new NativeSegment(1)) {
      refuse("refuse-raw-segment", raw, 0);
    }
  }

  public static void main(String[] args) {
    regression();
    positive();
    negativeInvalid();
    negativeRefused();
    System.out.println("Utf8Primitives49Check: " + checks + " checks passed");
  }
}
