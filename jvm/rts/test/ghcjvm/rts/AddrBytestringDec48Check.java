// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.ValueLayout;
import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;

/**
 * Bytestring ASCII dec/hex regression (dec48).
 *
 * <p>Regression: the pinned {@code _hs_bytestring_*_dec} /
 * {@code _hs_bytestring_*_hex} foreign calls had no RTS buffer writers, so
 * production lowering refused them. The fix adds the {@code Addr} instance
 * writers exercised here through their public API: each returns the address
 * one past the last byte written (padded rows return {@code void}).
 *
 * <p>Positive: signed min/max, unsigned max, zero, lowercase hex, padded9/18
 * including over-width renderings. Negative: out-of-span, negative-token,
 * closed-owner, and wrong-profile destinations refuse before any byte lands.
 */
public final class AddrBytestringDec48Check {
  private AddrBytestringDec48Check() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static NativeSegment dotted(int size) {
    NativeSegment seg = new NativeSegment(size);
    for (int i = 0; i < size; i++) {
      seg.setByte(i, (byte) '.');
    }
    return seg;
  }

  private static String text(NativeSegment seg, int from, int to) {
    StringBuilder sb = new StringBuilder();
    for (int i = from; i < to; i++) {
      sb.append((char) seg.segment().get(ValueLayout.JAVA_BYTE, i));
    }
    return sb.toString();
  }

  private static void dec(String name, String expected, long value,
      Function<Addr, Addr> call) {
    try (NativeSegment seg = dotted(32)) {
      Addr end = call.apply(seg.addr(0));
      String got = text(seg, 0, expected.length());
      check(name, expected.equals(got) && end.token == expected.length(),
          "expected [" + expected + "]@" + expected.length() + " got [" + got
              + "]@" + end.token);
    }
  }

  private static void padded(String name, String expected, long value,
      java.util.function.Consumer<Addr> call) {
    try (NativeSegment seg = dotted(32)) {
      call.accept(seg.addr(0));
      String got = text(seg, 0, expected.length());
      check(name, expected.equals(got) && text(seg, expected.length(), expected.length() + 1)
          .equals("."), "expected [" + expected + "] got [" + got + "]");
    }
  }

  private static void refused(String name, Runnable call) {
    boolean refused;
    try {
      call.run();
      refused = false;
    } catch (RuntimeException e) {
      refused = true;
    }
    check(name, refused, "accepted");
  }

  public static void main(String[] args) {
    // Positive: pointer-returning rows.
    dec("int-dec-zero", "0", 0, a -> Addr.intDec(0, a));
    dec("int-dec-negative", "-42", -42, a -> Addr.intDec(-42, a));
    dec("int-dec-min", "-2147483648", Integer.MIN_VALUE, a -> Addr.intDec(Integer.MIN_VALUE, a));
    dec("int-dec-max", "2147483647", Integer.MAX_VALUE, a -> Addr.intDec(Integer.MAX_VALUE, a));
    dec("ll-int-dec-min", "-9223372036854775808", Long.MIN_VALUE,
        a -> Addr.longLongIntDec(Long.MIN_VALUE, a));
    dec("ll-int-dec-max", "9223372036854775807", Long.MAX_VALUE,
        a -> Addr.longLongIntDec(Long.MAX_VALUE, a));
    dec("uint-dec-max", "4294967295", 0xFFFF_FFFFL, a -> Addr.uintDec(0xFFFF_FFFFL, a));
    dec("uint-dec-masked", "4294967295", -1L, a -> Addr.uintDec(-1L, a));
    dec("uint-hex-zero", "0", 0, a -> Addr.uintHex(0, a));
    dec("uint-hex-lower", "dead", 0xDEAD, a -> Addr.uintHex(0xDEAD, a));
    dec("uint-hex-max", "ffffffff", 0xFFFF_FFFFL, a -> Addr.uintHex(0xFFFF_FFFFL, a));
    dec("ll-uint-dec-max", "18446744073709551615", -1L, a -> Addr.longLongUintDec(-1L, a));
    dec("ll-uint-hex-max", "ffffffffffffffff", -1L, a -> Addr.longLongUintHex(-1L, a));
    dec("ll-uint-hex-zero", "0", 0, a -> Addr.longLongUintHex(0, a));

    try (NativeSegment seg = dotted(8)) { // interior base leaves prefix untouched
      Addr end = Addr.intDec(7, seg.addr(3));
      check("int-dec-offset-base",
          text(seg, 0, 8).equals("...7....") && end.token == 4,
          "got [" + text(seg, 0, 8) + "]@" + end.token);
    }

    padded("padded9-positive", "000000042", 42, a -> Addr.intDecPadded9(42, a)); // padded rows
    padded("padded9-max", "999999999", 999999999, a -> Addr.intDecPadded9(999999999, a));
    padded("padded18-zero", "000000000000000000", 0, a -> Addr.longLongIntDecPadded18(0, a));
    padded("padded18-max", "999999999999999999", 999999999999999999L,
        a -> Addr.longLongIntDecPadded18(999999999999999999L, a));
    try (NativeSegment seg = dotted(20)) {
      Addr base = seg.addr(0);
      refused("negative padded9", () -> Addr.intDecPadded9(-1, base));
      refused("overflow padded9", () -> Addr.intDecPadded9(1000000000, base));
      refused("negative padded18", () -> Addr.longLongIntDecPadded18(Long.MIN_VALUE, base));
      refused("overflow padded18", () -> Addr.longLongIntDecPadded18(1000000000000000000L, base));
      check("invalid-padding-no-write", text(seg, 0, 20).equals(".".repeat(20)), "buffer changed");
      check("memchr-first", Addr.memchr(base, 302, 20).token == base.token, "wrong index");
      check("memchr-miss", Addr.memchr(base, 0, 20) == Addr.nullAddr(), "missing null");
      refused("negative memchr", () -> Addr.memchr(base, 1, -1));
    }

    // Negative: out-of-span refuses with no bytes written.
    try (NativeSegment seg = dotted(4)) {
      refused("oob-int-dec", () -> Addr.intDec(12345, seg.addr(2)));
      check("oob-int-dec-preserves", text(seg, 0, 4).equals("...."),
          "got [" + text(seg, 0, 4) + "]");
      refused("oob-padded18", () -> Addr.longLongIntDecPadded18(1, seg.addr(0)));
      check("oob-padded18-preserves", text(seg, 0, 4).equals("...."),
          "got [" + text(seg, 0, 4) + "]");
      refused("oob-negative-token", () -> Addr.uintHex(0xFF, seg.addr(0).plus(-1)));
    }

    // Negative: wrong profile / closed owner refuse.
    refused("pure-int-dec", () -> Addr.intDec(1, Addr.pure(0)));
    refused("static-int-dec", () -> Addr.intDec(1, Addr.staticBytes(new byte[] {'.'})));
    refused("managed-int-dec", () -> Addr.intDec(1, Addr.managedAddr(new Object())));
    NativeSegment closed = new NativeSegment(8);
    Addr closedAddr = closed.addr(0);
    closed.close();
    refused("closed-int-dec", () -> Addr.intDec(1, closedAddr));
    refused("closed-padded9", () -> Addr.intDecPadded9(1, closedAddr));

    System.out.println("ok AddrBytestringDec48Check (" + passed + " checks)");
    if (!FAILURES.isEmpty()) {
      System.out.println("FAIL AddrBytestringDec48Check: " + FAILURES);
      System.exit(1);
    }
  }
}
