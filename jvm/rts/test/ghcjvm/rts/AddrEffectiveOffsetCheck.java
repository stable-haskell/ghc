// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;
import java.lang.foreign.ValueLayout;

/**
 * D-011 effective-offset regression (bounded).
 *
 * <p>Rule under test: the effective address {@code token + offset} must be
 * overflow-checked — it must refuse, never silently wrap. The fixed
 * behaviour asserted here is:
 *
 * <ul>
 *   <li>STATIC {@code readCharOff}: overflow refuses with
 *       {@code IllegalStateException} (same family as every other
 *       {@code indexCharOffAddr#} refusal in {@link Addr#readCharOff}).
 *   <li>NATIVE {@code readInt8Off}/{@code writeInt8Off}: overflow refuses
 *       with {@code IndexOutOfBoundsException} (same family as the
 *       {@code byteAddress} overflow guard and every FFM span fault), and a
 *       refused write leaves the segment unchanged.
 * </ul>
 *
 * <p>RED prediction on the OLD code: {@code Addr#readCharOff} computes the
 * static index with unchecked {@code token + offset}, so
 * {@code staticBytes(...).plus(Long.MIN_VALUE).readCharOff(Long.MIN_VALUE)}
 * wraps to index 0 and returns byte 0 instead of refusing. Likewise the
 * NATIVE {@code readInt8Off}/{@code writeInt8Off} paths add
 * {@code token + offset} unchecked before the FFM span check, so
 * {@code Addr.nativeAddr(seg, Long.MIN_VALUE).readInt8Off(Long.MIN_VALUE)}
 * wraps to offset 0 and reads byte 0 (the write stores byte 0) instead of
 * refusing. The RED predictions above describe the old-code behavior; the
 * cases below are wired into {@code make rts-addr-effective-offset-check}
 * and passing.
 *
 * <p>GREEN expectation after the fix: every {@code *-overflow-*} case below
 * refuses with its stated family; all in-span, terminator, span-bound, and
 * ordering cases behave exactly as on the old code. These are safety/profile
 * tests, not GHC compatibility PASS: native GHC invalid-pointer overflow is
 * NOT an oracle. PURE profile is excluded: no chained-plus wrap success is
 * asserted as contract anywhere in this file.
 */
public final class AddrEffectiveOffsetCheck {
  private AddrEffectiveOffsetCheck() {}

  private static int checks;

  public static void main(String[] args) {
    run();
  }

  private static void run() {
    staticCases();
    nativeCases();
    orderingCases();
    System.out.println("ok AddrEffectiveOffsetCheck (" + checks + " checks)");
  }

  // (1) STATIC readCharOff: overflow, in-span, terminator, true bounds.
  private static void staticCases() {
    Addr base = Addr.staticBytes(new byte[] {'A', 'B', 'C'});

    // Overflow wraps to a valid index on old code (reads byte 0 / byte 1);
    // the fix refuses. Family-only: the fixed diagnostic text is new, so no
    // message string is asserted here.
    refusedFamily("static-char-min-plus-min-overflow",
        () -> base.plus(Long.MIN_VALUE).readCharOff(Long.MIN_VALUE));
    refusedFamily("static-char-min-plus-min-overflow-one",
        () -> base.plus(Long.MIN_VALUE + 1).readCharOff(Long.MIN_VALUE));

    // In-range loads, unchanged by the fix.
    check("static-char-zero", base.readCharOff(0) == 'A');
    check("static-char-two", base.readCharOff(2) == 'C');
    check("static-char-shifted-positive", base.plus(1).readCharOff(1) == 'C');
    // Valid negative offset landing in span.
    check("static-char-negative-in-span", base.plus(1).readCharOff(-1) == 'A');

    // Terminator rule: index == len reads NUL, including from a shifted base.
    check("static-char-terminator", base.readCharOff(3) == '\0');
    check("static-char-shifted-terminator", base.plus(3).readCharOff(0) == '\0');

    // True before/past-span failures (refuse on old and new code alike).
    refused("static-char-before-span", () -> base.readCharOff(-1));
    refused("static-char-past-terminator", () -> base.readCharOff(4));
    refused("static-char-negative-base", () -> base.plus(-1).readCharOff(0));
    refused("static-char-base-past-terminator", () -> base.plus(5).readCharOff(0));
    // Positive wrap lands out of span on old code too (still refused).
    refused("static-char-positive-add-overflow", () -> base.plus(Long.MAX_VALUE).readCharOff(1));
  }

  // (2) NATIVE readInt8Off/writeInt8Off over sentinel bytes.
  private static void nativeCases() {
    try (NativeSegment seg = new NativeSegment(8)) {
      byte[] sentinel = {0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, (byte) 0x80};
      for (int i = 0; i < sentinel.length; i++) {
        seg.setByte(i, sentinel[i]);
      }
      Addr base = seg.addr(0);

      // Normal loads, signed-byte semantics, negative in-span offset.
      check("native-int8-zero", base.readInt8Off(0) == 0x11);
      check("native-int8-signed", base.readInt8Off(7) == (byte) 0x80);
      check("native-int8-negative-in-span", seg.addr(3).readInt8Off(-3) == 0x11);
      check("native-int8-shifted-negative", base.plus(1).readInt8Off(-1) == 0x11);

      // Normal store round-trips and restores the sentinel.
      base.writeInt8Off(0, (byte) 0x7F);
      check("native-int8-write", base.readInt8Off(0) == (byte) 0x7F);
      base.writeInt8Off(0, (byte) 0x11);
      bytesEqual("native-int8-restore", sentinel, snapshot(seg.segment()));

      // Overflow wraps to offset 0 on old code (reads/writes byte 0);
      // the fix refuses with IndexOutOfBoundsException.
      byte[] before = snapshot(seg.segment());
      bounds("native-int8-min-plus-min-overflow-read",
          () -> Addr.nativeAddr(seg, Long.MIN_VALUE).readInt8Off(Long.MIN_VALUE));
      bytesEqual("native-int8-overflow-read-preserves", before, snapshot(seg.segment()));
      bounds("native-int8-min-plus-min-overflow-write",
          () -> Addr.nativeAddr(seg, Long.MIN_VALUE).writeInt8Off(Long.MIN_VALUE, (byte) 0x7F));
      bytesEqual("native-int8-overflow-write-preserves", before, snapshot(seg.segment()));

      // Non-overflow FFM span bounds: no synthetic terminator at end,
      // negative offsets refused, overruns refused without mutation.
      bounds("native-int8-no-synthetic-terminator", () -> base.readInt8Off(8));
      bounds("native-int8-negative-offset", () -> base.readInt8Off(-1));
      bounds("native-int8-write-past-end", () -> base.writeInt8Off(8, (byte) 1));
      bytesEqual("native-int8-span-write-preserves", before, snapshot(seg.segment()));
      bounds("native-int8-positive-add-overflow",
          () -> Addr.nativeAddr(seg, Long.MAX_VALUE).readInt8Off(1));

      check("native-int8-owner-open", !seg.isClosed());
    }
  }

  // (3) Ordering unchanged: closed-owner and wrong-profile refusals win.
  private static void orderingCases() {
    // Closed owner wins over arithmetic/span checks: even the overflowing
    // effective offset below refuses as IllegalStateException, never
    // IndexOutOfBoundsException.
    NativeSegment closedStorage = new NativeSegment(4);
    Addr closedOverflow = Addr.nativeAddr(closedStorage, Long.MIN_VALUE);
    Addr closedBase = closedStorage.addr(0);
    closedStorage.close();
    check("ordering-closed-cleanup", closedStorage.isClosed());
    refused("ordering-closed-beats-overflow-read",
        () -> closedOverflow.readInt8Off(Long.MIN_VALUE));
    refused("ordering-closed-beats-overflow-write",
        () -> closedOverflow.writeInt8Off(Long.MIN_VALUE, (byte) 1));
    refused("ordering-closed-beats-span-read", () -> closedBase.readInt8Off(0));
    refused("ordering-closed-beats-span-write",
        () -> closedBase.writeInt8Off(0, (byte) 1));

    // Wrong profiles refused before access (families from source, with the
    // established REFUSED: diagnostic prefix).
    refused("ordering-pure-int8-read", () -> Addr.pure(0).readInt8Off(0));
    refused("ordering-pure-int8-write", () -> Addr.pure(0).writeInt8Off(0, (byte) 1));
    refused("ordering-managed-int8-read", () -> Addr.managedAddr(new Object()).readInt8Off(0));
    refused("ordering-static-int8-write",
        () -> Addr.staticBytes(new byte[] {'A'}).writeInt8Off(0, (byte) 1));
    refused("ordering-pure-char-read", () -> Addr.pure(0).readCharOff(0));
    refused("ordering-managed-char-read",
        () -> Addr.managedAddr(new Object()).readCharOff(0));
  }

  private static byte[] snapshot(MemorySegment segment) {
    byte[] bytes = new byte[(int) segment.byteSize()];
    for (int i = 0; i < bytes.length; i++) {
      bytes[i] = segment.get(ValueLayout.JAVA_BYTE, i);
    }
    return bytes;
  }

  private static void bytesEqual(String name, byte[] expected, byte[] actual) {
    if (!java.util.Arrays.equals(expected, actual)) {
      throw new AssertionError(name + ": segment mutated");
    }
    checks++;
  }

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void bounds(String name, Runnable operation) {
    try {
      operation.run();
    } catch (IndexOutOfBoundsException expected) {
      checks++;
      System.out.println("ok " + name);
      return;
    } catch (Throwable failure) {
      throw new AssertionError(
          name + ": expected IndexOutOfBoundsException got " + failure, failure);
    }
    throw new AssertionError(name + ": expected IndexOutOfBoundsException, none thrown");
  }

  // Established refusal paths: family plus the REFUSED: prefix already
  // present in Addr source diagnostics.
  private static void refused(String name, Runnable operation) {
    try {
      operation.run();
    } catch (IllegalStateException expected) {
      if (expected.getMessage() != null && expected.getMessage().startsWith("REFUSED:")) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": REFUSED prefix missing: " + expected.getMessage());
    } catch (Throwable failure) {
      throw new AssertionError(
          name + ": expected IllegalStateException got " + failure, failure);
    }
    throw new AssertionError(name + ": expected IllegalStateException, none thrown");
  }

  // New overflow-refusal paths: exact family only. The fixed diagnostic text
  // does not exist in the old source, so no message string is asserted.
  private static void refusedFamily(String name, Runnable operation) {
    try {
      operation.run();
    } catch (IllegalStateException expected) {
      checks++;
      System.out.println("ok " + name);
      return;
    } catch (Throwable failure) {
      throw new AssertionError(
          name + ": expected IllegalStateException got " + failure, failure);
    }
    throw new AssertionError(name + ": expected IllegalStateException, none thrown");
  }
}
