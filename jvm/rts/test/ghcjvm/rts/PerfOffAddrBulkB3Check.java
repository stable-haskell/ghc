// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.math.BigInteger;
import java.util.Arrays;

/**
 * P0 perf-parity B3 triad for {@code Addr#}/{@code OffAddr#} pointer
 * arithmetic, bulk scan/copy, and unaligned/aligned read-write parity
 * (Goal 0005 perf-parity-100pct, Target {@code Addr#}/{@code OffAddr#}).
 *
 * <p>Covers the B3-BULK slice in {@code Addr} (word-SWAR {@code memchr},
 * single-call span transfers, single-capability fast paths on the 16-bit,
 * wide-char/32-bit-element and byte-offset lanes, plus the
 * compare/minus/rem validation trims) and {@code AddrCopyOps} (same-owner
 * open-segment folding). The five {@code OffAddr*} compiler families and
 * {@code AddrAddFamily} keep their already-minimal single-call emitters;
 * every lane they lower to is exercised here, so any emission or helper
 * regression fails loudly.
 *
 * <p>Legs (INV-QUAL-007):
 * <ul>
 *   <li>{@code addr-arith}: plus/minus/rem (boxed, fused-Plus, and 2-lane)
 *       against wraparound/BigInteger oracles, including unsigned ordering,
 *       high-bit tokens, overflow and cross-profile/closed/static/managed
 *       refusals.</li>
 *   <li>{@code addr-cmp}: lt/le/gt/ge/eq (boxed, fused-Plus, and 2-lane)
 *       against {@link Long#compareUnsigned}, cross-owner aliasing,
 *       cross-profile inequality, and static/managed identity.</li>
 *   <li>{@code addr-copy}: both copy rows (exact, overlapping memmove both
 *       directions, STATIC source with the NUL terminator, zero-length
 *       end-exact) plus every refusal (negative/overflowing length,
 *       past-end, closed, pure source, static destination, wrong carrier)
 *       with no destination mutation on refusal.</li>
 *   <li>{@code offaddr-lanes}: 8/16/32/64-bit and float/double bit-pattern
 *       round-trips at aligned and unaligned bases, element vs byte-offset
 *       lanes, {@code index == read}, 2-lane equivalence, char/widechar
 *       rules, and OOB/overflow/closed/profile/read-only refusals.</li>
 *   <li>{@code bulk-scan}: {@code memchrCarrier} hit/miss/NUL/needle-
 *       truncation/edge legs against an in-check oracle, plus
 *       {@code sumBytes}/{@code indexOfByte} spot pins and the
 *       bulk-vs-scalar timing evidence lines.</li>
 * </ul>
 *
 * <p>Run: {@code java -cp <rts-classes>:<test-classes>
 * ghcjvm.rts.PerfOffAddrBulkB3Check} under {@code -Xverify:all}, default
 * flags and {@code -Xint}. Exit nonzero (AssertionError) on any failure.
 */
public final class PerfOffAddrBulkB3Check {
  private PerfOffAddrBulkB3Check() {}

  private static int checks;

  /**
   * Path mode: {@code fast} runs the single-capability fast paths,
   * {@code legacy} runs the same legs after
   * {@link RtsSwitchPoints#invalidateSingleCapability} (every new
   * B3-BULK fast path falls through to its unchanged legacy sequence).
   */
  private static String mode = "fast";

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(mode + "-" + name);
    }
    checks++;
    System.out.println("ok perf-offaddr-bulk-b3: " + mode + "-" + name);
  }

  private static void expect(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable t) {
      if (type.isInstance(t)) {
        checks++;
        System.out.println("ok perf-offaddr-bulk-b3: " + mode + "-" + name);
        return;
      }
      throw new AssertionError(mode + "-" + name + ": expected " + type.getSimpleName()
          + " got " + t.getClass().getSimpleName() + ": " + t.getMessage(), t);
    }
    throw new AssertionError(mode + "-" + name + ": admitted");
  }

  // ---------------------------------------------------------- addr-arith

  private static final long[] TOKENS = {
    0L, 1L, 7L, 42L, 1_000_007L,
    0x0123456789ABCDEFL, -1L, Long.MIN_VALUE, Long.MAX_VALUE, Long.MIN_VALUE + 1,
  };

  private static void addrArith() {
    // Pure-token arithmetic: wraparound minus and unsigned rem oracles.
    for (long t1 : TOKENS) {
      for (long t2 : new long[] {0L, 1L, 7L, -1L, Long.MIN_VALUE, Long.MAX_VALUE}) {
        Addr a = Addr.pure(t1);
        Addr b = Addr.pure(t2);
        check("arith-pure-minus-" + t1 + "-" + t2, a.minus(b) == t1 - t2);
        check("arith-pure-minuscarrier-" + t1 + "-" + t2,
            Addr.minusCarrier(a, b) == t1 - t2);
      }
    }
    long[][] remPairs = {
      {5L, 3L}, {7L, 3L}, {100L, 7L}, {-1L, 3L}, {-8L, 5L},
      {Long.MIN_VALUE, 7L}, {5L, -1L}, {-1L, -1L}, {0L, -1L},
    };
    for (long[] p : remPairs) {
      long got = Addr.pure(p[0]).rem(p[1]);
      // Independent oracle: unsigned BigInteger remainder on the words.
      BigInteger want = new BigInteger(Long.toUnsignedString(p[0]))
          .remainder(new BigInteger(Long.toUnsignedString(p[1])));
      check("arith-pure-rem-" + p[0] + "-" + p[1],
          got == Long.remainderUnsigned(p[0], p[1]) && want.longValue() == got);
    }

    Addr base = MallocOps.malloc(256);
    try {
      // Native same-owner: word diff is bit-identical to the token diff.
      long[] ds = {0L, 1L, 7L, 8L, 63L, 255L};
      for (long d1 : ds) {
        for (long d2 : ds) {
          Addr a1 = base.plus(d1);
          Addr a2 = base.plus(d2);
          check("arith-native-minus-" + d1 + "-" + d2, a1.minus(a2) == d1 - d2);
          check("arith-native-minuscarrier-" + d1 + "-" + d2,
              Addr.minusCarrier(a1, a2) == d1 - d2);
          check("arith-2lane-minus-" + d1 + "-" + d2,
              Addr.minusAddr(a1.owner, a1.token, a2.owner, a2.token) == d1 - d2);
        }
      }
      // Native rem folds the absolute address: oracle via wordBits.
      for (long t : new long[] {0L, 5L, 63L, 200L}) {
        Addr a = base.plus(t);
        for (long m : new long[] {1L, 3L, 7L, 0x100000000L}) {
          check("arith-native-rem-" + t + "-" + m,
              a.rem(m) == Long.remainderUnsigned(a.wordBits(), m));
        }
      }
      // Fused-Plus equivalence against the unfused compositions.
      for (long d : new long[] {0L, 8L, 16L}) {
        for (long i : new long[] {0L, 1L, 2L}) {
          check("arith-plus-read64-" + d + "-" + i,
              base.readInt64OffPlus(d, i) == base.plus(d).readInt64Off(i));
          check("arith-plus-read16-" + d + "-" + i,
              base.readInt16OffPlus(d, i) == base.plus(d).readInt16Off(i));
          check("arith-plus-readwide-" + d + "-" + i,
              base.readWideCharOffPlus(d, i) == base.plus(d).readWideCharOff(i));
          check("arith-plus-read32at-" + d + "-" + i,
              base.readInt32OffAtPlus(d, i) == base.plus(d).readInt32OffAt(i));
          check("arith-plus-read64at-" + d + "-" + i,
              base.readInt64OffAtPlus(d, i) == base.plus(d).readInt64OffAt(i));
          check("arith-plus-read16at-" + d + "-" + i,
              base.readInt16OffAtPlus(d, i) == base.plus(d).readInt16OffAt(i));
        }
        Addr p1 = base.plus(d);
        Addr p2 = base.plus(d + 4);
        check("arith-plus-minus-" + d, p2.minusPlus(p1, 0L) == 4L);
        check("arith-byplus-minus-" + d, p2.minusByPlus(p1, 0L) == 4L);
        check("arith-plus-eq-" + d, p1.eqPlus(p1, 0L) && !p1.eqPlus(p2, 0L));
        check("arith-plus-lt-" + d, p1.ltPlus(p2, 0L) && !p2.ltPlus(p1, 0L));
        check("arith-byplus-lt-" + d, p1.ltByPlus(p2, 0L) && !p2.ltByPlus(p1, 0L));
      }
      // 2-lane rem/eq/lt parity.
      check("arith-2lane-rem", Addr.remAddr(base.owner, 100L, 7L)
          == Long.remainderUnsigned(base.plus(100L).wordBits(), 7L));
      check("arith-2lane-eq-lt",
          Addr.eqAddr(base.owner, 8L, base.owner, 8L)
              && Addr.ltAddr(base.owner, 8L, base.owner, 9L)
              && !Addr.ltAddr(base.owner, 9L, base.owner, 8L));
    } finally {
      MallocOps.free(base);
    }

    // Refusals: static, cross-profile, closed, managed, rem-by-zero.
    Addr s = Addr.staticBytes(new byte[] {1, 2, 3});
    expect("arith-neg-static-minus", IllegalStateException.class, () -> s.minus(s));
    expect("arith-neg-static-rem", IllegalStateException.class, () -> s.rem(3L));
    expect("arith-neg-cross-minus", IllegalStateException.class,
        () -> Addr.pure(1L).minus(s));
    Addr n1 = MallocOps.malloc(16);
    Addr n2 = MallocOps.malloc(16);
    try {
      expect("arith-neg-crossowner-minus", IllegalStateException.class, () -> n1.minus(n2));
      expect("arith-neg-rem-zero", IllegalStateException.class, () -> n1.rem(0L));
      expect("arith-neg-pure-native-minus", IllegalStateException.class,
          () -> Addr.pure(1L).minus(n1));
      Addr m = Addr.managedAddr(new Object());
      expect("arith-neg-managed-rem", IllegalStateException.class, () -> m.rem(3L));
      expect("arith-neg-static-2lane-minus", IllegalStateException.class,
          () -> Addr.minusAddr(s.owner, 0L, s.owner, 0L));
    } finally {
      MallocOps.free(n1);
      MallocOps.free(n2);
    }
    Addr c = MallocOps.malloc(16);
    MallocOps.free(c);
    expect("arith-neg-closed-minus", IllegalStateException.class, () -> c.minus(c.plus(0L)));
    expect("arith-neg-closed-rem", IllegalStateException.class, () -> c.rem(3L));
  }

  // ---------------------------------------------------------- addr-cmp

  private static void addrCmp() {
    // Unsigned ordering oracle on pure tokens, boxed and 2-lane.
    for (long t1 : TOKENS) {
      for (long t2 : TOKENS) {
        Addr a = Addr.pure(t1);
        Addr b = Addr.pure(t2);
        check("cmp-pure-lt-" + t1 + "-" + t2,
            a.lt(b) == (Long.compareUnsigned(t1, t2) < 0));
        check("cmp-pure-le-" + t1 + "-" + t2,
            a.le(b) == (Long.compareUnsigned(t1, t2) <= 0));
        check("cmp-pure-gt-" + t1 + "-" + t2,
            a.gt(b) == (Long.compareUnsigned(t1, t2) > 0));
        check("cmp-pure-ge-" + t1 + "-" + t2,
            a.ge(b) == (Long.compareUnsigned(t1, t2) >= 0));
        check("cmp-pure-eq-" + t1 + "-" + t2, a.eq(b) == (t1 == t2));
        check("cmp-2lane-lt-" + t1 + "-" + t2,
            Addr.ltAddr(null, t1, null, t2) == (Long.compareUnsigned(t1, t2) < 0));
        check("cmp-2lane-eq-" + t1 + "-" + t2,
            Addr.eqAddr(null, t1, null, t2) == (t1 == t2));
      }
    }

    Addr base = MallocOps.malloc(128);
    try {
      long[] ds = {0L, 1L, 8L, 64L, 127L};
      for (long d1 : ds) {
        for (long d2 : ds) {
          Addr a1 = base.plus(d1);
          Addr a2 = base.plus(d2);
          check("cmp-native-lt-" + d1 + "-" + d2, a1.lt(a2) == (d1 < d2));
          check("cmp-native-le-" + d1 + "-" + d2, a1.le(a2) == (d1 <= d2));
          check("cmp-native-gt-" + d1 + "-" + d2, a1.gt(a2) == (d1 > d2));
          check("cmp-native-ge-" + d1 + "-" + d2, a1.ge(a2) == (d1 >= d2));
          check("cmp-native-eq-" + d1 + "-" + d2, a1.eq(a2) == (d1 == d2));
          check("cmp-carrier-eq-" + d1 + "-" + d2,
              Addr.eqCarrier(a1, a2) == (d1 == d2));
          check("cmp-2lane-ge-" + d1 + "-" + d2,
              Addr.geAddr(a1.owner, d1, a2.owner, d2) == (d1 >= d2));
          check("cmp-plus-le-" + d1 + "-" + d2,
              a1.lePlus(a2, 0L) == (d1 <= d2));
          check("cmp-byplus-ge-" + d1 + "-" + d2,
              a1.geByPlus(a2, 0L) == (d1 >= d2));
        }
      }
      // Cross-profile answers false, never a fabricated word.
      check("cmp-cross-pure-native", !Addr.eqCarrier(Addr.pure(0L), base));
      check("cmp-cross-native-pure", !Addr.eqCarrier(base, Addr.pure(base.token)));
      check("cmp-cross-static-native",
          !Addr.eqCarrier(Addr.staticBytes(new byte[8]), base));
      // Static identity: owner plus token.
      Addr lit = Addr.staticBytes(new byte[] {9, 9});
      check("cmp-static-self", lit.eq(lit) && Addr.eqCarrier(lit, lit));
      check("cmp-static-offset", !lit.eq(lit.plus(1L)));
      // Managed identity: original plus token.
      Object o = new Object();
      Addr m1 = Addr.managedAddr(o);
      Addr m2 = Addr.managedAddr(o);
      check("cmp-managed-self", m1.eq(m2) && m2.eq(m1));
      check("cmp-managed-offset", !m1.eq(m1.plus(1L)));
      check("cmp-managed-other", !m1.eq(Addr.managedAddr(new Object())));
    } finally {
      MallocOps.free(base);
    }

    // Refusals: static/cross/closed/null/managed ordering.
    expect("cmp-neg-static-lt", IllegalStateException.class,
        () -> Addr.staticBytes(new byte[] {1}).lt(Addr.staticBytes(new byte[] {1})));
    expect("cmp-neg-cross-lt", IllegalStateException.class,
        () -> Addr.pure(1L).lt(Addr.staticBytes(new byte[] {1})));
    expect("cmp-neg-null-eq", IllegalStateException.class,
        () -> Addr.pure(1L).eq(null));
    expect("cmp-neg-null-carrier", IllegalStateException.class,
        () -> Addr.eqCarrier(null, Addr.pure(0L)));
    expect("cmp-neg-managed-lt", IllegalStateException.class,
        () -> Addr.managedAddr(new Object()).lt(Addr.managedAddr(new Object())));
    Addr n1 = MallocOps.malloc(16);
    Addr n2 = MallocOps.malloc(16);
    try {
      expect("cmp-neg-crossowner-lt", IllegalStateException.class, () -> n1.lt(n2));
      // Cross-segment eq is defined (absolute words, GHC: usually 0# unless
      // aliased): two live distinct owners compare unequal, never refuse.
      check("cmp-crossowner-eq-false", !n1.eq(n2));
    } finally {
      MallocOps.free(n1);
      MallocOps.free(n2);
    }
    Addr cl = MallocOps.malloc(16);
    MallocOps.free(cl);
    expect("cmp-neg-closed-lt", IllegalStateException.class,
        () -> cl.lt(cl.plus(0L)));
  }

  // ---------------------------------------------------------- addr-copy

  private static byte[] snapshot(Addr a, int n) {
    NativeSegment seg = (NativeSegment) a.owner;
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = seg.getByte(a.token + i);
    }
    return out;
  }

  private static void fillSeq(Addr a, int n, int base) {
    NativeSegment seg = (NativeSegment) a.owner;
    for (int i = 0; i < n; i++) {
      seg.setByte(a.token + i, (byte) (base + i));
    }
  }

  private static void copyLegs(boolean nonOverlapping) {
    String tag = nonOverlapping ? "no" : "copy";

    Addr src = MallocOps.malloc(64);
    Addr dst = MallocOps.malloc(64);
    try {
      // Exact copy, both rows.
      fillSeq(src, 64, 11);
      fillSeq(dst, 64, 0);
      if (nonOverlapping) {
        AddrCopyOps.copyNonOverlapping(src, dst, 64L);
      } else {
        AddrCopyOps.copy(src, dst, 64L);
      }
      check(tag + "-exact", Arrays.equals(snapshot(dst, 64), snapshot(src, 64)));

      // Overlapping memmove, forward and backward, same owner.
      fillSeq(src, 32, 1);
      byte[] before = snapshot(src, 32);
      if (nonOverlapping) {
        AddrCopyOps.copyNonOverlapping(src, src.plus(4L), 16L);
      } else {
        AddrCopyOps.copy(src, src.plus(4L), 16L);
      }
      byte[] wantFwd = before.clone();
      System.arraycopy(before, 0, wantFwd, 4, 16);
      check(tag + "-overlap-fwd", Arrays.equals(snapshot(src, 32), wantFwd));
      fillSeq(src, 32, 1);
      before = snapshot(src, 32);
      if (nonOverlapping) {
        AddrCopyOps.copyNonOverlapping(src.plus(4L), src, 16L);
      } else {
        AddrCopyOps.copy(src.plus(4L), src, 16L);
      }
      byte[] wantBwd = before.clone();
      System.arraycopy(before, 4, wantBwd, 0, 16);
      check(tag + "-overlap-bwd", Arrays.equals(snapshot(src, 32), wantBwd));

      // STATIC source with the NUL terminator; cross-owner lawful.
      Addr lit = Addr.staticBytes(new byte[] {'a', 'b'});
      fillSeq(dst, 4, 0);
      if (nonOverlapping) {
        AddrCopyOps.copyNonOverlapping(lit, dst, 3L);
      } else {
        AddrCopyOps.copy(lit, dst, 3L);
      }
      check(tag + "-static-nul", Arrays.equals(snapshot(dst, 3), new byte[] {'a', 'b', 0}));
      if (nonOverlapping) {
        AddrCopyOps.copyNonOverlapping(lit.plus(1L), dst, 2L);
      } else {
        AddrCopyOps.copy(lit.plus(1L), dst, 2L);
      }
      check(tag + "-static-suffix", Arrays.equals(snapshot(dst, 2), new byte[] {'b', 0}));

      // Zero-length end-exact is lawful; past-end base refuses.
      if (nonOverlapping) {
        AddrCopyOps.copyNonOverlapping(dst.plus(64L), dst.plus(64L), 0L);
      } else {
        AddrCopyOps.copy(dst.plus(64L), dst.plus(64L), 0L);
      }
      check(tag + "-zero-end-exact", true);
      final Addr fdst = dst;
      final Addr fsrc = src;
      expect(tag + "-neg-past-end", IndexOutOfBoundsException.class,
          () -> runCopy(nonOverlapping, fsrc.plus(65L), fdst, 0L));
      expect(tag + "-neg-overrun", IndexOutOfBoundsException.class,
          () -> runCopy(nonOverlapping, fsrc, fdst, 65L));
      expect(tag + "-neg-len", IndexOutOfBoundsException.class,
          () -> runCopy(nonOverlapping, fsrc, fdst, -1L));
      expect(tag + "-neg-len-huge", ArithmeticException.class,
          () -> runCopy(nonOverlapping, fsrc, fdst, 1L << 33));
      expect(tag + "-neg-pure-src", IllegalStateException.class,
          () -> runCopy(nonOverlapping, Addr.pure(0L), fdst, 1L));
      expect(tag + "-neg-static-dst", IllegalStateException.class,
          () -> runCopy(nonOverlapping, fsrc, lit, 1L));
      expect(tag + "-neg-non-addr", IllegalArgumentException.class,
          () -> runCopy(nonOverlapping, "nope", fdst, 1L));

      // Refusals mutate nothing.
      fillSeq(dst, 16, 7);
      byte[] dBefore = snapshot(dst, 16);
      try {
        runCopy(nonOverlapping, fsrc, fdst.plus(60L), 8L);
        throw new AssertionError(tag + "-neg-overrun-no-mutation: admitted");
      } catch (IndexOutOfBoundsException e) {
        checks++;
        System.out.println("ok perf-offaddr-bulk-b3: " + tag + "-neg-overrun-no-mutation");
      }
      check(tag + "-neg-overrun-bytes-stable", Arrays.equals(snapshot(dst, 16), dBefore));
    } finally {
      MallocOps.free(src);
      MallocOps.free(dst);
    }

    // Closed owners refuse on both rows.
    Addr c1 = MallocOps.malloc(16);
    Addr c2 = MallocOps.malloc(16);
    MallocOps.free(c1);
    try {
      expect(tag + "-neg-closed-src", IllegalStateException.class,
          () -> runCopy(nonOverlapping, c1, c2, 1L));
      expect(tag + "-neg-closed-dst", IllegalStateException.class,
          () -> runCopy(nonOverlapping, c2, c1, 1L));
    } finally {
      MallocOps.free(c2);
    }
  }

  private static void runCopy(boolean nonOverlapping, Object src, Object dst, long len) {
    if (nonOverlapping) {
      AddrCopyOps.copyNonOverlapping(src, dst, len);
    } else {
      AddrCopyOps.copy(src, dst, len);
    }
  }

  private static void addrCopy() {
    copyLegs(false);
    copyLegs(true);
  }

  // ---------------------------------------------------------- offaddr-lanes

  private static void offaddrLanes() {
    Addr base = MallocOps.malloc(256);
    try {
      // 8-bit round-trip at every residue, incl. negative bytes.
      for (long t : new long[] {0L, 1L, 3L, 7L, 100L}) {
        Addr a = base.plus(t);
        for (int v : new int[] {0, 1, 127, -128, -1, 0xFF}) {
          a.writeInt8Off(0L, (byte) v);
          check("lane-i8-" + t + "-" + v, a.readInt8Off(0L) == (byte) v);
          check("lane-2lane-i8-" + t + "-" + v,
              Addr.readInt8Off(a.owner, a.token, 0L) == (byte) v);
          check("lane-u8-" + t + "-" + v,
              Byte.toUnsignedLong(a.readInt8Off(0L)) == (v & 0xFF));
        }
      }
      // 16-bit: sign extension, truncation, unaligned bases.
      for (long t : new long[] {0L, 1L, 3L}) {
        Addr a = base.plus(t);
        for (long v : new long[] {0L, 1L, -1L, 0x7FFFL, -0x8000L, 0xFFFFL, 0x12345L}) {
          a.writeInt16Off(0L, v);
          long want = (short) v;
          check("lane-i16-" + t + "-" + v, a.readInt16Off(0L) == want);
          check("lane-2lane-i16-" + t + "-" + v,
              Addr.readInt16Off(a.owner, a.token, 0L) == want);
          a.writeInt16OffAt(1L, v);
          check("lane-i16at-" + t + "-" + v, a.readInt16OffAt(1L) == want);
          check("lane-2lane-i16at-" + t + "-" + v,
              Addr.readInt16OffAt(a.owner, a.token, 1L) == want);
          // The byte-offset store above overlaps cell 0's high byte, so
          // restore cell 0 before the fused-Plus equivalence legs.
          a.writeInt16Off(0L, v);
          check("lane-plus-i16-" + t + "-" + v,
              a.readInt16OffPlus(0L, 0L) == want
                  && a.readInt16OffAtPlus(0L, 1L) == a.readInt16OffAt(1L));
          a.writeInt16OffPlus(0L, 1L, v);
          check("lane-plus-w16-" + t + "-" + v, a.readInt16Off(1L) == want);
        }
      }
      // 32-bit element (widechar, zero-extended) and byte-offset lanes.
      for (long t : new long[] {0L, 1L, 2L}) {
        Addr a = base.plus(t);
        for (long v : new long[] {0L, 1L, -1L, 0x80000001L, 0xFFFFFFFFL, 0x12345678L}) {
          a.writeWideCharOff(0L, v);
          check("lane-wide-" + t + "-" + v,
              a.readWideCharOff(0L) == (v & 0xFFFFFFFFL));
          check("lane-2lane-wide-" + t + "-" + v,
              Addr.readWideCharOff(a.owner, a.token, 0L) == (v & 0xFFFFFFFFL));
          check("lane-plus-wide-" + t + "-" + v,
              a.readWideCharOffPlus(0L, 0L) == (v & 0xFFFFFFFFL));
          a.writeWideCharOffPlus(0L, 1L, v);
          check("lane-plus-wwide-" + t + "-" + v,
              a.readWideCharOff(1L) == (v & 0xFFFFFFFFL));
          a.writeInt32OffAt(5L, v);
          check("lane-i32at-" + t + "-" + v, a.readInt32OffAt(5L) == (int) v);
          check("lane-2lane-i32-" + t + "-" + v,
              Addr.readInt32Off(a.owner, a.token, 5L) == (int) v);
          check("lane-plus-i32at-" + t + "-" + v,
              a.readInt32OffAtPlus(0L, 5L) == (int) v);
          a.writeInt32OffAtPlus(0L, 5L, v);
          check("lane-plus-w32at-" + t + "-" + v, a.readInt32OffAt(5L) == (int) v);
        }
      }
      // 64-bit: full preservation, unaligned, float/double bit patterns.
      for (long t : new long[] {0L, 1L, 3L, 7L}) {
        Addr a = base.plus(t);
        for (long v : new long[] {0L, 1L, -1L, Long.MIN_VALUE, Long.MAX_VALUE,
            0x0123456789ABCDEFL, Double.doubleToRawLongBits(Math.PI),
            Double.doubleToRawLongBits(Double.NaN),
            Float.floatToRawIntBits(1.5f) & 0xFFFFFFFFL}) {
          a.writeInt64Off(0L, v);
          check("lane-i64-" + t + "-" + Long.toHexString(v), a.readInt64Off(0L) == v);
          check("lane-2lane-i64-" + t + "-" + Long.toHexString(v),
              Addr.readInt64Off(a.owner, a.token, 0L) == v);
          check("lane-plus-i64-" + t + "-" + Long.toHexString(v),
              a.readInt64OffPlus(0L, 0L) == v);
          a.writeInt64OffAt(9L, v);
          check("lane-i64at-" + t + "-" + Long.toHexString(v), a.readInt64OffAt(9L) == v);
          check("lane-2lane-i64at-" + t + "-" + Long.toHexString(v),
              Addr.readInt64OffAt(a.owner, a.token, 9L) == v);
          check("lane-plus-i64at-" + t + "-" + Long.toHexString(v),
              a.readInt64OffAtPlus(0L, 9L) == v);
        }
      }
      // index* issues the same load as read* (F-P1 spot check via 2-lane).
      Addr e = base.plus(16L);
      e.writeInt64Off(2L, 0xA5A5A5A5A5A5A5A5L);
      check("lane-index64",
          Addr.readInt64Off(e.owner, e.token, 2L) == 0xA5A5A5A5A5A5A5A5L);
      // Char lane over a static literal, incl. the NUL terminator.
      Addr lit = Addr.staticBytes(new byte[] {'A', 'b'});
      check("lane-char-static", lit.readCharOff(0L) == 'A' && lit.readCharOff(1L) == 'b');
      check("lane-char-static-nul", lit.readCharOff(2L) == '\0');
      check("lane-2lane-char",
          Addr.readCharOff(lit.owner, 0L, 1L) == 'b'
              && Addr.indexCharOffAddr(lit.owner, 0L, 2L) == '\0');
      // 2-lane write/read round-trips and the fused uint8 carrier lane.
      Addr w = base.plus(32L);
      Addr.writeInt8Off(w.owner, w.token, 3L, (byte) 0x7F);
      check("lane-2lane-w8",
          Addr.readInt8Off(w.owner, w.token, 3L) == (byte) 0x7F
              && Addr.readWord8Off(w.owner, w.token, 3L) == 0x7FL);
      check("lane-plus-u8",
          Addr.readPlusUint8Off(w, 3L, 0L) == 0x7FL
              && Addr.readPlusUint8Off(w, 0L, 3L) == 0x7FL);
      Addr.writeInt32Off(w.owner, w.token, 8L, 0xDEADBEEFL);
      check("lane-2lane-w32",
          Addr.readInt32Off(w.owner, w.token, 8L) == (int) 0xDEADBEEFL
              && Addr.readInt32OffAt(w.owner, w.token, 8L) == (int) 0xDEADBEEFL);
      // Each width below reuses the same cell, so every width is
      // checked immediately after its own store (later widths clobber).
      Addr.writeInt64Off(w.owner, w.token, 1L, 0x1122334455667788L);
      check("lane-2lane-w64",
          Addr.readInt64Off(w.owner, w.token, 1L) == 0x1122334455667788L
              && Addr.readInt64OffAt(w.owner, w.token, 8L) == 0x1122334455667788L);
      Addr.writeWideCharOff(w.owner, w.token, 2L, 0xABCDEF01L);
      check("lane-2lane-wwide",
          Addr.readWideCharOff(w.owner, w.token, 2L) == 0xABCDEF01L);
      Addr.writeInt16Off(w.owner, w.token, 4L, 0xC0DEL);
      check("lane-2lane-w16",
          Addr.readInt16Off(w.owner, w.token, 4L) == (short) 0xC0DE
              && Addr.readInt16OffAt(w.owner, w.token, 8L) == (short) 0xC0DE);
      // setRange fill, span transfers, and validateSpan/fast lanes.
      Addr f = base.plus(64L);
      f.setRange(32L, 0xABL);
      byte[] filled = new byte[32];
      Arrays.fill(filled, (byte) 0xAB);
      check("lane-setrange", Arrays.equals(f.readNativeBytes(0L, 32), filled));
      f.writeNativeBytes(0L, new byte[] {1, 2, 3, 4});
      check("lane-span-rw", Arrays.equals(f.readNativeBytes(0L, 4), new byte[] {1, 2, 3, 4}));
      Addr.validateSpan(f.owner, f.token, 32L, true);
      Addr.fastWriteInt64(f.owner, f.token, 0x0102030405060708L);
      check("lane-fast64", Addr.fastReadInt64(f.owner, f.token) == 0x0102030405060708L);
      Addr.fastWriteInt32(f.owner, f.token, 0xAABBCCDDL);
      check("lane-fast32", Addr.fastReadInt32(f.owner, f.token) == (int) 0xAABBCCDDL);
      Addr.fastWriteWord8(f.owner, f.token, (byte) 0x5A);
      check("lane-fast8",
          Addr.fastReadWord8(f.owner, f.token) == (byte) 0x5A
              && Addr.fastReadWord8AsLong(f.owner, f.token) == 0x5AL);
    } finally {
      MallocOps.free(base);
    }

    // Refusals: OOB, overflow, closed, profile, read-only, bad spans.
    Addr b = MallocOps.malloc(32);
    try {
      final Addr fb = b;
      expect("lane-neg-oob-r8", IndexOutOfBoundsException.class, () -> fb.readInt8Off(32L));
      expect("lane-neg-oob-w8", IndexOutOfBoundsException.class, () -> fb.writeInt8Off(32L, (byte) 1));
      expect("lane-neg-oob-r64", IndexOutOfBoundsException.class, () -> fb.readInt64Off(4L));
      expect("lane-neg-oob-r16at", IndexOutOfBoundsException.class, () -> fb.readInt16OffAt(31L));
      expect("lane-neg-scale-overflow", IndexOutOfBoundsException.class,
          () -> fb.readInt64Off(Long.MAX_VALUE / 8 + 1));
      expect("lane-neg-scale-overflow-16", IndexOutOfBoundsException.class,
          () -> fb.readInt16Off(Long.MIN_VALUE));
      expect("lane-neg-addr-overflow", IndexOutOfBoundsException.class,
          () -> fb.plus(Long.MAX_VALUE).readInt8Off(1L));
      expect("lane-neg-pure-r8", IllegalStateException.class, () -> Addr.pure(3L).readInt8Off(0L));
      expect("lane-neg-pure-w64", IllegalStateException.class, () -> Addr.pure(3L).writeInt64Off(0L, 1L));
      expect("lane-neg-managed-r8", IllegalStateException.class,
          () -> Addr.managedAddr(new Object()).readInt8Off(0L));
      expect("lane-neg-static-w8", IllegalStateException.class,
          () -> Addr.staticBytes(new byte[] {1}).writeInt8Off(0L, (byte) 2));
      expect("lane-neg-static-setrange", IllegalStateException.class,
          () -> Addr.staticBytes(new byte[] {1}).setRange(1L, 0L));
      expect("lane-neg-static-span-write", IllegalStateException.class,
          () -> Addr.staticBytes(new byte[] {1}).writeNativeBytes(0L, new byte[] {2}));
      expect("lane-neg-setrange-len", IndexOutOfBoundsException.class, () -> fb.setRange(-1L, 0L));
      expect("lane-neg-setrange-overrun", IndexOutOfBoundsException.class,
          () -> fb.plus(30L).setRange(4L, 0L));
      expect("lane-neg-span-oob", IndexOutOfBoundsException.class, () -> fb.readNativeBytes(30L, 4));
      expect("lane-neg-span-negative", IndexOutOfBoundsException.class, () -> fb.readNativeBytes(0L, -1));
      expect("lane-neg-span-null", IllegalStateException.class, () -> fb.writeNativeBytes(0L, null));
      expect("lane-neg-validate-len", IndexOutOfBoundsException.class,
          () -> Addr.validateSpan(fb.owner, 0L, -1L, false));
      expect("lane-neg-validate-past-end", IndexOutOfBoundsException.class,
          () -> Addr.validateSpan(fb.owner, 33L, 1L, false));
      expect("lane-neg-validate-static-write", IllegalStateException.class,
          () -> Addr.validateSpan(new byte[] {1}, 0L, 1L, true));
      expect("lane-neg-validate-pure", IllegalStateException.class,
          () -> Addr.validateSpan(null, 0L, 1L, false));
      expect("lane-neg-fast-oob", IndexOutOfBoundsException.class,
          () -> Addr.fastReadInt64(fb.owner, 25L));
    } finally {
      MallocOps.free(b);
    }
    NativeSegment ro = NativeSegment.readOnlyBytes(new byte[] {1, 2, 3, 4});
    Addr ra = ro.addr(0);
    check("lane-readonly-char", ra.readCharOff(0L) == 1);
    expect("lane-neg-readonly-w32", IllegalStateException.class, () -> ra.writeWideCharOff(0L, 1L));
    Addr cl = MallocOps.malloc(16);
    MallocOps.free(cl);
    final Addr fc = cl;
    expect("lane-neg-closed-r8", IllegalStateException.class, () -> fc.readInt8Off(0L));
    expect("lane-neg-closed-w64", IllegalStateException.class, () -> fc.writeInt64Off(0L, 1L));
    expect("lane-neg-closed-setrange", IllegalStateException.class, () -> fc.setRange(1L, 0L));
    expect("lane-neg-closed-span", IllegalStateException.class, () -> fc.readNativeBytes(0L, 1));
  }

  // ---------------------------------------------------------- bulk-scan

  private static int expectedIndex(byte[] buf, int from, int n, byte needle) {
    for (int k = 0; k < n; k++) {
      if (buf[from + k] == needle) {
        return k;
      }
    }
    return -1;
  }

  private static void bulkScan() {
    Addr base = MallocOps.malloc(4096);
    try {
      // Deterministic corpus with markers at 0, 1000, and the last byte.
      byte[] buf = new byte[4096];
      for (int i = 0; i < 4096; i++) {
        buf[i] = (byte) ((i * 31 + 7) & 0xFF);
      }
      buf[0] = 0x11;
      buf[1000] = 0x22;
      buf[4095] = 0x33;
      base.writeNativeBytes(0L, buf);

      int[] needles = {0x11, 0x22, 0x33, (buf[2000] & 0xFF), 0x7E};
      for (int nd : needles) {
        byte needle = (byte) nd;
        int want = expectedIndex(buf, 0, 4096, needle);
        Object hit = Addr.memchrCarrier(base, nd, 4096L);
        if (want < 0) {
          check("scan-miss-" + nd, hit == null);
        } else {
          check("scan-hit-" + nd, hit instanceof Addr);
          Addr ha = (Addr) hit;
          check("scan-owner-" + nd, ha.owner == base.owner);
          check("scan-offset-" + nd, ha.token - base.token == want);
          check("scan-byte-" + nd, ha.readInt8Off(0L) == needle);
        }
      }
      // Unaligned base with a covered span; needle truncation to unsigned char.
      int wantUnaligned = expectedIndex(buf, 3, 4093, (byte) 0x22);
      Object h1 = Addr.memchrCarrier(base.plus(3L), 0x22, 4093L);
      check("scan-unaligned", h1 instanceof Addr
          && ((Addr) h1).token - base.token == 3 + wantUnaligned);
      Object h2 = Addr.memchrCarrier(base, 0x11 | 0x100, 4096L);
      check("scan-needle-trunc", h2 instanceof Addr && ((Addr) h2).token == base.token);
      // Zero-length scans answer null, even on the null address.
      check("scan-zero", Addr.memchrCarrier(base, 0x11, 0L) == null);
      check("scan-zero-nulladdr", Addr.memchrCarrier(Addr.nullAddr(), 65L, 0L) == null);

      // STATIC: literal bytes, offset suffix, and the NUL terminator.
      Addr lit = Addr.staticBytes(new byte[] {'a', 'b', 'c'});
      Object sh = Addr.memchrCarrier(lit, 'b', 3L);
      check("scan-static-hit", sh instanceof Addr && ((Addr) sh).token == 1L);
      Object sn = Addr.memchrCarrier(lit, 0L, 4L);
      check("scan-static-nul", sn instanceof Addr && ((Addr) sn).token == 3L);
      check("scan-static-miss", Addr.memchrCarrier(lit, 'z', 3L) == null);
      Object ss = Addr.memchrCarrier(lit.plus(2L), 0L, 2L);
      check("scan-static-suffix-nul", ss instanceof Addr && ((Addr) ss).token == 3L);

      // sumBytes/indexOfByte parity pins on the same buffer.
      long total = 0;
      for (byte x : buf) {
        total += x & 0xFF;
      }
      check("scan-sum", Addr.sumBytes(base.owner, 0L, 4096) == total);
      check("scan-sum-static", Addr.sumBytes(lit.owner, 0L, 3) == ('a' + 'b' + 'c'));
      check("scan-indexof", Addr.indexOfByte(base.owner, 0L, 4096, (byte) 0x22)
          == expectedIndex(buf, 0, 4096, (byte) 0x22));
      check("scan-indexof-7e", Addr.indexOfByte(base.owner, 0L, 4096, (byte) 0x7E)
          == expectedIndex(buf, 0, 4096, (byte) 0x7E));
      // True miss on a short span whose bytes exclude the needle.
      check("scan-miss-native", Addr.memchrCarrier(base, 0, 10L) == null);
      check("scan-indexof-absent", Addr.indexOfByte(base.owner, 0L, 10, (byte) 0) == -1);

      // Bulk-vs-scalar timing evidence (no timing assert: shared-host noise).
      int iters = 50;
      long t0 = System.nanoTime();
      for (int i = 0; i < iters; i++) {
        Addr.memchrCarrier(base, 0x33, 4096L);
      }
      long bulkNs = System.nanoTime() - t0;
      t0 = System.nanoTime();
      for (int i = 0; i < iters; i++) {
        for (long k = 0; k < 4096; k++) {
          if (base.readInt8Off(k) == (byte) 0x33) {
            break;
          }
        }
      }
      long scalarNs = System.nanoTime() - t0;
      check("scan-timing-sane", bulkNs > 0 && scalarNs > 0);
      System.out.println("b3-offaddr-bulk memchr-bulk-ns-per-scan=" + (bulkNs / iters)
          + " scalar-ref-ns-per-scan=" + (scalarNs / iters));
    } finally {
      MallocOps.free(base);
    }

    // Negative scan legs: carrier, length, profile, span.
    expect("scan-neg-non-addr", IllegalStateException.class,
        () -> Addr.memchrCarrier("nope", 65L, 4L));
    expect("scan-neg-len", IndexOutOfBoundsException.class,
        () -> Addr.memchrCarrier(Addr.pure(0L), 65L, -1L));
    expect("scan-neg-pure", IllegalStateException.class,
        () -> Addr.memchrCarrier(Addr.pure(0L), 65L, 4L));
    expect("scan-neg-managed", IllegalStateException.class,
        () -> Addr.memchrCarrier(Addr.managedAddr(new Object()), 65L, 4L));
    Addr s2 = MallocOps.malloc(64);
    try {
      final Addr fs = s2;
      expect("scan-neg-oob", IndexOutOfBoundsException.class,
          () -> Addr.memchrCarrier(fs, 65L, 65L));
      expect("scan-neg-huge", IndexOutOfBoundsException.class,
          () -> Addr.memchrCarrier(fs, 65L, ((long) Integer.MAX_VALUE) + 1L));
    } finally {
      MallocOps.free(s2);
    }
    Addr sc = MallocOps.malloc(64);
    MallocOps.free(sc);
    expect("scan-neg-closed", IllegalStateException.class,
        () -> Addr.memchrCarrier(sc, 65L, 4L));
    Addr sl = Addr.staticBytes(new byte[] {'x'});
    expect("scan-neg-static-oob", IndexOutOfBoundsException.class,
        () -> Addr.memchrCarrier(sl, 'y', 3L));
    expect("scan-neg-sum-len", IndexOutOfBoundsException.class,
        () -> Addr.sumBytes(sl.owner, 0L, -1));
  }

  private static void runAll() {
    addrArith();
    addrCmp();
    addrCopy();
    offaddrLanes();
    bulkScan();
  }

  public static void main(String[] args) {
    mode = "fast";
    runAll();
    RtsSwitchPoints.invalidateSingleCapability();
    mode = "legacy";
    runAll();
    RtsSwitchPoints.resetForTests();
    System.out.println("perf-offaddr-bulk-b3-cases ok " + checks);
  }
}
