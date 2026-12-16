// SPDX-License-Identifier: Apache-2.0
// Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
package ghcjvm.rts;

import java.util.Arrays;

/** Empty ByteString source with a real, checked destination (encoding004). */
public final class EmptyAddrCopyCheck {
  private EmptyAddrCopyCheck() {}

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
  }

  private static void expect(String name, Class<? extends RuntimeException> type, Runnable action) {
    try {
      action.run();
    } catch (RuntimeException e) {
      if (type.isInstance(e)) {
        return;
      }
      throw e;
    }
    throw new AssertionError(name + ": admitted");
  }

  private static byte[] snapshot(Addr addr, int n) {
    NativeSegment seg = (NativeSegment) addr.owner;
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = seg.getByte(addr.token + i);
    }
    return out;
  }

  private static void copy(boolean nonOverlapping, Addr dst, Addr src, long len) {
    if (nonOverlapping) {
      AddrCopyOps.copyNonOverlapping(src, dst, len);
    } else {
      AddrCopyOps.copy(src, dst, len);
    }
  }

  private static void emptyNullSource(boolean nonOverlapping) {
    String tag = nonOverlapping ? "no" : "copy";
    ByteArray perm = ByteArrayOps.newPinnedByteArray(10);
    for (int i = 0; i < 10; i++) {
      perm.writeInt8(i, (byte) (i + 1));
    }
    final Addr dst = ByteArrayOps.mutableByteArrayContents(perm);
    byte[] before = snapshot(dst, 10);
    final Addr nullSrc = Addr.nullAddr();
    check(tag + "-null-src-pure-zero",
        nullSrc.profile() == Addr.Profile.PURE && nullSrc.token == 0L
            && nullSrc.owner == null && !nullSrc.isInertWord());
    // Positive/regression: exact null (and pure(0), the same singleton)
    // with len 0 is a no-op at base, mid-span, and exact-end destinations.
    copy(nonOverlapping, dst, nullSrc, 0L);
    check(tag + "-null-src-zero-noop", Arrays.equals(snapshot(dst, 10), before));
    copy(nonOverlapping, dst.plus(5), Addr.pure(0), 0L);
    check(tag + "-null-src-zero-mid-noop", Arrays.equals(snapshot(dst, 10), before));
    copy(nonOverlapping, dst.plus(10), nullSrc, 0L);
    check(tag + "-null-src-zero-exact-end-noop", Arrays.equals(snapshot(dst, 10), before));
    // Negative: nonzero length admits nothing, empty or not.
    expect(tag + "-null-src-len1", IllegalStateException.class,
        () -> copy(nonOverlapping, dst, Addr.nullAddr(), 1L));
    // Negative: shifted pure offsets are not the exact null address.
    expect(tag + "-null-src-plus1-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, dst, Addr.nullAddr().plus(1), 0L));
    expect(tag + "-null-src-minus1-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, dst, Addr.nullAddr().plus(-1), 0L));
    // Negative: nonzero pure (compact-shaped) tokens stay refused at len 0.
    expect(tag + "-pure-nonzero-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, dst, Addr.pure((0xC0BL << 52) | 1L), 0L));
    // Negative: inert words grant no authority, at zero or nonzero bits.
    expect(tag + "-inert-nonzero-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, dst, Addr.inertWord(0x1234L), 0L));
    expect(tag + "-inert-zero-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, dst, Addr.box(Addr.InertWords.INSTANCE, 0L), 0L));
    // Negative: a MANAGED zero token is not the exact null address.
    expect(tag + "-managed-src-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, dst, Addr.managedAddr(new Object()), 0L));
    // Order: a refused source still refuses before a bad destination.
    expect(tag + "-pure-src-before-bad-dst-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, dst.plus(11), Addr.pure(1), 0L));
    // Destination always validated for the admitted empty source.
    final Addr lit = Addr.staticBytes(new byte[] {1, 2, 3});
    expect(tag + "-null-src-static-dst-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, lit, Addr.nullAddr(), 0L));
    expect(tag + "-null-src-pure-dst-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, Addr.pure(0), Addr.nullAddr(), 0L));
    expect(tag + "-null-src-dst-past-end-zero", IndexOutOfBoundsException.class,
        () -> copy(nonOverlapping, dst.plus(11), Addr.nullAddr(), 0L));
    NativeSegment closedSeg = new NativeSegment(10);
    Addr closedDst = closedSeg.addr(0);
    closedSeg.close();
    expect(tag + "-null-src-closed-dst-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, closedDst, Addr.nullAddr(), 0L));
    expect(tag + "-null-src-neg-len", IndexOutOfBoundsException.class,
        () -> copy(nonOverlapping, dst, Addr.nullAddr(), -1L));
    expect(tag + "-null-src-huge-len", ArithmeticException.class,
        () -> copy(nonOverlapping, dst, Addr.nullAddr(), Long.MAX_VALUE));
    check(tag + "-empty-null-no-mutation", Arrays.equals(snapshot(dst, 10), before));
  }

  public static void main(String[] args) {
    emptyNullSource(false);
    emptyNullSource(true);
    System.out.println("EmptyAddrCopyCheck passed");
  }
}
