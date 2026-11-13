// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * Wave 5 nofib-closeout Addr-copy checks (W5-4).
 *
 * <p>Pins the {@code shootout/fannkuch-redux} diagnosis at the RTS layer.
 * That benchmark allocates two exact 10-byte pinned buffers
 * ({@code allocaArray 10 :: Ptr Word8} lowers to
 * {@code newAlignedPinnedByteArray# 10 1} plus {@code byteArrayContents#}),
 * shifts them with {@code plusAddr# 1}, and copies with {@code moveArray} /
 * {@code copyArray} (lowering to {@code copyAddrToAddr#} /
 * {@code copyAddrToAddrNonOverlapping#}). Its terminal loop carries the
 * mixed-radix counter to all-max and calls {@code moveArray p (p+1) 10},
 * i.e. {@code copyAddrToAddr#} with {@code src = (perm, token 1, span 10)},
 * {@code dst = (perm, token 0, span 10)}, {@code len 10}: the source range
 * {@code [1,11)} overruns the 10-byte span, so the strict copy refuses with
 * {@code IndexOutOfBoundsException} before any destination byte is mutated.
 * Native GHC tolerates the one-byte heap overrun via allocator slack (the
 * access is undefined behaviour there too); this runtime fails closed.
 *
 * <p>Positive legs prove every lawful fannkuch-pattern copy works
 * (exact-end copies, overlapping {@code memmove} shifts, offset pointers,
 * zero-length end-exact copies) on both copy rows. Negative legs prove the
 * terminal-cascade shape and every other genuine violation (negative and
 * integer-overflowing lengths, closed owners, past-end spans, static
 * destinations, lifted-cell intersections) still throw before any
 * destination mutation (INV-TEST-003).
 *
 * <p>Run: {@code java -cp <rts-classes>:<test-classes>
 * ghcjvm.rts.Wave5AddrCopyNofibCheck}.
 */
public final class Wave5AddrCopyNofibCheck {
  private Wave5AddrCopyNofibCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok wave5-nofib: " + name);
  }

  private static void expect(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable t) {
      if (type.isInstance(t)) {
        checks++;
        System.out.println("ok wave5-nofib: " + name);
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName()
          + " got " + t.getClass().getSimpleName() + ": " + t.getMessage(), t);
    }
    throw new AssertionError(name + ": admitted");
  }

  /** A 10-byte pinned buffer exactly like {@code allocaArray 10 :: Ptr Word8}. */
  private static ByteArray pinned10() {
    return ByteArrayOps.newPinnedByteArray(10);
  }

  private static void fillSeq(ByteArray array, int base) {
    for (int i = 0; i < 10; i++) {
      array.writeInt8(i, (byte) (base + i));
    }
  }

  private static byte[] snapshot(Addr addr, int n) {
    NativeSegment seg = (NativeSegment) addr.owner;
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = seg.getByte(addr.token + i);
    }
    return out;
  }

  private static boolean bytesEqual(byte[] a, byte[] b) {
    if (a.length != b.length) {
      return false;
    }
    for (int i = 0; i < a.length; i++) {
      if (a[i] != b[i]) {
        return false;
      }
    }
    return true;
  }

  private static byte[] seq(int base, int n) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) (base + i);
    }
    return out;
  }

  /** The fannkuch allocation shape: pinned 10-byte contents with an exact span. */
  private static void allocaShape() {
    ByteArray perm = pinned10();
    Addr base = ByteArrayOps.mutableByteArrayContents(perm);
    check("alloca-native", base.profile() == Addr.Profile.NATIVE);
    check("alloca-token-zero", base.token == 0L);
    check("alloca-span-exact-10", ((NativeSegment) base.owner).byteSize() == 10L);
    Addr p1 = base.plus(1);
    check("alloca-plus-1", p1.token == 1L && p1.owner == base.owner);
    Addr p9 = base.plus(9);
    check("alloca-plus-9", p9.token == 9L);
    Addr end = base.plus(10);
    check("alloca-plus-10-end-exact", end.token == 10L);
  }

  /** Every lawful fannkuch-pattern copy works, on both copy rows. */
  private static void lawfulCopies(boolean nonOverlapping) {
    String tag = nonOverlapping ? "no" : "copy";
    // The `copyArray destF perm n` pattern: exact full copy across owners.
    ByteArray perm = pinned10();
    fillSeq(perm, 0);
    ByteArray destF = pinned10();
    Addr p = ByteArrayOps.mutableByteArrayContents(perm);
    Addr q = ByteArrayOps.mutableByteArrayContents(destF);
    copy(nonOverlapping, q, p, 10L);
    check(tag + "-full-exact", bytesEqual(snapshot(q, 10), seq(0, 10)));
    // The maximal lawful shift (`moveArray p (p+1) 9`): src [1,10), dst [0,9).
    ByteArray w = pinned10();
    fillSeq(w, 0);
    Addr b = ByteArrayOps.mutableByteArrayContents(w);
    copy(nonOverlapping, b, b.plus(1), 9L);
    check(tag + "-shift-9",
        bytesEqual(snapshot(b, 10), new byte[] {1, 2, 3, 4, 5, 6, 7, 8, 9, 9}));
    // Small in-place shifts in both overlap directions stay memmove-correct.
    ByteArray v = pinned10();
    fillSeq(v, 0);
    Addr c = ByteArrayOps.mutableByteArrayContents(v);
    copy(nonOverlapping, c, c.plus(2), 6L);
    check(tag + "-overlap-fwd",
        bytesEqual(snapshot(c, 10), new byte[] {2, 3, 4, 5, 6, 7, 6, 7, 8, 9}));
    fillSeq(v, 0);
    copy(nonOverlapping, c.plus(2), c, 6L);
    check(tag + "-overlap-bwd",
        bytesEqual(snapshot(c, 10), new byte[] {0, 1, 0, 1, 2, 3, 4, 5, 8, 9}));
    // Zero-length end-exact copies are no-ops on both lanes.
    copy(nonOverlapping, b.plus(10), b.plus(10), 0L);
    check(tag + "-zero-end-exact", bytesEqual(snapshot(b, 10),
        new byte[] {1, 2, 3, 4, 5, 6, 7, 8, 9, 9}));
  }

  /** Exact-end source copy: src [1,11) is one past the span, dst is fine. */
  private static void terminalCascadeRefused(boolean nonOverlapping) {
    String tag = nonOverlapping ? "no" : "copy";
    ByteArray perm = pinned10();
    fillSeq(perm, 0);
    Addr base = ByteArrayOps.mutableByteArrayContents(perm);
    byte[] before = snapshot(base, 10);
    final Addr src = base.plus(1);
    final Addr dst = base;
    expect(tag + "-terminal-cascade-src-overrun", IndexOutOfBoundsException.class,
        () -> copy(nonOverlapping, dst, src, 10L));
    check(tag + "-terminal-cascade-no-mutation", bytesEqual(snapshot(base, 10), before));
  }

  private static void copy(boolean nonOverlapping, Addr dst, Addr src, long len) {
    if (nonOverlapping) {
      AddrCopyOps.copyNonOverlapping(src, dst, len);
    } else {
      AddrCopyOps.copy(src, dst, len);
    }
  }

  /** Every other genuine violation still throws before any mutation. */
  private static void violations(boolean nonOverlapping) {
    String tag = nonOverlapping ? "no" : "copy";
    ByteArray perm = pinned10();
    fillSeq(perm, 0);
    ByteArray other = pinned10();
    fillSeq(other, 100);
    Addr p = ByteArrayOps.mutableByteArrayContents(perm);
    Addr q = ByteArrayOps.mutableByteArrayContents(other);
    byte[] pBefore = snapshot(p, 10);
    byte[] qBefore = snapshot(q, 10);
    final Addr fp = p;
    final Addr fq = q;
    // Negative and integer-overflowing lengths.
    expect(tag + "-neg-len", IndexOutOfBoundsException.class,
        () -> copy(nonOverlapping, fq, fp, -1L));
    expect(tag + "-huge-len", ArithmeticException.class,
        () -> copy(nonOverlapping, fq, fp, Long.MAX_VALUE));
    expect(tag + "-int-overflow-len", ArithmeticException.class,
        () -> copy(nonOverlapping, fq, fp, (1L << 33)));
    // Genuine past-end spans on each lane.
    expect(tag + "-src-past-end", IndexOutOfBoundsException.class,
        () -> copy(nonOverlapping, fq, fp.plus(6), 5L));
    expect(tag + "-dst-past-end", IndexOutOfBoundsException.class,
        () -> copy(nonOverlapping, fq.plus(6), fp, 5L));
    // Zero-length copies with a past-end base still refuse.
    expect(tag + "-zero-src-past-end", IndexOutOfBoundsException.class,
        () -> copy(nonOverlapping, fq, fp.plus(11), 0L));
    expect(tag + "-zero-dst-past-end", IndexOutOfBoundsException.class,
        () -> copy(nonOverlapping, fq.plus(11), fp, 0L));
    // Static destinations and pure addresses stay refused.
    final Addr lit = Addr.staticBytes(new byte[] {1, 2, 3});
    expect(tag + "-static-dst", IllegalStateException.class,
        () -> copy(nonOverlapping, lit, fp, 1L));
    expect(tag + "-pure-src", IllegalStateException.class,
        () -> copy(nonOverlapping, fq, Addr.pure(0), 1L));
    expect(tag + "-pure-dst", IllegalStateException.class,
        () -> copy(nonOverlapping, Addr.pure(0), fp, 1L));
    check(tag + "-no-mutation", bytesEqual(snapshot(fp, 10), pBefore)
        && bytesEqual(snapshot(fq, 10), qBefore));
  }

  /** Closed owners refuse on both lanes, including zero-length copies. */
  private static void closedOwners(boolean nonOverlapping) {
    String tag = nonOverlapping ? "no" : "copy";
    // Closed source against an open destination: the copy refuses before
    // any destination byte is mutated.
    NativeSegment s = new NativeSegment(10);
    NativeSegment d = new NativeSegment(10);
    for (int i = 0; i < 10; i++) {
      d.setByte(i, (byte) (0xA0 + i));
    }
    Addr src = s.addr(0);
    Addr dst = d.addr(0);
    byte[] dCanary = snapshot(dst, 10);
    s.close();
    expect(tag + "-closed-src", IllegalStateException.class,
        () -> copy(nonOverlapping, dst, src, 1L));
    expect(tag + "-closed-src-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, dst, src, 0L));
    check(tag + "-closed-src-no-mutation", bytesEqual(snapshot(dst, 10), dCanary));
    d.close();
    // Closed destination against a live source: destination validation is
    // genuinely exercised (the source lane stays open, so only the closed
    // destination can refuse).
    NativeSegment sLive = new NativeSegment(10);
    NativeSegment dClosed = new NativeSegment(10);
    Addr srcLive = sLive.addr(0);
    Addr dstClosed = dClosed.addr(0);
    dClosed.close();
    expect(tag + "-closed-dst", IllegalStateException.class,
        () -> copy(nonOverlapping, dstClosed, srcLive, 1L));
    expect(tag + "-closed-dst-zero", IllegalStateException.class,
        () -> copy(nonOverlapping, dstClosed, srcLive, 0L));
    sLive.close();
  }

  /** Lifted-cell intersections refuse on each lane without mutating. */
  private static void liftedCells(boolean nonOverlapping) {
    String tag = nonOverlapping ? "no" : "copy";
    Object referent = new Object();
    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(referent);
    try (NativeSegment s = new NativeSegment(16);
        NativeSegment d = new NativeSegment(16);
        NativeSegment e = new NativeSegment(16)) {
      for (int i = 0; i < 16; i++) {
        s.setByte(i, (byte) i);
        d.setByte(i, (byte) (100 + i));
        e.setByte(i, (byte) (50 + i));
      }
      // Source lane: range [0,8) meets the 8-byte cell at 4 ([4,12)).
      s.setLiftedCells(new NativeSegment.StablePtrCellTable(
          Map.of(4L, new NativeSegment.StablePtrCell(carrier))));
      final Addr src = s.addr(0);
      final Addr dst = d.addr(0);
      byte[] dBefore = snapshot(dst, 16);
      expect(tag + "-lifted-src", IllegalStateException.class,
          () -> copy(nonOverlapping, dst, src, 8L));
      check(tag + "-lifted-src-no-mutation", bytesEqual(snapshot(dst, 16), dBefore));
      // Destination lane: clean source range [0,8), guarded dst [4,12)
      // meets the 8-byte cell at 8 ([8,16)).
      d.setLiftedCells(new NativeSegment.StablePtrCellTable(
          Map.of(8L, new NativeSegment.StablePtrCell(carrier))));
      final Addr clean = e.addr(0);
      final Addr guardedDst = d.addr(4);
      expect(tag + "-lifted-dst", IllegalStateException.class,
          () -> copy(nonOverlapping, guardedDst, clean, 8L));
      check(tag + "-lifted-dst-no-mutation", bytesEqual(snapshot(dst, 16), dBefore));
    } finally {
      StableTable.RUNTIME.free(carrier.id);
    }
  }

  public static void main(String[] args) {
    allocaShape();
    for (boolean nonOverlapping : new boolean[] {false, true}) {
      lawfulCopies(nonOverlapping);
      terminalCascadeRefused(nonOverlapping);
      violations(nonOverlapping);
      closedOwners(nonOverlapping);
      liftedCells(nonOverlapping);
    }
    System.out.println("wave5-nofib-checks " + checks);
  }
}
