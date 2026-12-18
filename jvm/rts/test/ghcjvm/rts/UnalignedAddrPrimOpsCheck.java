// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * Rank-113 triad: upstream {@code UnalignedAddrPrimOps} {@code Addr#} section
 * over {@code mutableByteArrayContents#} (pinned ByteArray storage addressed
 * through the {@code Word8OffAddrAsAddr#} lane).
 *
 * <p>Regression: storing the pure token {@code nullPtr.plusPtr(1234567890123)}
 * with {@code writeWord8OffAddrAsAddr#} at offset 0 and reading it back with
 * {@code readWord8OffAddrAsAddr#} faulted with {@code REFUSED:
 * readAddrOffAddr# unregistered pointer cell at 0} (exit 4 after printing
 * {@code Addr#}), because the OffAddr lane minted no inert result for an
 * unregistered pure word while the ByteArray carrier lane already did
 * (addr253). Positive: pure/inert words round-trip at every byte offset
 * 0..16 with filler bytes intact, arbitrary pattern bytes assemble
 * little-endian, the zero word is {@code nullAddr#}, and exactly registered
 * cells (aligned or unaligned) keep exact native provenance. Negative:
 * out-of-span/unchecked-overflow offsets refuse, stale words over a
 * registered cell refuse, partial overlaps and lifted intersections refuse,
 * forged bits colliding with a live handle grant no authority, and
 * non-ByteArray native owners keep the strict F-A2 refusal (checked-C
 * safety: no arbitrary long-to-Addr minting there).
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.UnalignedAddrPrimOpsCheck}.
 */
public final class UnalignedAddrPrimOpsCheck {
  private UnalignedAddrPrimOpsCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private interface ThrowingRunnable {
    void run() throws Throwable;
  }

  private static void expect(String name, Class<? extends Throwable> type, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": expected " + type.getSimpleName() + " got " + failure, failure);
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static void expectMsg(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)
          && failure.getMessage() != null
          && failure.getMessage().contains(cause)) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(
          name + ": expected " + type.getSimpleName() + " caused by '" + cause + "' got " + failure,
          failure);
    }
    throw new AssertionError(
        name + ": expected " + type.getSimpleName() + " caused by '" + cause + "'");
  }

  /** Exact upstream shape: 24-byte pinned array, 0x34 filler, offsets 0..16. */
  private static void regression() {
    ByteArray arr = new ByteArray(24, true);
    arr.setRange(0, 24, (byte) 0x34);
    Addr base = arr.mutableContents();
    Addr val = Addr.pure(1234567890123L);
    for (long off = 0; off <= 16; off++) {
      arr.setRange(0, 24, (byte) 0x34);
      OffAddrPointerOps.writeAddrOffAt(base, off, val);
      Addr read = OffAddrPointerOps.readAddrOffAt(base, off);
      check("regression-off" + off + "-eq", Addr.eqCarrier(read, val));
      check("regression-off" + off + "-inert", read.isInertWord() && read.token == val.token);
      check("regression-off" + off + "-bytes", ((NativeSegment) base.owner).getLong(off) == val.token);
      boolean filler = true;
      for (int i = 0; i < 24; i++) {
        if (i < off || i >= off + 8) {
          filler &= arr.readInt8(i) == (byte) 0x34;
        }
      }
      check("regression-off" + off + "-filler", filler);
    }
    // The exact first failure from the pixel log: offset 0 read-back.
    ByteArray first = new ByteArray(24, true);
    first.setRange(0, 24, (byte) 0x34);
    Addr firstBase = first.mutableContents();
    OffAddrPointerOps.writeAddrOffAt(firstBase, 0, val);
    check("regression-first-offset0",
        Addr.eqCarrier(OffAddrPointerOps.readAddrOffAt(firstBase, 0), val));
  }

  private static long leWord(byte[] b, int off) {
    long w = 0;
    for (int k = 7; k >= 0; k--) {
      w = (w << 8) | (b[off + k] & 0xffL);
    }
    return w;
  }

  private static void positive() {
    byte[] pat = new byte[40];
    for (int i = 0; i < pat.length; i++) {
      pat[i] = (byte) (i * 31 + 7);
    }
    ByteArray arr = new ByteArray(40, true);
    for (int i = 0; i < pat.length; i++) {
      arr.writeInt8(i, pat[i]);
    }
    Addr base = arr.mutableContents();
    for (long off = 0; off + 8 <= 40; off++) {
      Addr read = OffAddrPointerOps.readAddrOffAt(base, off);
      check("positive-pattern-off" + off,
          read.isInertWord() && read.token == leWord(pat, (int) off));
    }
    // Negative pure token (sign bits verbatim) at an unaligned offset.
    Addr neg = Addr.pure(-1234567890123L);
    OffAddrPointerOps.writeAddrOffAt(base, 3, neg);
    check("positive-negative-token",
        Addr.eqCarrier(OffAddrPointerOps.readAddrOffAt(base, 3), neg));
    // Copy the inert word back out through the same lane, byte-exact.
    ByteArray dst = new ByteArray(24, true);
    dst.setRange(0, 24, (byte) 0x34);
    Addr dstBase = dst.mutableContents();
    Addr inert = OffAddrPointerOps.readAddrOffAt(base, 3);
    OffAddrPointerOps.writeAddrOffAt(dstBase, 5, inert);
    Addr copied = OffAddrPointerOps.readAddrOffAt(dstBase, 5);
    check("positive-inert-copy", copied.isInertWord() && copied.token == neg.token
        && ((NativeSegment) dstBase.owner).getLong(5) == neg.token);
    // Zero word over unregistered storage is nullAddr#, never inert-nonzero.
    ByteArray zero = new ByteArray(16, true);
    Addr zeroBase = zero.mutableContents();
    check("positive-zero-null", OffAddrPointerOps.readAddrOffAt(zeroBase, 1) == Addr.nullAddr());
    // Exactly registered cells keep native provenance, aligned and unaligned.
    try (NativeSegment target = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(32, true);
      Addr cbase = carrier.mutableContents();
      NativeSegment src = (NativeSegment) cbase.owner;
      src.setLong(17, target.baseAddress() + 4);
      Addr.installPointerCells(src, Map.of(17L, new Addr.PointerTarget(target, 4)));
      Addr got = OffAddrPointerOps.readAddrOffAt(cbase, 17);
      check("positive-registered-unaligned", got.owner == target && got.token == 4);
      // Typed native store at an unaligned offset registers and reads back.
      OffAddrPointerOps.writeAddrOffAt(cbase, 9, target.addr(8));
      Addr got9 = OffAddrPointerOps.readAddrOffAt(cbase, 9);
      check("positive-typed-native-unaligned", got9.owner == target && got9.token == 8);
    }
  }

  private static void negative() {
    ByteArray arr = new ByteArray(24, true);
    arr.setRange(0, 24, (byte) 0x34);
    Addr base = arr.mutableContents();
    expectMsg("negative-oob-end", IndexOutOfBoundsException.class, "out of span",
        () -> OffAddrPointerOps.readAddrOffAt(base, 17));
    expectMsg("negative-oob-negative", IndexOutOfBoundsException.class, "out of span",
        () -> OffAddrPointerOps.readAddrOffAt(base, -1));
    expect("negative-overflow-max", IndexOutOfBoundsException.class,
        () -> OffAddrPointerOps.readAddrOffAt(base, Long.MAX_VALUE));
    expect("negative-overflow-min", IndexOutOfBoundsException.class,
        () -> OffAddrPointerOps.readAddrOffAt(base, Long.MIN_VALUE));
    // Non-ByteArray native owners stay strict: unregistered pure bits refuse
    // aligned, and unaligned offsets refuse before any reinterpretation.
    try (NativeSegment seg = new NativeSegment(16)) {
      seg.setLong(0, 1234567890123L);
      expectMsg("negative-malloc-unregistered", IllegalStateException.class,
          "unregistered pointer cell", () -> OffAddrPointerOps.readAddrOffAt(seg.addr(0), 0));
      expectMsg("negative-malloc-unaligned", IllegalStateException.class,
          "unaligned byte offset", () -> OffAddrPointerOps.readAddrOffAt(seg.addr(0), 1));
    }
    // Registered cell owns its word: stale, zero and partial overlaps refuse.
    NativeSegment other = new NativeSegment(16);
    try (NativeSegment target = new NativeSegment(16)) {
      ByteArray carrier = new ByteArray(32, true);
      Addr cbase = carrier.mutableContents();
      NativeSegment src = (NativeSegment) cbase.owner;
      src.setLong(0, target.baseAddress() + 4);
      Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(target, 4)));
      src.setLong(0, other.baseAddress());
      expectMsg("negative-registered-stale", IllegalStateException.class, "stale",
          () -> OffAddrPointerOps.readAddrOffAt(cbase, 0));
      expectMsg("negative-registered-partial", IllegalStateException.class, "partially overlaps",
          () -> OffAddrPointerOps.readAddrOffAt(cbase, 1));
      // A typed null store clears overlapping registration (the frozen
      // NativePointerStoreOps contract), so the zero word reads null.
      OffAddrPointerOps.writeAddrOffAt(cbase, 0, Addr.nullAddr());
      check("negative-registered-zero-clears",
          OffAddrPointerOps.readAddrOffAt(cbase, 0) == Addr.nullAddr());
      // Forged bits colliding with a live handle, read inertly, grant nothing.
      ByteArray forgedCarrier = new ByteArray(16, true);
      Addr fbase = forgedCarrier.mutableContents();
      ((NativeSegment) fbase.owner).setLong(0, target.baseAddress() + 4);
      Addr forged = OffAddrPointerOps.readAddrOffAt(fbase, 0);
      check("negative-forged-inert-not-target",
          forged.isInertWord() && !forged.eq(target.addr(4)));
      expectMsg("negative-forged-no-deref", IllegalStateException.class, "wrong-profile",
          () -> forged.readInt64Off(0));
      expectMsg("negative-forged-no-pure", IllegalStateException.class, "inert",
          () -> forged.asPureToken());
    } finally {
      other.close();
    }
    // Lifted StablePtr cells own their bytes on this lane too.
    {
      ByteArray carrier = new ByteArray(32, true);
      Addr cbase = carrier.mutableContents();
      NativeSegment src = (NativeSegment) cbase.owner;
      StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr(new Object());
      try {
        StablePtrCells.installStablePtrCells(src, Map.of(16L, (Object) ptr));
        expectMsg("negative-lifted-intersect", IllegalStateException.class, "lifted StablePtr cell",
            () -> OffAddrPointerOps.readAddrOffAt(cbase, 17));
      } finally {
        StableTable.RUNTIME.free(ptr.id);
      }
    }
    // Closed registered target refuses.
    NativeSegment closedTarget = new NativeSegment(8);
    try {
      ByteArray carrier = new ByteArray(16, true);
      Addr cbase = carrier.mutableContents();
      NativeSegment src = (NativeSegment) cbase.owner;
      src.setLong(0, closedTarget.baseAddress());
      Addr.installPointerCells(src, Map.of(0L, new Addr.PointerTarget(closedTarget, 0)));
      closedTarget.close();
      expectMsg("negative-closed-target", IllegalStateException.class, "target closed",
          () -> OffAddrPointerOps.readAddrOffAt(cbase, 0));
    } finally {
      closedTarget.close();
    }
  }

  public static void main(String[] args) {
    regression();
    positive();
    negative();
    System.out.println("UnalignedAddrPrimOpsCheck: " + checks + " checks ok");
  }
}
