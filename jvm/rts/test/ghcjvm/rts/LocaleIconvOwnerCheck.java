// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;

/**
 * Focused check for {@link LocaleIconvOwner}: the owned STATIC {@code
 * localeEncoding} Addr and the RTS-constructed F-A2-registered iconv
 * pointer-cell pair (ICONV-OWN-001 producer path). Self-contained: fresh
 * inline segments only, no fixtures, no threads, no native calls.
 */
public final class LocaleIconvOwnerCheck {
  static int passed;
  static int failed;

  static void check(String name, boolean cond) {
    if (cond) {
      passed++;
    } else {
      failed++;
      System.out.println("FAIL " + name);
    }
  }

  static void expectRefused(String name, Runnable r) {
    try {
      r.run();
      failed++;
      System.out.println("FAIL " + name + " (no throw)");
    } catch (IllegalStateException t) {
      check(name, String.valueOf(t.getMessage()).startsWith("REFUSED: "));
    } catch (Throwable t) {
      failed++;
      System.out.println("FAIL " + name + " (wrong throw " + t.getClass().getName() + ")");
    }
  }

  public static void main(String[] args) {
    byte[] want = new byte[] {'U', 'T', 'F', '-', '8', 0};

    Addr a = LocaleIconvOwner.localeEncodingAddr();
    check("locale-native-profile", a.profile() == Addr.Profile.NATIVE);

    // The pinned consumer reads with the mutable family; both families observe.
    byte[] got = new byte[6];
    for (int i = 0; i < 6; i++) {
      got[i] = a.readInt8Off(i);
    }
    check("locale-payload-mutable", Arrays.equals(got, want));

    Addr b = LocaleIconvOwner.localeEncodingAddr();
    check("locale-fresh-owner", !a.eq(b) && a.eq(a) && b.eq(b));
    check("locale-fresh-segment", a.owner != b.owner);

    char[] chars = new char[6];
    for (int i = 0; i < 6; i++) {
      chars[i] = a.readCharOff(i);
    }
    check("locale-chars", new String(chars).equals("UTF-8\0"));

    byte[] suffix = new byte[4];
    for (int i = 0; i < 4; i++) {
      suffix[i] = a.plus(2L).readInt8Off(i);
    }
    check("locale-suffix", Arrays.equals(suffix, new byte[] {'F', '-', '8', 0}));

    // Read-only: a guest store fails closed (any throw), and the bytes stay intact.
    boolean storeThrew = false;
    try {
      a.writeInt8Off(0, (byte) 'x');
    } catch (Throwable t) {
      storeThrew = true;
    }
    check("locale-store-fails-closed", storeThrew);
    check("locale-no-alias", LocaleIconvOwner.localeEncodingAddr().readInt8Off(0) == 'U');

    try (NativeSegment inSeg = new NativeSegment(32L);
        NativeSegment outSeg = new NativeSegment(32L)) {
      inSeg.setByte(8L, (byte) 0x41);
      outSeg.setByte(0L, (byte) 0x42);
      Addr inPointee = inSeg.addr(8L);
      Addr outPointee = outSeg.addr(0L);
      try (LocaleIconvOwner.PointerCells cells =
          LocaleIconvOwner.PointerCells.produce(inPointee, outPointee)) {
        Addr inCell = cells.inCell();
        Addr outCell = cells.outCell();
        check("cells-in-resolves", inCell.readAddrOff(0L).eq(inPointee));
        check("cells-out-resolves", outCell.readAddrOff(0L).eq(outPointee));
        check("cells-distinct", !inCell.eq(outCell));
        check("cells-retain-in", cells.inPointee().eq(inPointee));
        check("cells-retain-out", cells.outPointee().eq(outPointee));
        check("cells-pointee-bytes-intact",
            inCell.readAddrOff(0L).readInt8Off(0L) == (byte) 0x41
                && outCell.readAddrOff(0L).readInt8Off(0L) == (byte) 0x42);
      }
      try (LocaleIconvOwner.PointerCells endExact =
          LocaleIconvOwner.PointerCells.produce(inSeg.addr(32L), outSeg.addr(32L))) {
        check("cells-end-exact",
            endExact.inCell().readAddrOff(0L).eq(inSeg.addr(32L))
                && endExact.outCell().readAddrOff(0L).eq(outSeg.addr(32L)));
      }
    }

    expectRefused("cells-null-in",
        () -> LocaleIconvOwner.PointerCells.produce(null, Addr.pure(1L)));
    expectRefused("cells-pure-pointee", () -> {
      try (NativeSegment seg = new NativeSegment(8L)) {
        LocaleIconvOwner.PointerCells.produce(Addr.pure(1L), seg.addr(0L));
      }
    });
    expectRefused("cells-static-pointee", () -> {
      try (NativeSegment seg = new NativeSegment(8L)) {
        LocaleIconvOwner.PointerCells.produce(
            seg.addr(0L), Addr.staticBytes(new byte[] {1}));
      }
    });
    NativeSegment closed = new NativeSegment(8L);
    Addr closedPointee = closed.addr(0L);
    closed.close();
    expectRefused("cells-closed-pointee", () -> {
      try (NativeSegment seg = new NativeSegment(8L)) {
        LocaleIconvOwner.PointerCells.produce(closedPointee, seg.addr(0L));
      }
    });
    expectRefused("cells-token-past-end", () -> {
      try (NativeSegment seg = new NativeSegment(8L)) {
        LocaleIconvOwner.PointerCells.produce(seg.addr(0L), seg.addr(9L));
      }
    });
    expectRefused("cells-token-negative", () -> {
      try (NativeSegment seg = new NativeSegment(8L)) {
        LocaleIconvOwner.PointerCells.produce(seg.addr(0L).plus(-1L), seg.addr(0L));
      }
    });

    try (NativeSegment seg = new NativeSegment(16L)) {
      Addr pointee = seg.addr(4L);
      try (LocaleIconvOwner.PointerCells cells =
          LocaleIconvOwner.PointerCells.produce(pointee, seg.addr(0L))) {
        Addr cell = cells.inCell();
        cell.writeInt64Off(0L, pointee.wordBits() + 0x1000L);
        expectRefused("cells-stale-word", () -> cell.readAddrOff(0L));
      }
      try (LocaleIconvOwner.PointerCells cells =
          LocaleIconvOwner.PointerCells.produce(pointee, seg.addr(0L))) {
        Addr cell = cells.inCell();
        cell.writeInt64Off(0L, 0L);
        check("cells-zero-null", cell.readAddrOff(0L).eq(Addr.nullAddr()));
      }
    }

    NativeSegment keepSeg = new NativeSegment(8L);
    Addr keepPointee = keepSeg.addr(0L);
    LocaleIconvOwner.PointerCells spent =
        LocaleIconvOwner.PointerCells.produce(keepPointee, keepPointee);
    Addr spentCell = spent.inCell();
    spent.close();
    expectRefused("cells-close-invalidates", () -> spentCell.readAddrOff(0L));
    keepPointee.writeInt8Off(0L, (byte) 7);
    check("cells-pointee-borrowed", keepPointee.readInt8Off(0L) == (byte) 7);
    keepSeg.close();

    System.out.println("LocaleIconvOwnerCheck: " + passed + " passed, " + failed + " failed");
    if (failed != 0) {
      System.exit(1);
    }
  }
}
