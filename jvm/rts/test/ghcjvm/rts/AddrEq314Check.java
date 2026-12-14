// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Goal0037 addreq314 triad: Haskell {@code eqAddr#}/{@code neAddr#} numerical
 * equality on the carrier lane ({@code Addr.eqCarrier} / {@code Addr.eqPlusCarrier},
 * the entries production JvmProductionLower emits for both primops).
 *
 * <p>Regression: pinned primops/should_run/T4442.hs Addr# cell — the value
 * {@code nullPtr `plusPtr` 1234567890123} written into a ByteArray at byte
 * offsets 0..16 reads back and indexes back as an inert word, and the
 * carrier comparison against the owner-null pure original answered false
 * before this slice (the strict internal {@code eq} lane kept inert and
 * pure apart). Positive: matching inert / owner-null pure words compare
 * equal numerically at every signed bound (Long.MIN_VALUE..MAX_VALUE),
 * in both orders, through the fused plus lane with its exact effective
 * offset (wrapping deltas included); managed/static/native carrier
 * semantics are unchanged. Negative: inert never equals native, static
 * or managed carriers (bits collisions grant no provenance — deref and
 * numeric authority still refuse), mismatched words stay unequal, and
 * Java-null carriers, non-address or closed-native fused bases, and
 * unknown owners refuse loudly. The internal strict lanes ({@code eq},
 * {@code eqPlus}, raw-owner {@code eqAddr}) are pinned unchanged.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.AddrEq314Check}.
 */
public final class AddrEq314Check {
  private AddrEq314Check() {}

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
          name + ": expected " + type.getSimpleName() + " caused by '" + cause + "' got " + failure, failure);
    }
    throw new AssertionError(
        name + ": expected " + type.getSimpleName() + " caused by '" + cause + "'");
  }

  private static final long T4442_WORD = 1234567890123L;

  private static Addr inertWithBits(long bits) {
    ByteArray src = new ByteArray(8);
    src.writeInt64(0, bits);
    return ByteArrayPointerOps.readAddrArray(src, 0);
  }

  /** Exact T4442 Addr# shape: write/read/index a pure word at offsets 0..16. */
  private static void regression() {
    Addr expected = Addr.nullAddr().plus(T4442_WORD);
    for (long offset = 0; offset <= 16; offset++) {
      ByteArray marr = new ByteArray(24);
      marr.setRange(0, 24, (byte) 0x34);
      ByteArrayPointerOps.writeWord8ArrayAsAddr(marr, offset, expected);
      boolean fillerIntact =
          (offset == 0 || marr.readInt8((int) offset - 1) == (byte) 0x34)
              && (offset + 8 >= 24 || marr.readInt8((int) offset + 8) == (byte) 0x34);
      Addr read = ByteArrayPointerOps.readWord8ArrayAsAddr(marr, offset);
      ByteArray frozen = marr.freeze();
      Addr indexed = ByteArrayPointerOps.indexWord8ArrayAsAddr(frozen, offset);
      check("regression-t4442-offset-" + offset,
          fillerIntact
              && read.isInertWord() && read.token == T4442_WORD
              && indexed.isInertWord() && indexed.token == T4442_WORD
              && Addr.eqCarrier(read, expected)
              && Addr.eqCarrier(expected, read)
              && Addr.eqCarrier(indexed, expected)
              && Addr.eqCarrier(expected, indexed));
      check("regression-strict-lanes-offset-" + offset,
          !read.eq(expected) && !expected.eq(read) && !read.eqPlus(expected, 0L));
    }
  }

  /** Signed-bound numerical matches, fused effective offsets, unchanged profiles. */
  private static void positive() {
    long[] bounds = {
      Long.MIN_VALUE, -T4442_WORD, -1L, 0L, 1L, T4442_WORD, Long.MAX_VALUE
    };
    for (long v : bounds) {
      Addr inert = inertWithBits(v);
      Addr pure = Addr.pure(v);
      check("positive-signed-bound-" + v,
          Addr.eqCarrier(inert, pure) && Addr.eqCarrier(pure, inert)
              && Addr.eqCarrier(inert, inert) && Addr.eqCarrier(pure, pure));
    }
    Addr inert123 = inertWithBits(T4442_WORD);
    Addr inertZero = Addr.box(inert123.owner, 0L);
    check("positive-inert-zero-null",
        Addr.eqCarrier(inertZero, Addr.nullAddr()) && Addr.eqCarrier(Addr.nullAddr(), inertZero));
    Addr inertMax = inertWithBits(Long.MAX_VALUE);
    Addr inertMin = inertWithBits(Long.MIN_VALUE);
    Addr inert5 = inertWithBits(5L);
    Addr inert10 = inertWithBits(10L);
    Addr inert7 = inertWithBits(7L);
    check("positive-eqplus-null-base",
        Addr.eqPlusCarrier(Addr.nullAddr(), T4442_WORD, inert123));
    check("positive-eqplus-inert-base",
        Addr.eqPlusCarrier(inert123, 0L, Addr.nullAddr().plus(T4442_WORD)));
    check("positive-eqplus-exact-offset",
        Addr.eqPlusCarrier(inert123, 1L, Addr.pure(T4442_WORD + 1L))
            && Addr.eqPlusCarrier(Addr.pure(7L), 3L, Addr.pure(10L))
            && Addr.eqPlusCarrier(inert10, -3L, inert7));
    check("positive-eqplus-wrap-bounds",
        Addr.eqPlusCarrier(inertMax, 1L, Addr.pure(Long.MIN_VALUE))
            && Addr.eqPlusCarrier(Addr.pure(Long.MAX_VALUE), 1L, inertMin)
            && Addr.eqPlusCarrier(inert5, -5L, Addr.nullAddr()));
    check("positive-native-carrier",
        Addr.eqCarrier(Addr.pure(7L), inert7) && Addr.eqCarrier(inert7, Addr.pure(7L)));
    Object referent = new Object();
    Addr m1 = Addr.managedAddr(referent);
    Addr m2 = Addr.managedAddr(referent);
    check("positive-managed-carrier",
        Addr.eqCarrier(m1, m2) && !Addr.eqCarrier(m1, m1.plus(8L)));
    Addr statik = Addr.staticBytes(new byte[] {1, 2, 3, 4});
    check("positive-static-carrier",
        Addr.eqCarrier(statik.plus(2L), statik.plus(2L))
            && !Addr.eqCarrier(statik, Addr.staticBytes(new byte[] {1, 2, 3, 4})));
    try (NativeSegment seg = new NativeSegment(16)) {
      check("positive-native-segment-carrier",
          Addr.eqCarrier(seg.addr(4L), seg.addr(4L))
              && !Addr.eqCarrier(seg.addr(4L), seg.addr(8L))
              && Addr.eqPlusCarrier(seg.addr(4L), 4L, seg.addr(8L)));
    }
    StableTable.StablePtr ptr = StableTable.RUNTIME.mkPtr(new Object());
    try {
      check("positive-mixed-stableptr-carrier",
          Addr.eqCarrier(ptr, ptr)
              && !Addr.eqCarrier(Addr.pure(7L), ptr)
              && !Addr.eqCarrier(ptr, Addr.pure(7L)));
    } finally {
      StableTable.RUNTIME.free(ptr.id);
    }
  }

  /** Cross-provenance inequality and every preserved refusal. */
  private static void negative() {
    Addr inert8 = inertWithBits(8L);
    Addr inert10 = inertWithBits(10L);
    check("negative-numeric-mismatch",
        !Addr.eqCarrier(inert10, Addr.pure(11L))
            && !Addr.eqCarrier(Addr.pure(11L), inert10)
            && !Addr.eqPlusCarrier(inert10, 1L, Addr.pure(10L))
            && !Addr.eqPlusCarrier(Addr.pure(10L), 1L, inert10));
    try (NativeSegment target = new NativeSegment(16)) {
      long bits = target.baseAddress() + 4;
      Addr forged = inertWithBits(bits);
      check("negative-inert-not-native",
          !Addr.eqCarrier(forged, target.addr(4L))
              && !Addr.eqCarrier(target.addr(4L), forged)
              && !Addr.eqPlusCarrier(forged, 0L, target.addr(4L))
              && !Addr.eqPlusCarrier(target.addr(4L), 0L, forged));
      check("negative-strict-lanes-forged",
          !forged.eq(target.addr(4L)) && !forged.eq(Addr.pure(bits))
              && !forged.eqPlus(Addr.pure(bits), 0L)
              && !Addr.eqAddr(forged.owner, forged.token, null, bits));
      expectMsg("negative-forged-read-refuses", IllegalStateException.class, "wrong-profile",
          () -> forged.readInt8Off(0));
      expectMsg("negative-forged-numeric-refuses", IllegalStateException.class, "inert",
          () -> forged.asPureToken());
      expectMsg("negative-forged-lt-refuses", IllegalStateException.class, "inert",
          () -> forged.lt(forged));
    }
    Addr statik8 = Addr.staticBytes(new byte[16]).plus(8L);
    check("negative-inert-not-static",
        !Addr.eqCarrier(inert8, statik8) && !Addr.eqCarrier(statik8, inert8)
            && !Addr.eqPlusCarrier(statik8.plus(-8L), 8L, inert8)
            && !Addr.eqPlusCarrier(inert8, 0L, statik8));
    Addr managed8 = Addr.managedAddr(new Object()).plus(8L);
    check("negative-inert-not-managed",
        !Addr.eqCarrier(inert8, managed8) && !Addr.eqCarrier(managed8, inert8)
            && !Addr.eqPlusCarrier(managed8, 0L, inert8)
            && !Addr.eqPlusCarrier(inert8, 0L, managed8));
    expectMsg("negative-eqcarrier-null-left", IllegalStateException.class,
        "REFUSED: eqAddr# with null carrier", () -> Addr.eqCarrier(null, Addr.pure(1L)));
    expectMsg("negative-eqcarrier-null-right", IllegalStateException.class,
        "REFUSED: eqAddr# with null carrier", () -> Addr.eqCarrier(Addr.pure(1L), null));
    expectMsg("negative-eqplus-null-base", IllegalStateException.class,
        "REFUSED: plusAddr# on a non-address carrier",
        () -> Addr.eqPlusCarrier(null, 1L, Addr.pure(1L)));
    expectMsg("negative-eqplus-foreign-base", IllegalStateException.class,
        "REFUSED: plusAddr# on a non-address carrier",
        () -> Addr.eqPlusCarrier("bogus", 1L, Addr.pure(1L)));
    StableTable.StablePtr fusedBase = StableTable.RUNTIME.mkPtr(new Object());
    try {
      expectMsg("negative-eqplus-stableptr-base", IllegalStateException.class,
          "REFUSED: plusAddr# on a non-address carrier",
          () -> Addr.eqPlusCarrier(fusedBase, 0L, Addr.pure(1L)));
    } finally {
      StableTable.RUNTIME.free(fusedBase.id);
    }
    expectMsg("negative-eqplus-null-other", IllegalStateException.class,
        "REFUSED: eqAddr# with null carrier",
        () -> Addr.eqPlusCarrier(Addr.pure(1L), 1L, null));
    NativeSegment closedSeg = new NativeSegment(16);
    Addr closedAddr = closedSeg.addr(4L);
    closedSeg.close();
    try (NativeSegment openSeg = new NativeSegment(16)) {
      expectMsg("negative-closed-eqcarrier", IllegalStateException.class, "closed or missing",
          () -> Addr.eqCarrier(closedAddr, openSeg.addr(4L)));
      expectMsg("negative-closed-eqplus-base", IllegalStateException.class, "closed or missing",
          () -> Addr.eqPlusCarrier(closedAddr, 0L, Addr.pure(4L)));
      expectMsg("negative-closed-eqplus-before-null", IllegalStateException.class,
          "closed or missing", () -> Addr.eqPlusCarrier(closedAddr, 0L, null));
    }
    Addr unknown = Addr.box(new Object(), 5L);
    expectMsg("negative-unknown-eqcarrier-left", IllegalStateException.class, "unknown owner",
        () -> Addr.eqCarrier(unknown, Addr.pure(5L)));
    expectMsg("negative-unknown-eqcarrier-right", IllegalStateException.class, "unknown owner",
        () -> Addr.eqCarrier(Addr.pure(5L), unknown));
    expectMsg("negative-unknown-eqplus-base", IllegalStateException.class, "unknown owner",
        () -> Addr.eqPlusCarrier(unknown, 0L, Addr.pure(5L)));
  }

  public static void main(String[] args) {
    regression();
    positive();
    negative();
    System.out.println("addreq314-checks " + checks + " PASS");
  }
}
