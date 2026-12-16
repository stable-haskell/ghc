// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Wave-302 slot-10 triad check for the {@code UnalignedAddrPrimOps} /
 * {@code Monoid_ByteArray} / {@code cgrun066} / {@code overflow1} cluster.
 *
 * <p>Regression: the {@code Addr#} arm of {@code UnalignedAddrPrimOps}
 * writes a pure token ({@code nullPtr `plusPtr` int}) through
 * {@code writeWord8OffAddrAsAddr#} over a pinned {@code ByteArray} contents
 * {@code Addr#} at byte offsets 0..16 and reads it back through
 * {@code index}/{@code readWord8OffAddrAsAddr#}. The pinned-contents owner
 * is borrowed direct-buffer storage, yet {@link OffAddrPointerOps} applied
 * the strict arena F-A2 discipline: aligned reads stale-refused the
 * unregistered pure word and unaligned reads refused outright, crashing
 * the program (pixel bad exit 4). The pinned-contents lane now resolves
 * like the {@code ByteArrayPointerOps} logical lane (registered cells
 * keep native provenance; unregistered nonzero words reinterpret as the
 * pure token they were written from; a zero unaligned word still refuses
 * before the zero rule), while arena-owned segments keep the frozen
 * strict contract. Scalar unaligned arms route through {@code Addr} and
 * {@code Monoid_ByteArray}/{@code overflow1} size validation through
 * {@code ByteArrayOps} + compiler-emitted {@code timesInt2#} (not owned
 * here); the copy-overflow negatives below pin the owned
 * {@link ByteArrayAddrCopyOps} fail-closed size validation those tests
 * depend on, and the STATIC copy leg pins the owned NUL-terminator copy
 * beside {@code cgrun066}'s C-string reads.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g --enable-native-access=ALL-UNNAMED
 * -cp <rts>:<rts-test> ghcjvm.rts.PrimOpsW302Check}.
 */
public final class PrimOpsW302Check {
  private PrimOpsW302Check() {}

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

  private static void expect(
      String name, Class<? extends Throwable> type, String cause, ThrowingRunnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (type.isInstance(failure)
          && (cause == null
              || (failure.getMessage() != null && failure.getMessage().contains(cause)))) {
        checks++;
        System.out.println("ok " + name);
        return;
      }
      throw new AssertionError(name + ": wrong refusal " + failure, failure);
    }
    throw new AssertionError(name + ": expected refusal");
  }

  /** Regression (+): pure-token Addr roundtrip on pinned contents, offsets 0..16. */
  private static void pinnedPureRoundtrip() {
    ByteArray ba = ByteArrayOps.newPinnedByteArray(24);
    Addr contents = ByteArrayOps.mutableByteArrayContents(ba);
    long bits = 1234567890123L;
    for (long off = 0; off <= 16; off++) {
      final long at = off;
      ByteArrayOps.writeAsInt64(ba, 0, 0x3434343434343434L);
      ByteArrayOps.writeAsInt64(ba, 8, 0x3434343434343434L);
      ByteArrayOps.writeAsInt64(ba, 16, 0x3434343434343434L);
      OffAddrPointerOps.writeAddrOffAt(contents, at, Addr.pure(bits));
      Addr got = OffAddrPointerOps.readAddrOffAt(contents, at);
      check("reg-pinned-pure-off" + at, got.eq(Addr.pure(bits)) && got.token == bits);
      check("reg-pinned-bytes-off" + at, ByteArrayOps.asInt64(ba, at) == bits);
    }
    // Frozen pinned contents take the same lane (index view in the test):
    // write through the mutable contents Addr, freeze, read back through
    // the frozen contents Addr.
    ByteArray ba2 = ByteArrayOps.newPinnedByteArray(24);
    Addr contents2 = ByteArrayOps.mutableByteArrayContents(ba2);
    OffAddrPointerOps.writeAddrOffAt(contents2, 5, Addr.pure(bits));
    Addr frozen = ByteArrayOps.byteArrayContents(ba2.freeze());
    check("pos-pinned-frozen-writeVisible", ByteArrayOps.asInt64(ba2, 5) == bits);
    check(
        "pos-frozen-contents-roundtrip",
        OffAddrPointerOps.readAddrOffAt(frozen, 5).eq(Addr.pure(bits)));
  }

  /** Positive: registered native cells on pinned contents keep provenance. */
  private static void pinnedRegisteredRoundtrip() {
    ByteArray ba = ByteArrayOps.newPinnedByteArray(24);
    Addr contents = ByteArrayOps.mutableByteArrayContents(ba);
    try (NativeSegment target = new NativeSegment(16)) {
      OffAddrPointerOps.writeAddrOffAt(contents, 3, target.addr(4));
      Addr got = OffAddrPointerOps.readAddrOffAt(contents, 3);
      check(
          "pos-pinned-registered-unaligned",
          got.owner == target && got.token == 4 && got.profile() == Addr.Profile.NATIVE);
      OffAddrPointerOps.writeAddrOffAt(contents, 8, target.addr(0));
      Addr gotAligned = OffAddrPointerOps.readAddrOffAt(contents, 8);
      check(
          "pos-pinned-registered-aligned",
          gotAligned.owner == target && gotAligned.token == 0);
      // A zero word on the aligned pinned lane still maps to nullAddr#.
      OffAddrPointerOps.writeAddrOffAt(contents, 16, Addr.nullAddr());
      check(
          "pos-pinned-aligned-zero-null",
          OffAddrPointerOps.readAddrOffAt(contents, 16).eq(Addr.nullAddr()));
    }
  }

  /** Negative: arena-owned segments keep the frozen strict F-A2 contract. */
  private static void arenaStrictPreserved() {
    try (NativeSegment seg = new NativeSegment(32)) {
      Addr base = seg.addr(0);
      OffAddrPointerOps.writeAddrOffAt(base, 0, Addr.pure(0x1234L));
      expect(
          "neg-arena-aligned-pure-unregistered",
          IllegalStateException.class,
          "unregistered",
          () -> OffAddrPointerOps.readAddrOffAt(base, 0));
      expect(
          "neg-arena-unaligned",
          IllegalStateException.class,
          "unaligned",
          () -> OffAddrPointerOps.readAddrOffAt(base, 1));
      expect(
          "neg-pure-base",
          IllegalStateException.class,
          "wrong-profile",
          () -> OffAddrPointerOps.readAddrOffAt(Addr.pure(0), 0));
    }
  }

  /** Negative: pinned zero/span refusals fail closed (shape before zero rule). */
  private static void pinnedRefusals() {
    ByteArray ba = ByteArrayOps.newPinnedByteArray(24);
    Addr contents = ByteArrayOps.mutableByteArrayContents(ba);
    expect(
        "neg-pinned-unaligned-zero",
        IllegalStateException.class,
        "unaligned",
        () -> OffAddrPointerOps.readAddrOffAt(contents, 1));
    expect(
        "neg-pinned-unaligned-span",
        IllegalStateException.class,
        "unaligned",
        () -> OffAddrPointerOps.readAddrOffAt(contents, 17));
    expect(
        "neg-pinned-aligned-span",
        IndexOutOfBoundsException.class,
        null,
        () -> OffAddrPointerOps.readAddrOffAt(contents, 24));
    // Numeric-only storage (no typed store on this owner) keeps the
    // strict pointer-lane refusal even when pinned (w299 shape).
    ByteArray numeric = ByteArrayOps.newPinnedByteArray(24);
    Addr numericContents = ByteArrayOps.mutableByteArrayContents(numeric);
    numericContents.writeInt64OffAt(1, 0x1122334455667788L);
    expect(
        "neg-pinned-numeric-only-unaligned",
        IllegalStateException.class,
        "unaligned",
        () -> OffAddrPointerOps.readAddrOffAt(numericContents, 1));
  }

  /** Negative/positive: owned copy size validation + STATIC NUL copy (cgrun066 neighbour). */
  private static void copySizeValidation() {
    ByteArray src = ByteArrayOps.newByteArray(8);
    ByteArray dst = ByteArrayOps.newByteArray(8);
    try (NativeSegment seg = new NativeSegment(8)) {
      expect(
          "neg-copy-huge-len",
          ArithmeticException.class,
          "length",
          () -> ByteArrayAddrCopyOps.toAddr(src, 0, seg.addr(0), Long.MAX_VALUE));
      expect(
          "neg-copy-negative-len",
          IndexOutOfBoundsException.class,
          "negative length",
          () -> ByteArrayAddrCopyOps.fromAddr(seg.addr(0), dst, 0, -1));
      expect(
          "neg-copy-pure-dst",
          IllegalStateException.class,
          null,
          () -> ByteArrayAddrCopyOps.toAddr(src, 0, Addr.pure(0), 8));
      check("neg-copy-dst-unchanged", ByteArrayOps.asInt64(dst, 0) == 0L);
    }
    // Positive: STATIC literal plus NUL terminator copies byte-exact (cgrun066 shape).
    ByteArray out = ByteArrayOps.newByteArray(4);
    ByteArrayAddrCopyOps.fromAddr(Addr.staticBytes(new byte[] {'f', 'f'}), out, 0, 3);
    check(
        "pos-static-nul-copy",
        ByteArrayOps.indexInt8(out, 0) == 'f'
            && ByteArrayOps.indexInt8(out, 1) == 'f'
            && ByteArrayOps.indexInt8(out, 2) == 0);
    expect(
        "neg-static-overrun-keeps-dst",
        IndexOutOfBoundsException.class,
        null,
        () -> ByteArrayAddrCopyOps.fromAddr(Addr.staticBytes(new byte[] {'f'}), out, 3, 2));
    check("neg-static-overrun-tail-intact", ByteArrayOps.indexInt8(out, 3) == 0);
  }

  public static void main(String[] args) {
    pinnedPureRoundtrip();
    pinnedRegisteredRoundtrip();
    arenaStrictPreserved();
    pinnedRefusals();
    copySizeValidation();
    System.out.println("PrimOpsW302Check PASS (" + checks + " checks)");
  }
}
