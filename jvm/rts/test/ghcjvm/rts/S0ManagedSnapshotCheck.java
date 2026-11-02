// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Arrays;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Goal 0031 S0 managed byte-span snapshot table checks: every positive and
 * negative path of {@link S0ManagedSnapshotOps} over the
 * {@link ByteArray#s0CapturePlainSpan}/{@link ByteArray#s0WritebackPlainSpan}
 * seams — happy-path isolation and sentinel preservation, zero-length
 * boundary spans, the 4096-byte cap, the one-outstanding-snapshot-per-realm
 * bound with monotonic incarnation serials, all source/destination refusal
 * codes with destination-untouched proof, and the controlled-race
 * {@code S0_BUSY} lease behavior for concurrent release/close during an
 * in-flight writeback.
 *
 * <p>Run: {@code S0ManagedSnapshotCheck} via
 * {@code make rts-s0-managed-snapshot-check}.
 */
public final class S0ManagedSnapshotCheck {
  private S0ManagedSnapshotCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError(name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static byte[] pattern(int n, int seed) {
    byte[] out = new byte[n];
    for (int i = 0; i < n; i++) {
      out[i] = (byte) (seed * 31 + i * 17 + (i >>> 3));
    }
    return out;
  }

  private static ByteArray filled(int n, int seed) {
    ByteArray ba = new ByteArray(n, false);
    ba.writeBytes(0, pattern(n, seed));
    return ba;
  }

  /** Opens a realm and binds it as current; returns the realm serial. */
  private static long freshRealm() {
    long realm = S0ManagedSnapshotOps.openRealm();
    check("realm-opens-positive", realm > 0L);
    S0ManagedSnapshotOps.bindCurrentRealm(realm);
    check("realm-v1-current", S0ManagedSnapshotOps.realmV1() == realm);
    return realm;
  }

  /** Registers one lifted cell at {@code cellOff} on a pinned array. */
  private static StableTable.StablePtr plantLiftedCell(ByteArray pinned, long cellOff) {
    NativeSegment owner = (NativeSegment) pinned.mutableContents().owner;
    check("lifted-owner-present", owner != null);
    StableTable.StablePtr carrier = StableTable.RUNTIME.mkPtr(new Object());
    owner.setLiftedCells(
        new NativeSegment.StablePtrCellTable(Map.of(cellOff, new NativeSegment.StablePtrCell(carrier))));
    return carrier;
  }

  private static void happyPath() {
    long realm = freshRealm();
    ByteArray src = filled(32, 3);
    long tok = S0ManagedSnapshotOps.captureV1(src, 4, 16);
    check("happy-capture", tok > 0L);
    // Mutating the source after capture must not affect the snapshot.
    src.writeBytes(4, new byte[16]);
    byte[] sentinel = pattern(32, 9);
    ByteArray dst = filled(32, 9);
    check("happy-writeback",
        S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 8, 16) == S0ManagedSnapshotOps.S0_OK);
    byte[] expect = pattern(32, 9);
    byte[] captured = pattern(32, 3);
    System.arraycopy(captured, 4, expect, 8, 16);
    check("happy-sentinels-preserved", Arrays.equals(dst.snapshotBytes(0, 32), expect));
    check("happy-release", S0ManagedSnapshotOps.releaseV1(realm, tok) == S0ManagedSnapshotOps.S0_OK);
    check("happy-second-release-stale",
        S0ManagedSnapshotOps.releaseV1(realm, tok) == S0ManagedSnapshotOps.S0_RELEASE_STALE_TOKEN);
    check("happy-writeback-after-release-stale",
        S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 8, 16)
            == S0ManagedSnapshotOps.S0_WRITEBACK_STALE_TOKEN);
    check("happy-close", S0ManagedSnapshotOps.closeRealm(realm) == S0ManagedSnapshotOps.S0_OK);
  }

  private static void zeroLengthBoundary() {
    long realm = freshRealm();
    ByteArray src = filled(16, 5);
    long tok = S0ManagedSnapshotOps.captureV1(src, 16, 0);
    check("zero-capture-at-end", tok > 0L);
    ByteArray dst = filled(16, 7);
    check("zero-writeback-at-end",
        S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 16, 0) == S0ManagedSnapshotOps.S0_OK);
    check("zero-dst-unchanged", Arrays.equals(dst.snapshotBytes(0, 16), pattern(16, 7)));
    check("zero-release", S0ManagedSnapshotOps.releaseV1(realm, tok) == S0ManagedSnapshotOps.S0_OK);
    check("zero-close", S0ManagedSnapshotOps.closeRealm(realm) == S0ManagedSnapshotOps.S0_OK);
  }

  private static void maxSnapshotBoundary() {
    long realm = freshRealm();
    ByteArray src = filled(5000, 11);
    long tok = S0ManagedSnapshotOps.captureV1(src, 0, 4096);
    check("max-capture-4096", tok > 0L);
    check("max-release", S0ManagedSnapshotOps.releaseV1(realm, tok) == S0ManagedSnapshotOps.S0_OK);
    check("max-capture-4097-refuses",
        S0ManagedSnapshotOps.captureV1(src, 0, 4097) == 0L);
    check("max-close", S0ManagedSnapshotOps.closeRealm(realm) == S0ManagedSnapshotOps.S0_OK);
  }

  private static void oneOutstandingPerRealm() {
    long realm = freshRealm();
    ByteArray src = filled(32, 13);
    long tok1 = S0ManagedSnapshotOps.captureV1(src, 0, 16);
    check("outstanding-first", tok1 > 0L);
    check("outstanding-second-refuses",
        S0ManagedSnapshotOps.captureV1(src, 0, 16) == 0L);
    check("outstanding-release",
        S0ManagedSnapshotOps.releaseV1(realm, tok1) == S0ManagedSnapshotOps.S0_OK);
    long tok2 = S0ManagedSnapshotOps.captureV1(src, 0, 16);
    check("outstanding-recapture-monotonic", tok2 > tok1);
    check("outstanding-release-2",
        S0ManagedSnapshotOps.releaseV1(realm, tok2) == S0ManagedSnapshotOps.S0_OK);
    check("outstanding-close", S0ManagedSnapshotOps.closeRealm(realm) == S0ManagedSnapshotOps.S0_OK);
  }

  private static void sourceRefusals() {
    long realm = freshRealm();
    ByteArray src = filled(32, 17);
    check("src-null", S0ManagedSnapshotOps.captureV1(null, 0, 4) == 0L);
    check("src-wrong-kind", S0ManagedSnapshotOps.captureV1("nope", 0, 4) == 0L);
    check("src-negative-off", S0ManagedSnapshotOps.captureV1(src, -1, 4) == 0L);
    check("src-negative-len", S0ManagedSnapshotOps.captureV1(src, 4, -1) == 0L);
    check("src-past-end", S0ManagedSnapshotOps.captureV1(src, 30, 4) == 0L);
    check("src-off-at-size-plus-len", S0ManagedSnapshotOps.captureV1(src, 33, 0) == 0L);
    check("src-huge-off",
        S0ManagedSnapshotOps.captureV1(src, (long) Integer.MAX_VALUE + 1, 1) == 0L);
    check("src-long-max",
        S0ManagedSnapshotOps.captureV1(src, Long.MAX_VALUE, 1) == 0L);

    long liftedRealm = S0ManagedSnapshotOps.openRealm();
    ByteArray pinned = new ByteArray(64, true);
    pinned.pin();
    pinned.writeBytes(0, pattern(64, 19));
    StableTable.StablePtr carrier = plantLiftedCell(pinned, 8L);
    try {
      check("src-lifted-intersect",
          S0ManagedSnapshotOps.captureInRealmV1(liftedRealm, pinned, 4, 16) == 0L);
      check("src-lifted-head-overlap",
          S0ManagedSnapshotOps.captureInRealmV1(liftedRealm, pinned, 0, 9) == 0L);
      check("src-lifted-zero-covered",
          S0ManagedSnapshotOps.captureInRealmV1(liftedRealm, pinned, 10, 0) == 0L);
      long disjoint = S0ManagedSnapshotOps.captureInRealmV1(liftedRealm, pinned, 16, 8);
      check("src-lifted-disjoint-ok", disjoint > 0L);
      check("src-lifted-disjoint-release",
          S0ManagedSnapshotOps.releaseV1(liftedRealm, disjoint) == S0ManagedSnapshotOps.S0_OK);
      long abut = S0ManagedSnapshotOps.captureInRealmV1(liftedRealm, pinned, 8, 0);
      check("src-lifted-zero-at-cell-start-ok", abut > 0L);
      check("src-lifted-zero-at-cell-start-release",
          S0ManagedSnapshotOps.releaseV1(liftedRealm, abut) == S0ManagedSnapshotOps.S0_OK);
    } finally {
      StableTable.RUNTIME.free(carrier.id);
    }
    check("src-close", S0ManagedSnapshotOps.closeRealm(realm) == S0ManagedSnapshotOps.S0_OK);
    check("src-lifted-close",
        S0ManagedSnapshotOps.closeRealm(liftedRealm) == S0ManagedSnapshotOps.S0_OK);
  }

  private static void destinationRefusals() {
    long realm = freshRealm();
    ByteArray src = filled(32, 23);
    long tok = S0ManagedSnapshotOps.captureV1(src, 4, 16);
    check("dst-setup-capture", tok > 0L);

    ByteArray dst = filled(32, 29);
    byte[] before = dst.snapshotBytes(0, 32);
    check("dst-bad-length-short",
        S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 8, 15)
            == S0ManagedSnapshotOps.S0_WRITEBACK_BAD_LENGTH);
    check("dst-bad-length-negative",
        S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 8, -1)
            == S0ManagedSnapshotOps.S0_WRITEBACK_BAD_LENGTH);
    check("dst-short-unchanged", Arrays.equals(dst.snapshotBytes(0, 32), before));

    check("dst-negative-off",
        S0ManagedSnapshotOps.writebackV1(realm, tok, dst, -1, 16)
            == S0ManagedSnapshotOps.S0_WRITEBACK_BAD_BOUNDS);
    check("dst-past-end",
        S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 20, 16)
            == S0ManagedSnapshotOps.S0_WRITEBACK_BAD_BOUNDS);
    check("dst-bounds-unchanged", Arrays.equals(dst.snapshotBytes(0, 32), before));

    ByteArray frozen = filled(32, 31).freeze();
    check("dst-frozen",
        S0ManagedSnapshotOps.writebackV1(realm, tok, frozen, 8, 16)
            == S0ManagedSnapshotOps.S0_WRITEBACK_FROZEN_DEST);

    ByteArray pinnedDst = new ByteArray(32, true);
    pinnedDst.pin();
    pinnedDst.writeBytes(0, pattern(32, 37));
    StableTable.StablePtr carrier = plantLiftedCell(pinnedDst, 8L);
    ByteArray pinnedHead = new ByteArray(32, true);
    pinnedHead.pin();
    pinnedHead.writeBytes(0, pattern(32, 39));
    StableTable.StablePtr headCarrier = plantLiftedCell(pinnedHead, 0L);
    try {
      check("dst-lifted-intersect",
          S0ManagedSnapshotOps.writebackV1(realm, tok, pinnedDst, 4, 16)
              == S0ManagedSnapshotOps.S0_WRITEBACK_LIFTED_SPAN);
      check("dst-lifted-head-cell",
          S0ManagedSnapshotOps.writebackV1(realm, tok, pinnedHead, 4, 16)
              == S0ManagedSnapshotOps.S0_WRITEBACK_LIFTED_SPAN);
      check("dst-lifted-unchanged",
          Arrays.equals(pinnedDst.snapshotBytes(0, 32), pattern(32, 37)));
      check("dst-lifted-head-unchanged",
          Arrays.equals(pinnedHead.snapshotBytes(0, 32), pattern(32, 39)));
    } finally {
      StableTable.RUNTIME.free(carrier.id);
      StableTable.RUNTIME.free(headCarrier.id);
    }

    // A zero-length writeback still refuses a strictly covering lifted cell;
    // the snapshot itself must be zero-length so the length preflight passes.
    long zeroRealm = S0ManagedSnapshotOps.openRealm();
    long tokZ = S0ManagedSnapshotOps.captureInRealmV1(zeroRealm, src, 8, 0);
    check("dst-lifted-zero-setup", tokZ > 0L);
    check("dst-lifted-zero-covered",
        S0ManagedSnapshotOps.writebackV1(zeroRealm, tokZ, pinnedDst, 10, 0)
            == S0ManagedSnapshotOps.S0_WRITEBACK_LIFTED_SPAN);
    check("dst-lifted-zero-still-live",
        S0ManagedSnapshotOps.releaseV1(zeroRealm, tokZ) == S0ManagedSnapshotOps.S0_OK);
    check("dst-lifted-zero-close",
        S0ManagedSnapshotOps.closeRealm(zeroRealm) == S0ManagedSnapshotOps.S0_OK);

    check("dst-stale-token",
        S0ManagedSnapshotOps.writebackV1(realm, tok + 999, dst, 8, 16)
            == S0ManagedSnapshotOps.S0_WRITEBACK_STALE_TOKEN);
    check("dst-realm-mismatch",
        S0ManagedSnapshotOps.writebackV1(realm + 999, tok, dst, 8, 16)
            == S0ManagedSnapshotOps.S0_WRITEBACK_BAD_REALM);
    check("dst-token-still-releasable",
        S0ManagedSnapshotOps.releaseV1(realm, tok) == S0ManagedSnapshotOps.S0_OK);
    check("dst-close", S0ManagedSnapshotOps.closeRealm(realm) == S0ManagedSnapshotOps.S0_OK);

    long closedRealm = S0ManagedSnapshotOps.openRealm();
    ByteArray src2 = filled(32, 41);
    long tok2 = S0ManagedSnapshotOps.captureInRealmV1(closedRealm, src2, 0, 8);
    check("dst-closed-setup", tok2 > 0L);
    check("dst-closed-close",
        S0ManagedSnapshotOps.closeRealm(closedRealm) == S0ManagedSnapshotOps.S0_OK);
    ByteArray dst2 = filled(32, 43);
    check("dst-closed-writeback",
        S0ManagedSnapshotOps.writebackV1(closedRealm, tok2, dst2, 0, 8)
            == S0ManagedSnapshotOps.S0_WRITEBACK_BAD_REALM);
    check("dst-closed-release",
        S0ManagedSnapshotOps.releaseV1(closedRealm, tok2) == S0ManagedSnapshotOps.S0_RELEASE_BAD_REALM);
  }

  private static void busyLease() {
    long realm = freshRealm();
    ByteArray src = filled(32, 47);
    ByteArray dst = filled(32, 53);
    long tok = S0ManagedSnapshotOps.captureV1(src, 4, 16);
    check("busy-setup-capture", tok > 0L);

    AtomicInteger releaseDuringWriteback = new AtomicInteger(999);
    S0ManagedSnapshotOps.s0WritebackInFlightHook =
        () -> releaseDuringWriteback.set(S0ManagedSnapshotOps.releaseV1(realm, tok));
    int writeStatus;
    try {
      writeStatus = S0ManagedSnapshotOps.writebackV1(realm, tok, dst, 8, 16);
    } finally {
      S0ManagedSnapshotOps.s0WritebackInFlightHook = null;
    }
    check("busy-writeback-succeeds", writeStatus == S0ManagedSnapshotOps.S0_OK);
    check("busy-release-during-writeback",
        releaseDuringWriteback.get() == S0ManagedSnapshotOps.S0_BUSY);
    byte[] expect = pattern(32, 53);
    System.arraycopy(pattern(32, 47), 4, expect, 8, 16);
    check("busy-writeback-landed", Arrays.equals(dst.snapshotBytes(0, 32), expect));
    check("busy-token-survives",
        S0ManagedSnapshotOps.releaseV1(realm, tok) == S0ManagedSnapshotOps.S0_OK);
    check("busy-close", S0ManagedSnapshotOps.closeRealm(realm) == S0ManagedSnapshotOps.S0_OK);

    long closingRealm = S0ManagedSnapshotOps.openRealm();
    long tok2 = S0ManagedSnapshotOps.captureInRealmV1(closingRealm, src, 0, 8);
    check("busy-close-setup", tok2 > 0L);
    ByteArray dst2 = filled(32, 59);
    AtomicInteger closeDuringWriteback = new AtomicInteger(999);
    S0ManagedSnapshotOps.s0WritebackInFlightHook =
        () -> closeDuringWriteback.set(S0ManagedSnapshotOps.closeRealm(closingRealm));
    int writeStatus2;
    try {
      writeStatus2 = S0ManagedSnapshotOps.writebackV1(closingRealm, tok2, dst2, 0, 8);
    } finally {
      S0ManagedSnapshotOps.s0WritebackInFlightHook = null;
    }
    check("busy-close-during-writeback", closeDuringWriteback.get() == S0ManagedSnapshotOps.S0_BUSY);
    check("busy-close-writeback-lands", writeStatus2 == S0ManagedSnapshotOps.S0_OK);
    check("busy-closed-release-refuses",
        S0ManagedSnapshotOps.releaseV1(closingRealm, tok2) == S0ManagedSnapshotOps.S0_RELEASE_BAD_REALM);
    check("busy-closed-writeback-refuses",
        S0ManagedSnapshotOps.writebackV1(closingRealm, tok2, dst2, 0, 8)
            == S0ManagedSnapshotOps.S0_WRITEBACK_BAD_REALM);
    check("busy-closed-capture-refuses",
        S0ManagedSnapshotOps.captureInRealmV1(closingRealm, src, 0, 8) == 0L);
  }

  public static void main(String[] args) {
    happyPath();
    zeroLengthBoundary();
    maxSnapshotBoundary();
    oneOutstandingPerRealm();
    sourceRefusals();
    destinationRefusals();
    busyLease();
    System.out.println("s0-managed-snapshot-checks " + checks);
  }
}
