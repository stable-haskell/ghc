// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Immutable location token for a cold stack snapshot chunk. */
public final class StackDecodeCursor {
  private final StackClone.Snapshot snapshot;
  private final int segmentIndex;

  private StackDecodeCursor(StackClone.Snapshot snapshot, int segmentIndex) {
    this.snapshot = snapshot;
    this.segmentIndex = segmentIndex;
  }

  /** The public carrier for a snapshot denotes its top chunk. */
  public static StackDecodeCursor top(StackClone.Snapshot snapshot) {
    if (snapshot == null || snapshot.segmentCount() == 0) {
      throw new IllegalArgumentException("snapshot has no stack chunks");
    }
    return new StackDecodeCursor(snapshot, snapshot.segmentCount() - 1);
  }

  static StackDecodeCursor at(StackClone.Snapshot snapshot, int segmentIndex) {
    return new StackDecodeCursor(snapshot, segmentIndex);
  }

  public StackClone.Snapshot snapshot() {
    return snapshot;
  }

  /** Bottom-first index of the represented cloned chunk. */
  public int segmentIndex() {
    return segmentIndex;
  }

  static StackDecodeCursor resolve(Object carrier) throws StackClone.CloneFailedException {
    if (carrier instanceof StackClone.Snapshot snapshot) {
      if (snapshot.segmentCount() == 0) {
        throw faultEmptySnapshot();
      }
      return top(snapshot);
    }
    if (carrier instanceof StackDecodeCursor cursor
        && cursor.snapshot != null
        && cursor.segmentIndex >= 0
        && cursor.segmentIndex < cursor.snapshot.segmentCount()) {
      return cursor;
    }
    throw faultBadCarrier();
  }

  /** Cold fault constructors for the resolve above: identical diagnostics, outlined. */
  private static StackClone.CloneFailedException faultEmptySnapshot() {
    return fault("snapshot has no chunks");
  }

  private static StackClone.CloneFailedException faultBadCarrier() {
    return fault("carrier is not a snapshot or cursor");
  }

  static StackClone.CloneFailedException fault(String detail) {
    return new StackClone.CloneFailedException(StackClone.FailReason.CORRUPT_EXTENT, detail);
  }
}
