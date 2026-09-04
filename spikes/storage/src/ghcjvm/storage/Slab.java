// SPDX-License-Identifier: Apache-2.0
package ghcjvm.storage;

/**
 * The handle/slab comparand under measurement. A node is two consecutive ints
 * in one flat {@code int[]}: {@code [payload, nextHandle]}. A "reference" is an
 * int handle, which is the word index of the node inside the arena.
 *
 * <p>This is a measurement comparand and nothing else. What it deliberately
 * does NOT have, and therefore does not pay for, is recorded in README.md and
 * in the results header:
 *
 * <ul>
 *   <li>no reclamation of any kind: allocation is a bump of {@link #cursor},
 *       and {@link #reset()} frees an entire generation in O(1) with no
 *       tracing, no copying and no finalization;
 *   <li>no per-object header, so no class identity, no monitor, no hash;
 *   <li>no way to hold a host reference (a boxed value, a byte array, an FFM
 *       segment) without a side table this prototype does not implement;
 *   <li>no write barrier, no card marking, no safepoint interaction;
 *   <li>no bounds discipline beyond the JVM's own array bounds check.
 * </ul>
 *
 * Any number produced against this class is a number for that reduced object,
 * not for a storage layer that could carry Haskell closure semantics.
 */
public final class Slab {
  /** Words per node: [0] payload, [1] next handle. */
  public static final int STRIDE = 2;
  public static final int NIL = -1;

  public final int[] words;
  public int cursor;

  public Slab(int capacityNodes) {
    this.words = new int[capacityNodes * STRIDE];
    this.cursor = 0;
  }

  /** Bump-allocate one node; returns its handle. */
  public int alloc(int payload, int next) {
    int h = cursor;
    words[h] = payload;
    words[h + 1] = next;
    cursor = h + STRIDE;
    return h;
  }

  /** Drop every node in O(1). No tracing, no copying, no finalization. */
  public void reset() {
    cursor = 0;
  }

  public int liveNodes() {
    return cursor / STRIDE;
  }
}
