// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * F-A2 source-scoped trusted-cell helpers for the Goal 0024 Q2
 * offaddr-pointer lane ({@code indexAddrOffAddr#}, {@code writeAddrOffAddr#},
 * {@code indexWord8OffAddrAsAddr#}, {@code readWord8OffAddrAsAddr#}, {@code
 * writeWord8OffAddrAsAddr#}).
 *
 * <p>This class adds no cell kinds or table storage: every load goes through
 * {@link Addr#readAddrOff(long)} (volatile acquire before the raw load, zero
 * rule, registered-bits equality), and typed stores delegate to
 * {@link NativePointerStoreOps}, which updates the source owner's existing
 * immutable F-A2 table alongside the raw word. Raw word stores and copies do
 * not create pointer ownership. There is deliberately no
 * byte-offset load implementation here: duplicating the acquire/zero/stale
 * guards would fork the frozen F-A2 discipline. Instead the Word8As views
 * delegate to the element discipline exactly when the byte offset names an
 * 8-byte cell, and refuse loudly otherwise:
 *
 * <ul>
 *   <li>Aligned byte offsets ({@code off % 8 == 0}) delegate to {@code
 *   readAddrOff(off / 8)}. The delegation is exact: {@code
 *   multiplyExact(off / 8, 8)} cannot overflow (its magnitude is at most
 *   {@code |off|}), so the element path computes the identical {@code
 *   addExact(token, off)} cell, span check, table acquire, and stale
 *   comparison as a native byte-offset F-A2 load would.</li>
 *   <li>Unaligned byte offsets refuse with {@link IllegalStateException}
 *   before any load, including before the zero rule. Shape checks precede
 *   the zero rule throughout the F-A2 paths (span checks behave the same
 *   way in {@link Addr#readAddrOff(long)}), so a zero unaligned word
 *   refuses rather than returning null. This is a loud target-defined
 *   restriction of the frozen contract, never a silent reinterpretation:
 *   there is no arbitrary {@code long} to {@code Addr} conversion on any
 *   path.</li>
 *   <li>Exception: a pure pinned ByteArray contents base (never touched
 *   by C) resolves through {@link Addr#resolveByteArrayWord} via
 *   {@code Addr.resolveByteArrayContentsWord8} at any byte offset —
 *   registered cells keep native provenance, every other word is inert
 *   data, and span/lifted/partial/stale refusals are unchanged. Inert
 *   words grant no dereference or FFI authority, so this mints no
 *   arbitrary native address; every other owner stays strict above.</li>
 * </ul>
 *
 * <p>A typed native-target store writes its checked absolute address and
 * publishes the matching source-cell owner/offset/expected-bits record after
 * the bytes. It replaces overlapping records and preserves unrelated records
 * verbatim. PURE values retain their raw token representation but do not
 * register ownership; {@code nullAddr#} stores zero and clears overlapping
 * ownership so the load zero rule returns null. STATIC values refuse. Each
 * store validates the complete destination, target, read-only state, and
 * lifted-cell disjointness before changing bytes. Same-source typed stores
 * serialize with one another. Unsynchronized native mutation and close races
 * remain unqualified; raw word stores/copies remain raw and never register.
 */
public final class OffAddrPointerOps {
  private OffAddrPointerOps() {}

  /**
   * Byte-offset trusted pointer load for {@code readWord8OffAddrAsAddr#}
   * and {@code indexWord8OffAddrAsAddr#}: exact F-A2 delegation on aligned
   * offsets, loud refusal on unaligned ones.
   */
  public static Addr readAddrOffAt(Addr base, long byteOffset) {
    if (base == null) {
      throw new IllegalStateException(
          "REFUSED: Word8OffAddrAsAddr load with null Addr");
    }
    // Pure ByteArray contents base (upstream UnalignedAddrPrimOps): the
    // same inert discipline as the ByteArray carrier lane, at any byte
    // offset. Null means some other owner: strict F-A2 below, unchanged.
    Addr contents = base.resolveByteArrayContentsWord8(byteOffset);
    if (contents != null) {
      return contents;
    }
    // B3: the unaligned arm (system-property lookup plus diagnostic build)
    // lives in a cold helper so the aligned hot path stays lean and carries
    // zero invokedynamic string concats.
    if ((byteOffset & 7L) != 0L) {
      return unalignedRead(base, byteOffset);
    }
    // B3: the guard above proves byteOffset is an exact multiple of 8, so the
    // shift is exactly the division for every long (negatives included: exact
    // division coincides with floor), without paying a long-divide on the
    // hot element path.
    return base.readAddrOff(byteOffset >> 3);
  }

  /** Cold unaligned arm of {@link #readAddrOffAt}: exact prior semantics. */
  private static Addr unalignedRead(Addr base, long byteOffset) {
    if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      return base.readAddrOffByteOffset(byteOffset);
    }
    throw new IllegalStateException(
        "REFUSED: Word8OffAddrAsAddr load at unaligned byte offset "
            + byteOffset
            + " (F-A2 element discipline addresses 8-byte cells;"
            + " no silent unaligned pointer reinterpretation)");
  }

  /**
   * Element pointer store for {@code writeAddrOffAddr#}: raw-word store of
   * the value's machine word at {@code base + index*8}, so a later F-A2
   * load stale-refuses unless the trusted producer registered the cell.
   */
  public static void writeAddrOff(Addr base, long index, Addr value) {
    if (base == null) {
      throw new IllegalStateException(
          "REFUSED: writeAddrOffAddr# with null base Addr");
    }
    if (value == null) {
      throw new IllegalStateException(
          "REFUSED: writeAddrOffAddr# with null value Addr");
    }
    NativePointerStoreOps.writeAddrOff(base, index, value);
  }

  /**
   * Byte-offset pointer store for {@code writeWord8OffAddrAsAddr#}: raw-word
   * store of the value's machine word at {@code base + byteOffset}.
   */
  public static void writeAddrOffAt(Addr base, long byteOffset, Addr value) {
    if (base == null) {
      throw new IllegalStateException(
          "REFUSED: writeWord8OffAddrAsAddr# with null base Addr");
    }
    if (value == null) {
      throw new IllegalStateException(
          "REFUSED: writeWord8OffAddrAsAddr# with null value Addr");
    }
    NativePointerStoreOps.writeAddrOffAt(base, byteOffset, value);
  }
}
