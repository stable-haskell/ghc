// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * F-A2 source-scoped trusted-cell helpers for the Goal 0024 Q2
 * offaddr-pointer lane ({@code indexAddrOffAddr#}, {@code writeAddrOffAddr#},
 * {@code indexWord8OffAddrAsAddr#}, {@code readWord8OffAddrAsAddr#}, {@code
 * writeWord8OffAddrAsAddr#}).
 *
 * <p>This class adds no cell kinds, no table storage, and no ordering change:
 * every load goes through {@link Addr#readAddrOff(long)} (volatile acquire
 * before the raw load, zero rule, registered-bits equality), and every store
 * goes through the existing {@code Addr.writeInt64Off}/{@code
 * writeInt64OffAt} raw-word primitives. There is deliberately no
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
 * </ul>
 *
 * <p>Writes store the value's machine word ({@link Addr#wordBits}:
 * absolute address for native values, identity token for pure values) as a
 * raw 64-bit word. A later F-A2 load of that cell succeeds only when the
 * trusted producer registered the identical cell and target; otherwise it
 * stale-refuses honestly ({@code unregistered pointer cell} or {@code
 * stale or unregistered pointer word}). Writing {@code nullAddr#} stores
 * zero, which the zero rule maps back to null. Static-literal and
 * closed-owner values refuse inside {@code wordBits}; pure/static/closed
 * bases and span/overflow failures refuse inside the delegated primitives
 * with their existing messages.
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
    if ((byteOffset & 7L) != 0L) {
      throw new IllegalStateException(
          "REFUSED: Word8OffAddrAsAddr load at unaligned byte offset "
              + byteOffset
              + " (F-A2 element discipline addresses 8-byte cells;"
              + " no silent unaligned pointer reinterpretation)");
    }
    return base.readAddrOff(byteOffset / 8);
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
    base.writeInt64Off(index, value.wordBits());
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
    base.writeInt64OffAt(byteOffset, value.wordBits());
  }
}
