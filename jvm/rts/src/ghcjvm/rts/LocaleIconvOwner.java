// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.Map;

/**
 * Owner-preserving producers for the locale/iconv FFI edge (ICONV-OWN-001).
 *
 * <p>Two disjoint producers, no shared state:
 *
 * <ol>
 *   <li>{@link #localeEncodingAddr()}: the {@code localeEncoding} C string
 *   ({@code DeviceLocale.encodingBytes()}) as an owned read-only {@link
 *   Addr.Profile#NATIVE NATIVE} {@code Addr#}. Each call returns a fresh
 *   immutable owner, so the result never aliases the private {@code
 *   DeviceLocale} bytes nor any previously returned address. NATIVE (not
 *   STATIC) because the pinned consumer ({@code localeEncodingName})
 *   reads the bytes with the mutable {@code readInt8OffAddr#} family,
 *   which refuses STATIC regions; read-only so the immutable {@code
 *   indexCharOffAddr#} family keeps working and guest stores fail
 *   closed through the FFM guard.</li>
 *   <li>{@link PointerCells#produce(Addr, Addr)}: the RTS-constructed
 *   counterpart of the two pointer cells pinned {@code Iconv.hs} builds via
 *   {@code with} ({@code iconvRecode:177-182}). Haskell-created cells carry
 *   no pointee ownership beyond the typed store itself — init pokes compile
 *   to {@code writeAddrOffAddr#} ({@link OffAddrPointerOps#writeAddrOff}, an
 *   installing F-A2 store since Goal 0024 Iconv18), so {@link
 *   Addr#readAddrOff(long)} loads them back. This producer performs the
 *   identical typed store and then publishes the trusted same-package F-A2
 *   registration ({@link Addr#installPointerCells}), retaining cell owners
 *   and pointee owners for the session lifetime.</li>
 * </ol>
 *
 * <p>Explicitly out of scope: the two {@code size_t} count cells (width and
 * placement would be range guesses), any scalar conversion ({@code
 * int2Addr#}/{@code addr2Int#} stay refused inside {@link Addr}), the FFM
 * {@code iconv(3)} call itself, and the {@code cd} handle table — those
 * belong to the future {@code IconvOps} row, not this helper.
 */
public final class LocaleIconvOwner {
  private LocaleIconvOwner() {}

  /**
   * The NUL-terminated locale codeset name as an owned read-only NATIVE
   * {@code Addr#} (automatic lifetime, no close). Fresh immutable owner per
   * call; both the mutable {@code readInt8OffAddr#} family (the pinned
   * consumer) and the immutable {@code indexCharOffAddr#} family observe
   * the {@code DeviceLocale} bytes. Guest stores fail closed.
   */
  public static Addr localeEncodingAddr() {
    return NativeSegment.readOnlyCString(DeviceLocale.encodingBytes()).addr(0);
  }

  /**
   * RTS-owned F-A2-registered iconv pointer-cell pair: one 8-byte NATIVE cell
   * per pointee, each with its own single-entry pointer-cell table.
   *
   * <p>The holder retains the cell owners and the pointee {@code Addr}s (hence
   * their {@code NativeSegment} owners) in final fields. FFM storage is not
   * GC-relocated, so retention is the pin: no {@code ByteArray} Pin is
   * involved and none is claimed. {@code hs_iconv} is UNSAFE (no safe point),
   * so locals/fields suffice per INV-STACK-003; nothing is published to any
   * registry.
   *
   * <p>{@link #close()} closes the two cell owners only. Pointee owners are
   * borrowed, never closed here.
   */
  public static final class PointerCells implements AutoCloseable {
    private final NativeSegment inCellOwner;
    private final NativeSegment outCellOwner;
    private final Addr inPointee;
    private final Addr outPointee;

    private PointerCells(
        NativeSegment inCellOwner, NativeSegment outCellOwner, Addr inPointee, Addr outPointee) {
      this.inCellOwner = inCellOwner;
      this.outCellOwner = outCellOwner;
      this.inPointee = inPointee;
      this.outPointee = outPointee;
    }

    /**
     * Produce a registered cell pair over the two pointee addresses.
     *
     * <p>Fail-closed order, before any allocation: each pointee must be
     * non-null, NATIVE, held by an open {@code NativeSegment}, with its
     * token in {@code [0, size]} (end-exact admitted, mirroring {@link
     * Addr#installPointerCells}; byte dereference of an end-exact pointee is
     * the consumer's own fault). Only then are the 8-byte cell owners
     * allocated, the raw pointer words stored via the same RAW primitive the
     * {@code Iconv.hs} init pokes compile to, and the single-entry F-A2
     * tables installed (expected bits derived from the live target address
     * inside {@code installPointerCells}; F-STAB disjointness enforced
     * there).
     */
    public static PointerCells produce(Addr inPointee, Addr outPointee) {
      NativeSegment inSeg = requirePointee("in", inPointee);
      NativeSegment outSeg = requirePointee("out", outPointee);
      NativeSegment inCellOwner = new NativeSegment(8L);
      boolean inDone = false;
      try {
        NativeSegment outCellOwner = new NativeSegment(8L);
        boolean outDone = false;
        try {
          Addr inCell = inCellOwner.addr(0L);
          Addr outCell = outCellOwner.addr(0L);
          OffAddrPointerOps.writeAddrOff(inCell, 0L, inPointee);
          OffAddrPointerOps.writeAddrOff(outCell, 0L, outPointee);
          Addr.installPointerCells(
              inCellOwner, Map.of(0L, new Addr.PointerTarget(inSeg, inPointee.token)));
          Addr.installPointerCells(
              outCellOwner, Map.of(0L, new Addr.PointerTarget(outSeg, outPointee.token)));
          outDone = true;
          inDone = true;
          return new PointerCells(inCellOwner, outCellOwner, inPointee, outPointee);
        } finally {
          if (!outDone) {
            outCellOwner.close();
          }
        }
      } finally {
        if (!inDone) {
          inCellOwner.close();
        }
      }
    }

    private static NativeSegment requirePointee(String role, Addr pointee) {
      if (pointee == null) {
        throw coldNullPointee(role);
      }
      if (pointee.profile() != Addr.Profile.NATIVE) {
        throw coldProfile(role, pointee.profile());
      }
      if (!(pointee.owner instanceof NativeSegment seg) || seg.isClosed()) {
        throw coldOwner(role);
      }
      long size = seg.byteSize();
      if (pointee.token < 0 || pointee.token > size) {
        throw coldToken(role, pointee.token, size);
      }
      return seg;
    }

    /** Cold null-pointee refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldNullPointee(String role) {
      return new IllegalStateException(
          "REFUSED: iconv " + role + " pointee is a null Addr");
    }

    /** Cold profile refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldProfile(String role, Addr.Profile profile) {
      return new IllegalStateException(
          "REFUSED: iconv " + role + " pointee must be NATIVE, have " + profile);
    }

    /** Cold owner refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldOwner(String role) {
      return new IllegalStateException(
          "REFUSED: iconv " + role + " pointee owner closed or missing");
    }

    /** Cold token refusal: message byte-identical, built off the path. */
    private static IllegalStateException coldToken(String role, long token, long size) {
      return new IllegalStateException(
          "REFUSED: iconv " + role + " pointee token " + token
              + " outside [0," + size + "]");
    }

    /** The registered cell naming the {@code in} pointee (element 0). */
    public Addr inCell() {
      return inCellOwner.addr(0L);
    }

    /** The registered cell naming the {@code out} pointee (element 0). */
    public Addr outCell() {
      return outCellOwner.addr(0L);
    }

    /** The retained {@code in} pointee address. */
    public Addr inPointee() {
      return inPointee;
    }

    /** The retained {@code out} pointee address. */
    public Addr outPointee() {
      return outPointee;
    }

    @Override
    public void close() {
      inCellOwner.close();
      outCellOwner.close();
    }
  }
}
