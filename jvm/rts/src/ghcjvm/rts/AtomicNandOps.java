// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Single-CX NAND steps for the two adopted D5 names ({@code
 * fetchNandWordAddr#}, {@code fetchNandIntArray#}).
 *
 * <p>Lineage: ADR 0022 D5 fixes the NAND function ({@code new = ~(old
 * & operand)}, return OLD, one successful volatile CX) and Goal 0024
 * adopts ONLY these two names as handler-owned non-parking resumable
 * SC RMW. This class is the single-CX step ONLY: each entry performs
 * exactly one frozen single-witness compare-and-exchange and returns
 * its witness. There is no retry, no Pin/segment retention across the
 * call boundary, and no new ordering claim: YIELD-on-loss,
 * resume-continuation delivery, and the multi-attempt memory-order row
 * stay coordinator-owned at integration (Specs, handler, Loader,
 * inventory, Make leaf, memory-order row).
 *
 * <p>Delegation (OffAddr family layout: thin static legs over frozen
 * entries, cf. {@link NarrowAddrCasOps}, {@link OffAddrPointerOps},
 * {@code OffAddrAtomicFamily}):
 *
 * <ul>
 *   <li>{@link #addr} delegates to the frozen {@link Addr#casWord}
 *   word lane (NATIVE-only, open owner, in-span, 8-aligned token,
 *   lifted-intersection refusal all inherited unchanged).</li>
 *   <li>{@link #array} delegates to the frozen {@link
 *   ByteArrayOps#casInt64} element lane (index in machine words;
 *   frozen/mutate, logical bounds, index*width overflow, and
 *   lifted-intersection refusal all inherited unchanged).</li>
 * </ul>
 *
 * <p>Assumptions recorded for the integrator (not decided here):
 *
 * <ul>
 *   <li>Signature order is primop argument order with the entry
 *   witness last: {@code addr(address, operand, expected)}, {@code
 *   array(array, index, operand, expected)}. The coordinator may
 *   reorder at handler wiring.</li>
 *   <li>Ordering per entry is exactly whatever the frozen sibling
 *   provides (volatile CX; Pin-enclosed for arrays). No claim is made
 *   about the multi-attempt SC RMW: that row is coordinator-owned.</li>
 *   <li>{@code Int#} vs {@code Word#} is a Haskell-level sign view;
 *   the NAND bitwise function is representation-identical, hence the
 *   shared {@code long} shape.</li>
 *   <li>The explicit read-only pre-check in {@link #addr} is mirrored
 *   from {@link NarrowAddrCasOps} (loud {@link IllegalStateException}
 *   before any handle op); every other guard is inherited from frozen
 *   {@link Addr#casWord} with its frozen messages.</li>
 * </ul>
 *
 * <p>The six held names ({@code atomicCasWord8Addr#}, {@code
 * atomicCasWord16Addr#}, {@code atomicCasAddrAddr#}, {@code
 * atomicExchangeAddrAddr#}, {@code casInt8Array#}, {@code
 * casInt16Array#}) have no entry here: narrow 8/16 CAS and the
 * Addr-typed RMWs are retained holds with no frozen sibling to mirror
 * (see the author report for the exact open questions).
 */
public final class AtomicNandOps {
  private AtomicNandOps() {}

  /**
   * One {@code fetchNandWordAddr#} entry: a single strong CX of {@code
   * ~(expected & operand)} against {@code expected} at this address's
   * word lane, returning the observed prior word (the OLD witness).
   * A lost race returns the live witness and stores nothing; the
   * caller reseeds and re-enters (coordinator-owned continuation).
   */
  public static long addr(Addr address, long operand, long expected) {
    if (address == null) {
      throw new IllegalStateException("REFUSED: fetchNandWordAddr# on null Addr");
    }
    refuseIfReadOnly(address, "fetchNandWordAddr#");
    return address.casWord(expected, ~(expected & operand));
  }

  /**
   * One {@code fetchNandIntArray#} entry: a single strong CX of {@code
   * ~(expected & operand)} against {@code expected} at element {@code
   * index} (machine words), returning the observed prior element.
   * A lost race returns the live witness and stores nothing; the
   * caller reseeds and re-enters (coordinator-owned continuation).
   */
  public static long array(Object array, long index, long operand, long expected) {
    return ByteArrayOps.casInt64(array, index, expected, ~(expected & operand));
  }

  /**
   * Narrow-CAS mirror: refuse read-only native storage loudly before
   * any handle op. Profile/owner/closed refusal stays with frozen
   * {@link Addr#casWord} (early return, never a divergent message).
   */
  private static void refuseIfReadOnly(Addr address, String operation) {
    if (address.profile() != Addr.Profile.NATIVE || !(address.owner instanceof NativeSegment seg)) {
      return;
    }
    if (seg.isClosed()) {
      return;
    }
    if (seg.segment().isReadOnly()) {
      failReadOnly(operation);
    }
  }

  /**
   * Cold refusal builder (B3 inline-budget outlining): the read-only string
   * concatenation lives here, never on the hot {@link #addr} path, so the
   * entry carries zero {@code invokedynamic} string concats. The message is
   * byte-identical to the pre-B3 inline string.
   */
  private static void failReadOnly(String operation) {
    throw new IllegalStateException("REFUSED: " + operation + " on read-only native storage");
  }
}
