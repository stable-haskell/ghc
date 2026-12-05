// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.foreign.MemorySegment;

/**
 * Storage-only atomic envelope + gate for one physical native allocation
 * (Goal 0024 narrow-Addr gate; INV-RTS-004).
 *
 * <p>One {@code AtomicStorage} covers one physical allocation — a direct
 * {@link NativeSegment} arena block or a pinned {@link ByteArray} envelope —
 * and every participating guest atomic on that allocation synchronizes on
 * the same dedicated {@link #gate}: 8/16/32/64-bit CAS, word atomic
 * read/write/fetch/exchange, and typed pointer stores/CAS/exchange. The
 * gate is storage-only: a bare monitor object plus the envelope view, with
 * no {@code ByteArray}, {@code Pin}, guest-closure, snapshot, or guest-identity
 * backreference (ADR 0019 leaf edges), so a borrowed owner retains exactly
 * its storage and lifetime, never its lender.
 *
 * <p>The {@link #envelope} is the proven aligned physical span. It starts at
 * the logical base and spans at least the {@code roundUp4} cover of the
 * public logical extent, so every in-span narrow lane's 4-aligned 32-bit
 * cover lies inside it; public logical extents ({@link NativeSegment#byteSize},
 * FFM span checks on the exact view) stay exact and never expose padding.
 * Direct owners allocate the padded envelope with a proven 8-aligned base;
 * trusted {@code ByteArray} borrowing passes its proven envelope with the
 * identical allocation gate (checked at the bridge: matching bases,
 * sufficient cover, 8-aligned base, writable envelope).
 *
 * <p>Ordering (INV-RTS-004): entering the gate monitor acquires, exiting
 * releases, so participating atomics on one allocation form one
 * happens-before chain and overlapping widths (a narrow cover sharing bytes
 * with a word lane, a pointer word sharing bytes with a narrow lane)
 * linearize instead of tearing or witnessing across each other. This monitor
 * edge is added to — never instead of — the existing discipline: volatile
 * {@code VarHandle} accesses, full-barrier CAS, the F-A2 immutable-table
 * release/acquire publication, and the existing source-owner ({@code
 * NativeSegment}) and {@code Pin} synchronization are all retained. Lock
 * order is {@code Pin}/source-owner monitor {@code ->} storage gate, never
 * reversed and never a target-owner monitor; the gate is always a leaf, so
 * no new deadlock cycle exists. Replacement and unpin install fresh
 * allocation state (a fresh gate with the fresh view); an old {@code Addr}
 * keeps its old envelope, gate, and lifetime, detached from the new view.
 *
 * <p>UNQUALIFIED (explicitly not language UB): raw/foreign writers that
 * bypass every participant, setup-time full-table replacement racing a
 * concurrent typed op, owner close racing an op from another thread, and
 * native/{@code Pin} lifecycle sharing outside this contract. A cover word
 * that changes under the gate can only come from such excluded
 * interference, so a gated narrow CAS fails closed loudly there instead of
 * ever reporting a false narrow mismatch.
 */
final class AtomicStorage {
  private final MemorySegment envelope;
  private final Object gate;

  /**
   * One envelope + dedicated gate pair. Both references are required; the
   * trusted callers (direct allocation, trusted borrowing) supply a proven
   * envelope and a fresh-per-allocation gate.
   */
  /*
   * Note [B3 AtomicStorage Cold Outlining]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * The constructor is the hot gate-pairing entry: both refusal constructors
   * build out of line via the cold builders below, so the hot entry keeps
   * zero allocation on success and stays under the C2 325B inline budget.
   * Messages and the envelope/gate pairing are byte-identical; the
   * storage-only gate discipline (INV-RTS-004) is untouched.
   */
  AtomicStorage(MemorySegment envelope, Object gate) {
    if (envelope == null) {
      throw refuseNullEnvelope();
    }
    if (gate == null) {
      throw refuseNullGate();
    }
    this.envelope = envelope;
    this.gate = gate;
  }

  /** Cold refusal builder (See Note [B3 AtomicStorage Cold Outlining]). */
  private static IllegalArgumentException refuseNullEnvelope() {
    return new IllegalArgumentException("atomic storage envelope must not be null");
  }

  /** Cold refusal builder (See Note [B3 AtomicStorage Cold Outlining]). */
  private static IllegalArgumentException refuseNullGate() {
    return new IllegalArgumentException("atomic storage gate must not be null");
  }

  /** The proven aligned physical span (a superset of the logical extent). */
  MemorySegment envelope() {
    return envelope;
  }

  /** The dedicated storage-only gate monitor for this allocation. */
  Object gate() {
    return gate;
  }
}
