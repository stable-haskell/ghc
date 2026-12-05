// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import java.util.Objects;

/**
 * Global addresses of canonical SCC members.
 *
 * <p>{@link SccAddress} addresses member {@code projectionIndex} of the value
 * SCC hashed to {@code sccHash} ({@code (H_mstg, j)}). {@link AdtConAddress}
 * addresses constructor {@code conIndex} of type-constructor
 * {@code tyConIndex} inside the ADT component hashed to {@code adtHash}
 * ({@code (H_adt, t, c)}).
 *
 * <p>See Note [B3 CAS Hash Inline Budget] in Hash256: address derivation is
 * already allocation-free (field reads plus integer mixing); this class is
 * pinned here so the lane covers all eight CAS sources.
 */
public final class SccAddress {
  private final Hash256 sccHash;
  private final int projectionIndex;

  /** Member {@code projectionIndex} (0-based canonical slot) of {@code sccHash}. */
  public SccAddress(Hash256 sccHash, int projectionIndex) {
    this.sccHash = Objects.requireNonNull(sccHash, "sccHash");
    if (projectionIndex < 0) {
      throw new IllegalArgumentException("projectionIndex must be >= 0");
    }
    this.projectionIndex = projectionIndex;
  }

  public Hash256 sccHash() {
    return sccHash;
  }

  public int projectionIndex() {
    return projectionIndex;
  }

  /**
   * Address-derived lexical cost-center id from {@code (H_mstg,
   * projectionIndex)}: the truncated id of the SCC hash folded with the slot
   * and normalized to nonzero.
   *
   * <p>Slice 3 {@code Info} ids use the finer binder-scoped {@link
   * Hash256#hash64(String, String, String, Hash256)} over {@code (unit,
   * module, binderKey, H_mstg)} (see {@code SymbolSidecar}), which keeps two
   * &alpha;-identical top-level definitions in one module distinct; this
   * address-only id cannot.
   */
  public long lexicalCostCenterId() {
    long id = sccHash.truncatedCostCenterId();
    // 64-bit avalanche (splitmix64 finalizer) over id + slot.
    long z = id + 0x9E3779B97F4A7C15L + (long) projectionIndex * 0xBF58476D1CE4E5B9L;
    z = (z ^ (z >>> 30)) * 0xBF58476D1CE4E5B9L;
    z = (z ^ (z >>> 27)) * 0x94D049BB133111EBL;
    z ^= z >>> 31;
    return z == 0L ? 1L : z;
  }

  @Override
  public boolean equals(Object o) {
    return o instanceof SccAddress a
        && projectionIndex == a.projectionIndex
        && sccHash.equals(a.sccHash);
  }

  @Override
  public int hashCode() {
    return 31 * sccHash.hashCode() + projectionIndex;
  }

  @Override
  public String toString() {
    return "(" + sccHash.toHex().substring(0, 12) + ".., " + projectionIndex + ")";
  }

  /** Constructor address {@code (H_adt, tyConIndex, conIndex)}. */
  public record AdtConAddress(Hash256 adtHash, int tyConIndex, int conIndex) {
    public AdtConAddress {
      Objects.requireNonNull(adtHash, "adtHash");
      if (tyConIndex < 0 || conIndex < 0) {
        throw new IllegalArgumentException("indices must be >= 0");
      }
    }
  }
}
