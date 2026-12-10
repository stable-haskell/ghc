// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/** Generated-code entry points for the stable-pointer primop family. */
public final class StablePtrOps {
  private StablePtrOps() {}

  /** Allocate a fresh stable pointer without evaluating its payload. */
  public static Object make(Object payload) {
    if (payload == null) {
      throw new IllegalStateException("REFUSED: makeStablePtr# on null payload");
    }
    return StableTable.RUNTIME.mkPtr(payload);
  }

  /** Read a stable pointer payload without entering it. */
  public static Object deRef(Object carrier) {
    StableTable.StablePtr ptr = requireRuntimePtr(carrier);
    Object payload = StableTable.RUNTIME.deRef(ptr.id);
    if (payload != ptr.referent) {
      return faultMismatch(ptr);
    }
    return payload;
  }

  /** Compare stable-pointer identities, not the identities of their payloads. */
  public static long equal(Object leftCarrier, Object rightCarrier) {
    StableTable.StablePtr left = requireRuntimePtr(leftCarrier);
    StableTable.StablePtr right = requireRuntimePtr(rightCarrier);
    return left == right ? 1L : 0L;
  }

  /**
   * Pinned {@code hs_free_stable_ptr} (Goal 0028 sharedCAF loser-free):
   * release a runtime-owned carrier. Null, non-carrier, and
   * foreign-table inputs refuse loudly via the ownership check; an
   * already-freed id refuses loudly from the table (no silent
   * double-free).
   */
  public static void free(Object carrier) {
    StableTable.StablePtr ptr = requireRuntimePtr(carrier);
    StableTable.RUNTIME.free(ptr.id);
  }

  /**
   * F-STAB: validate a guest StablePtr carrier (runtime table ownership,
   * intact edges). The lifted-cell installer validates every stored carrier
   * through this single choke point; no duplicated edge checks.
   */
  static StableTable.StablePtr requireCarrier(Object carrier) {
    return requireRuntimePtr(carrier);
  }

  /**
   * Note [Unlifted StablePtr word-lane carrier]
   *
   * <p>{@code StablePtr#} is an AddrRep (word-lane) type: generated code may
   * legitimately present its carrier as an {@link Addr} word (or a boxed
   * {@link Long} id) instead of the {@link StableTable.StablePtr} object.
   * Such a carrier resolves exactly when its word names a still-live runtime
   * carrier ({@link StableTable#getById} hit, then the same ownership check
   * as the object lane); unknown words keep the loud non-carrier refusal on
   * every profile. This widens no FFI lane: a word that names no live
   * carrier is refused identically with and without {@code allowUserFfi},
   * and a hit returns the identical carrier object the object lane returns.
   */
  private static StableTable.StablePtr requireRuntimePtr(Object carrier) {
    // B3: the cheap instanceof runs before any table probe. Every
    // lifted/stable call funnels here with a real carrier, so the hot path
    // stays a single instanceof; the refusal diagnostics live out of line
    // so the hot body stays small enough for C2 to inline.
    if (carrier instanceof StableTable.StablePtr ptr) {
      return requireOwned(ptr);
    }
    if (carrier instanceof Addr addr) {
      StableTable.StablePtr found = StableTable.RUNTIME.getById(addr.wordBits());
      if (found != null) {
        return requireOwned(found);
      }
    }
    if (carrier instanceof Long id) {
      StableTable.StablePtr found = StableTable.RUNTIME.getById(id.longValue());
      if (found != null) {
        return requireOwned(found);
      }
    }
    return faultNonCarrier(carrier);
  }

  /** Hot ownership probe: intact edges on a well-typed carrier. */
  private static StableTable.StablePtr requireOwned(StableTable.StablePtr ptr) {
    WaitEdge edge = ptr.edge;
    if (ptr.id > 0L && edge != null
        && edge.kind == WaitEdge.Kind.STABLE_PTR
        && edge.edgeClass == WaitEdge.EdgeClass.ADMIN_ONLY
        && edge.resource == StableTable.RUNTIME
        && edge.waiter == null
        && edge.cancelToken == ptr.id) {
      return ptr;
    }
    return faultForeign(ptr);
  }

  /** Cold: non-carrier refusal diagnostic (never on the hot path). */
  private static StableTable.StablePtr faultNonCarrier(Object carrier) {
    throw new IllegalStateException("REFUSED: non-StablePtr carrier "
        + (carrier == null ? "null" : carrier.getClass().getName()));
  }

  /** Cold: foreign-table refusal diagnostic (never on the hot path). */
  private static StableTable.StablePtr faultForeign(StableTable.StablePtr ptr) {
    throw new IllegalStateException("REFUSED: StablePtr is not owned by the runtime table");
  }

  /** Cold: carrier/id mismatch refusal (never on the hot path). */
  private static Object faultMismatch(StableTable.StablePtr ptr) {
    throw new IllegalStateException("REFUSED: StablePtr carrier/id mismatch " + ptr.id);
  }
}
