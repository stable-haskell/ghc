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

  private static StableTable.StablePtr requireRuntimePtr(Object carrier) {
    // B3: the cheap instanceof runs before the system-property lookup. Every
    // lifted/stable call funnels here with a real carrier (never an Addr),
    // so the hot path skips one synchronized property-table read per call;
    // behavior is identical (both conjuncts are pure, order is
    // unobservable). The refusal diagnostics live out of line so the hot
    // body stays small enough for C2 to inline.
    if (carrier instanceof Addr addr && Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      StableTable.StablePtr found = StableTable.RUNTIME.findPtr(addr.wordBits());
      if (found != null) {
        return found;
      }
    }
    if (carrier instanceof StableTable.StablePtr ptr) {
      return requireOwned(ptr);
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
