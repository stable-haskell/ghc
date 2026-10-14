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
      throw new IllegalStateException("REFUSED: StablePtr carrier/id mismatch " + ptr.id);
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
   * F-STAB: validate a guest StablePtr carrier (runtime table ownership,
   * intact edges). The lifted-cell installer validates every stored carrier
   * through this single choke point; no duplicated edge checks.
   */
  static StableTable.StablePtr requireCarrier(Object carrier) {
    return requireRuntimePtr(carrier);
  }

  private static StableTable.StablePtr requireRuntimePtr(Object carrier) {
    if (!(carrier instanceof StableTable.StablePtr ptr)) {
      throw new IllegalStateException("REFUSED: non-StablePtr carrier "
          + (carrier == null ? "null" : carrier.getClass().getName()));
    }
    WaitEdge edge = ptr.edge;
    if (ptr.id <= 0L || edge == null
        || edge.kind != WaitEdge.Kind.STABLE_PTR
        || edge.edgeClass != WaitEdge.EdgeClass.ADMIN_ONLY
        || edge.resource != StableTable.RUNTIME
        || edge.waiter != null
        || edge.cancelToken != ptr.id) {
      throw new IllegalStateException("REFUSED: StablePtr is not owned by the runtime table");
    }
    return ptr;
  }
}
