// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Stable pointer and stable name tables (Goal 0011). StablePtr is a strong
 * registered root until freed. StableName equality is same-object; semantic
 * death cleanup is deferred to Goal 0012.
 */
public final class StableTable {
  public static final class StablePtr {
    public final long id;
    public final Object referent;
    public final WaitEdge edge; // ADMIN_ONLY classification for HRP

    StablePtr(long id, Object referent, WaitEdge edge) {
      this.id = id;
      this.referent = referent;
      this.edge = edge;
    }
  }

  public static final class StableName {
    public final long id;
    public final Object referent;

    StableName(long id, Object referent) {
      this.id = id;
      this.referent = referent;
    }

    @Override
    public boolean equals(Object o) {
      if (!(o instanceof StableName sn)) {
        return false;
      }
      return referent == sn.referent;
    }

    @Override
    public int hashCode() {
      return System.identityHashCode(referent);
    }
  }

  /**
   * Identity key so StableName tables follow heap-object identity (GHC), not
   * {@code Object.equals}. ConcurrentHashMap alone would collapse equal payloads
   * (MM-3).
   */
  private static final class IdKey {
    final Object obj;

    IdKey(Object obj) {
      this.obj = obj;
    }

    @Override
    public boolean equals(Object o) {
      return o instanceof IdKey k && obj == k.obj;
    }

    @Override
    public int hashCode() {
      return System.identityHashCode(obj);
    }
  }

  private final ConcurrentHashMap<Long, StablePtr> ptrs = new ConcurrentHashMap<>();
  private final ConcurrentHashMap<IdKey, StableName> names = new ConcurrentHashMap<>();
  private final AtomicLong next = new AtomicLong(1);

  public StablePtr mkPtr(Object referent) {
    long id = next.getAndIncrement();
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.STABLE_PTR, // placeholder kind; Goal 0012 may refine
            WaitEdge.EdgeClass.ADMIN_ONLY,
            this,
            null,
            id);
    StablePtr sp = new StablePtr(id, referent, edge);
    ptrs.put(id, sp);
    return sp;
  }

  public Object deRef(long id) {
    StablePtr sp = ptrs.get(id);
    if (sp == null) {
      throw new IllegalStateException("stale StablePtr " + id);
    }
    return sp.referent;
  }

  public void free(long id) {
    if (ptrs.remove(id) == null) {
      throw new IllegalStateException("stale StablePtr " + id);
    }
  }

  public StableName mkName(Object referent) {
    if (referent == null) {
      throw new IllegalStateException("REFUSED: makeStableName# on null referent");
    }
    // XS-OD-3: a stable name through a link holder names the published
    // constructor, matching native identity through a static cycle.
    referent = Thunk.derefLinkHolder(referent);
    return names.computeIfAbsent(
        new IdKey(referent), k -> new StableName(next.getAndIncrement(), k.obj));
  }
}
