// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Stable pointer and stable name tables (Goal 0011). StablePtr is a strong
 * registered root until freed. StableName equality is same-object; semantic
 * death cleanup is deferred to Goal 0012.
 */
public final class StableTable {
  /**
   * The program's stable table (one program per JVM is the documented
   * target-defined constraint; cf. {@link CafRegistry#RUNTIME}). Generated
   * code reaches it through {@link #makeStableName} / {@link #stableNameToInt}.
   */
  public static final StableTable RUNTIME = new StableTable();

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
    if (referent == null) {
      throw new IllegalStateException("REFUSED: makeStablePtr# on null referent");
    }
    long id = next.getAndIncrement();
    WaitEdge edge =
        new WaitEdge(
            WaitEdge.Kind.STABLE_PTR, // placeholder kind; Goal 0012 may refine
            WaitEdge.EdgeClass.ADMIN_ONLY,
            this,
            null,
            id);
    StablePtr sp = new StablePtr(id, referent, edge);
    // See Note [W193-03 StablePtr fail-closed table]: fail closed on id
    // reuse instead of silently overwriting a live entry.
    if (ptrs.putIfAbsent(id, sp) != null) {
      throw idReuseFailure(id);
    }
    return sp;
  }

  public Object deRef(long id) {
    StablePtr sp = ptrs.get(id);
    if (sp == null) {
      throw staleFailure(id);
    }
    return sp.referent;
  }

  /**
   * Non-throwing ownership + identity + liveness probe for F-STAB load-time
   * stale refusal: true only when {@code carrier} is the still-registered
   * carrier for its id. Lifted loads check this first and refuse with cell
   * context instead of surfacing a bare deRef failure later. A null
   * carrier (never installed by the trusted installer) reads as absent.
   */
  boolean contains(StablePtr carrier) {
    if (carrier == null) {
      return false;
    }
    return ptrs.get(carrier.id) == carrier;
  }

  StablePtr findPtr(long id) {
    return ptrs.get(id);
  }

  /**
   * D-109/D-137: live StablePtr by id for C-written lifted cells. Returns the
   * live carrier iff {@link #contains} holds, else null (never a raw Addr).
   */
  StablePtr getById(long id) {
    StablePtr sp = ptrs.get(id);
    return sp != null && ptrs.get(sp.id) == sp ? sp : null;
  }

  /**
   * GC-trace accessor (Goal 0024 weak family, U-STABLE-ENUM). Copy of
   * the live stable pointers (freed ids are already removed from the
   * map). Weakly consistent; safe at a GC safe point. Stable names
   * stay administrative and are not enumerated here.
   */
  public List<StablePtr> livePtrs() {
    return new ArrayList<>(ptrs.values());
  }

  public void free(long id) {
    if (ptrs.remove(id) == null) {
      throw staleFailure(id);
    }
  }

  /*
   * Note [B3 Heap Cold Refusal Outlines]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * `deRef`/`free`/`stableNameToInt` are hot stable-pointer entries whose
   * success arms do a single map probe and no allocation. Each inline
   * refusal concatenation is an `invokedynamic makeConcatWithConstants`
   * (plus a `getClass()` call on the type refusal) that spends the C2
   * inline budget of those entries. The helpers below build
   * byte-identically the same refusals (same class, same text) and run at
   * most once per refusal; map probes, id allocation, and the
   * strong-root registration in `mkPtr` are untouched (INV-RTS-004,
   * INV-STACK-001..005, INV-HEAP-002). Zero new flags, zero workload
   * identity (INV-QUAL-006).
   */

  private static IllegalStateException staleFailure(long id) {
    return new IllegalStateException("stale StablePtr " + id);
  }

  private static IllegalStateException idReuseFailure(long id) {
    return new IllegalStateException("REFUSED: StablePtr id reuse " + id);
  }

  /*
   * Note [W193-03 StablePtr fail-closed table]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Fail-closed concurrent table (INV-HEAP-003: no host weak references
   * anywhere on this path). Every entry point refuses loudly instead of
   * returning a corrupt value or throwing a bare JVM exception:
   *
   * - `mkPtr` refuses a null referent (a null payload would surface as a
   *   bare NPE at a far `deRef`); ids come from a monotonic `AtomicLong`
   *   and are never reused, enforced by `putIfAbsent` so an id-allocation
   *   race fails closed instead of overwriting a live entry.
   * - `deRef`/`free` refuse stale ids, which covers double-free and
   *   never-allocated ids with the same loud refusal (freed ids stay
   *   absent: removal is the invalidation, and ids are never recycled).
   * - `getById` re-probes after the first read so a `free` racing the read
   *   observes absence instead of handing out a just-freed carrier (monotonic
   *   ids rule out ABA: the second probe can only go live -> absent).
   * - `contains` maps a null carrier to absent (never installed) rather than
   *   throwing, so the lifted-cell load path keeps its own cell context.
   * All state lives in a `ConcurrentHashMap` plus the id counter, so each
   * individual probe/registration is linearizable; compound caller sequences
   * (ownership check then `deRef`) still fail closed because the table half
   * refuses the stale id loudly.
   */

  private static IllegalStateException stableNameTypeFailure(Object name) {
    return new IllegalStateException("REFUSED: stableNameToInt# on non-StableName "
        + (name == null ? "null" : name.getClass().getName()));
  }

  /*
   * Note [StableName scalar-thunk chase]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Native makeStableName chases INDIRECTIONs to the indirectee object,
   * whose heap identity is stable. Two JVM scalar-thunk shapes have no
   * heap indirectee object: a settled ThunkW1 holds its word behind the
   * private W1_EVALUATED marker, and a settled PrimResult behind the
   * SETTLED_PRIM marker; payloadIfIndirect returns those markers
   * verbatim, so chasing through it named the shared marker singleton
   * and collided every settled scalar thunk onto one StableName
   * (stableptr003 / stablename001 shapes over scalar lists). The chase
   * in mkName therefore intercepts both shapes before the generic peek:
   * a settled ThunkW1 names its memoized canonical box (boxedW1 caches
   * one instance per thunk, so repeat naming is stable and distinct
   * thunks stay distinct), and a settled PrimResult names the thunk
   * itself (boxSettled mints a fresh box per call, so no box identity
   * is stable; the thunk is the only stable identity carrier). Every
   * other shape keeps the payloadIfIndirect chase unchanged; unsettled
   * scalar thunks fall through and name themselves, as before.
   */

  public StableName mkName(Object referent) {
    if (referent == null) {
      throw new IllegalStateException("REFUSED: makeStableName# on null referent");
    }
    // Native removeIndirections (rts/StableName.c, pinned GHC 9.14): IND and
    // IND_STATIC chase to the indirectee before the table lookup; every other
    // closure is named as-is. Only settled INDIRECTIONs chase here, so naming
    // before evaluation and after evaluation may differ, exactly as documented
    // for makeStableName. A BLACKHOLE names the thunk object itself
    // (target-defined; native names the blackhole queue word).
    // JMM: stateAcquire pairs with Thunk.publish's release; the plain payload
    // read cannot float above the acquire, so a settled indirectee is visible
    // (no new ordering; same shape as Thunk.enter).
    Object key = referent;
    Thunk first = null;
    java.util.IdentityHashMap<Thunk, Boolean> seen = null;
    while (key instanceof Thunk t) {
      // Settled scalar thunks carry their result behind a private marker
      // slot, and payloadIfIndirect would hand back that shared marker
      // singleton — naming it would give every settled scalar thunk the
      // SAME StableName. Chase each shape to a stable identity instead
      // (See Note [StableName scalar-thunk chase] below).
      if (t instanceof Thunk.ThunkW1 w1) {
        if (w1.isW1Evaluated()) {
          key = w1.boxedW1(); // memoized canonical box: stable identity
          break;
        }
      } else if (t instanceof Thunk.PrimResult pr) {
        if (pr.isPrimEvaluated()) {
          break; // settled prim: the thunk itself is the stable identity
        }
      }
      // See Note [Fused Indirection Peek] in Thunk: one poll plus one
      // acquire per chase step instead of the old stateAcquire/payload pair.
      Object p = t.payloadIfIndirect();
      if (p == null) {
        break; // Defensive: an unpublished holder names itself, never NPEs.
      }
      if (p instanceof Thunk next) {
        if (first == null) {
          first = t;
        } else {
          if (seen == null) {
            seen = new java.util.IdentityHashMap<>();
            seen.put(first, Boolean.TRUE);
          }
          seen.put(t, Boolean.TRUE);
        }
        if (next == first || (seen != null && seen.containsKey(next))) {
          // INDIRECTION cycle: stop before re-visiting an already-seen
          // thunk and name the last distinct thunk visited along the walk.
          break;
        }
      }
      key = p;
    }
    final Object resolved = key;
    return names.computeIfAbsent(
        new IdKey(resolved), k -> new StableName(next.getAndIncrement(), k.obj));
  }

  /**
   * Generated-code entry point for {@code makeStableName#} (StableNameFamily).
   * The carrier type stays RTS-private so the loader allowlist names only this
   * class. Returns the {@link StableName} as {@code Object}.
   */
  public static Object makeStableName(Object referent) {
    return RUNTIME.mkName(referent);
  }

  /**
   * Generated-code entry point for {@code stableNameToInt#}: the unique id of
   * a live entry (native: the SNO {@code sn} field, StgToCmm/Prim.hs
   * StableNameToIntOp). Same entry maps to the same int; distinct live entries
   * map to distinct ints (monotonic ids are never reused). A non-StableName
   * argument is refused loudly, never a bare ClassCastException.
   */
  public static long stableNameToInt(Object name) {
    if (!(name instanceof StableName sn)) {
      throw stableNameTypeFailure(name);
    }
    return sn.id;
  }

  /*
   * Note [W276-s3d Deterministic StaticPtr table backing]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Deterministic backing for the native StaticPtrTable row
   * (`hs_spt_lookup` / `hs_spt_key_count` / `hs_spt_keys`, rts/
   * StaticPtrTable.c): keys are the 16-byte fingerprint word pair
   * (w0, w1), first registration wins (native link order), a miss
   * reads as Java null (the native NULL), and enumeration sorts by
   * (w0, w1) signed order so repeated snapshots are byte-identical
   * regardless of registration or hash order. A null referent
   * refuses loudly, matching the mkPtr/mkName legs above; the table
   * is strong-rooted for the JVM lifetime like native SPT entries.
   */
  private record SptKey(long w0, long w1) {}

  private final ConcurrentHashMap<SptKey, Object> spt = new ConcurrentHashMap<>();

  /** Registers {@code referent} under fingerprint ({@code w0}, {@code w1}); first registration wins. */
  public Object registerStaticPtr(long w0, long w1, Object referent) {
    if (referent == null) {
      throw new IllegalStateException("REFUSED: registerStaticPtr on null referent");
    }
    Object prior = spt.putIfAbsent(new SptKey(w0, w1), referent);
    // W281-s1a bridge (See Note [W281-s1a SPT insert bridge] below): a Con
    // referent also registers in the live MallocOps table behind the
    // hs_spt_lookup foreign leg, so an insert made here resolves there.
    if (referent instanceof Con con) {
      MallocOps.registerStaticPtr(w0, w1, con);
    }
    return prior != null ? prior : referent;
  }

  /**
   * {@code hs_spt_insert} backing (native {@code rts/StaticPtrTable.c}:
   * {@code hs_spt_insert(key, data)}, the RTS-internal registration entry
   * behind link-time static-pointer registration; no pinned Haskell
   * foreign import declares it). First registration wins, null refuses
   * loudly, and a {@link Con} referent bridges into {@link
   * MallocOps#registerStaticPtr} so the foreign {@code hs_spt_lookup} /
   * {@code hs_spt_key_count} legs observe the insert. Returns the prior
   * referent on a duplicate key, else {@code referent} (matching
   * {@link #registerStaticPtr}).
   */
  public Object sptInsert(long w0, long w1, Object referent) {
    return registerStaticPtr(w0, w1, referent);
  }

  /** {@code hs_spt_lookup} backing: the registered referent, or null on a miss. */
  public Object sptLookup(long w0, long w1) {
    return spt.get(new SptKey(w0, w1));
  }

  /** {@code hs_spt_key_count} backing: the number of registered fingerprints. */
  public int sptKeyCount() {
    return spt.size();
  }

  /**
   * W298 clean {@code hs_spt_insert} helper on {@link #RUNTIME} (native
   * {@code rts/StaticPtrTable.c}): first registration wins, null refuses
   * loudly, {@link Con} referents bridge into the live MallocOps table
   * (see {@link #sptInsert}).
   */
  public static Object hsSptInsert(long w0, long w1, Object referent) {
    return RUNTIME.sptInsert(w0, w1, referent);
  }

  /** W298 clean {@code hs_spt_lookup} helper on {@link #RUNTIME}: referent or null on a miss. */
  public static Object hsSptLookup(long w0, long w1) {
    return RUNTIME.sptLookup(w0, w1);
  }

  /** W298 clean {@code hs_spt_key_count} helper on {@link #RUNTIME}. */
  public static int hsSptKeyCount() {
    return RUNTIME.sptKeyCount();
  }

  /** {@code hs_spt_keys} backing: a deterministic sorted copy of the live fingerprint keys. */
  public List<long[]> sptKeysSorted() {
    List<SptKey> keys = new ArrayList<>(spt.keySet());
    keys.sort(
        Comparator.comparingLong(SptKey::w0).thenComparingLong(SptKey::w1));
    List<long[]> out = new ArrayList<>(keys.size());
    for (SptKey k : keys) {
      out.add(new long[] {k.w0(), k.w1()});
    }
    return out;
  }

  /*
   * Note [W281-s1a SPT insert bridge]
   * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   * Two SPT tables existed side by side: this deterministic table and the
   * live MallocOps table behind the hs_spt_lookup foreign leg (populated
   * only from Con.noteConstructed). An insert through StableTable was
   * therefore invisible to a later foreign lookup. registerStaticPtr now
   * bridges Con referents into MallocOps (same first-wins putIfAbsent
   * discipline in both tables; non-Con referents cannot enter the
   * Con-typed live table and stay local to this deterministic backing).
   * The bridge runs only on the Con branch, so non-Con callers never
   * initialize MallocOps. hs_spt_insert itself is RTS-internal
   * registration (no pinned Haskell foreign import), so Admission admits
   * no foreign shape for it; sptInsert is its named backing leg here.
   */
}
