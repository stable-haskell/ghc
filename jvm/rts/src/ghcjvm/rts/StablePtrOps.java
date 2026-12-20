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
   * Pinned {@code hs_try_putmvar(capability, sp)} (rts/RtsAPI.c
   * {@code hs_try_putmvar_with_value} + Threads.c {@code performTryPutMVar}):
   * non-blocking {@code tryPutMVar mvar ()} of the explicit Haskell unit
   * ({@link MallocOps#HS_UNIT}, the single shared unit identity — this lane
   * and the native upcall lane put the identical object).
   *
   * <p>Shape: pinned {@code newStablePtrPrimMVar} stores the {@code MVar#}
   * directly ({@code PrimMVar} is an {@code unsafeCoerce#} of {@code MVar#}),
   * so the referent must be the {@link MVar} itself; wrapper/box shapes are
   * refused, never unwrapped.
   *
   * <p>Validation before side effects: a scheduler-bound fiber, enabled
   * capabilities, runtime-carrier ownership, the {@link #deRef} identity
   * choke point, and the direct-MVar referent all pass before anything is
   * claimed. Every refusal on those legs leaves the carrier live and still
   * owned by the caller; null, non-carrier (raw-word/native handles escaping
   * as {@link Addr} or boxed ids in the pure profile), stale, foreign, and
   * non-MVar inputs refuse loudly and deterministically. The capability
   * normalizes exactly as pinned ({@code <0} selects the calling fiber's
   * capability, then {@code % enabled_capabilities}).
   *
   * <p>Owner-deferred, single consumption: the specified call is
   * bounded-asynchronous and the compiled ccall runs on a Haskell
   * capability, so <em>every</em> submission — including one addressed to
   * an idle capability or to the caller's own — is serviced by the target
   * capability's owner, never by the claimant (there is no idle borrow).
   * Under {@link RtsLock#LOCK} the winner claims the carrier ({@code
   * tryPutClaimed}, the same lock {@code free}/{@code deRef} check-and-act
   * under, so the claim is linearizable against them), queues a {@link
   * Capability.PendingTryPut} holding carrier and MVar as strong pending
   * roots FIFO on that capability, raises {@code inboxPending}/{@code
   * tryPutPending}, refreshes the mounted fiber's summary bit, signals
   * bound carriers (a parked bound carrier wakes to drain; the signal
   * never sleeps and runs under the lock in the frozen RtsLock -&gt; task
   * monitor order), and returns. Concurrent losers refuse before any put
   * side effect. The owner performs and frees exactly once at the next
   * safe-point drain ({@link Capability#drainInbox}, pinned
   * scheduleProcessInbox order), so a following {@code tryTakeMVar} does
   * <em>not</em> yet see the value — the deferred visibility holds on
   * every capability, idle or busy. A full MVar refuses the put silently
   * (pinned void call) but the carrier is still consumed/freed at drain.
   * No upcall fiber is fabricated: the perform rides {@link
   * MVar#tryPutValue} on the draining owner carrier, and a queued taker's
   * wake keeps its real {@code postWake} routing by the taker's capability
   * at perform time.
   */
  public static void hsTryPutMVar(Fiber fiber, int capability, Object carrier) {
    if (fiber == null || fiber.scheduler == null) {
      throw new IllegalStateException(
          "REFUSED: hs_try_putmvar needs a scheduler-bound fiber");
    }
    Scheduler sched = fiber.scheduler;
    int enabled = sched.caps.size();
    if (enabled < 1) {
      throw new IllegalStateException(
          "REFUSED: hs_try_putmvar with no enabled capabilities");
    }
    int cap = capability < 0 ? fiber.capId : capability;
    if (cap < 0) {
      cap = 0;
    }
    cap %= enabled;
    // The managed ccall receives a StablePtr# object. Native handles
    // remain confined to the registered foreign entry point.
    if (!(carrier instanceof StableTable.StablePtr ptr)) {
      throw new IllegalStateException("REFUSED: hs_try_putmvar requires a StablePtr carrier");
    }
    Object payload = deRef(carrier);
    if (!(payload instanceof MVar mvar)) {
      throw new IllegalStateException(
          "REFUSED: hs_try_putmvar referent is not a direct MVar: "
              + (payload == null ? "null" : payload.getClass().getName()));
    }
    Capability c = sched.caps.get(cap);
    // Claim, enqueue, witness, and signal in one RtsLock section: the
    // PendingTryPut entry is the claimed carrier's strong root until the
    // owner drains it, and no competitor (free/deRef/second claim/legacy
    // consume) can interleave between the claim and the enqueue.
    synchronized (RtsLock.LOCK) {
      if (StableTable.RUNTIME.findPtr(ptr.id) != ptr) {
        throw new IllegalStateException("REFUSED: stale StablePtr " + ptr.id);
      }
      if (ptr.tryPutClaimed) {
        throw faultAlreadyClaimed(ptr);
      }
      ptr.tryPutClaimed = true;
      c.tryPutMVars.addLast(new Capability.PendingTryPut(ptr, mvar));
      c.tryPutPending = true;
      c.inboxPending = true;
      Fiber mounted = c.mountedFiber;
      if (mounted != null) {
        mounted.markInboxPending();
      }
      // Wake a bound carrier parked awaiting a signal so the owner drains
      // promptly instead of stranding the put behind a pending witness.
      // signalCarrier only bumps a generation and notifies (never sleeps),
      // in the frozen RtsLock -> task-monitor order.
      sched.signalBoundCarriersLocked();
    }
  }

  /**
   * W298: clean Static Pointer Table helpers (native
   * {@code hs_spt_insert} / {@code hs_spt_lookup} / {@code hs_spt_key_count},
   * {@code rts/StaticPtrTable.c}) over the deterministic
   * {@link StableTable} backing. Keys are the 16-byte fingerprint word
   * pair {@code (w0, w1)}; first registration wins; a lookup miss answers
   * null (the native NULL); a null referent refuses loudly. See Note
   * [W276-s3d Deterministic StaticPtr table backing] in
   * {@link StableTable}.
   */
  public static Object hsSptInsert(long w0, long w1, Object referent) {
    if (referent == null) {
      throw new IllegalStateException("REFUSED: registerStaticPtr on null referent");
    }
    // W308: first registration wins across the union. A duplicate insert
    // must return the prior referent WITHOUT reaching
    // StableTable.registerStaticPtr, whose Con bridge would otherwise
    // register the duplicate in the MallocOps table and shadow the
    // first referent on the StaticPtrOps foreign lookup leg (which
    // consults MallocOps first). The check-and-insert serializes on the
    // runtime table so concurrent duplicate inserts cannot both bridge.
    synchronized (StableTable.RUNTIME) {
      Object prior = StableTable.hsSptLookup(w0, w1);
      if (prior != null) {
        return prior;
      }
      return StableTable.hsSptInsert(w0, w1, referent);
    }
  }

  /** W298: {@code hs_spt_lookup} — the registered referent, or null on a miss. */
  public static Object hsSptLookup(long w0, long w1) {
    return StableTable.hsSptLookup(w0, w1);
  }

  /** W298: {@code hs_spt_key_count} — the number of registered fingerprints. */
  public static int hsSptKeyCount() {
    return StableTable.hsSptKeyCount();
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
   * <p>Provenance rule (W277 strict): in the pure JVM profile this single
   * choke point — reached by every {@code deRef}/{@code equal}/{@code free}
   * and by {@link #requireCarrier} for lifted-cell stores/installs —
   * accepts ONLY the identical runtime-registered
   * {@link StableTable.StablePtr} object with intact edges. A bare word
   * is data, never authority: {@code Addr.pure(live id)}, a boxed
   * {@link Long} live id, inert words, and the id bits persisted in a
   * ByteArray backing token (T4442 genuine writes) or any other backing
   * store never resolve in the pure profile; a registered lifted cell
   * loads the identical carrier object, which then passes here by
   * identity. A forged object carrying a live id (even with copied
   * valid-looking edges) refuses as not owned, a freed genuine carrier
   * refuses as stale, and null/unknown/inert inputs refuse as
   * non-carrier — the same diagnostics on every caller.
   *
   * <p>The explicit {@code ghcjvm.allowUserFfi=true} checked FFI profile
   * alone retains the legacy id exchange: an ownerless pure
   * {@link Addr} word or a boxed {@link Long} resolves only on a
   * {@link StableTable#getById} identity hit for a still-live carrier,
   * then the same ownership check as the object lane, returning the
   * identical carrier. Inert words (never probed through
   * {@code wordBits}), native/static/managed {@code Addr} shapes, and
   * unknown or stale words refuse as non-carrier there too.
   */
  private static StableTable.StablePtr requireRuntimePtr(Object carrier) {
    // B3: the cheap instanceof runs before any table probe. Every
    // lifted/stable call funnels here with a real carrier, so the hot path
    // stays a single instanceof; the refusal diagnostics live out of line
    // so the hot body stays small enough for C2 to inline.
    if (carrier instanceof StableTable.StablePtr ptr) {
      return requireOwned(ptr);
    }
    // W277: the word lane is FFI-profile only (see the note above). The
    // property read sits behind the object lane, off the pure hot path.
    if (Boolean.getBoolean("ghcjvm.allowUserFfi")) {
      long word;
      if (carrier instanceof Addr addr && addr.owner == null) {
        word = addr.wordBits();
      } else if (carrier instanceof Long id) {
        word = id.longValue();
      } else {
        return faultNonCarrier(carrier);
      }
      StableTable.StablePtr found = StableTable.RUNTIME.getById(word);
      if (found != null) {
        return requireOwned(found);
      }
    }
    return faultNonCarrier(carrier);
  }

  /**
   * Hot ownership probe: intact edges on a well-typed carrier, then
   * registration identity ({@code findPtr(id) == ptr}). A live id with a
   * different registered object is a forged same-id carrier (not owned);
   * no live entry is a freed genuine carrier (stale).
   */
  private static StableTable.StablePtr requireOwned(StableTable.StablePtr ptr) {
    WaitEdge edge = ptr.edge;
    if (ptr.id > 0L && edge != null
        && edge.kind == WaitEdge.Kind.STABLE_PTR
        && edge.edgeClass == WaitEdge.EdgeClass.ADMIN_ONLY
        && edge.resource == StableTable.RUNTIME
        && edge.waiter == null
        && edge.cancelToken == ptr.id) {
      StableTable.StablePtr registered = StableTable.RUNTIME.findPtr(ptr.id);
      if (registered == ptr) {
        return ptr;
      }
      return registered != null ? faultForeign(ptr) : faultStale(ptr);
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

  /** Cold: stale-carrier refusal diagnostic (never on the hot path). */
  private static StableTable.StablePtr faultStale(StableTable.StablePtr ptr) {
    throw new IllegalStateException("REFUSED: stale StablePtr " + ptr.id);
  }

  /** Cold: already-claimed carrier refusal (single-winner {@code hs_try_putmvar}). */
  private static IllegalStateException faultAlreadyClaimed(StableTable.StablePtr ptr) {
    return new IllegalStateException(
        "REFUSED: StablePtr already claimed by hs_try_putmvar " + ptr.id);
  }

  /** Cold: carrier/id mismatch refusal (never on the hot path). */
  private static Object faultMismatch(StableTable.StablePtr ptr) {
    throw new IllegalStateException("REFUSED: StablePtr carrier/id mismatch " + ptr.id);
  }
}
