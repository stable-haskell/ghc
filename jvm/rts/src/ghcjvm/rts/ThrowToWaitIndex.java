// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.Iterator;
import java.util.List;
import java.util.Map;

/**
 * O(1) active-{@code throwTo}-wait index (Perf Wave 8, WT 8-1).
 *
 * <p>Maps each <em>live wait target</em> {@link Fiber} to the sender
 * fibers currently parked on it — either via a {@link ThrowToBlocker}
 * ({@code sender.blockedOn} is the blocker whose {@link ThrowToBlocker#target}
 * is the key) or via the legacy direct pin ({@code sender.blockedOn} is the
 * target {@link Fiber} itself). {@link Scheduler#ackThrowers} drains the
 * entry for the dying target instead of scanning the entire
 * {@link Scheduler} registry, turning target death from O(registry) into
 * O(waiters).
 *
 * <p>Wait edges are keyed by the <em>specific wait registration</em>, not by
 * the bare {@code (target, sender)} pair: one entry per live
 * {@code (target, sender, blocker)} triple, where {@code blocker} is the
 * {@link ThrowToBlocker} instance (or the target {@link Fiber} for a direct
 * pin). A sender that re-parks keeps at most one live edge — linking the new
 * wait prunes any stale edge for the same sender whose blocker is no longer
 * current — and cancelling one {@link ThrowToBlocker} unlinks only that
 * blocker's own edge, never a newer registration for the same pair. The
 * death drain additionally filters drained senders against live
 * {@code blockedOn} state, exactly as the legacy registry scan did, so the
 * index and the scan stay behaviorally equivalent with zero stale retention.
 *
 * <p><b>Locking:</b> every method requires {@link RtsLock#LOCK} held by the
 * caller. Link and unlink sites run in the same critical section that
 * publishes or clears the corresponding {@code blockedOn} edge, so the index
 * and the park state change atomically; the death drain ({@code removeAll}
 * under the same lock) is therefore race-free against a concurrent park.
 * The {@link #waiterCount} field is additionally volatile so tests and
 * census legs can read emptiness without taking the lock.
 *
 * <p><b>Reachability (INV-HEAP-002):</b> this index is <em>administrative
 * reachability matching {@code blockedOn}</em> — every entry mirrors a live
 * park edge and is removed exactly when that edge ends (sender woken or
 * released, revoke winning while the sender is blocked in {@code throwTo},
 * target death drain, shutdown-message or scheduler-shutdown detach, and
 * the owning scheduler's direct-clear legs). Entries for settled waits are
 * never retained, so the index neither extends Haskell lifetime nor leaks
 * references to dead fibers. It is explicitly <em>not</em> a semantic root:
 * the {@link Scheduler} registry keeps its membership semantics untouched
 * (DONE fibers stay registered).
 *
 * <p><b>Link/unlink contract:</b> any site that parks a sender on a target
 * must link, and any site that ends that wait must unlink. The production
 * link sites are {@link ThrowToBlocker#link} (covering both {@link
 * ThrowToBlocker#arrangePark} and generic {@link Fiber#park} with a {@code
 * ThrowToBlocker}) and {@link Scheduler#linkDirectThrowToWait} for legacy
 * direct pins; every link site first prunes the sender's previous foreign
 * index via {@link Scheduler#pruneReplacedThrowToWait} and records it in
 * {@link Fiber#lastThrowToWaitIndex}. The production unlink sites are {@link
 * ThrowToBlocker#cancel} (revoke wins while blocked), {@link Scheduler}
 * wake/release/clear legs via {@link Scheduler#unlinkThrowToWaiter}, and the
 * death drain itself; wait-end legs additionally prune the sender's last
 * foreign index via {@link #removeSender}. A direct {@code blockedOn ==
 * target} pin with no index link is invisible to the death drain — direct
 * pins must link through {@link #link}.
 *
 * <p>Note [ThrowTo wait-index protocol]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * INV-RTS-002 (delivery bookkeeping) and INV-RTS-004 (fences). Every live
 * throwTo sender wait is exactly one edge in the owning scheduler's index,
 * published under {@link RtsLock#LOCK} in the same critical section that
 * publishes the park, and removed under the same lock in the same critical
 * section that ends the wait. Link and death drain are therefore totally
 * ordered: a park before DONE is drained; a DONE before park is refused by
 * the targetDone fast paths, never indexed. Cancelling one {@link
 * ThrowToBlocker} unlinks only that blocker's own edge, so a stale cancel
 * can never disturb a newer registration for the same pair.
 *
 * <p>No {@code VarHandle} is needed. {@link RtsLock#LOCK} is the single
 * mutation fence; the only lock-free reads are the volatile {@code
 * waiterCount} emptiness probes (and caller-audited {@code hasWaiters}
 * fast-path probes, whose verdict the owner message apply and the death
 * drain re-check under the lock). The index mirrors {@code blockedOn}
 * exactly and never retains settled waits, so it is administrative
 * reachability, never a semantic root (INV-HEAP-002).
 *
 * <p>Note [B3 Bound-ThrowTo Inline Budget]
 * ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
 * Perf Wave B3 keeps every hot handoff method in the bound/throwTo lane at
 * most 325 bytes of HotSpot C2 {@code FreqInlineSize} bytecode, verified
 * from the compiled class bytes by {@code PerfBoundThrowToB3Check}. The
 * empty index answers {@code hasSender}, {@code hasWaiters}, and {@code
 * unlink} with no hash lookup (the volatile {@code waiterCount} covers the
 * fast edge too, and every delivery verdict re-checks under the lock), and
 * the multi-waiter death drain appends each sender directly with no
 * quadratic {@code contains} scan: senders are unique across the drain
 * because {@code link} prunes every edge for the sender except the new
 * registration, the duplicate same-target re-link returns early, and one
 * blocker always names one target. Cold contention and error paths stay
 * outlined; delivery, masking, interruptibility, black-hole update, and
 * fences are unchanged (INV-RTS-001/002/004, INV-STACK-001..005).
 *
 * <p>B3 ThrowTo-Stm share (See Note [B3 ThrowTo-Stm Inline Budget] in {@link
 * Stm}): the pair-level {@link #unlink(Fiber, Fiber)} end and {@link
 * #pruneSenderExcept} drop every matching edge in one iterator pass (no
 * repeated re-scan per stale edge); the shared byTarget-side removal lives
 * in {@link #dropFromTarget}. Same edges removed, same counts, same
 * unspecified multi-waiter order; no new lock, no new JMM mode.
 */
final class ThrowToWaitIndex {
  /**
   * One live wait: identity on all three components. {@code blocker} is the
   * {@link ThrowToBlocker} instance the sender parked on, or the target
   * {@link Fiber} itself for a legacy direct pin.
   */
  private static final class WaitEntry {
    final Fiber target;
    final Fiber sender;
    final Object blocker;

    WaitEntry(Fiber target, Fiber sender, Object blocker) {
      this.target = target;
      this.sender = sender;
      this.blocker = blocker;
    }
  }

  /** Live waits by target; identity-keyed on target and entry. */
  private final IdentityHashMap<Fiber, IdentityHashMap<WaitEntry, Boolean>> byTarget =
      new IdentityHashMap<>();

  /** Live waits by sender; identity-keyed on sender and entry. */
  private final IdentityHashMap<Fiber, IdentityHashMap<WaitEntry, Boolean>> bySender =
      new IdentityHashMap<>();

  /** Total live wait edges. Guarded by {@link RtsLock#LOCK}. */
  private volatile int waiterCount;

  /**
   * Wave 29AM: uncontended single-edge fast slot. The {@code async} join and
   * the timeout-watchdog kill steady state hold at most one live wait edge at
   * a time: while this slot is live ({@code fastTarget != null}) the maps
   * stay empty and link/unlink allocate nothing (no {@link WaitEntry}, no
   * {@link IdentityHashMap} nodes). A second concurrent edge falls through to
   * the exact map path below; every read consults both stores, and {@link
   * #waiterCount} counts the fast edge too. All three fields are guarded by
   * {@link RtsLock#LOCK}, exactly like the maps.
   */
  private Fiber fastTarget;
  private Fiber fastSender;
  private Object fastBlocker;

  /**
   * Park {@code sender} on {@code target} via {@code blocker}. Prunes any
   * stale edge for the same sender whose blocker is no longer current (a
   * sender has at most one live wait, so re-parking supersedes), then records
   * this registration idempotently. Caller holds {@link RtsLock#LOCK}.
   */
  void link(Fiber target, Fiber sender, Object blocker) {
    if (target == null || sender == null || blocker == null) {
      throw new NullPointerException("ThrowToWaitIndex.link");
    }
    // Wave 29AM: an empty index parks the first edge in the fast slot with
    // zero allocation; the exact same-triple re-link stays idempotent; any
    // second live edge (or a re-park under a new blocker) falls through to
    // the exact map path below.
    if (waiterCount == 0) {
      fastTarget = target;
      fastSender = sender;
      fastBlocker = blocker;
      waiterCount = 1;
      return;
    }
    if (target == fastTarget && sender == fastSender && blocker == fastBlocker) {
      return;
    }
    if (fastTarget != null && sender == fastSender && blocker != fastBlocker) {
      clearFastEdgeLocked();
    }
    pruneSenderExcept(sender, blocker);
    IdentityHashMap<WaitEntry, Boolean> owned = bySender.get(sender);
    if (owned != null) {
      for (WaitEntry e : owned.keySet()) {
        if (e.target == target && e.blocker == blocker) {
          return;
        }
      }
    }
    WaitEntry entry = new WaitEntry(target, sender, blocker);
    IdentityHashMap<WaitEntry, Boolean> targets = byTarget.get(target);
    if (targets == null) {
      targets = new IdentityHashMap<>();
      byTarget.put(target, targets);
    }
    targets.put(entry, Boolean.TRUE);
    if (owned == null) {
      owned = new IdentityHashMap<>();
      bySender.put(sender, owned);
    }
    owned.put(entry, Boolean.TRUE);
    waiterCount++;
  }

  /**
   * Park {@code sender} on {@code target}, resolving the blocker from the
   * sender's live {@code blockedOn} (a {@link ThrowToBlocker} for that target
   * or the target itself for a legacy direct pin). Caller holds
   * {@link RtsLock#LOCK}.
   */
  void link(Fiber target, Fiber sender) {
    if (target == null || sender == null) {
      throw new NullPointerException("ThrowToWaitIndex.link");
    }
    link(target, sender, resolveBlocker(target, sender));
  }

  /** End this blocker's own wait registration, if present. Idempotent. */
  void unlink(Fiber target, Fiber sender, Object blocker) {
    if (target == null || sender == null || blocker == null) {
      return;
    }
    // Wave 29AM: drop a matching fast edge first (a no-op for any other
    // wait); the map leg below is then exact and usually a null-map return.
    clearFastEdgeLocked(target, sender, blocker);
    // B3: a cleared fast edge on an otherwise empty index ends the wait with
    // no hash lookup. The count covers exactly the live set, so zero means
    // no map entry can name this sender.
    if (waiterCount == 0) {
      return;
    }
    IdentityHashMap<WaitEntry, Boolean> owned = bySender.get(sender);
    if (owned == null) {
      return;
    }
    WaitEntry found = null;
    for (WaitEntry e : owned.keySet()) {
      if (e.target == target && e.blocker == blocker) {
        found = e;
        break;
      }
    }
    if (found != null) {
      removeEntry(found);
    }
  }

  /**
   * Legacy pair-level end: drop every registration for {@code (target,
   * sender)} regardless of blocker identity. Production wait-end legs use
   * {@link #unlink(Fiber, Fiber, Object)} so a stale cancel never disturbs a
   * newer registration; this form remains for exact-behavior harness probes.
   * Idempotent.
   */
  void unlink(Fiber target, Fiber sender) {
    if (target == null || sender == null) {
      return;
    }
    // Wave 29AM: the legacy pair-level end drops a matching fast edge too.
    if (fastTarget != null && sender == fastSender && target == fastTarget) {
      clearFastEdgeLocked();
    }
    IdentityHashMap<WaitEntry, Boolean> owned = bySender.get(sender);
    if (owned == null || owned.isEmpty()) {
      return;
    }
    // B3-ThrowTo-Stm single pass (See Note [B3 ThrowTo-Stm Inline Budget] in
    // {@link Stm}): remove every edge for this target while iterating (no
    // repeated re-scan per stale edge). Same edges removed as the old
    // find-remove-rescan loop; order stays unspecified.
    Iterator<Map.Entry<WaitEntry, Boolean>> it = owned.entrySet().iterator();
    while (it.hasNext()) {
      WaitEntry e = it.next().getKey();
      if (e.target == target) {
        it.remove();
        dropFromTarget(e);
      }
    }
    if (owned.isEmpty()) {
      bySender.remove(sender);
    }
  }

  /** True when {@code sender} still holds at least one live edge in this index. */
  boolean hasSender(Fiber sender) {
    if (sender == null) {
      return false;
    }
    // Wave 29AM: consult the fast slot as well as the maps.
    if (sender == fastSender) {
      return true;
    }
    // B3: the empty index answers without a hash lookup. The volatile count
    // is the single source of emptiness (it covers the fast edge too); a
    // concurrent link can only add an edge, which the caller re-checks under
    // the lock on every verdict that matters (delivery, death drain).
    if (waiterCount == 0) {
      return false;
    }
    IdentityHashMap<WaitEntry, Boolean> owned = bySender.get(sender);
    return owned != null && !owned.isEmpty();
  }

  /** True when at least one sender is parked on {@code target}. */
  boolean hasWaiters(Fiber target) {
    if (target == null) {
      return false;
    }
    // Wave 29AM: consult the fast slot as well as the maps.
    if (target == fastTarget) {
      return true;
    }
    // B3: same empty-index fast-false as hasSender (see above).
    if (waiterCount == 0) {
      return false;
    }
    IdentityHashMap<WaitEntry, Boolean> targets = byTarget.get(target);
    return targets != null && !targets.isEmpty();
  }

  /**
   * Remove and return every sender parked on {@code target}, or null when
   * none (so the death fast path allocates nothing). The caller filters
   * drained senders against live {@code blockedOn} state, mirroring the
   * legacy registry scan's skips (settled, DONE, or re-parked elsewhere).
   * Wave 29AI sub-5x: the single-waiter death (one sender parked on a dying
   * target, the {@code async} join shape) returns an immutable singleton
   * with no {@code ArrayList} and no quadratic {@code contains} scan; the
   * multi-waiter drain below is unchanged.
   */
  List<Fiber> removeAll(Fiber target) {
    if (target == null) {
      return null;
    }
    // Wave 29AM: fold a live fast edge for this target into the drain. The
    // pure fast hit keeps the exact singleton shape below; a mixed
    // fast-plus-maps drain appends the fast sender after the map senders
    // (multi-waiter order was already unspecified: IdentityHashMap makes no
    // order promise).
    Fiber fastSenderHit = null;
    if (target == fastTarget) {
      fastSenderHit = fastSender;
      clearFastEdgeLocked();
    }
    IdentityHashMap<WaitEntry, Boolean> targets = byTarget.remove(target);
    if (targets == null || targets.isEmpty()) {
      if (fastSenderHit == null) {
        return null;
      }
      return List.of(fastSenderHit);
    }
    if (targets.size() == 1 && fastSenderHit == null) {
      WaitEntry only = targets.keySet().iterator().next();
      Fiber sender = only.sender;
      IdentityHashMap<WaitEntry, Boolean> owned = bySender.get(sender);
      if (owned != null) {
        owned.remove(only);
        if (owned.isEmpty()) {
          bySender.remove(sender);
        }
      }
      waiterCount--;
      return List.of(sender);
    }
    // B3: senders are unique across the drain, so the list appends directly
    // with no quadratic contains scan. Uniqueness follows from the link
    // contract: link prunes every edge for the sender except the new
    // registration (at most one live edge per sender), the duplicate
    // same-(target, blocker) re-link returns early, and the same blocker
    // always names the same target (a ThrowToBlocker fixes its target; a
    // direct pin IS its target). Multi-waiter order stays unspecified, as
    // before (IdentityHashMap makes no order promise).
    ArrayList<Fiber> out = new ArrayList<>(targets.size() + (fastSenderHit == null ? 0 : 1));
    for (WaitEntry e : targets.keySet()) {
      IdentityHashMap<WaitEntry, Boolean> owned = bySender.get(e.sender);
      if (owned != null) {
        owned.remove(e);
        if (owned.isEmpty()) {
          bySender.remove(e.sender);
        }
      }
      waiterCount--;
      out.add(e.sender);
    }
    if (fastSenderHit != null) {
      out.add(fastSenderHit);
    }
    return out;
  }

  /** Total live wait edges. */
  int size() {
    return waiterCount;
  }

  /** True when no wait edge is live. */
  boolean isEmpty() {
    return waiterCount == 0;
  }

  /** Drop every edge (scheduler shutdown settles all waits at once). */
  void clear() {
    // Wave 29AM: the fast slot is part of the live set; waiterCount covers it.
    fastTarget = null;
    fastSender = null;
    fastBlocker = null;
    byTarget.clear();
    bySender.clear();
    waiterCount = 0;
  }

  /**
   * Resolve the blocker for a {@link #link(Fiber, Fiber)} call from the
   * sender's live park state.
   */
  private static Object resolveBlocker(Fiber target, Fiber sender) {
    Object block = sender.blockedOn;
    if (block instanceof ThrowToBlocker tb && tb.target() == target) {
      return tb;
    }
    if (block == target) {
      return target;
    }
    throw new IllegalStateException(
        "ThrowToWaitIndex.link without a live throwTo park for target=" + target.id
            + " sender=" + sender.id
            + " blockedOn=" + block);
  }

  /** Drop every wait edge for {@code sender} except {@code keep}. */
  private void pruneSenderExcept(Fiber sender, Object keep) {
    // Wave 29AM: a re-park under a new blocker supersedes a live fast edge too.
    if (fastTarget != null && sender == fastSender && keep != fastBlocker) {
      clearFastEdgeLocked();
    }
    IdentityHashMap<WaitEntry, Boolean> owned = bySender.get(sender);
    if (owned == null || owned.isEmpty()) {
      return;
    }
    // B3-ThrowTo-Stm single pass (See Note [B3 ThrowTo-Stm Inline Budget] in
    // {@link Stm}): same edges pruned as the old find-remove-rescan loop.
    Iterator<Map.Entry<WaitEntry, Boolean>> it = owned.entrySet().iterator();
    while (it.hasNext()) {
      WaitEntry e = it.next().getKey();
      if (e.blocker != keep) {
        it.remove();
        dropFromTarget(e);
      }
    }
    if (owned.isEmpty()) {
      bySender.remove(sender);
    }
  }

  /**
   * B3 shared byTarget-side removal (See Note [B3 ThrowTo-Stm Inline Budget]
   * in {@link Stm}): drop one entry's target-side registration and account
   * the live count. The caller already dropped the sender-side registration
   * (single-pass iterator removal). Same removal, same count, no new lock.
   * Caller holds {@link RtsLock#LOCK}.
   */
  private void dropFromTarget(WaitEntry e) {
    IdentityHashMap<WaitEntry, Boolean> targets = byTarget.get(e.target);
    if (targets != null) {
      targets.remove(e);
      if (targets.isEmpty()) {
        byTarget.remove(e.target);
      }
    }
    waiterCount--;
  }

  /**
   * Drop every wait edge for {@code sender} in this index, regardless of
   * target or blocker identity. Used when a sender re-parks onto a different
   * scheduler's index (or its wait ends): the previous foreign index must not
   * retain a stale edge for a wait that no longer exists there. Idempotent.
   * Caller holds {@link RtsLock#LOCK}.
   */
  void removeSender(Fiber sender) {
    if (sender == null) {
      return;
    }
    // Wave 29AM: a sender leaving the index drops its fast edge too.
    if (fastTarget != null && sender == fastSender) {
      clearFastEdgeLocked();
    }
    IdentityHashMap<WaitEntry, Boolean> owned = bySender.remove(sender);
    if (owned == null || owned.isEmpty()) {
      return;
    }
    // B3-ThrowTo-Stm: the detached map iterates exactly once; the shared
    // target-side removal keeps one accounting site.
    for (WaitEntry e : owned.keySet()) {
      dropFromTarget(e);
    }
  }

  /**
   * Wave 29AM: drop the live fast edge unconditionally. The caller must hold
   * a live slot (every call site establishes {@code fastTarget != null} or an
   * exact triple match first); the count covers exactly one fast edge.
   * Caller holds {@link RtsLock#LOCK}.
   */
  private void clearFastEdgeLocked() {
    fastTarget = null;
    fastSender = null;
    fastBlocker = null;
    waiterCount--;
  }

  /**
   * Wave 29AM: drop the fast edge only when it names exactly {@code (target,
   * sender, blocker)}. A null slot never matches (all three components are
   * non-null while live). Caller holds {@link RtsLock#LOCK}.
   */
  private void clearFastEdgeLocked(Fiber target, Fiber sender, Object blocker) {
    if (fastTarget == target && fastSender == sender && fastBlocker == blocker) {
      clearFastEdgeLocked();
    }
  }

  /** Remove one entry from both maps. The entry must be present. */
  private void removeEntry(WaitEntry entry) {
    IdentityHashMap<WaitEntry, Boolean> targets = byTarget.get(entry.target);
    if (targets != null) {
      targets.remove(entry);
      if (targets.isEmpty()) {
        byTarget.remove(entry.target);
      }
    }
    IdentityHashMap<WaitEntry, Boolean> owned = bySender.get(entry.sender);
    if (owned != null) {
      owned.remove(entry);
      if (owned.isEmpty()) {
        bySender.remove(entry.sender);
      }
    }
    waiterCount--;
  }
}
