// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.IdentityHashMap;
import java.util.List;
import java.util.WeakHashMap;

/**
 * Per-region state for the compact-region graph copy (Goal 0028 bounded slice).
 *
 * <p>One storage attaches to exactly one live region carrier, and a carrier
 * attaches to at most one live storage (the constructor refuses a second
 * attach). There is no global OWNERS root: membership is the copy-written
 * {@link Con#compactOwner} edge ({@code Con -> region}) plus region-lifetime
 * state held here as an {@link IdentityHashMap} from copied {@link Con} to a
 * marker, and the only static structure is a weak-keyed live set used to
 * route attach queries ({@link #forRegion}). Weak keys pin nothing: a dropped
 * storage (or region) lets its entry expire.
 *
 * <p>Capacity mirrors the attached region's allocator accounting ({@link
 * CompactBlockAccounting}, itself pinned to {@code rts/sm/CNF.c},
 * {@code rts/sm/BlockAlloc.c}, {@code rts/include/rts/storage/Block.h}):
 * the constructor seeds from the region's accounting snapshot, and the one
 * registered resize listener replaces the snapshot after every {@code
 * compactResize#}. Capacity is always allocator words ({@code
 * totalGroupWords}), never hp-used bytes. Admission is the {@code
 * has_room_for} analog ({@code CNF.c:443-448}): a node copies only when
 * {@code used + sizeW <= capacity}. Nursery/hp/hpLim mechanics have no JVM
 * counterpart (ordinary JVM objects per INV-HEAP-001); what ports is the
 * group capacity rule, the admission check, and refusal instead of implicit
 * growth. Copying past capacity refuses loudly via {@link #tryCharge}; this
 * class never resizes itself.
 *
 * <p>Resize wiring: the constructor registers exactly one listener on the
 * attached region ({@code carrier.addResizeListener(this::onRegionResized)}).
 * The callback pulls the region's fresh allocator snapshot and installs it;
 * the region read runs with no storage-side lock held (the notification
 * already runs outside the region monitor, so this re-acquires a released
 * monitor — never re-entry), and only the install takes the storage monitor.
 * The callback never mutates or re-enters the region (no resize, append,
 * notify, or listener registration) and never nests the two monitors.
 *
 * <p>Lock order is the static live set first, then the region monitor, then
 * the storage monitor; no path takes them in reverse, and the listener never
 * nests the region and storage monitors (it reads the region snapshot before
 * taking the storage monitor). Sessions drive single-threaded; the monitors
 * exist so a resize notification racing a copy stays coherent.
 */
public final class CompactGraphStorage {
  /** Live storages, weak-keyed: routing only, never a semantic root. */
  private static final WeakHashMap<CompactGraphStorage, Boolean> LIVE = new WeakHashMap<>();

  /** The opaque region carrier this storage is attached to. */
  private final Object region;
  /** Pinned allocator snapshot; replaced only by the resize listener. */
  private volatile CompactBlockAccounting.Region accounting;
  /** Logical words charged by copied members. */
  private long usedWords;
  /** Region members: copied constructors owned by this region. */
  private final IdentityHashMap<Con, Boolean> members = new IdentityHashMap<>();

  /**
   * Attach a new storage to the live region {@code region}, seeding
   * capacity from the region's current allocator snapshot and registering
   * exactly one resize listener on it. The seed and the registration run
   * under the region monitor, so a resize linearized before the seed is
   * covered by the seed and one linearized after is covered by its own
   * notification: no lost growth.
   *
   * @throws NullPointerException when {@code region} is null
   * @throws IllegalStateException when {@code region} is not a live
   *     compact-region carrier, or is already attached to a live storage
   *     (attach once; a second attach refuses)
   */
  public CompactGraphStorage(Object region) {
    if (region == null) {
      throw new NullPointerException("CompactGraphStorage region");
    }
    if (!(region instanceof CompactRegion carrier)) {
      throw new IllegalStateException(
          "REFUSED: CompactGraphStorage attaches to a compact-region carrier only, not "
              + region.getClass().getName());
    }
    synchronized (LIVE) {
      for (CompactGraphStorage live : LIVE.keySet()) {
        if (live.region == region) {
          throw new IllegalStateException(
              "REFUSED: region is already attached to a CompactGraphStorage (attach once)");
        }
      }
      synchronized (carrier) {
        this.region = region;
        this.accounting = carrier.accounting();
        carrier.addResizeListener(this::onRegionResized);
      }
      LIVE.put(this, Boolean.TRUE);
    }
  }

  /** The opaque region carrier this storage is attached to. */
  public Object region() {
    return region;
  }

  /** Allocator capacity in machine words (pinned group total, not hp-used). */
  public synchronized long capacityWords() {
    return accounting.totalGroupWords();
  }

  /** Logical words charged by copied members. */
  public synchronized long usedWords() {
    return usedWords;
  }

  /** The number of constructors owned by this region. */
  public synchronized int memberCount() {
    return members.size();
  }

  /** Whether {@code candidate} is a member of this region. */
  public synchronized boolean isMember(Con candidate) {
    return candidate != null && members.containsKey(candidate);
  }

  /**
   * The {@code has_room_for} analog: charge {@code sizeWords} when they fit,
   * otherwise report failure so the caller faults loudly. Never grows.
   */
  synchronized boolean tryCharge(long sizeWords) {
    if (sizeWords < 0) {
      throw new IllegalArgumentException("negative charge: " + sizeWords);
    }
    long capacity = accounting.totalGroupWords();
    if (usedWords > capacity - sizeWords) {
      return false;
    }
    usedWords += sizeWords;
    return true;
  }

  /**
   * Record a finished copy as a region member and point its {@link
   * Con#compactOwner} edge at this storage's carrier. The edge and the map
   * stay in lockstep: {@link #rollbackTo} clears both for a failed session.
   */
  synchronized void addMember(Con copy) {
    copy.compactOwner = region;
    members.put(copy, Boolean.TRUE);
  }

  /**
   * Roll a failed session back: restore the entry word count and drop the
   * members it added (clearing their owner edges too), so a fault leaves no
   * partial roots. Members added by earlier sessions are untouched.
   */
  synchronized void rollbackTo(long startUsed, List<Con> added) {
    usedWords = startUsed;
    for (Con copy : added) {
      members.remove(copy);
      copy.compactOwner = null;
    }
  }

  /**
   * The one resize listener for the attached region: pull its fresh
   * allocator snapshot after a completed {@code compactResize#}.
   *
   * @param carrier the notifying (attached) region; observed, never mutated
   */
  private void onRegionResized(CompactRegion carrier) {
    CompactBlockAccounting.Region fresh = carrier.accounting();
    synchronized (this) {
      accounting = fresh;
    }
  }

  /** The live storage attached to {@code region} by identity, or null. */
  static CompactGraphStorage forRegion(Object region) {
    synchronized (LIVE) {
      for (CompactGraphStorage live : LIVE.keySet()) {
        if (live.region == region) {
          return live;
        }
      }
      return null;
    }
  }
}
