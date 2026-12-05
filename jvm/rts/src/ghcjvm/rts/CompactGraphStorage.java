// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.WeakHashMap;

/**
 * Per-region state for the compact-region graph copy (Goal 0028 bounded slice).
 *
 * <p>One storage attaches to exactly one live region carrier, and a carrier
 * attaches to at most one live storage (the constructor refuses a second
 * attach). There is no global OWNERS root: membership is the copy-written
 * {@link Con#compactOwner()} edge ({@code Con -> region}) plus region-lifetime
 * state held here as an {@link IdentityHashMap} from copied {@link Con} to a
 * marker, and the only static structure is a weak-keyed live set used to
 * route attach queries ({@link #forRegion}). Weak keys pin nothing: a dropped
 * storage (or region) lets its entry expire.
 *
 * <p>Placement ports the pinned {@code allocateForCompact} nursery discipline
 * ({@code rts/sm/CNF.c:443-527}) in storage-only form: one {@code
 * {allocatorWords, freeWordOffset}} cursor per region group plus the nursery
 * index. The first group opens at 13 words (the pinned 104-byte first-group
 * header: 24-byte block header plus the 80-byte {@code Compact#}, {@code
 * CNF.c:386-389}); every appended group opens at 3 words (the pinned 24-byte
 * later-group header, {@code CNF.c:416-419}). Copies themselves live as
 * ordinary JVM objects per INV-HEAP-001 and are never bump-allocated into
 * the reservations; the cursors exist so admission, growth, and
 * fragmentation follow the native rule.
 *
 * <p>Placement per node is fast nursery fit, then the slow path (later groups
 * past the nursery first, wrapping around; a group with fewer than 7 free
 * words is skipped as full; a group admits only when its free offset is
 * below {@code 252 * 512} words and {@code free + size} fits its allocator
 * capacity), and finally one unclamped auto-growth append of {@code
 * max(autoBlockW * 8, BLOCK_ROUND_UP(sizeW * 8 + 24))} with the autosize
 * unchanged (the exact {@link CompactBlockAccounting#autoAppend} totals).
 * After an append the scan retries (the native retry): routine full
 * capacity grows, never refuses. Real resource failures stay honest: a
 * reservation {@link OutOfMemoryError} or an exact-arithmetic {@link
 * ArithmeticException} propagates with the current request unpublished while
 * previously committed growth persists.
 *
 * <p>Failure semantics are the native no-copy-transaction: committed
 * physical growth and consumed cursor words persist after a later fault;
 * only the failed session's unpublished members, owner edges, and logical
 * {@code usedWords} roll back ({@link #rollbackTo}). Consumed-but-uncharged
 * cursor words are the resulting physical holes.
 *
 * <p>Capacity mirrors the attached region's allocator accounting ({@link
 * CompactBlockAccounting}, itself pinned to {@code rts/sm/CNF.c},
 * {@code rts/sm/BlockAlloc.c}, {@code rts/include/rts/storage/Block.h}):
 * the constructor seeds from the region's accounting snapshot, and the one
 * registered resize listener replaces the snapshot after every {@code
 * compactResize#} and after every auto-growth append. Capacity is always
 * allocator words ({@code totalGroupWords}), never hp-used bytes.
 *
 * <p>Resize wiring: the constructor registers exactly one listener on the
 * attached region ({@code carrier.addResizeListener(this::onRegionResized)}).
 * The callback pulls the region's fresh allocator snapshot and installs it,
 * and reconciles the group cursors by count (the single structural writer:
 * both explicit resizes and auto-growth appends arrive through it, so each
 * region group owns exactly one cursor entry). The region read runs with no
 * storage-side lock held (the notification already runs outside the region
 * monitor, so this re-acquires a released monitor — never re-entry), and
 * only the install takes the storage monitor. The callback never mutates or
 * re-enters the region (no resize, append, notify, or listener registration)
 * and never nests the two monitors.
 *
 * <p>Growth wiring: {@link #place} reserves outside every monitor, commits
 * the region append under the region monitor, publishes storage structure
 * through the resize notification, and places under the storage monitor. No
 * path takes the region monitor while holding the storage monitor.
 *
 * <p>Lock order is the static live set first, then the region monitor, then
 * the storage monitor; no path takes them in reverse, and the listener never
 * nests the region and storage monitors (it reads the region state before
 * taking the storage monitor). Sessions drive single-threaded and the same
 * copy is serialized by the caller; the monitors exist so a resize
 * notification racing a copy stays coherent.
 */
public final class CompactGraphStorage {
  /** First-group cursor in words: the pinned 104-byte first-group header. */
  static final long FIRST_GROUP_CURSOR_WORDS = 13L;
  /** Appended-group cursor in words: the pinned 24-byte later-group header. */
  static final long LATER_GROUP_CURSOR_WORDS = 3L;
  /** Slow-path skip: groups with fewer free words than this read as full. */
  static final long MIN_SLOW_PATH_FREE_WORDS = 7L;
  /** Slow-path free-offset ceiling: one megablock group in words (252 * 512). */
  static final long SLOW_PATH_FREE_LIMIT_WORDS =
      CompactBlockAccounting.BLOCKS_PER_MBLOCK * CompactBlockAccounting.BLOCK_SIZE_WORDS;

  /** Storage-only placement cursor for one region group, in group-index order. */
  private static final class Group {
    /** Group capacity in words ({@code blocks * 512}). */
    final long allocatorWords;
    /** Next free word offset; bumped on placement, never rolled back. */
    long freeWordOffset;

    Group(long allocatorWords, long freeWordOffset) {
      this.allocatorWords = allocatorWords;
      this.freeWordOffset = freeWordOffset;
    }
  }

  /** Live storages, weak-keyed: routing only, never a semantic root. */
  private static final WeakHashMap<CompactGraphStorage, Boolean> LIVE = new WeakHashMap<>();

  /*
   * See Note [B3 Compact-Frame Hot-Path Budget] in {@link
   * AnnotateStackFrame}: the live-set scan below is the one hoisted lookup
   * shared by attach and routing, and every message builder lives in a cold
   * `fault*` helper so the placement scan keeps zero concatenation.
   */

  /** The opaque region carrier this storage is attached to. */
  private final Object region;
  /** Pinned allocator snapshot; replaced only by the resize listener. */
  private volatile CompactBlockAccounting.Region accounting;
  /** Logical words charged by copied members. */
  private long usedWords;
  /** Region members: copied constructors owned by this region. */
  private final IdentityHashMap<Con, Boolean> members = new IdentityHashMap<>();
  /** Per-group cursors in region group-index order; storage monitor guards. */
  private final ArrayList<Group> groups = new ArrayList<>();
  /** Current nursery group index; storage monitor guards. */
  private int nurseryIndex;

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
      throw faultNullRegion();
    }
    if (!(region instanceof CompactRegion carrier)) {
      throw faultNotCarrier(region);
    }
    synchronized (LIVE) {
      if (findLiveLocked(region) != null) {
        throw faultAlreadyAttached();
      }
      synchronized (carrier) {
        this.region = region;
        this.accounting = carrier.accounting();
        seedGroupsLocked(carrier);
        carrier.addResizeListener(this::onRegionResized);
      }
      LIVE.put(this, Boolean.TRUE);
    }
  }

  /** Cold null-region refusal: one call, no message cost on the hot path. */
  private static NullPointerException faultNullRegion() {
    return new NullPointerException("CompactGraphStorage region");
  }

  /** Cold foreign-carrier refusal: the class-name rendering lives here. */
  private static IllegalStateException faultNotCarrier(Object region) {
    return new IllegalStateException(
        "REFUSED: CompactGraphStorage attaches to a compact-region carrier only, not "
            + region.getClass().getName());
  }

  /** Cold double-attach refusal: one call, no message cost on the hot path. */
  private static IllegalStateException faultAlreadyAttached() {
    return new IllegalStateException(
        "REFUSED: region is already attached to a CompactGraphStorage (attach once)");
  }

  /**
   * Hoisted live-set scan: the single linear lookup shared by attach and
   * {@link #forRegion}, so only one iterator site walks the weak-keyed set.
   * The {@link #LIVE} monitor is held by the caller.
   */
  private static CompactGraphStorage findLiveLocked(Object region) {
    for (CompactGraphStorage live : LIVE.keySet()) {
      if (live.region == region) {
        return live;
      }
    }
    return null;
  }

  /**
   * Seed one fresh cursor per existing region group. The region monitor is
   * held by the caller (attach runs under it). Every cursor opens fresh
   * (first group 13, later groups 3): no copy could have consumed cursor
   * words yet, because placement requires an attached storage and attach
   * is once.
   */
  private void seedGroupsLocked(CompactRegion carrier) {
    int count = carrier.groupCount();
    for (int index = 0; index < count; index++) {
      long blocks = carrier.reservation(index).length / CompactBlockAccounting.BLOCK_SIZE;
      long words =
          Math.multiplyExact(blocks, CompactBlockAccounting.BLOCK_SIZE_WORDS);
      groups.add(new Group(
          words, index == 0 ? FIRST_GROUP_CURSOR_WORDS : LATER_GROUP_CURSOR_WORDS));
    }
    nurseryIndex = 0;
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

  /** Storage group entries (one cursor per region group once notified). */
  synchronized int groupCount() {
    return groups.size();
  }

  /** Allocator words of storage group {@code index}. */
  synchronized long groupAllocatorWords(int index) {
    return groups.get(index).allocatorWords;
  }

  /** Free-word offset (physical cursor) of storage group {@code index}. */
  synchronized long groupFreeOffset(int index) {
    return groups.get(index).freeWordOffset;
  }

  /** Current nursery group index. */
  synchronized int nurseryIndex() {
    return nurseryIndex;
  }

  /** Whether {@code candidate} is a member of this region. */
  public synchronized boolean isMember(Con candidate) {
    return candidate != null && members.containsKey(candidate);
  }

  /**
   * The {@code allocateForCompact} analog: reserve {@code sizeWords} for one
   * validated node, growing the region when no group admits it. Fast nursery
   * fit first, then the slow later-group search, then one unclamped
   * auto-growth append ({@link CompactBlockAccounting#autoAppend} totals,
   * autosize unchanged) followed by a scan retry; the loop exits once the
   * node places. Real resource failures ({@link OutOfMemoryError}, {@link
   * ArithmeticException}) propagate with the current request unpublished
   * while previously committed growth persists.
   */
  void place(long sizeWords) {
    if (sizeWords < 0) {
      throw faultNegativePlacement(sizeWords);
    }
    for (;;) {
      synchronized (this) {
        if (tryPlaceLocked(sizeWords)) {
          return;
        }
      }
      growFor(sizeWords);
    }
  }

  /**
   * Fast nursery fit plus the slow later-group search; the storage monitor
   * is held by the caller. The nursery cursor lives in its group entry, so
   * it is always persisted: the slow path reads every cursor from the
   * entries, scanning later groups past the nursery first and wrapping
   * around. A group with fewer than 7 free words is skipped as full; the
   * winning group becomes the nursery.
   *
   * @return whether the node placed (cursor bumped, words charged)
   */
  private boolean tryPlaceLocked(long sizeWords) {
    Group nursery = groups.get(nurseryIndex);
    if (nursery.allocatorWords - nursery.freeWordOffset >= sizeWords) {
      commitLocked(nursery, sizeWords);
      return true;
    }
    int count = groups.size();
    for (int step = 1; step < count; step++) {
      int index = (nurseryIndex + step) % count;
      Group candidate = groups.get(index);
      long free = candidate.freeWordOffset;
      long remaining = candidate.allocatorWords - free;
      if (remaining < MIN_SLOW_PATH_FREE_WORDS) {
        continue;
      }
      if (free >= SLOW_PATH_FREE_LIMIT_WORDS) {
        continue;
      }
      if (remaining < sizeWords) {
        continue;
      }
      nurseryIndex = index;
      commitLocked(candidate, sizeWords);
      return true;
    }
    return false;
  }

  /** Cold negative-placement refusal: the size rendering lives here. */
  private static IllegalArgumentException faultNegativePlacement(long sizeWords) {
    return new IllegalArgumentException("negative placement: " + sizeWords);
  }

  /** Bump one cursor and charge the logical words; storage monitor held. */
  private void commitLocked(Group group, long sizeWords) {
    group.freeWordOffset += sizeWords;
    usedWords = Math.addExact(usedWords, sizeWords);
  }

  /**
   * Append one unclamped auto-growth group ({@link
   * CompactBlockAccounting#autoAppend} totals, autosize unchanged), then let
   * {@link #place} retry the scan (the native retry). The reservation is a
   * real {@code byte[]} allocated outside every monitor; a racing explicit
   * resize can only add room, so the scan revalidates before the commit and
   * a fit there drops the reservation unused. The region append commits
   * under the region monitor without touching the autosize (no stale
   * overwrite of a racing resize's replacement autosize), and the new group
   * entry arrives through the resize notification — the single structural
   * writer — so no group is lost or doubled. No path takes the region
   * monitor while holding the storage monitor.
   */
  private void growFor(long sizeWords) {
    CompactRegion carrier = (CompactRegion) region;
    CompactBlockAccounting.Region snapshot = accounting;
    CompactBlockAccounting.Region next =
        CompactBlockAccounting.autoAppend(snapshot, sizeWords);
    long groupDelta = Math.subtractExact(
        next.totalGroupBlocks(), snapshot.totalGroupBlocks());
    long inventoryDelta = Math.subtractExact(
        next.totalInventoryBlocks(), snapshot.totalInventoryBlocks());
    long bytes = Math.multiplyExact(groupDelta, CompactBlockAccounting.BLOCK_SIZE);
    byte[] reservation = new byte[Math.toIntExact(bytes)];
    synchronized (this) {
      if (tryPlaceLocked(sizeWords)) {
        return;
      }
    }
    carrier.appendGrowth(reservation, groupDelta, inventoryDelta);
    carrier.notifyResized();
  }

  /**
   * Record a finished copy as a region member and point its {@link
   * Con#compactOwner()} edge at this storage's carrier. The edge and the map
   * stay in lockstep: {@link #rollbackTo} clears both for a failed session.
   * A shared {@code INTLIKE}/{@code CHARLIKE} cache entry is never
   * recorded: the member is a freshly constructed carrier with the same
   * payload, so shared boxes stay pristine (never owned, never marked).
   */
  synchronized void addMember(Con copy) {
    Con owned = copy;
    if (Con.isSharedStaticBox(copy)) {
      owned = CompactOwned.freshBoxFor((Con.W1) copy, region);
    }
    owned.setCompactOwner(region);
    members.put(owned, Boolean.TRUE);
  }

  /**
   * Roll a failed session back: restore the entry word count and drop the
   * members it added (clearing their owner edges too), so a fault leaves no
   * partial roots. Members added by earlier sessions are untouched. The
   * physical cursors are NOT rewound (native no-copy-transaction): consumed
   * words stay consumed as holes, and committed growth persists.
   */
  synchronized void rollbackTo(long startUsed, List<Con> added) {
    usedWords = startUsed;
    for (Con copy : added) {
      members.remove(copy);
      copy.setCompactOwner(null);
    }
  }

  /**
   * The one resize listener for the attached region: pull its fresh
   * allocator snapshot after a completed {@code compactResize#} or a
   * committed auto-growth append, and reconcile the group cursors by count
   * (appended groups open at 3 words; the nursery is unchanged). Region
   * groups are append-only with stable indexes, so the reconcile loop gives
   * every region group exactly one cursor entry however the notifications
   * interleave.
   *
   * @param carrier the notifying (attached) region; observed, never mutated
   */
  private void onRegionResized(CompactRegion carrier) {
    final CompactBlockAccounting.Region fresh;
    final int count;
    final long[] groupWords;
    synchronized (carrier) {
      fresh = carrier.accounting();
      count = carrier.groupCount();
      groupWords = new long[count];
      for (int index = 0; index < count; index++) {
        long blocks = carrier.reservation(index).length / CompactBlockAccounting.BLOCK_SIZE;
        groupWords[index] =
            Math.multiplyExact(blocks, CompactBlockAccounting.BLOCK_SIZE_WORDS);
      }
    }
    synchronized (this) {
      accounting = fresh;
      while (groups.size() < count) {
        groups.add(new Group(groupWords[groups.size()], LATER_GROUP_CURSOR_WORDS));
      }
    }
  }

  /** The live storage attached to {@code region} by identity, or null. */
  static CompactGraphStorage forRegion(Object region) {
    synchronized (LIVE) {
      return findLiveLocked(region);
    }
  }
}
