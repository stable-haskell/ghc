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
 * <p>Placement per node follows the pinned retry exactly: strict fast
 * nursery fit ({@code cursor + size < capacity}, so an exact fit never
 * places in the nursery); when the nursery is full (fewer than 7 words
 * remain, or its free offset reaches the {@code 252 * 512}-word megablock
 * limit) the nursery advances past full groups only and retries the fast
 * fit at the first non-full group, or, past the last group, appends one
 * {@code autoBlockW} group and makes it the nursery; when the nursery is
 * not full, only later groups are scanned with {@code has_room_for} (an
 * exact fit admits; the free offset must stay below the megablock limit)
 * and a spill winner does not become the nursery. Groups at or before the
 * nursery are never scanned: there is no wrap-around. Failing both, one
 * unclamped append of {@code max(autoBlockW * 8, BLOCK_ROUND_UP(sizeW * 8 +
 * 24))} takes the node directly (the exact {@link
 * CompactBlockAccounting#autoAppend} totals, autosize unchanged) with the
 * nursery unchanged. After an append the scan retries (the native retry):
 * routine full capacity grows, never refuses. Real resource failures stay
 * honest: a reservation {@link OutOfMemoryError} or an exact-arithmetic
 * {@link ArithmeticException} propagates with the current request
 * unpublished while previously committed growth persists. A {@code
 * NEED_AUTO_NURSERY} outcome publishes no past-end sentinel: the nursery
 * index stays at the last valid full nursery the scan started from, so a
 * growth failure leaves a valid index (the pinned transient null nursery
 * is never observable between calls) and the retry re-advances from there.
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
  /** Placement outcome: the node placed (cursor bumped, words charged). */
  private static final int PLACED = 0;
  /** Placement outcome: nursery advanced past the last group; append the
   *  {@code autoBlockW} group that becomes the nursery, then retry. */
  private static final int NEED_AUTO_NURSERY = 1;
  /** Placement outcome: no later group admits; append the unclamped
   *  oversized group that takes the node, nursery unchanged, then retry. */
  private static final int NEED_OVERSIZED = 2;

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
  /**
   * Current nursery group index; storage monitor guards. Always names a
   * live group: a pending auto-block append ({@code CNF.c:496-501}) is
   * reported by {@link #tryPlaceLocked} returning {@link #NEED_AUTO_NURSERY}
   * without moving this index, never by a past-end sentinel.
   */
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
   * validated node, growing the region when no group admits it. Each round
   * runs the pinned scan under the storage monitor and, when it cannot
   * place, appends exactly the group the pinned outcome names ({@link
   * #growFor}); a growth round whose racing recheck already placed the node
   * returns at once, so one node is charged exactly once. Real resource
   * failures ({@link OutOfMemoryError}, {@link ArithmeticException})
   * propagate with the current request unpublished while previously
   * committed growth persists; a failed auto-nursery growth retains the
   * last valid full nursery (no past-end sentinel is ever published).
   */
  void place(long sizeWords) {
    if (sizeWords < 0) {
      throw faultNegativePlacement(sizeWords);
    }
    for (;;) {
      int need;
      synchronized (this) {
        need = tryPlaceLocked(sizeWords);
      }
      if (need == PLACED) {
        return;
      }
      if (growFor(sizeWords, need == NEED_AUTO_NURSERY)) {
        return;
      }
    }
  }

  /**
   * One pinned placement round; the storage monitor is held by the caller
   * and every cursor lives in its group entry, so each bump persists before
   * the monitor drops. Mirrors {@code CNF.c:482-527}: strict fast nursery
   * fit first; a full nursery advances past full groups only and retries
   * the fast fit at the first non-full group; past the last full group it
   * returns {@link #NEED_AUTO_NURSERY} with {@code nurseryIndex} unchanged
   * (still naming the full nursery the scan started from — no past-end
   * sentinel is published, so a growth failure in {@link #growFor} cannot
   * leave one observable between calls and the retry re-advances); a
   * non-full nursery spills to the first later group with room, the nursery
   * unchanged and never wrapping to earlier groups; otherwise
   * {@link #NEED_OVERSIZED}.
   *
   * @return {@link #PLACED}, {@link #NEED_AUTO_NURSERY}, or
   *     {@link #NEED_OVERSIZED}
   */
  private int tryPlaceLocked(long sizeWords) {
    while (true) {
      Group nursery = groups.get(nurseryIndex);
      if (nursery.allocatorWords - nursery.freeWordOffset > sizeWords) {
        commitLocked(nursery, sizeWords);
        return PLACED;
      }
      if (isFull(nursery)) {
        int index = nurseryIndex + 1;
        while (index < groups.size() && isFull(groups.get(index))) {
          index++;
        }
        if (index < groups.size()) {
          nurseryIndex = index;
          continue;
        }
        return NEED_AUTO_NURSERY;
      }
      for (int index = nurseryIndex + 1; index < groups.size(); index++) {
        Group candidate = groups.get(index);
        if (hasRoomFor(candidate, sizeWords)) {
          commitLocked(candidate, sizeWords);
          return PLACED;
        }
      }
      return NEED_OVERSIZED;
    }
  }

  /** Pinned {@code has_room_for} ({@code CNF.c:443-448}): the free offset
   *  stays below one megablock and the exact fit admits. */
  private static boolean hasRoomFor(Group group, long sizeWords) {
    return group.freeWordOffset < SLOW_PATH_FREE_LIMIT_WORDS
        && group.allocatorWords - group.freeWordOffset >= sizeWords;
  }

  /** Pinned {@code block_is_full} ({@code CNF.c:450-465}): no room for a
   *  7-word closure, by either the remaining-words or the limit arm. */
  private static boolean isFull(Group group) {
    return !hasRoomFor(group, MIN_SLOW_PATH_FREE_WORDS);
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
   * Append the one group the pinned outcome names, then let {@link #place}
   * retry the scan (the native retry): the {@code autoBlockW} group for
   * {@code autoNursery} (a zero-size autosize request totals exactly that
   * for every reachable autosize, which is at least one block), else the
   * unclamped oversized group ({@code autoAppend} totals, autosize
   * unchanged). Deltas are computed from the observer snapshot and the
   * reservation is a real {@code byte[]} allocated outside every monitor,
   * so an exact-arithmetic failure refuses before any reservation or
   * append. The equality compare against that snapshot and the append
   * itself then run atomically under the carrier monitor (reentrant into
   * {@code appendGrowth}): a racing resize makes the compare mismatch,
   * the monitor drops, {@link #onRegionResized} refreshes the listener
   * snapshot, and placement rechecks — charging the node exactly once
   * and appending nothing when the racing group admits it. The append
   * never touches the autosize, the notification runs only after the
   * carrier monitor drops, and the new group entry arrives through it —
   * the single structural writer — so no group is lost or doubled.
   *
   * @param autoNursery whether the outcome was {@link #NEED_AUTO_NURSERY}
   * @return whether the recheck already placed the node (charged once);
   *     the caller must not retry the placement in that case
   */
  private boolean growFor(long sizeWords, boolean autoNursery) {
    CompactRegion carrier = (CompactRegion) region;
    for (;;) {
      CompactBlockAccounting.Region basis;
      synchronized (this) {
        if (tryPlaceLocked(sizeWords) == PLACED) {
          return true;
        }
        basis = accounting;
      }
      CompactBlockAccounting.Region next =
          CompactBlockAccounting.autoAppend(basis, autoNursery ? 0L : sizeWords);
      long groupDelta = Math.subtractExact(
          next.totalGroupBlocks(), basis.totalGroupBlocks());
      long inventoryDelta = Math.subtractExact(
          next.totalInventoryBlocks(), basis.totalInventoryBlocks());
      byte[] reservation = new byte[Math.toIntExact(
          Math.multiplyExact(groupDelta, CompactBlockAccounting.BLOCK_SIZE))];
      boolean appended = false;
      synchronized (carrier) {
        if (carrier.accounting().equals(basis)) {
          carrier.appendGrowth(reservation, groupDelta, inventoryDelta);
          appended = true;
        }
      }
      if (appended) {
        carrier.notifyResized();
        return false;
      }
      onRegionResized(carrier);
    }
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
    applyResized(fresh, groupWords);
  }

  /**
   * Note [Compact resize notification order]
   * Notifications run after release of the carrier monitor. An older
   * snapshot can arrive last. Each append adds exactly one group and
   * never changes existing groups, so the count orders snapshots. An
   * equal count is a repeat and may never replace the current accounting.
   */
  private synchronized boolean applyResized(
      CompactBlockAccounting.Region fresh, long[] groupWords) {
    int count = groupWords.length;
    if (count <= groups.size()) {
      return count == groups.size() && accounting.equals(fresh);
    }
    accounting = fresh;
    while (groups.size() < count) {
      groups.add(new Group(groupWords[groups.size()], LATER_GROUP_CURSOR_WORDS));
    }
    return true;
  }

  /** The live storage attached to {@code region} by identity, or null. */
  static CompactGraphStorage forRegion(Object region) {
    synchronized (LIVE) {
      return findLiveLocked(region);
    }
  }
}
