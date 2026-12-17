// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Focused pins for the pinned {@code allocateForCompact} nursery discipline
 * ({@code rts/sm/CNF.c:443-527}) in {@link CompactGraphStorage}: strict fast
 * nursery fit, advance past full groups only, later-group spill that does
 * not move the nursery, no wrap-around, the auto-block nursery append, the
 * unclamped oversized append, and single charging through the growth
 * recheck. Placement is driven through the package-private
 * {@link CompactGraphStorage#place} seam (the same seam the session charges
 * per node) and observed through the group cursor seams.
 *
 * <p>Test triad (INV-QUAL-007), all expectations derived from the pinned C
 * source and the pinned 13-word first-group / 3-word appended-group headers,
 * never from JVM counters:
 *
 * <ul>
 *   <li><b>Regression (red on the pre-fix storage):</b> an exact nursery fit
 *       pushes placement to later groups or growth instead of consuming the
 *       nursery slot; a spill never becomes the nursery; a full nursery
 *       advances (past the last group through one auto-block group, then
 *       the oversized group); the growth recheck charges exactly once; a
 *       failed auto-nursery growth retains the last valid full nursery
 *       instead of publishing the past-end sentinel (on the sentinel tree
 *       the retained-nursery checks fail: the index equals the group count
 *       and the next explicit resize silently adopts its group); and the
 *       megablock-scale sequence below lands on the upstream offsets
 *       (the pre-fix wrap-and-adopt scan lands on the different split noted
 *       there).</li>
 *   <li><b>Positive:</b> advance to a non-full successor retrying the fast
 *       fit; an exact fit admitted by the slow path; a smaller later node
 *       still using the nursery's exact-fit remainder; oversized groups
 *       admitting the node that forced them; placement after a failed
 *       growth re-advancing from the retained nursery and charging once.</li>
 *   <li><b>Negative:</b> negative placements refuse with state unchanged;
 *       a group whose free offset reached the megablock limit refuses the
 *       slow path even with words to spare; an exact nursery fit below the
 *       7-word full threshold advances instead of placing; a growth whose
 *       exact arithmetic overflows refuses before any reservation, append,
 *       or charge is published; a stale out-of-order resize notification
 *       and a truncated snapshot refuse without regressing capacity.</li>
 * </ul>
 *
 * <p>Double-charge schedule: interleaving a resize between {@code place}'s
 * first scan and {@code growFor}'s recheck is pinned directly: {@code
 * growFor} invoked in the exact state a racing resize produces must place
 * once, report {@code true} (the caller then returns without retrying), and
 * append nothing. On the pre-fix tree the two-argument seam is absent and
 * the case fails naming it, in the established failing-first shape of
 * {@link CompactAutoGrowStructureCheck}. The queued-resize schedule is
 * deterministic with barriers: a test listener registered before the
 * storage listener blocks the notification after the resize has committed
 * on the carrier but before the storage observes it, so growth must
 * revalidate against the carrier, charge exactly once, and append nothing
 * (the pre-fix storage appends a redundant group sized from its stale
 * snapshot). The stale-observer schedule is likewise deterministic: the
 * split {@code applyResized} install is replayed reflectively with a
 * snapshot pulled before two newer resizes, and must refuse without
 * regressing capacity or cursors.
 *
 * <p>Growth-failure schedule: no production hook is added either. The
 * exact-arithmetic failure {@code growFor} propagates from {@code
 * autoAppend} before any reservation is allocated is injected test-locally
 * by saturating the storage's private accounting snapshot through
 * reflection (a {@code Long.MAX_VALUE} group total makes the one-block
 * auto append overflow deterministically); the nursery retained across
 * that failure, the refusal's unpublished state, and recovery through an
 * explicit resize (whose notification reinstalls the carrier's true
 * snapshot) are then pinned through the public seams.
 *
 * <p>Megablock derivation (upstream {@code ghc-compact} T18757 shape, from
 * source): {@code compactSized 1032192 False ()} allocates one 252-block
 * group (cursor 13, autosize 129024 words) and adds {@code ()}, a static
 * nullary closure that elides with no placement; then 510 copies of a
 * 2-word wrapper over a 502-word byte array (4000 payload bytes = 500
 * words, plus header and length words), parent first. Groups fill as:
 * objects 1-255 whole in group 0; object 256's array forces the oversized
 * megablock append to group 1 while the nursery stays at group 0 (objects
 * 256-497 spill their 2-word wrappers into group 0, their arrays into
 * group 1); object 498's 2 words leave 5 words in group 0, so its array
 * placement finds the nursery full, advances to group 1, and retries
 * there; objects 499-510 stay in group 1. Final cursors are therefore
 * 129019 and 128037 words ({@code 1032152} and {@code 1024296} bytes by
 * the {@code bd->free - bd->start} serialized-size rule), nursery 1. The
 * pre-fix scan (non-strict nursery fit, wrap-around, spill winner adopted
 * as nursery) instead produced cursors 128535 and 128521.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.CompactNurseryPlacementCheck}. Prints one deterministic
 * summary line.
 */
public final class CompactNurseryPlacementCheck {
  private CompactNurseryPlacementCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("CompactNurseryPlacementCheck: " + name);
    }
    checks++;
  }

  /** A fresh real region carrier, held opaquely as {@link Object}. */
  private static Object freshRegion() {
    return CompactRegionOps.newRegion(0);
  }

  private static CompactGraphStorage attached(Object region) {
    return new CompactGraphStorage(region);
  }

  /** Invoke the private growth seam; a missing seam fails naming it. */
  private static boolean growForOnce(CompactGraphStorage storage, long size, boolean auto) {
    try {
      Method growth = CompactGraphStorage.class.getDeclaredMethod(
          "growFor", long.class, boolean.class);
      growth.setAccessible(true);
      return (Boolean) growth.invoke(storage, size, auto);
    } catch (NoSuchMethodException missing) {
      throw new AssertionError(
          "CompactNurseryPlacementCheck: growFor(long,boolean) seam absent (pre-fix tree?)");
    } catch (ReflectiveOperationException failed) {
      throw new AssertionError(
          "CompactNurseryPlacementCheck: growFor seam invocation failed: " + failed);
    }
  }

  /** Invoke the split snapshot-install seam; a missing seam fails naming it. */
  private static boolean applyResizedOnce(CompactGraphStorage storage,
      CompactBlockAccounting.Region fresh, long[] groupWords) {
    try {
      Method apply = CompactGraphStorage.class.getDeclaredMethod(
          "applyResized", CompactBlockAccounting.Region.class, long[].class);
      apply.setAccessible(true);
      return (Boolean) apply.invoke(storage, fresh, groupWords);
    } catch (NoSuchMethodException missing) {
      throw new AssertionError(
          "CompactNurseryPlacementCheck: applyResized(Region,long[]) seam absent (pre-fix tree?)");
    } catch (ReflectiveOperationException failed) {
      throw new AssertionError(
          "CompactNurseryPlacementCheck: applyResized seam invocation failed: " + failed);
    }
  }

  /** Per-group allocator words of a carrier, in group-index order. */
  private static long[] groupWordsOf(Object region) {
    CompactRegion carrier = (CompactRegion) region;
    long[] words = new long[carrier.groupCount()];
    for (int index = 0; index < words.length; index++) {
      long blocks = carrier.reservation(index).length / CompactBlockAccounting.BLOCK_SIZE;
      words[index] = Math.multiplyExact(blocks, CompactBlockAccounting.BLOCK_SIZE_WORDS);
    }
    return words;
  }

  /** Negative placements refuse loudly and publish nothing. */
  private static void negativePlacementRefused() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    storage.place(0);
    check("zero placement is a no-op", storage.usedWords() == 0
        && storage.groupFreeOffset(0) == 13 && storage.groupCount() == 1);
    boolean refused = false;
    try {
      storage.place(-1);
    } catch (IllegalArgumentException expected) {
      refused = "negative placement: -1".equals(expected.getMessage());
    }
    check("negative placement refused", refused);
    check("negative placement publishes nothing", storage.usedWords() == 0
        && storage.groupFreeOffset(0) == 13 && storage.groupCount() == 1
        && storage.nurseryIndex() == 0 && CompactRegionOps.size(region) == 4096);
  }

  /**
   * Exact nursery fit (8 of 8 remaining) never places in the nursery: the
   * non-full nursery spills to the later group and stays the nursery, so a
   * later smaller node still consumes the exact remainder there.
   */
  private static void exactFitNurserySpillsAndStays() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    CompactRegionOps.resize(region, 0);
    storage.place(480);
    storage.place(8);
    storage.place(3);
    check("exactfit setup cursor", storage.groupFreeOffset(0) == 504);
    storage.place(8);
    check("exactfit spills", storage.groupFreeOffset(0) == 504
        && storage.groupFreeOffset(1) == 11 && storage.nurseryIndex() == 0);
    storage.place(8);
    check("exactfit spills again", storage.groupFreeOffset(1) == 19
        && storage.nurseryIndex() == 0 && storage.usedWords() == 507);
    storage.place(1);
    check("exactfit remainder still nursery", storage.groupFreeOffset(0) == 505
        && storage.groupFreeOffset(1) == 19 && storage.usedWords() == 508
        && storage.groupCount() == 2 && CompactRegionOps.size(region) == 8192);
  }

  /** An exact fit below 7 words reads full and advances the nursery. */
  private static void exactFitSmallAdvances() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    CompactRegionOps.resize(region, 0);
    storage.place(493);
    storage.place(6);
    check("small exactfit advances", storage.groupFreeOffset(0) == 506
        && storage.groupFreeOffset(1) == 9 && storage.nurseryIndex() == 1
        && storage.usedWords() == 499 && storage.groupCount() == 2);
    storage.place(6);
    check("small exactfit nursery sticks", storage.groupFreeOffset(1) == 15
        && storage.nurseryIndex() == 1 && storage.usedWords() == 505);
  }

  /** A full nursery advances to the first non-full group and retries fast. */
  private static void advancePastFullPositive() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    CompactRegionOps.resize(region, 0);
    storage.place(496);
    storage.place(8);
    check("advance to successor", storage.groupFreeOffset(0) == 509
        && storage.groupFreeOffset(1) == 11 && storage.nurseryIndex() == 1
        && storage.usedWords() == 504 && storage.groupCount() == 2);
  }

  /**
   * An exact nursery fit with no later group admits grows oversized even
   * though the nursery slot exists; the nursery is unchanged, so a smaller
   * later node still fits there.
   */
  private static void exactFitNurseryGrowsOversized() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    storage.place(491);
    storage.place(8);
    check("exactfit grows", storage.groupFreeOffset(0) == 504
        && storage.groupFreeOffset(1) == 11 && storage.nurseryIndex() == 0
        && storage.usedWords() == 499 && storage.groupCount() == 2
        && CompactRegionOps.size(region) == 8192);
    storage.place(2);
    check("exactfit room reusable", storage.groupFreeOffset(0) == 506
        && storage.groupFreeOffset(1) == 11 && storage.usedWords() == 501);
  }

  /** The slow path admits an exact fit; the nursery does not move. */
  private static void spillExactFitAdmitted() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    CompactRegionOps.resize(region, 0);
    storage.place(480);
    storage.place(20);
    check("spill setup", storage.groupFreeOffset(0) == 493
        && storage.groupFreeOffset(1) == 23 && storage.nurseryIndex() == 0);
    storage.place(489);
    check("spill exact fit", storage.groupFreeOffset(0) == 493
        && storage.groupFreeOffset(1) == 512 && storage.nurseryIndex() == 0
        && storage.usedWords() == 989);
  }

  /**
   * Past the last full group the pinned retry appends one auto-block group
   * as the new nursery first; only when the node still cannot fast-fit
   * there does the oversized append take it.
   */
  private static void autoNurseryThenOversized() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    storage.place(496);
    storage.place(600);
    check("auto nursery then oversized", storage.groupCount() == 3
        && storage.groupAllocatorWords(0) == 512 && storage.groupAllocatorWords(1) == 512
        && storage.groupAllocatorWords(2) == 1024 && storage.groupFreeOffset(0) == 509
        && storage.groupFreeOffset(1) == 3 && storage.groupFreeOffset(2) == 603
        && storage.nurseryIndex() == 1 && storage.usedWords() == 1096
        && CompactRegionOps.size(region) == 16384);
  }

  /**
   * Advancing skips every consecutive full group. Derivation (five
   * 512-word groups after four zero resizes; cursors 13, 3, 3, 3, 3):
   * {@code place(496)} fills the nursery to 509 (3 words left);
   * {@code place(8)} finds it full and advances the nursery to group 1
   * (cursor 11); {@code place(509)} does not strict-fit group 1 (501
   * words left) and exact-fits group 2 by the slow path (cursor 512);
   * the second {@code place(509)} exact-fits group 3 the same way; {@code
   * place(495)} strict-fits the nursery (501 &gt; 495) leaving 6 words
   * there, below the 7-word full threshold. Used: 496+8+509+509+495 =
   * 2017. Then {@code place(7)} cannot strict-fit the nursery (6 left),
   * reads it full, skips the full groups 2 and 3, and retries fast in
   * group 4 (cursor 10, used 2024).
   */
  private static void advanceSkipsConsecutiveFull() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    CompactRegionOps.resize(region, 0);
    CompactRegionOps.resize(region, 0);
    CompactRegionOps.resize(region, 0);
    CompactRegionOps.resize(region, 0);
    storage.place(496);
    storage.place(8);
    storage.place(509);
    storage.place(509);
    storage.place(495);
    check("multi-skip setup", storage.groupCount() == 5 && storage.nurseryIndex() == 1
        && storage.groupFreeOffset(0) == 509 && storage.groupFreeOffset(1) == 506
        && storage.groupFreeOffset(2) == 512 && storage.groupFreeOffset(3) == 512
        && storage.groupFreeOffset(4) == 3 && storage.usedWords() == 2017
        && CompactRegionOps.size(region) == 20480);
    storage.place(7);
    check("multi-skip advance", storage.groupFreeOffset(0) == 509
        && storage.groupFreeOffset(1) == 506 && storage.groupFreeOffset(2) == 512
        && storage.groupFreeOffset(3) == 512 && storage.groupFreeOffset(4) == 10
        && storage.nurseryIndex() == 4
        && storage.usedWords() == 2024 && CompactRegionOps.size(region) == 20480);
  }

  /**
   * The megablock-limit arm of {@code has_room_for}: an oversized group
   * whose free offset passed {@code 252 * 512} words refuses the slow path
   * despite 130093 words remaining, so the next node grows a fresh group
   * and the nursery stays put.
   */
  private static void oversizedLimitRefusesSpill() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    storage.place(130000);
    check("oversized group taken", storage.groupCount() == 2
        && storage.groupAllocatorWords(1) == 260096 && storage.groupFreeOffset(0) == 13
        && storage.groupFreeOffset(1) == 130003 && storage.nurseryIndex() == 0
        && storage.usedWords() == 130000 && storage.capacityWords() == 260608
        && CompactRegionOps.size(region) == 2084864);
    storage.place(499);
    check("over-limit spill refused", storage.groupCount() == 3
        && storage.groupFreeOffset(0) == 13 && storage.groupFreeOffset(1) == 130003
        && storage.groupFreeOffset(2) == 502 && storage.nurseryIndex() == 0
        && storage.usedWords() == 130499);
  }

  /**
   * The growth recheck charges exactly once: in the state a racing resize
   * produces (a fitting later group added after the first scan failed),
   * {@code growFor} places through its recheck, reports the placement so
   * {@code place} does not retry and charge again, and appends nothing.
   */
  private static void growthRecheckChargesOnce() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    CompactRegionOps.resize(region, 0);
    storage.place(491);
    boolean placed = growForOnce(storage, 8, false);
    check("recheck placed once", placed && storage.usedWords() == 499
        && storage.groupCount() == 2 && storage.groupFreeOffset(0) == 504
        && storage.groupFreeOffset(1) == 11 && storage.nurseryIndex() == 0
        && CompactRegionOps.size(region) == 8192);
    storage.place(8);
    check("recheck follow-up charged once", storage.groupFreeOffset(1) == 19
        && storage.usedWords() == 507 && storage.nurseryIndex() == 0);
  }

  /** Saturate the private accounting snapshot (test-local, no hook). */
  private static void saturateAccounting(CompactGraphStorage storage) {
    try {
      Field accounting = CompactGraphStorage.class.getDeclaredField("accounting");
      accounting.setAccessible(true);
      accounting.set(storage, new CompactBlockAccounting.Region(
          Long.MAX_VALUE, Long.MAX_VALUE, CompactBlockAccounting.BLOCK_SIZE_WORDS));
    } catch (ReflectiveOperationException failed) {
      throw new AssertionError(
          "CompactNurseryPlacementCheck: accounting saturation failed: " + failed);
    }
  }

  /**
   * A failed auto-nursery growth retains the last valid full nursery.
   * Derivation: one 512-word group, {@code place(496)} leaves the nursery
   * at 509 (full, 3 words left). With the accounting snapshot saturated,
   * {@code place(8)} returns {@code NEED_AUTO_NURSERY} from its scan and
   * {@code growFor}'s one-block {@code autoAppend} overflows before any
   * reservation or append: the refusal publishes nothing and the nursery
   * stays at group 0 (the sentinel tree left it at 1, one past the only
   * group). An explicit zero resize then appends group 1 through the
   * carrier and its notification reinstalls the true snapshot and the new
   * cursor without adopting the resized group as nursery; the next {@code
   * place(8)} advances legitimately past the full nursery and charges
   * the node exactly once.
   */
  private static void growFailureRetainsNursery() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    storage.place(496);
    check("growfail setup", storage.groupCount() == 1 && storage.nurseryIndex() == 0
        && storage.groupFreeOffset(0) == 509 && storage.usedWords() == 496
        && CompactRegionOps.size(region) == 4096);
    saturateAccounting(storage);
    boolean refused = false;
    try {
      storage.place(8);
    } catch (ArithmeticException expected) {
      refused = true;
    }
    check("grow failure refuses", refused);
    check("grow failure retains nursery", storage.nurseryIndex() == 0
        && storage.nurseryIndex() < storage.groupCount()
        && storage.groupCount() == 1 && storage.groupFreeOffset(0) == 509
        && storage.usedWords() == 496 && CompactRegionOps.size(region) == 4096);
    CompactRegionOps.resize(region, 0);
    check("resize after failure keeps nursery", storage.nurseryIndex() == 0
        && storage.groupCount() == 2 && storage.groupFreeOffset(0) == 509
        && storage.groupFreeOffset(1) == 3 && storage.usedWords() == 496
        && CompactRegionOps.size(region) == 8192);
    storage.place(8);
    check("place after failure advances once", storage.nurseryIndex() == 1
        && storage.groupFreeOffset(0) == 509 && storage.groupFreeOffset(1) == 11
        && storage.usedWords() == 504 && storage.groupCount() == 2
        && CompactRegionOps.size(region) == 8192);
  }

  /**
   * Megablock-scale regression: 510 parent-first (2, 502) placements after
   * the elided static unit land on the pinned cursors 129019 and 128037
   * words (see the class derivation), nursery advanced to group 1 during
   * object 498. The pre-fix scan produced 128535 and 128521.
   */
  private static void megablockScaleSequence() {
    Object region = CompactRegionOps.newRegion(1032192);
    CompactGraphStorage storage = attached(region);
    check("megablock seed", storage.groupCount() == 1
        && storage.groupAllocatorWords(0) == 129024 && storage.groupFreeOffset(0) == 13
        && storage.nurseryIndex() == 0 && storage.capacityWords() == 129024
        && CompactRegionOps.size(region) == 1032192);
    for (int i = 0; i < 510; i++) {
      storage.place(2);
      storage.place(502);
    }
    check("megablock cursors", storage.groupCount() == 2
        && storage.groupAllocatorWords(1) == 129024
        && storage.groupFreeOffset(0) == 129019 && storage.groupFreeOffset(1) == 128037
        && storage.nurseryIndex() == 1 && storage.usedWords() == 257040
        && storage.capacityWords() == 258048);
    check("megablock serialized sizes", storage.groupFreeOffset(0) * 8L == 1032152L
        && storage.groupFreeOffset(1) * 8L == 1024296L
        && CompactRegionOps.size(region) == 2064384);
  }

  /**
   * Stale out-of-order notification: a snapshot pulled before two newer
   * resizes installs afterwards and must refuse without regressing the
   * observer (capacity stays 1536 words, three cursor groups). A truncated
   * snapshot covering fewer than the installed groups also refuses. The
   * current-generation snapshot installs idempotently. Regression: the
   * pre-fix listener installed whatever it pulled last, regressing capacity
   * to 512 words; on that tree the split install seam is absent and this
   * case fails naming it.
   */
  private static void staleNotificationRefused() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    CompactRegion carrier = (CompactRegion) region;
    CompactBlockAccounting.Region oldSnapshot = carrier.accounting();
    long[] oldWords = groupWordsOf(region);
    CompactRegionOps.resize(region, 0);
    CompactRegionOps.resize(region, 0);
    check("stale setup", storage.groupCount() == 3 && storage.capacityWords() == 1536
        && carrier.accounting().totalGroupBlocks() == 3
        && CompactRegionOps.size(region) == 12288);
    boolean installed = applyResizedOnce(storage, oldSnapshot, oldWords);
    check("stale notification refused", !installed && storage.capacityWords() == 1536
        && storage.groupCount() == 3 && storage.nurseryIndex() == 0
        && storage.usedWords() == 0 && CompactRegionOps.size(region) == 12288);
    boolean truncated = applyResizedOnce(storage, carrier.accounting(), new long[] {512});
    check("truncated snapshot refused", !truncated && storage.capacityWords() == 1536
        && storage.groupCount() == 3 && storage.usedWords() == 0
        && CompactRegionOps.size(region) == 12288);
    boolean current = applyResizedOnce(storage, carrier.accounting(), groupWordsOf(region));
    check("current snapshot installs", current && storage.capacityWords() == 1536
        && storage.groupCount() == 3 && storage.nurseryIndex() == 0
        && storage.usedWords() == 0 && CompactRegionOps.size(region) == 12288);
  }

  /**
   * Stale installation after auto-growth: a snapshot pulled before the
   * {@code autoAppend} group commits is replayed through the split install
   * seam after that group installed (placement charged in it, nursery
   * advanced). The replay must refuse by group count without regressing
   * capacity, cursors, nursery, or charge; a same-count snapshot with
   * conflicting accounting (same totals, different autosize) likewise
   * refuses. Regression: a listener that blindly installs its pulled
   * snapshot regresses to one group and drops the appended cursor. The
   * follow-up placement is the positive arm: it still charges exactly
   * once in the appended group.
   */
  private static void staleInstallationAfterGrowthRefused() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    CompactRegion carrier = (CompactRegion) region;
    CompactBlockAccounting.Region stale = carrier.accounting();
    long[] staleWords = groupWordsOf(region);
    storage.place(496);
    storage.place(8);
    check("stale-install growth setup", storage.groupCount() == 2
        && storage.nurseryIndex() == 1 && storage.groupFreeOffset(0) == 509
        && storage.groupFreeOffset(1) == 11 && storage.usedWords() == 504
        && storage.capacityWords() == 1024 && CompactRegionOps.size(region) == 8192);
    boolean installed = applyResizedOnce(storage, stale, staleWords);
    check("stale installation after growth refused", !installed
        && storage.groupCount() == 2 && storage.nurseryIndex() == 1
        && storage.groupFreeOffset(0) == 509 && storage.groupFreeOffset(1) == 11
        && storage.usedWords() == 504 && storage.capacityWords() == 1024
        && CompactRegionOps.size(region) == 8192);
    CompactBlockAccounting.Region conflict = new CompactBlockAccounting.Region(
        carrier.accounting().totalGroupBlocks(),
        carrier.accounting().totalInventoryBlocks(),
        carrier.accounting().autoBlockWords() + CompactBlockAccounting.BLOCK_SIZE_WORDS);
    boolean conflictInstalled = applyResizedOnce(storage, conflict, groupWordsOf(region));
    check("conflicting same-count installation refused", !conflictInstalled
        && storage.groupCount() == 2 && storage.capacityWords() == 1024
        && storage.usedWords() == 504 && CompactRegionOps.size(region) == 8192);
    storage.place(8);
    check("placement after stale refusal charges once", storage.groupFreeOffset(1) == 19
        && storage.usedWords() == 512 && storage.groupCount() == 2
        && CompactRegionOps.size(region) == 8192);
  }

  /**
   * Growth racing a queued resize, deterministically with barriers: a
   * listener registered before the storage listener blocks the resize
   * notification after the resize commits on the carrier (two groups,
   * 8192 bytes) but before the storage observes it (still one group, 512
   * words). {@code place(8)} with the nursery full at 509 must revalidate
   * against the carrier, install the queued group, advance the nursery
   * there, charge exactly once, and append nothing; releasing the barrier
   * lets the queued notification install idempotently, and a follow-up
   * placement charges exactly once more. Regression: pre-fix {@code
   * growFor} sized its append from the stale observer snapshot and grew the
   * region to a redundant third group (12288 bytes).
   */
  private static void queuedResizeGrowthChargesOnce() {
    Object region = freshRegion();
    CompactRegion carrier = (CompactRegion) region;
    CountDownLatch notifyEntered = new CountDownLatch(1);
    CountDownLatch releaseNotify = new CountDownLatch(1);
    AtomicBoolean gate = new AtomicBoolean(false);
    AtomicReference<Throwable> resizeError = new AtomicReference<>();
    carrier.addResizeListener(target -> {
      if (gate.compareAndSet(false, true)) {
        notifyEntered.countDown();
        try {
          if (!releaseNotify.await(45, TimeUnit.SECONDS)) {
            throw new AssertionError("queued resize release timeout");
          }
        } catch (InterruptedException interrupted) {
          Thread.currentThread().interrupt();
          throw new RuntimeException(interrupted);
        }
      }
    });
    CompactGraphStorage storage = attached(region);
    storage.place(496);
    check("queued setup", storage.groupCount() == 1 && storage.nurseryIndex() == 0
        && storage.groupFreeOffset(0) == 509 && storage.usedWords() == 496
        && CompactRegionOps.size(region) == 4096);
    Thread resizer = new Thread(() -> {
      try {
        CompactRegionOps.resize(region, 0);
      } catch (Throwable failure) {
        resizeError.set(failure);
      }
    });
    resizer.start();
    try {
      boolean entered;
      try {
        entered = notifyEntered.await(30, TimeUnit.SECONDS);
      } catch (InterruptedException interrupted) {
        Thread.currentThread().interrupt();
        throw new AssertionError("CompactNurseryPlacementCheck: queued resize await interrupted");
      }
      check("queued resize entered notify", entered);
      check("queued resize unpublished to storage", carrier.groupCount() == 2
          && CompactRegionOps.size(region) == 8192 && storage.groupCount() == 1
          && storage.capacityWords() == 512);
      storage.place(8);
      check("queued growth charges once", storage.usedWords() == 504
          && storage.groupCount() == 2 && storage.nurseryIndex() == 1
          && storage.groupFreeOffset(0) == 509 && storage.groupFreeOffset(1) == 11
          && carrier.groupCount() == 2 && CompactRegionOps.size(region) == 8192);
    } finally {
      releaseNotify.countDown();
    }
    try {
      resizer.join(30000);
    } catch (InterruptedException interrupted) {
      Thread.currentThread().interrupt();
      throw new AssertionError("CompactNurseryPlacementCheck: queued resize join interrupted");
    }
    check("queued resize completes clean", !resizer.isAlive() && resizeError.get() == null);
    check("queued notification idempotent", storage.groupCount() == 2
        && storage.capacityWords() == 1024 && storage.usedWords() == 504
        && storage.nurseryIndex() == 1 && CompactRegionOps.size(region) == 8192);
    storage.place(8);
    check("queued follow-up charges once", storage.groupFreeOffset(1) == 19
        && storage.usedWords() == 512 && CompactRegionOps.size(region) == 8192);
  }

  public static void main(String[] args) {
    negativePlacementRefused();
    exactFitNurserySpillsAndStays();
    exactFitSmallAdvances();
    advancePastFullPositive();
    exactFitNurseryGrowsOversized();
    spillExactFitAdmitted();
    autoNurseryThenOversized();
    advanceSkipsConsecutiveFull();
    oversizedLimitRefusesSpill();
    growthRecheckChargesOnce();
    queuedResizeGrowthChargesOnce();
    staleNotificationRefused();
    staleInstallationAfterGrowthRefused();
    growFailureRetainsNursery();
    megablockScaleSequence();
    System.out.println("CompactNurseryPlacementCheck: " + checks + " checks passed");
  }
}
