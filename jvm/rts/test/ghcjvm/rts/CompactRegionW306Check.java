// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.ref.WeakReference;

/**
 * W306 slot-05 checks: compact-region size accounting, auto-growth, and ownership.
 *
 * <p>Regression: {@link CompactOwned#freshBoxFor} minted a plain {@link Con.W1} whose owner edge
 * lived in Con's weak side table, so a shared-box member did not strongly retain its region
 * (the W12 strong-owner guarantee every {@code CompactOwned} carrier provides). The fresh box
 * must be a {@link CompactOwned.W1} retaining the region across GC.
 *
 * <p>Positives pin the megablock auto-append table (CNF.c/BlockAlloc.c macros) and the T18757
 * two-megablock allocator totals; negatives refuse null/overflow/zero-block inputs closed.
 */
public final class CompactRegionW306Check {
  private CompactRegionW306Check() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("CompactRegionW306Check: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void eq(String name, long actual, long expected) {
    check(name + " (" + actual + " == " + expected + ")", actual == expected);
  }

  private static void refuses(String name, Class<? extends Throwable> type, Runnable action) {
    try {
      action.run();
    } catch (Throwable failure) {
      check(name + " refuses " + type.getSimpleName(), type.isInstance(failure));
      return;
    }
    throw new AssertionError("CompactRegionW306Check: " + name + " did not refuse");
  }

  private static final Info LEAF =
      Info.constructor("Check.W306Leaf", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});

  private static WeakReference<Object> retainedRegion;

  /** Region reachable only through the fresh box's owner edge after this returns. */
  private static Con retainedBox() {
    Object region = CompactRegionOps.newRegion(0);
    retainedRegion = new WeakReference<>(region);
    Con.W1 box = new Con.W1(LEAF, 7L);
    return CompactOwned.freshBoxFor(box, region);
  }

  private static void regressionStrongOwner() throws Exception {
    Con fresh = retainedBox();
    check("reg fresh is CompactOwned.W1", fresh instanceof CompactOwned.W1);
    check("reg fresh owned", CompactOwned.isOwned(fresh));
    eq("reg fresh payload", ((Con.W1) fresh).w0, 7L);
    for (int i = 0; i < 200 && retainedRegion.get() != null; i++) {
      System.gc();
      Thread.sleep(5);
    }
    check("reg region retained by member", retainedRegion.get() != null);
    check("reg owner edge survives GC", fresh.compactOwner() == retainedRegion.get());
  }

  private static void positives() {
    Object region = CompactRegionOps.newRegion(0);
    Con.W1 box = new Con.W1(LEAF, 42L);
    Con fresh = CompactOwned.freshBoxFor(box, region);
    check("pos fresh distinct", fresh != box);
    eq("pos fresh payload", ((Con.W1) fresh).w0, 42L);
    check("pos fresh info", fresh.info == LEAF);
    check("pos source pristine", box.compactOwner() == null && !CompactOwned.isOwned(box));
    check("pos isOwned null-safe", !CompactOwned.isOwned(null));

    // Megablock auto-append table: requested -> (raw group, inventory) per BlockAlloc.c.
    eq("pos mblocks 252", CompactBlockAccounting.mblocksForBlocks(252), 1);
    eq("pos mblocks 253", CompactBlockAccounting.mblocksForBlocks(253), 2);
    eq("pos group 253", CompactBlockAccounting.allocatedGroupBlocks(253), 508);
    eq("pos inventory 253", CompactBlockAccounting.inventoryBlocks(253), 504);
    eq("pos group 509", CompactBlockAccounting.allocatedGroupBlocks(509), 764);
    eq("pos inventory 509", CompactBlockAccounting.inventoryBlocks(509), 756);

    // T18757 allocator totals: 252-block region plus one auto-appended 252-block group.
    CompactBlockAccounting.Region first = CompactBlockAccounting.newRegion(1032192);
    eq("pos t18757 first blocks", first.totalGroupBlocks(), 252);
    CompactBlockAccounting.Region grown = CompactBlockAccounting.autoAppend(first, 502);
    eq("pos t18757 grown blocks", grown.totalGroupBlocks(), 504);
    eq("pos t18757 grown inventory", grown.totalInventoryBlocks(), 504);
    eq("pos t18757 autosize unchanged", grown.autoBlockWords(), 129024);
    eq("pos t18757 allocator bytes", grown.totalGroupAllocatorBytes(), 2064384);

    // Unclamped autosize growth beyond one megablock group.
    CompactBlockAccounting.Region big =
        CompactBlockAccounting.autoAppend(CompactBlockAccounting.newRegion(0), 200000);
    eq("pos big group", big.totalGroupBlocks(), 509);
    eq("pos big inventory", big.totalInventoryBlocks(), 505);
    eq("pos big autosize unchanged", big.autoBlockWords(), 512);

    // Unsigned wrap/clamp and zero-block refusal at the Ops surface.
    eq("pos new wrap -1", CompactRegionOps.size(CompactRegionOps.newRegion(-1L)), 4096);
    eq("pos new clamp MIN", CompactRegionOps.size(CompactRegionOps.newRegion(Long.MIN_VALUE)),
        1032192);
  }

  private static void negatives() {
    Object region = CompactRegionOps.newRegion(0);
    refuses("neg freshBoxFor null", NullPointerException.class,
        () -> CompactOwned.freshBoxFor(null, region));
    refuses("neg resume null session", NullPointerException.class,
        () -> new CompactCopyResume(null));
    refuses("neg accounting negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.newRegion(-1));
    refuses("neg mblocks zero", IllegalArgumentException.class,
        () -> CompactBlockAccounting.mblocksForBlocks(0));
    refuses("neg mblocks negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.mblocksForBlocks(-3));
    refuses("neg heap overflow blocks", ArithmeticException.class,
        () -> CompactBlockAccounting.allocatedGroupBlocks(
            CompactBlockAccounting.HEAP_OVERFLOW_BLOCKS));
    refuses("neg autoAppend null region", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoAppend(null, 1));
    refuses("neg autosize negative", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(-512, 0));
    refuses("neg autosize unaligned", IllegalArgumentException.class,
        () -> CompactBlockAccounting.autoNextAlignedBytes(1, 0));
    refuses("neg new zero-block", IllegalStateException.class,
        () -> CompactRegionOps.newRegion(-104));
    refuses("neg resize zero-block", IllegalStateException.class,
        () -> CompactRegionOps.resize(region, -24));
    eq("neg failed resize unchanged", CompactRegionOps.size(region), 4096);
    refuses("neg size null carrier", IllegalStateException.class,
        () -> CompactRegionOps.size(null));

    // Resume delegation: non-positive step bounds refuse, a real session completes.
    CompactGraphStorage storage = new CompactGraphStorage(CompactRegionOps.newRegion(0));
    Con leaf = Con.make(LEAF, new long[] {9}, new Object[0]);
    CompactCopySession session = new CompactCopySession(storage, leaf, false);
    CompactCopyResume resume = new CompactCopyResume(session);
    refuses("neg resume zero steps", IllegalArgumentException.class, () -> resume.resume(0));
    refuses("neg resume negative steps", IllegalArgumentException.class,
        () -> resume.resume(-2));
    CompactCopyResume next = resume;
    while (next != null) {
      next = next.resume(16);
    }
    check("pos session terminal", session.isTerminal() && !session.isFault());
    check("pos session result owned", CompactOwned.isOwned(session.result()));
  }

  public static void main(String[] args) throws Exception {
    regressionStrongOwner();
    positives();
    negatives();
    System.out.println("CompactRegionW306Check: " + checks + " checks passed");
  }
}
