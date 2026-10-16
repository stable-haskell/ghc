// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Method;

/**
 * Placement-structure pins for compact-region auto-growth: per-group
 * allocator words, free-word cursors, and the nursery index.
 *
 * <p>Covers: fresh cursors (one 512-word group at offset 13, nursery 0);
 * the Chain166 boundary (offset 511, no growth); Wide fragmentation (62+3
 * / 63+5: offsets 509 and 507, nursery 1); the 126th wide node (third group
 * at offset 11, nursery 2); cursor consumption persisting across a fault
 * while logical words roll back (offsets 511 and 110: the physical holes);
 * and explicit resize leaving the nursery unchanged (third group fresh at
 * offset 3).
 *
 * <p>Every numeric expectation is native-derived from the pinned headers
 * (13-word first cursor from 104 bytes, 3-word appended cursor from 24
 * bytes) plus node sizes: 3-word links, 8-word wide nodes. None is read
 * from a JVM counter and echoed back.
 *
 * <p>Failing-first shape: the placement seams ({@code groupCount}, {@code
 * groupAllocatorWords}, {@code groupFreeOffset}, {@code nurseryIndex}) are
 * new with auto-growth, so this file reaches them by reflection and every
 * case asserts copy behavior first. Against the unmodified parent the file
 * still compiles and runs, and REDs honestly: behavioral cases RED at the
 * first old past-capacity FAULT (or, where the copy fits on both trees, at
 * the first absent-seam read, which fails naming the missing seam).
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.CompactAutoGrowStructureCheck}. Prints one deterministic
 * summary line.
 */
public final class CompactAutoGrowStructureCheck {
  private CompactAutoGrowStructureCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("CompactAutoGrowStructureCheck: " + name);
    }
    checks++;
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  /** A fresh real region carrier, held opaquely as {@link Object}. */
  private static Object freshRegion() {
    return CompactRegionOps.newRegion(0);
  }

  private static CompactGraphStorage attached(Object region) {
    return new CompactGraphStorage(region);
  }

  /**
   * Read a no-arg int placement seam. A missing seam fails naming it: on
   * the pre-autogrow parent the cursor model does not exist.
   */
  private static int seamInt(CompactGraphStorage storage, String name) {
    try {
      Method seam = CompactGraphStorage.class.getDeclaredMethod(name);
      return (Integer) seam.invoke(storage);
    } catch (NoSuchMethodException missing) {
      throw new AssertionError(
          "CompactAutoGrowStructureCheck: placement seam " + name + " absent (pre-autogrow tree?)");
    } catch (ReflectiveOperationException failed) {
      throw new AssertionError(
          "CompactAutoGrowStructureCheck: placement seam " + name + " failed: " + failed);
    }
  }

  /**
   * Read a one-arg long placement seam. A missing seam fails naming it:
   * on the pre-autogrow parent the cursor model does not exist.
   */
  private static long seamLong(CompactGraphStorage storage, String name, int index) {
    try {
      Method seam = CompactGraphStorage.class.getDeclaredMethod(name, int.class);
      return (Long) seam.invoke(storage, index);
    } catch (NoSuchMethodException missing) {
      throw new AssertionError(
          "CompactAutoGrowStructureCheck: placement seam " + name + " absent (pre-autogrow tree?)");
    } catch (ReflectiveOperationException failed) {
      throw new AssertionError(
          "CompactAutoGrowStructureCheck: placement seam " + name + " failed: " + failed);
    }
  }

  /** Chain link: one word field plus one closure field (3 words). */
  private static final Info LINK = Info.constructor("Check.AutoGrowLink", 1,
      new byte[] {Abi.REP_INT, Abi.REP_REF}, new String[] {"int", "lifted"});
  /** Scalar leaf: one word payload, zero GC-pointer fields (2 words). */
  private static final Info LEAF =
      Info.constructor("Check.AutoGrowLeaf", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  /** Wide node: seven word fields, no references (8 words). */
  private static final Info WIDE = Info.constructor("Check.AutoGrowWide", 1,
      new byte[] {Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_INT, Abi.REP_INT,
          Abi.REP_INT},
      new String[] {"int", "int", "int", "int", "int", "int", "int"});
  /** Pair: two closure fields (3 words). */
  private static final Info PAIR = Info.constructor("Check.AutoGrowPair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});

  private static Con leaf(long v) {
    return Con.make(LEAF, new long[] {v}, new Object[0]);
  }

  private static Con pair(Object left, Object right) {
    return Con.make(PAIR, new long[0], new Object[] {left, right});
  }

  private static Con wide(long base) {
    return Con.make(WIDE,
        new long[] {base, base + 1, base + 2, base + 3, base + 4, base + 5, base + 6},
        new Object[0]);
  }

  /** Chain of {@code links} links over {@code tail}. */
  private static Con valueChain(int links, Object tail) {
    Object child = tail;
    for (int i = links; i >= 1; i--) {
      child = Con.make(LINK, new long[] {i}, new Object[] {child});
    }
    return (Con) child;
  }

  /**
   * Mark a test constructor as linker-static by setting the real published
   * bit directly (the publication-time write the linker performs).
   */
  private static void publishStaticForTest(Con con) {
    con.guestStatic = true;
  }

  /** Thunk code that fails loud if the copy ever enters it. */
  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("CompactAutoGrowStructureCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("CompactAutoGrowStructureCheck: thunk info read");
    }
  }

  private static Thunk thunk(String name) {
    return new Thunk(Info.thunk(new NeverEntered(), 0, name), new long[0], new Object[0]);
  }

  /** Fresh attach: one 512-word group at offset 13, nursery 0. */
  private static void freshCursors() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    check("fresh groups", seamInt(storage, "groupCount") == 1);
    check("fresh allocator words", seamLong(storage, "groupAllocatorWords", 0) == 512);
    check("fresh free offset", seamLong(storage, "groupFreeOffset", 0) == 13);
    check("fresh nursery", seamInt(storage, "nurseryIndex") == 0);
  }

  /** Chain166: offset 13 + 166 * 3 = 511, one word left, no growth. */
  private static void chain166Boundary() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con tail = leaf(0);
    publishStaticForTest(tail);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(
        f, region, valueChain(166, tail), CompactGraphOps.FLAG_SHARING);
    check("chain166 status", status == Abi.RETURN);
    check("chain166 size", CompactRegionOps.size(region) == 4096);
    check("chain166 groups", seamInt(storage, "groupCount") == 1);
    check("chain166 free offset", seamLong(storage, "groupFreeOffset", 0) == 511);
    check("chain166 nursery", seamInt(storage, "nurseryIndex") == 0);
  }

  /**
   * Wide fragmentation: 62 nodes + 3 words in group 0 (offset 13 + 62 * 8
   * = 509), 63 nodes + 5 words in group 1 (offset 3 + 63 * 8 = 507).
   */
  private static void wide62plus3_63plus5() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    for (int i = 0; i < 125; i++) {
      Fiber f = fiber();
      int status = CompactGraphOps.copyInto(
          f, region, wide(i * 8L), CompactGraphOps.FLAG_SHARING);
      check("wide125 status " + i, status == Abi.RETURN);
    }
    check("wide125 size", CompactRegionOps.size(region) == 8192);
    check("wide125 groups", seamInt(storage, "groupCount") == 2);
    check("wide125 allocator words 0", seamLong(storage, "groupAllocatorWords", 0) == 512);
    check("wide125 allocator words 1", seamLong(storage, "groupAllocatorWords", 1) == 512);
    check("wide125 free offset 0", seamLong(storage, "groupFreeOffset", 0) == 509);
    check("wide125 free offset 1", seamLong(storage, "groupFreeOffset", 1) == 507);
    check("wide125 nursery", seamInt(storage, "nurseryIndex") == 1);
  }

  /** The 126th wide node appends group 2 (offset 3 + 8 = 11), nursery 2. */
  private static void after126th() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    for (int i = 0; i < 126; i++) {
      Fiber f = fiber();
      int status = CompactGraphOps.copyInto(
          f, region, wide(i * 8L), CompactGraphOps.FLAG_SHARING);
      check("wide126 status " + i, status == Abi.RETURN);
    }
    check("wide126 size", CompactRegionOps.size(region) == 12288);
    check("wide126 groups", seamInt(storage, "groupCount") == 3);
    check("wide126 free offset 0", seamLong(storage, "groupFreeOffset", 0) == 509);
    check("wide126 free offset 1", seamLong(storage, "groupFreeOffset", 1) == 507);
    check("wide126 free offset 2", seamLong(storage, "groupFreeOffset", 2) == 11);
    check("wide126 nursery", seamInt(storage, "nurseryIndex") == 2);
  }

  /**
   * Chain200 then a faulting pair: cursors stay at 511 and 110 (the 5
   * placed-but-rolled-back words are physical holes) while logical words
   * and members roll back exactly and growth persists.
   */
  private static void holesAfterFault() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con tail = leaf(0);
    publishStaticForTest(tail);
    Fiber f = fiber();
    int grown = CompactGraphOps.copyInto(
        f, region, valueChain(200, tail), CompactGraphOps.FLAG_SHARING);
    check("holes grown status", grown == Abi.RETURN);
    check("holes grown size", CompactRegionOps.size(region) == 8192);
    Con doomed = pair(leaf(1), thunk("Check.AutoGrowDoomed"));
    Fiber h = fiber();
    int doomedStatus =
        CompactGraphOps.copyInto(h, region, doomed, CompactGraphOps.FLAG_SHARING);
    check("holes fault status", doomedStatus == Abi.FAULT);
    check("holes fault names thunk",
        h.faultMessage() != null && h.faultMessage().contains("thunk"));
    check("holes size kept", CompactRegionOps.size(region) == 8192);
    check("holes groups", seamInt(storage, "groupCount") == 2);
    check("holes free offset 0", seamLong(storage, "groupFreeOffset", 0) == 511);
    check("holes free offset 1", seamLong(storage, "groupFreeOffset", 1) == 110);
    check("holes words rolled back", storage.usedWords() == 200 * 3);
    check("holes members rolled back", storage.memberCount() == 200);
  }

  /** Explicit resize appends a fresh group 2 at offset 3; nursery stays 1. */
  private static void nurseryUnchangedByResize() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con tail = leaf(0);
    publishStaticForTest(tail);
    Fiber f = fiber();
    int grown = CompactGraphOps.copyInto(
        f, region, valueChain(200, tail), CompactGraphOps.FLAG_SHARING);
    check("nursery grown status", grown == Abi.RETURN);
    check("nursery grown nursery", seamInt(storage, "nurseryIndex") == 1);
    CompactRegionOps.resize(region, 0);
    check("nursery groups", seamInt(storage, "groupCount") == 3);
    check("nursery unchanged", seamInt(storage, "nurseryIndex") == 1);
    check("nursery fresh allocator words", seamLong(storage, "groupAllocatorWords", 2) == 512);
    check("nursery fresh free offset", seamLong(storage, "groupFreeOffset", 2) == 3);
    check("nursery size", CompactRegionOps.size(region) == 12288);
  }

  public static void main(String[] args) {
    freshCursors();
    chain166Boundary();
    wide62plus3_63plus5();
    after126th();
    holesAfterFault();
    nurseryUnchangedByResize();
    System.out.println("CompactAutoGrowStructureCheck: " + checks + " checks passed");
  }
}
