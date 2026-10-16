// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Behavioral pins for compact-region auto-growth ({@code allocateForCompact}).
 *
 * <p>Covers: Chain166 fitting the 499 usable first-group words without
 * growth; Chain167/Chain200 growing a fresh region to 8192 bytes; Chain200
 * length 200 with checksum 20100 and copied-member 1 / original 0 through
 * the unchanged {@link CompactBlockOps} membership query; growth through
 * both {@code add} (no sharing) and {@code addWithSharing}; Wide
 * fragmentation (125 singles to 8192, the 126th to 12288); committed growth
 * persisting across a later fault with logical rollback exact; and explicit
 * resize keeping append + autosize-change semantics on top of grown
 * capacity (growth itself leaves the autosize unchanged).
 *
 * <p>Every numeric expectation is native-derived from the pinned headers
 * (104-byte first group, 24-byte appended groups: cursors 13 and 3 words),
 * never from JVM counters. Chains use 3-word links (one word plus one
 * closure field) over an elided static tail: Chain166 needs 498 words
 * (fits 499), Chain167 needs 501 (grows), Chain200 needs 600 (one growth).
 * Wide nodes are 8 words (seven payload words plus the header).
 *
 * <p>Failing-first shape: this file uses only pre-autogrow APIs, so it
 * compiles and runs against the unmodified parent. There Chain166 and the
 * size preconditions stay GREEN (no-growth pins), while every growth case
 * REDs: Chain167 (direct and add-sharing) via size (4096, never 8192 — the
 * old 512-word model admits 501 words without growing), and
 * Chain200/add-plain/wide/fault/resize via the old past-capacity FAULT.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.CompactAutoGrowCheck}. Prints one deterministic summary line.
 */
public final class CompactAutoGrowCheck {
  private CompactAutoGrowCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("CompactAutoGrowCheck: " + name);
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

  /** Chain of {@code links} links valued 1..links from the root, over {@code tail}. */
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

  /** Walk result: link count, word checksum, and the terminal object. */
  private static final class Walk {
    final int links;
    final long sum;
    final Object tail;

    Walk(int links, long sum, Object tail) {
      this.links = links;
      this.sum = sum;
      this.tail = tail;
    }
  }

  /** Iterative walk of a W1R1 chain; returns links, checksum, and the tail. */
  private static Walk walkSum(Object root) {
    int links = 0;
    long sum = 0;
    Object current = root;
    while (true) {
      current = Thunk.derefLinkHolder(current);
      if (current instanceof Con.W1R1 c) {
        links++;
        sum += c.w0;
        current = c.r0;
        continue;
      }
      return new Walk(links, sum, current);
    }
  }

  /** Thunk code that fails loud if the copy ever enters it. */
  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("CompactAutoGrowCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("CompactAutoGrowCheck: thunk info read");
    }
  }

  private static Thunk thunk(String name) {
    return new Thunk(Info.thunk(new NeverEntered(), 0, name), new long[0], new Object[0]);
  }

  private static void expectFault(String name, int status, Fiber f, String needle) {
    check(name + " status", status == Abi.FAULT);
    check(name + " names " + needle,
        f.faultMessage() != null && f.faultMessage().contains(needle));
    check(name + " roots nothing", f.r[0] == null);
  }

  private static void expectBit(String name, int status, Fiber f, long bit) {
    check(name + " status", status == Abi.RETURN);
    check(name + " bit", f.w[0] == bit);
  }

  /** Size preconditions the growth boundaries assume (same rule both trees). */
  private static void sizesAgree() {
    check("sizewords link three words", HeapClosureOps.constructorSizeWords(LINK) == 3);
    check("sizewords wide eight words", HeapClosureOps.constructorSizeWords(WIDE) == 8);
    check("sizewords leaf two words", HeapClosureOps.constructorSizeWords(LEAF) == 2);
  }

  /** Chain166 needs 498 words: fits the 499 usable words without growth. */
  private static void chain166FitsWithoutGrowth() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con tail = leaf(0);
    publishStaticForTest(tail);
    Con root = valueChain(166, tail);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    check("chain166 status", status == Abi.RETURN);
    check("chain166 no growth", CompactRegionOps.size(region) == 4096);
    check("chain166 words", storage.usedWords() == 166 * 3);
    check("chain166 members", storage.memberCount() == 166);
    Walk walk = walkSum(f.r[0]);
    check("chain166 length", walk.links == 166);
    check("chain166 checksum", walk.sum == 166 * 167 / 2);
    check("chain166 tail elided", walk.tail == tail);
  }

  /** Chain167 needs 501 words: one 1-block growth to 8192 bytes. */
  private static void chain167GrowsTo8192() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con tail = leaf(0);
    publishStaticForTest(tail);
    Con root = valueChain(167, tail);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    check("chain167 status", status == Abi.RETURN);
    check("chain167 size", CompactRegionOps.size(region) == 8192);
    check("chain167 capacity", storage.capacityWords() == 1024);
    check("chain167 words", storage.usedWords() == 167 * 3);
    check("chain167 members", storage.memberCount() == 167);
    Walk walk = walkSum(f.r[0]);
    check("chain167 length", walk.links == 167);
    check("chain167 checksum", walk.sum == 167 * 168 / 2);
    check("chain167 tail elided", walk.tail == tail);
  }

  /** Chain200: length 200, checksum 20100, copied member 1, original 0. */
  private static void chain200Full() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con tail = leaf(0);
    publishStaticForTest(tail);
    Con root = valueChain(200, tail);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    check("chain200 status", status == Abi.RETURN);
    check("chain200 size", CompactRegionOps.size(region) == 8192);
    check("chain200 words", storage.usedWords() == 200 * 3);
    check("chain200 members", storage.memberCount() == 200);
    Walk walk = walkSum(f.r[0]);
    check("chain200 length", walk.links == 200);
    check("chain200 checksum", walk.sum == 20100);
    check("chain200 tail elided", walk.tail == tail);
    Fiber g = fiber();
    expectBit("chain200 copied member", CompactBlockOps.contains(g, region, f.r[0]), g, 1);
    Fiber h = fiber();
    expectBit("chain200 original unowned", CompactBlockOps.contains(h, region, root), h, 0);
  }

  /** Growth through both {@code add} (no sharing) and {@code addWithSharing}. */
  private static void addAndSharingGrow() {
    Object plain = freshRegion();
    Con tail = leaf(0);
    publishStaticForTest(tail);
    Con root = valueChain(200, tail);
    Fiber f = fiber();
    int plainStatus = CompactBlockOps.add(f, plain, root);
    check("add status", plainStatus == Abi.RETURN);
    check("add size", CompactRegionOps.size(plain) == 8192);
    Walk walk = walkSum(f.r[0]);
    check("add length", walk.links == 200);
    check("add checksum", walk.sum == 20100);
    CompactGraphStorage plainStorage = CompactGraphStorage.forRegion(plain);
    check("add storage attached", plainStorage != null);
    check("add words", plainStorage.usedWords() == 200 * 3);
    Object shared = freshRegion();
    Fiber g = fiber();
    int sharedStatus = CompactBlockOps.addWithSharing(g, shared, valueChain(167, tail));
    check("add-sharing status", sharedStatus == Abi.RETURN);
    check("add-sharing size", CompactRegionOps.size(shared) == 8192);
    Walk sharedWalk = walkSum(g.r[0]);
    check("add-sharing length", sharedWalk.links == 167);
    check("add-sharing checksum", sharedWalk.sum == 167 * 168 / 2);
  }

  /** 125 wide singles (8 words each) to 8192, the 126th to 12288. */
  private static void wideFragmentationSizes() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    for (int i = 0; i < 125; i++) {
      Fiber f = fiber();
      int status = CompactGraphOps.copyInto(
          f, region, wide(i * 8L), CompactGraphOps.FLAG_SHARING);
      check("wide125 status " + i, status == Abi.RETURN);
    }
    check("wide125 size", CompactRegionOps.size(region) == 8192);
    check("wide125 capacity", storage.capacityWords() == 1024);
    check("wide125 words", storage.usedWords() == 125 * 8);
    check("wide125 members", storage.memberCount() == 125);
    Fiber g = fiber();
    int grown = CompactGraphOps.copyInto(g, region, wide(1000), CompactGraphOps.FLAG_SHARING);
    check("wide126 status", grown == Abi.RETURN);
    check("wide126 size", CompactRegionOps.size(region) == 12288);
    check("wide126 capacity", storage.capacityWords() == 1536);
    check("wide126 words", storage.usedWords() == 126 * 8);
    check("wide126 members", storage.memberCount() == 126);
  }

  /**
   * Committed growth persists across a later fault while logical words and
   * members roll back exactly and the region stays usable.
   */
  private static void growthPersistsAfterFault() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con tail = leaf(0);
    publishStaticForTest(tail);
    Fiber f = fiber();
    int grown = CompactGraphOps.copyInto(
        f, region, valueChain(200, tail), CompactGraphOps.FLAG_SHARING);
    check("persist grown status", grown == Abi.RETURN);
    check("persist grown size", CompactRegionOps.size(region) == 8192);
    Con doomed = pair(leaf(1), thunk("Check.AutoGrowDoomed"));
    Fiber h = fiber();
    int doomedStatus =
        CompactGraphOps.copyInto(h, region, doomed, CompactGraphOps.FLAG_SHARING);
    expectFault("persist fault", doomedStatus, h, "thunk");
    check("persist size kept", CompactRegionOps.size(region) == 8192);
    check("persist capacity kept", storage.capacityWords() == 1024);
    check("persist words rolled back", storage.usedWords() == 200 * 3);
    check("persist members rolled back", storage.memberCount() == 200);
    Fiber g = fiber();
    int again = CompactGraphOps.copyInto(g, region, leaf(9), CompactGraphOps.FLAG_SHARING);
    check("persist region usable", again == Abi.RETURN);
    check("persist no further growth", CompactRegionOps.size(region) == 8192);
  }

  /**
   * Explicit resize keeps append + autosize-change semantics on top of grown
   * capacity; growth itself leaves the autosize unchanged.
   */
  private static void explicitResizeAfterGrowth() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con tail = leaf(0);
    publishStaticForTest(tail);
    Fiber f = fiber();
    int grown = CompactGraphOps.copyInto(
        f, region, valueChain(200, tail), CompactGraphOps.FLAG_SHARING);
    check("resize grown status", grown == Abi.RETURN);
    check("resize grown size", CompactRegionOps.size(region) == 8192);
    check("resize growth keeps autosize",
        ((CompactRegion) region).accounting().autoBlockWords() == 512);
    CompactRegionOps.resize(region, 4096);
    check("resize size", CompactRegionOps.size(region) == 16384);
    check("resize capacity", storage.capacityWords() == 2048);
    check("resize agreement", storage.capacityWords() == CompactRegionOps.size(region) / 8);
    check("resize replaces autosize",
        ((CompactRegion) region).accounting().autoBlockWords() == 1024);
    Fiber g = fiber();
    int again = CompactGraphOps.copyInto(g, region, leaf(3), CompactGraphOps.FLAG_SHARING);
    check("resize copy status", again == Abi.RETURN);
    check("resize no spurious growth", CompactRegionOps.size(region) == 16384);
  }

  public static void main(String[] args) {
    sizesAgree();
    chain166FitsWithoutGrowth();
    chain167GrowsTo8192();
    chain200Full();
    addAndSharingGrow();
    wideFragmentationSizes();
    growthPersistsAfterFault();
    explicitResizeAfterGrowth();
    System.out.println("CompactAutoGrowCheck: " + checks + " checks passed");
  }
}
