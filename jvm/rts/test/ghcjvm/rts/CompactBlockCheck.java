// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Standalone checks for the eight remaining compact primops ({@link CompactBlockOps}):
 * membership pins ({@code contains}/{@code containsAny} against the retained {@code
 * compactOwner} edge), lazy storage attach plus delegation agreement for {@code add}/
 * {@code addWithSharing} (sharing identity vs duplication, elision, thunk/legacy
 * refusals, over-capacity auto-growth), block-walk pins over REAL region reservations ({@code
 * firstBlock}/{@code nextBlock}: exact 104/24 utilized bytes, order, termination,
 * resize stability, cross-region and unknown-handle refusals, charged-region refusal),
 * exact pinned {@code BLOCK_ROUND_UP} sizing for {@code allocateBlock} (no clamp, no
 * overhead, zero-block faults, heap-overflow OOM, real writable segments, {@code
 * previous} validation), and the always-refusing {@code fixupPointers}.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.CompactBlockCheck}. Prints one ok line per check plus a summary line.
 */
public final class CompactBlockCheck {
  private CompactBlockCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("CompactBlockCheck: " + name);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private static void eq(String name, long actual, long expected) {
    if (actual != expected) {
      throw new AssertionError(name + ": expected " + expected + " got " + actual);
    }
    checks++;
    System.out.println("ok " + name);
  }

  private interface ThrowingAction {
    void run() throws Throwable;
  }

  private static void refuses(String name, Class<? extends Throwable> type,
      ThrowingAction action, String detail) {
    try {
      action.run();
    } catch (Throwable failure) {
      if (!type.isInstance(failure)) {
        throw new AssertionError(
            name + ": expected " + type.getSimpleName() + " got " + failure, failure);
      }
      if (detail != null
          && (failure.getMessage() == null || !failure.getMessage().contains(detail))) {
        throw new AssertionError(name + ": message lacks '" + detail + "': " + failure);
      }
      checks++;
      System.out.println("ok " + name);
      return;
    }
    throw new AssertionError(name + ": expected " + type.getSimpleName());
  }

  private static Fiber fiber() {
    return new Fiber(1000, 1000, false);
  }

  private static Object freshRegion() {
    return CompactRegionOps.newRegion(0);
  }

  /** Scalar leaf: one word payload, zero GC-pointer fields. */
  private static final Info LEAF =
      Info.constructor("Block.Leaf", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  /** Pair: two closure fields. */
  private static final Info PAIR = Info.constructor("Block.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  /** Chain link: one closure field. */
  private static final Info NODE = Info.constructor(
      "Block.Node", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  /** Explicit nullary: empty manifest tags. */
  private static final Info UNIT =
      Info.constructor("Block.Unit", 1, new byte[0], new String[0]);
  /** Legacy descriptor: no manifest semantic tags. */
  private static final Info LEGACY =
      Info.constructor("Legacy.BlockOpaque", 1, new byte[] {Abi.REP_REF});

  private static Con leaf(long v) {
    return Con.make(LEAF, new long[] {v}, new Object[0]);
  }

  private static Con pair(Object left, Object right) {
    return Con.make(PAIR, new long[0], new Object[] {left, right});
  }

  private static Con unit() {
    return Con.make(UNIT, new long[0], new Object[0]);
  }

  private static Con chain(int links, Object tail) {
    Object child = tail;
    for (int i = 0; i < links; i++) {
      child = Con.make(NODE, new long[0], new Object[] {child});
    }
    return (Con) child;
  }

  private static void publishStaticForTest(Con con) {
    con.markGuestStatic();
  }

  /** Thunk code that fails loud if the copy ever enters it. */
  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("CompactBlockCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("CompactBlockCheck: thunk info read");
    }
  }

  private static Thunk thunk(String name) {
    return new Thunk(Info.thunk(new NeverEntered(), 0, name), new long[0], new Object[0]);
  }

  /** Assert a FAULT status with a named diagnostic and cleared r[0]. */
  private static void expectFault(String name, int status, Fiber f, String needle) {
    check(name + " status", status == Abi.FAULT);
    check(name + " names " + needle,
        f.faultMessage() != null && f.faultMessage().contains(needle));
    check(name + " clears r0", f.r[0] == null);
  }

  private static void expectBit(String name, int status, Fiber f, long bit) {
    check(name + " status", status == Abi.RETURN);
    eq(name + " bit", f.w[0], bit);
  }

  private static boolean isNullAddr(Object value) {
    return value instanceof Addr addr
        && addr.profile() == Addr.Profile.PURE
        && addr.token == 0L;
  }

  private static long pureToken(Object value) {
    if (!(value instanceof Addr addr) || addr.profile() != Addr.Profile.PURE) {
      throw new AssertionError("not a pure Addr: " + value);
    }
    return addr.token;
  }

  private static void membership() {
    Object region = freshRegion();
    Con original = pair(leaf(1), leaf(2));
    Con statik = leaf(7);
    publishStaticForTest(statik);

    // Fresh region, no storage: everything answers 0, nothing refuses.
    Fiber f = fiber();
    expectBit("contains fresh pair", CompactBlockOps.contains(f, region, original), f, 0);
    f = fiber();
    expectBit("contains null value", CompactBlockOps.contains(f, region, null), f, 0);
    f = fiber();
    expectBit("contains foreign object", CompactBlockOps.contains(f, region, new Object()), f, 0);
    f = fiber();
    expectBit("contains static scalar", CompactBlockOps.contains(f, region, statik), f, 0);
    f = fiber();
    expectBit("contains-any fresh pair", CompactBlockOps.containsAny(f, original), f, 0);
    f = fiber();
    expectBit("contains-any null", CompactBlockOps.containsAny(f, null), f, 0);
    f = fiber();
    expectBit("contains-any foreign", CompactBlockOps.containsAny(f, "nope"), f, 0);

    // Stale reference registers are cleared by word-only results.
    f = fiber();
    f.r[0] = original;
    f.r[1] = region;
    expectBit("contains clears stale refs", CompactBlockOps.contains(f, region, original), f, 0);
    check("contains r0 cleared", f.r[0] == null);
    check("contains r1 cleared", f.r[1] == null);

    // Bad region carriers fault loudly (containsAny has no carrier to fault on).
    f = fiber();
    expectFault("contains null region", CompactBlockOps.contains(f, null, original), f,
        "non-CompactRegion");
    f = fiber();
    expectFault("contains foreign region",
        CompactBlockOps.contains(f, new Object(), original), f, "non-CompactRegion");
  }

  private static void adds() {
    // Lazy attach: the first add on a storage-less region provisions once and copies.
    Object region = freshRegion();
    check("no storage before first add", CompactGraphStorage.forRegion(region) == null);
    Con original = pair(leaf(1), leaf(2));
    Fiber f = fiber();
    int status = CompactBlockOps.add(f, region, original);
    check("add status", status == Abi.RETURN);
    check("add copies", f.r[0] instanceof Con && f.r[0] != original);
    Con copy = (Con) f.r[0];
    check("add owner edge", CompactGraphOps.regionOf(copy) == region);
    check("add original untouched", CompactGraphOps.regionOf(original) == null);
    CompactGraphStorage storage = CompactGraphStorage.forRegion(region);
    check("add attached storage", storage != null);
    eq("add charged words", storage.usedWords(), 2 + 2 + 3);
    eq("add member count", storage.memberCount(), 3);

    // Membership roundtrip through both queries.
    f = fiber();
    expectBit("contains copy", CompactBlockOps.contains(f, region, copy), f, 1);
    f = fiber();
    expectBit("contains-any copy", CompactBlockOps.containsAny(f, copy), f, 1);
    f = fiber();
    expectBit("contains original", CompactBlockOps.contains(f, region, original), f, 0);
    Object other = freshRegion();
    f = fiber();
    expectBit("contains other region", CompactBlockOps.contains(f, other, copy), f, 0);

    // A second add reuses the attached storage (no second-attach fault).
    f = fiber();
    check("second add status", CompactBlockOps.add(f, region, leaf(9)) == Abi.RETURN);
    check("second add reuses storage", CompactGraphStorage.forRegion(region) == storage);
    eq("second add member count", storage.memberCount(), 4);

    // Attach-once is preserved: an explicit attach after auto-attach refuses.
    refuses("explicit attach after auto-attach", IllegalStateException.class,
        () -> new CompactGraphStorage(region), "already attached");

    // Sharing: one shared leaf copies once with sharing, twice without.
    Object shareRegion = freshRegion();
    Con shared = leaf(11);
    Con dag = pair(shared, shared);
    f = fiber();
    check("sharing add status",
        CompactBlockOps.addWithSharing(f, shareRegion, dag) == Abi.RETURN);
    Con sharedCopy = (Con) f.r[0];
    Object sharedLeft = ((Con.R2) sharedCopy).r0;
    Object sharedRight = ((Con.R2) sharedCopy).r1;
    check("sharing preserves identity", sharedLeft == sharedRight);
    Object plainRegion = freshRegion();
    f = fiber();
    check("plain add status", CompactBlockOps.add(f, plainRegion, dag) == Abi.RETURN);
    Con plainCopy = (Con) f.r[0];
    check("plain add duplicates",
        ((Con.R2) plainCopy).r0 != ((Con.R2) plainCopy).r1);

    // Elided static scalar: the original returns, nothing charges, contains stays 0.
    Object staticRegion = freshRegion();
    Con statik = leaf(13);
    publishStaticForTest(statik);
    f = fiber();
    check("static add status", CompactBlockOps.add(f, staticRegion, statik) == Abi.RETURN);
    check("static elides to original", f.r[0] == statik);
    eq("static charges nothing",
        CompactGraphStorage.forRegion(staticRegion).usedWords(), 0L);
    f = fiber();
    expectBit("contains elided static", CompactBlockOps.contains(f, staticRegion, statik), f, 0);

    // Retained refusals propagate: thunks, legacy descriptors, null roots.
    Object faultRegion = freshRegion();
    f = fiber();
    expectFault("add thunk root", CompactBlockOps.add(f, faultRegion, thunk("t")),
        f, "unevaluated thunk");
    Con legacy = Con.make(LEGACY, new long[0], new Object[] {leaf(1)});
    f = fiber();
    expectFault("add legacy descriptor",
        CompactBlockOps.addWithSharing(f, faultRegion, legacy), f, "legacy");
    f = fiber();
    expectFault("add null root", CompactBlockOps.add(f, faultRegion, null), f,
        "non-constructor");

    // Bad carriers fault before any attach or copy.
    f = fiber();
    expectFault("add null region", CompactBlockOps.add(f, null, original), f,
        "non-CompactRegion");
    f = fiber();
    expectFault("add foreign region",
        CompactBlockOps.add(f, new Object(), original), f, "non-CompactRegion");
    f = fiber();
    expectFault("add-sharing foreign region",
        CompactBlockOps.addWithSharing(f, "compact", original), f, "non-CompactRegion");

    // Over capacity now grows (auto-growth). Parent-RED reproducer, source
    // preserved: chain(300) needs 602 words against 499 usable first-group
    // words (512 minus the 13-word header) and faulted "past region
    // capacity" pre-autogrow; now it appends one 1-block group (mirrors the
    // CompactGraphCheck 421-436 revision: requested behavior, not weakened).
    Object tight = freshRegion();
    Con big = chain(300, unit());
    f = fiber();
    check("add past capacity grows status", CompactBlockOps.add(f, tight, big) == Abi.RETURN);
    check("add past capacity grows member", CompactGraphOps.regionOf(f.r[0]) == tight);
    CompactGraphStorage grown = CompactGraphStorage.forRegion(tight);
    check("add past capacity grows capacity", grown.capacityWords() == 1024);
    check("add past capacity grows words", grown.usedWords() == 300 * 2 + 2);
    check("add past capacity grows members", grown.memberCount() == 301);
    CompactRegionOps.resize(tight, 0);
    f = fiber();
    check("add after resize status", CompactBlockOps.add(f, tight, big) == Abi.RETURN);
    check("add after resize member", CompactGraphOps.regionOf(f.r[0]) == tight);
  }

  private static void readds() {
    // M3: re-adding a member owned by the target region returns it unchanged
    // (same reference, same member count, same used words) through each variant.
    Object region = freshRegion();
    Fiber f = fiber();
    check("readd setup status",
        CompactBlockOps.add(f, region, pair(leaf(1), leaf(2))) == Abi.RETURN);
    Con copy = (Con) f.r[0];
    CompactGraphStorage storage = CompactGraphStorage.forRegion(region);
    long used = storage.usedWords();
    int members = storage.memberCount();
    f = fiber();
    check("readd plain status",
        CompactBlockOps.add(f, region, copy) == Abi.RETURN);
    check("readd plain same reference", f.r[0] == copy);
    eq("readd plain member count", storage.memberCount(), members);
    eq("readd plain used words", storage.usedWords(), used);
    f = fiber();
    check("readd sharing status",
        CompactBlockOps.addWithSharing(f, region, copy) == Abi.RETURN);
    check("readd sharing same reference", f.r[0] == copy);
    eq("readd sharing member count", storage.memberCount(), members);
    eq("readd sharing used words", storage.usedWords(), used);

    // Composite: an already-owned child nested under a fresh constructor. The
    // parent copy re-adds unchanged through each variant.
    Object region2 = freshRegion();
    Fiber g = fiber();
    check("readd nested child status",
        CompactBlockOps.add(g, region2, leaf(5)) == Abi.RETURN);
    Con ownedChild = (Con) g.r[0];
    long usedBefore = CompactGraphStorage.forRegion(region2).usedWords();
    int membersBefore = CompactGraphStorage.forRegion(region2).memberCount();
    Con freshChild = leaf(6);
    g = fiber();
    check("readd nested parent status",
        CompactBlockOps.add(g, region2, pair(ownedChild, freshChild)) == Abi.RETURN);
    Con parentCopy = (Con) g.r[0];
    check("readd nested reuses owned child", ((Con.R2) parentCopy).r0 == ownedChild);
    check("readd nested copies fresh child", ((Con.R2) parentCopy).r1 != freshChild);
    CompactGraphStorage storage2 = CompactGraphStorage.forRegion(region2);
    eq("readd nested used delta", storage2.usedWords() - usedBefore, 5L);
    eq("readd nested members delta", (long) (storage2.memberCount() - membersBefore), 2L);
    long used2 = storage2.usedWords();
    int members2 = storage2.memberCount();
    g = fiber();
    check("readd nested plain status",
        CompactBlockOps.add(g, region2, parentCopy) == Abi.RETURN);
    check("readd nested plain same reference", g.r[0] == parentCopy);
    eq("readd nested plain member count", storage2.memberCount(), members2);
    eq("readd nested plain used words", storage2.usedWords(), used2);
    g = fiber();
    check("readd nested sharing status",
        CompactBlockOps.addWithSharing(g, region2, parentCopy) == Abi.RETURN);
    check("readd nested sharing same reference", g.r[0] == parentCopy);
    eq("readd nested sharing member count", storage2.memberCount(), members2);
    eq("readd nested sharing used words", storage2.usedWords(), used2);

    // Nested owned reuse through the sharing variant: same identity and charge.
    Object region2s = freshRegion();
    g = fiber();
    check("readd nested sharing child status",
        CompactBlockOps.addWithSharing(g, region2s, leaf(5)) == Abi.RETURN);
    Con ownedChildS = (Con) g.r[0];
    long usedBeforeS = CompactGraphStorage.forRegion(region2s).usedWords();
    int membersBeforeS = CompactGraphStorage.forRegion(region2s).memberCount();
    Con freshChildS = leaf(6);
    g = fiber();
    check("readd nested sharing parent status",
        CompactBlockOps.addWithSharing(g, region2s, pair(ownedChildS, freshChildS)) == Abi.RETURN);
    Con parentCopyS = (Con) g.r[0];
    check("readd nested sharing reuses owned child",
        ((Con.R2) parentCopyS).r0 == ownedChildS);
    check("readd nested sharing copies fresh child",
        ((Con.R2) parentCopyS).r1 != freshChildS);
    CompactGraphStorage storage2s = CompactGraphStorage.forRegion(region2s);
    eq("readd nested sharing used delta", storage2s.usedWords() - usedBeforeS, 5L);
    eq("readd nested sharing members delta",
        (long) (storage2s.memberCount() - membersBeforeS), 2L);

    // Cross-region: a member of another region still copies (no false reuse).
    Object region3 = freshRegion();
    g = fiber();
    check("readd cross status",
        CompactBlockOps.add(g, region3, copy) == Abi.RETURN);
    check("readd cross copies",
        g.r[0] != copy && CompactGraphOps.regionOf(g.r[0]) == region3);
  }

  private static void walk() {
    // Three-group region: first 104, rest 24, then (nullAddr#, 0).
    Object region = freshRegion();
    CompactRegionOps.resize(region, 0);
    CompactRegionOps.resize(region, 0);
    Fiber f = fiber();
    check("first status", CompactBlockOps.firstBlock(f, region) == Abi.RETURN);
    Object first = f.r[0];
    check("first handle is pure", first instanceof Addr
        && ((Addr) first).profile() == Addr.Profile.PURE);
    check("first handle nonzero", pureToken(first) != 0L);
    eq("first utilized", f.w[0], 104L);
    f = fiber();
    check("next status", CompactBlockOps.nextBlock(f, region, first) == Abi.RETURN);
    Object second = f.r[0];
    check("second handle distinct", pureToken(second) != pureToken(first));
    eq("second utilized", f.w[0], 24L);
    f = fiber();
    check("third status", CompactBlockOps.nextBlock(f, region, second) == Abi.RETURN);
    Object third = f.r[0];
    eq("third utilized", f.w[0], 24L);
    f = fiber();
    check("past-last status", CompactBlockOps.nextBlock(f, region, third) == Abi.RETURN);
    check("past-last null", isNullAddr(f.r[0]));
    eq("past-last zero", f.w[0], 0L);

    // Handles track live region state, not snapshots: mint, resize, keep walking.
    Object growing = freshRegion();
    f = fiber();
    check("growing first status",
        CompactBlockOps.firstBlock(f, growing) == Abi.RETURN);
    Object gfirst = f.r[0];
    f = fiber();
    check("growing single past-last",
        CompactBlockOps.nextBlock(f, growing, gfirst) == Abi.RETURN && isNullAddr(f.r[0]));
    CompactRegionOps.resize(growing, 0);
    f = fiber();
    check("growing reaches appended group",
        CompactBlockOps.nextBlock(f, growing, gfirst) == Abi.RETURN);
    check("growing appended utilized", f.w[0] == 24L && !isNullAddr(f.r[0]));

    // Bad carriers fault; handles of another region fault.
    f = fiber();
    expectFault("first null region", CompactBlockOps.firstBlock(f, null), f,
        "non-CompactRegion");
    f = fiber();
    expectFault("first foreign region",
        CompactBlockOps.firstBlock(f, new Object()), f, "non-CompactRegion");
    Object foreign = freshRegion();
    Fiber g = fiber();
    check("foreign first status", CompactBlockOps.firstBlock(g, foreign) == Abi.RETURN);
    f = fiber();
    expectFault("next foreign-region handle",
        CompactBlockOps.nextBlock(f, region, g.r[0]), f, "another region");

    // Unknown, null, foreign-profile, and mutated handles fault loudly.
    f = fiber();
    expectFault("next null block", CompactBlockOps.nextBlock(f, region, null), f,
        "not a live compact block handle");
    f = fiber();
    expectFault("next non-Addr block",
        CompactBlockOps.nextBlock(f, region, new Object()), f, "non-Addr");
    f = fiber();
    expectFault("next nullAddr block",
        CompactBlockOps.nextBlock(f, region, Addr.nullAddr()), f, "nullAddr#");
    f = fiber();
    expectFault("next static Addr",
        CompactBlockOps.nextBlock(f, region, Addr.staticBytes(new byte[] {1})), f,
        "static literal");
    f = fiber();
    expectFault("next unknown token",
        CompactBlockOps.nextBlock(f, region, Addr.pure(12345L)), f, "unknown");
    Addr mutated = (Addr) first;
    f = fiber();
    expectFault("next mutated handle",
        CompactBlockOps.nextBlock(f, region, mutated.plus(1L)), f, "unknown");

    // A charged region refuses export; rollback and elision keep it exportable.
    Object charged = freshRegion();
    f = fiber();
    check("charged first before add",
        CompactBlockOps.firstBlock(f, charged) == Abi.RETURN);
    Object before = f.r[0];
    f = fiber();
    check("charged add status",
        CompactBlockOps.add(f, charged, leaf(5)) == Abi.RETURN);
    f = fiber();
    expectFault("charged first refuses", CompactBlockOps.firstBlock(f, charged), f,
        "holding a copied graph");
    f = fiber();
    expectFault("charged next refuses", CompactBlockOps.nextBlock(f, charged, before), f,
        "holding a copied graph");
    Object rolled = freshRegion();
    f = fiber();
    check("rolled-back add faults",
        CompactBlockOps.add(f, rolled, thunk("t")) == Abi.FAULT);
    f = fiber();
    check("rolled-back export works",
        CompactBlockOps.firstBlock(f, rolled) == Abi.RETURN && f.w[0] == 104L);
    Object elided = freshRegion();
    Con statik = leaf(17);
    publishStaticForTest(statik);
    f = fiber();
    check("elided add status", CompactBlockOps.add(f, elided, statik) == Abi.RETURN);
    f = fiber();
    check("elided export works",
        CompactBlockOps.firstBlock(f, elided) == Abi.RETURN && f.w[0] == 104L);
  }

  private static void stability() {
    // H1: repeated first/next queries on an unchanged region return
    // eqAddr#-equal handles (the pinned same-block-address rule).
    Object region = freshRegion();
    CompactRegionOps.resize(region, 0);
    CompactRegionOps.resize(region, 0);
    Fiber f = fiber();
    check("stable first status",
        CompactBlockOps.firstBlock(f, region) == Abi.RETURN);
    Addr first1 = (Addr) f.r[0];
    f = fiber();
    check("stable first repeat status",
        CompactBlockOps.firstBlock(f, region) == Abi.RETURN);
    Addr first2 = (Addr) f.r[0];
    check("stable first eqAddr", first1.eq(first2));
    f = fiber();
    check("stable next status",
        CompactBlockOps.nextBlock(f, region, first1) == Abi.RETURN);
    Addr second1 = (Addr) f.r[0];
    f = fiber();
    check("stable next repeat status",
        CompactBlockOps.nextBlock(f, region, first2) == Abi.RETURN);
    Addr second2 = (Addr) f.r[0];
    check("stable next eqAddr", second1.eq(second2));
    check("stable indices differ", !first1.eq(second1));

    // Registry growth is bounded by reservations: hundreds of repeated
    // queries over a long-lived 3-group region add exactly 3 entries, then
    // repeating the sweep adds none.
    Object region2 = freshRegion();
    CompactRegionOps.resize(region2, 0);
    CompactRegionOps.resize(region2, 0);
    int before = CompactBlockOps.groupRegistrySize();
    Addr seen = null;
    boolean allEq = true;
    for (int i = 0; i < 300; i++) {
      Fiber g = fiber();
      if (CompactBlockOps.firstBlock(g, region2) != Abi.RETURN) {
        throw new AssertionError("stable sweep first failed at " + i);
      }
      allEq &= seen == null || seen.eq((Addr) g.r[0]);
      seen = (Addr) g.r[0];
      Fiber h = fiber();
      if (CompactBlockOps.nextBlock(h, region2, g.r[0]) != Abi.RETURN) {
        throw new AssertionError("stable sweep next failed at " + i);
      }
      Fiber k = fiber();
      if (CompactBlockOps.nextBlock(k, region2, h.r[0]) != Abi.RETURN) {
        throw new AssertionError("stable sweep third failed at " + i);
      }
      Fiber last = fiber();
      if (CompactBlockOps.nextBlock(last, region2, k.r[0]) != Abi.RETURN
          || !isNullAddr(last.r[0])) {
        throw new AssertionError("stable sweep past-last failed at " + i);
      }
    }
    check("stable sweep handles equal", allEq);
    int after = CompactBlockOps.groupRegistrySize();
    eq("stable registry delta", (long) (after - before), 3L);
    for (int i = 0; i < 300; i++) {
      Fiber g = fiber();
      if (CompactBlockOps.firstBlock(g, region2) != Abi.RETURN) {
        throw new AssertionError("stable resweep first failed at " + i);
      }
      Fiber h = fiber();
      if (CompactBlockOps.nextBlock(h, region2, g.r[0]) != Abi.RETURN) {
        throw new AssertionError("stable resweep next failed at " + i);
      }
    }
    eq("stable registry flat", (long) CompactBlockOps.groupRegistrySize(), (long) after);
  }

  private static long importBytes(Object handle) {
    Addr addr = (Addr) handle;
    check("import handle native", addr.profile() == Addr.Profile.NATIVE && addr.token == 0L);
    return ((NativeSegment) addr.owner).byteSize();
  }

  private static void allocate() {
    // Exact BLOCK_ROUND_UP with no overhead and no clamp.
    Fiber f = fiber();
    check("alloc 1 status",
        CompactBlockOps.allocateBlock(f, 1L, Addr.nullAddr()) == Abi.RETURN);
    Object one = f.r[0];
    eq("alloc 1 bytes", importBytes(one), 4096L);
    f = fiber();
    check("alloc 4096 status",
        CompactBlockOps.allocateBlock(f, 4096L, Addr.nullAddr()) == Abi.RETURN);
    eq("alloc 4096 bytes", importBytes(f.r[0]), 4096L);
    f = fiber();
    check("alloc 4097 status",
        CompactBlockOps.allocateBlock(f, 4097L, Addr.nullAddr()) == Abi.RETURN);
    eq("alloc 4097 bytes", importBytes(f.r[0]), 8192L);
    f = fiber();
    check("alloc 1032192 status",
        CompactBlockOps.allocateBlock(f, 1032192L, Addr.nullAddr()) == Abi.RETURN);
    eq("alloc 1032192 bytes", importBytes(f.r[0]), 1032192L);
    f = fiber();
    check("alloc past-252 unclamped status",
        CompactBlockOps.allocateBlock(f, 1032193L, Addr.nullAddr()) == Abi.RETURN);
    eq("alloc past-252 unclamped bytes", importBytes(f.r[0]), 1036288L);

    // Backing is real writable memory, distinct per call.
    Addr first = (Addr) one;
    first.writeInt8Off(32L, (byte) 0x5A);
    first.writeInt8Off(4095L, (byte) 0xA5);
    check("import byte 32", first.readInt8Off(32L) == (byte) 0x5A);
    check("import byte 4095", first.readInt8Off(4095L) == (byte) 0xA5);
    f = fiber();
    check("alloc second status",
        CompactBlockOps.allocateBlock(f, 1L, Addr.nullAddr()) == Abi.RETURN);
    check("import segments distinct", ((Addr) f.r[0]).owner != first.owner);
    check("import bytes isolated", ((Addr) f.r[0]).readInt8Off(32L) == (byte) 0
        && ((Addr) f.r[0]).readInt8Off(4095L) == (byte) 0);

    // Chained previous links; only live import bases (or nullAddr#) admit.
    f = fiber();
    check("alloc chained status",
        CompactBlockOps.allocateBlock(f, 100L, one) == Abi.RETURN);
    eq("alloc chained bytes", importBytes(f.r[0]), 4096L);
    Object region = freshRegion();
    Fiber g = fiber();
    check("alloc region-handle probe",
        CompactBlockOps.firstBlock(g, region) == Abi.RETURN);
    f = fiber();
    expectFault("alloc region-handle previous",
        CompactBlockOps.allocateBlock(f, 100L, g.r[0]), f, "previous");
    f = fiber();
    expectFault("alloc unknown-token previous",
        CompactBlockOps.allocateBlock(f, 100L, Addr.pure(777L)), f, "previous");
    f = fiber();
    expectFault("alloc offset previous",
        CompactBlockOps.allocateBlock(f, 100L, first.plus(8L)), f, "not a block base");
    f = fiber();
    expectFault("alloc non-Addr previous",
        CompactBlockOps.allocateBlock(f, 100L, new Object()), f, "previous");
    f = fiber();
    expectFault("alloc null previous",
        CompactBlockOps.allocateBlock(f, 100L, null), f, "previous");

    // Zero-block sizes fault: signed [-4095, 0], size normalized before previous.
    f = fiber();
    expectFault("alloc size 0", CompactBlockOps.allocateBlock(f, 0L, Addr.nullAddr()), f,
        "zero-block");
    f = fiber();
    expectFault("alloc size -1", CompactBlockOps.allocateBlock(f, -1L, Addr.nullAddr()), f,
        "zero-block");
    f = fiber();
    expectFault("alloc size -4095",
        CompactBlockOps.allocateBlock(f, -4095L, Addr.nullAddr()), f,
        "18446744073709547521");
    f = fiber();
    expectFault("alloc size before previous",
        CompactBlockOps.allocateBlock(f, 0L, new Object()), f, "zero-block");

    // At or past HS_INT32_MAX blocks the pinned heap-overflow bound OOMs.
    refuses("alloc bound blocks OOM", OutOfMemoryError.class,
        () -> CompactBlockOps.allocateBlock(fiber(), 8796093020160L - 4095L, Addr.nullAddr()),
        "HS_INT32_MAX");
    refuses("alloc below-zero-edge OOM", OutOfMemoryError.class,
        () -> CompactBlockOps.allocateBlock(fiber(), -4096L, Addr.nullAddr()),
        "heap overflow");
    refuses("alloc max-long OOM", OutOfMemoryError.class,
        () -> CompactBlockOps.allocateBlock(fiber(), Long.MAX_VALUE, Addr.nullAddr()),
        "heap overflow");
  }

  private static void links() {
    // M4: allocateBlock(previous) writes the new block's link word at byte 16
    // of the previous import block (pinned previous->next).
    Fiber f = fiber();
    check("link first status",
        CompactBlockOps.allocateBlock(f, 64L, Addr.nullAddr()) == Abi.RETURN);
    Addr a = (Addr) f.r[0];
    NativeSegment segA = (NativeSegment) a.owner;
    eq("link initially zero", segA.getLong(16L), 0L);
    eq("link A.self", segA.getLong(0L), segA.baseAddress());
    f = fiber();
    check("link second status",
        CompactBlockOps.allocateBlock(f, 64L, a) == Abi.RETURN);
    Addr b = (Addr) f.r[0];
    NativeSegment segB = (NativeSegment) b.owner;
    eq("link A.next is B", segA.getLong(16L), segB.baseAddress());
    check("link narrow write", segA.getLong(0L) == segA.baseAddress()
        && segA.getByte(8L) == (byte) 0
        && segA.getByte(15L) == (byte) 0 && segA.getByte(24L) == (byte) 0);
    eq("link B fresh zero", segB.getLong(16L), 0L);
    eq("link B.self", segB.getLong(0L), segB.baseAddress());
    // Chaining B under a third block leaves A.next untouched.
    f = fiber();
    check("link third status",
        CompactBlockOps.allocateBlock(f, 64L, b) == Abi.RETURN);
    Addr c = (Addr) f.r[0];
    NativeSegment segC = (NativeSegment) c.owner;
    eq("link B.next is C", segB.getLong(16L), segC.baseAddress());
    eq("link A.next stable", segA.getLong(16L), segB.baseAddress());
    eq("link C.self", segC.getLong(0L), segC.baseAddress());
    eq("link C fresh zero", segC.getLong(16L), 0L);
    eq("link A.self stable", segA.getLong(0L), segA.baseAddress());
  }

  private static void fixup() {
    Fiber f = fiber();
    check("fixup import probe",
        CompactBlockOps.allocateBlock(f, 64L, Addr.nullAddr()) == Abi.RETURN);
    Object base = f.r[0];

    // Even a live import base refuses: import publication is unimplemented.
    f = fiber();
    int status = CompactBlockOps.fixupPointers(f, base, leaf(1));
    check("fixup live-base status", status == Abi.FAULT);
    check("fixup live-base names import",
        f.faultMessage() != null && f.faultMessage().contains("unimplemented"));
    check("fixup clears r0", f.r[0] == null);
    check("fixup clears r1", f.r[1] == null);

    // Non-bases fault more precisely, before the import fault is reached.
    f = fiber();
    expectFault("fixup null first", CompactBlockOps.fixupPointers(f, null, leaf(1)), f,
        "live import-block base");
    f = fiber();
    expectFault("fixup non-Addr first",
        CompactBlockOps.fixupPointers(f, new Object(), leaf(1)), f, "non-Addr");
    Object region = freshRegion();
    Fiber g = fiber();
    check("fixup region-handle probe",
        CompactBlockOps.firstBlock(g, region) == Abi.RETURN);
    f = fiber();
    expectFault("fixup region-handle first",
        CompactBlockOps.fixupPointers(f, g.r[0], leaf(1)), f, "never fix up");
    f = fiber();
    expectFault("fixup import handle in walk",
        CompactBlockOps.nextBlock(f, region, base), f, "not a live compact block handle");
  }

  private static void fibers() {
    Object region = freshRegion();
    refuses("contains null fiber", NullPointerException.class,
        () -> CompactBlockOps.contains(null, region, leaf(1)), "fiber");
    refuses("contains-any null fiber", NullPointerException.class,
        () -> CompactBlockOps.containsAny(null, leaf(1)), "fiber");
    refuses("first null fiber", NullPointerException.class,
        () -> CompactBlockOps.firstBlock(null, region), "fiber");
    refuses("next null fiber", NullPointerException.class,
        () -> CompactBlockOps.nextBlock(null, region, Addr.nullAddr()), "fiber");
    refuses("alloc null fiber", NullPointerException.class,
        () -> CompactBlockOps.allocateBlock(null, 8L, Addr.nullAddr()), "fiber");
    refuses("fixup null fiber", NullPointerException.class,
        () -> CompactBlockOps.fixupPointers(null, Addr.nullAddr(), leaf(1)), "fiber");
    refuses("add null fiber", NullPointerException.class,
        () -> CompactBlockOps.add(null, region, leaf(1)), "fiber");
    refuses("add-sharing null fiber", NullPointerException.class,
        () -> CompactBlockOps.addWithSharing(null, region, leaf(1)), "fiber");
  }

  private static void extents() {
    // Ref-carrying RETURNs leave exactly r[0] populated (checking live-extent rule).
    Object region = freshRegion();
    CompactRegionOps.resize(region, 0);
    Fiber f = fiber();
    f.r[1] = leaf(1);
    f.r[2] = region;
    check("first clears above r0",
        CompactBlockOps.firstBlock(f, region) == Abi.RETURN
            && f.r[0] != null && f.r[1] == null && f.r[2] == null);
    Object first = f.r[0];
    f = fiber();
    f.r[1] = first;
    f.r[3] = region;
    check("next clears above r0",
        CompactBlockOps.nextBlock(f, region, first) == Abi.RETURN
            && f.r[0] != null && f.r[1] == null && f.r[3] == null);
    f = fiber();
    f.r[1] = region;
    check("alloc clears above r0",
        CompactBlockOps.allocateBlock(f, 16L, Addr.nullAddr()) == Abi.RETURN
            && f.r[0] != null && f.r[1] == null);
    f = fiber();
    f.r[1] = leaf(2);
    check("add clears above r0",
        CompactBlockOps.add(f, freshRegion(), leaf(2)) == Abi.RETURN
            && f.r[0] != null && f.r[1] == null);
    f = fiber();
    f.r[1] = leaf(3);
    check("sharing clears above r0",
        CompactBlockOps.addWithSharing(f, freshRegion(), leaf(3)) == Abi.RETURN
            && f.r[0] != null && f.r[1] == null);
  }

  public static void main(String[] args) {
    if (args.length != 0) {
      throw new IllegalArgumentException("no modes: runs membership, adds, readds,"
          + " walk, stability, allocate, links, fixup, extents, then fibers");
    }
    membership();
    adds();
    readds();
    walk();
    stability();
    allocate();
    links();
    fixup();
    extents();
    fibers();
    System.out.println("ok CompactBlockCheck " + checks);
  }
}
