// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayDeque;
import java.util.IdentityHashMap;

/**
 * Focused pins for the compact-region graph copy ({@link CompactGraphOps}):
 * sharing identity vs no-sharing duplication, self and mutual cycles with
 * sharing, bounded no-sharing cycle divergence, static scalar elision vs
 * pointer-bearing static copies, nullary copies, membership, resize growth
 * plus copy-past-capacity refusal, a 10k-deep chain without {@link
 * StackOverflowError}, thunk/legacy/unknown-lane refusals, holder hygiene
 * (no unpublished holder escapes), and attach/flag validation.
 *
 * <p>Real-seam conformance legs additionally pin: the linker-published
 * {@link Con#isGuestStatic()} mark as the sole elision provenance (hand-built
 * values read false and copy); the copy-written {@link Con#compactOwner()}
 * roundtrip (copies point at the carrier, originals untouched, rollback
 * precision); real {@code compactResize#} notification reaching storage
 * (exact capacity agreement plus listener snapshot semantics); and {@link
 * HeapClosureOps#constructorSizeWords} agreement on narrow/mixed shapes.
 *
 * <p>Constructor cycles are holder-mediated (a published {@link
 * Thunk#linkHolder} in the reference field), the only cycle shape
 * expressible with final {@link Con} fields — the same shape linker-built
 * static cycles take. No Java thread allocation surrogate, no global
 * registries: every assertion reads the copies, the storage, or the fiber.
 *
 * <p>Regions are real carriers observed opaquely: tests hold them as {@link
 * Object} and grow them only through {@link CompactRegionOps#resize}.
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.CompactGraphCheck}. Prints one deterministic summary line.
 */
public final class CompactGraphCheck {
  private CompactGraphCheck() {}

  private static int checks;

  private static void check(String name, boolean ok) {
    if (!ok) {
      throw new AssertionError("CompactGraphCheck: " + name);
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

  /** Scalar leaf: one word payload, zero GC-pointer fields. */
  private static final Info LEAF =
      Info.constructor("Check.Leaf", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  /** Pair: two closure fields. */
  private static final Info PAIR = Info.constructor("Check.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  /** Chain link: one closure field. */
  private static final Info NODE = Info.constructor(
      "Check.Node", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  /** Explicit nullary: empty manifest tags. */
  private static final Info UNIT =
      Info.constructor("Check.Unit", 1, new byte[0], new String[0]);
  /** Legacy descriptor: no manifest semantic tags. */
  private static final Info LEGACY = Info.constructor("Legacy.Opaque", 1, new byte[] {Abi.REP_REF});
  /** Unknown word lane 99 with a non-closure tag. */
  private static final Info UNKNOWN_LANE = Info.constructor(
      "Check.Weird", 1, new byte[] {(byte) 99}, new String[] {"word8"});
  /** Payload reference slot: carried as-is, never traversed. */
  private static final Info PAYLOAD_BOX = Info.constructor(
      "Check.PayloadBox", 1, new byte[] {Abi.REP_REF}, new String[] {"addr"});
  /** Four narrow payload lanes: packed into one machine word. */
  private static final Info FOUR_INT8 = Info.constructor("Check.FourInt8", 1,
      new byte[] {Abi.REP_INT8, Abi.REP_INT8, Abi.REP_INT8, Abi.REP_INT8},
      new String[] {"int8", "int8", "int8", "int8"});
  /** Mixed narrow/closure shape: one closure plus one narrow lane. */
  private static final Info MIXED_NARROW = Info.constructor("Check.MixedNarrow", 1,
      new byte[] {Abi.REP_REF, Abi.REP_INT8}, new String[] {"lifted", "int8"});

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

  /**
   * Mark a test constructor as linker-static with the real published mark.
   * The linker marks {@link Con#isGuestStatic()} once before publication
   * (see the static builders in {@code Linker}); tests simulate exactly
   * that publication-time write.
   */
  private static void publishStaticForTest(Con con) {
    con.markGuestStatic();
  }

  /** Iterative deref-walk of an R1 chain ending in a C0; returns the links. */
  private static int walkChain(Object root) {
    int links = 0;
    Object current = root;
    while (true) {
      current = Thunk.derefLinkHolder(current);
      if (current instanceof Con.R1 c) {
        links++;
        current = c.r0;
        continue;
      }
      if (current instanceof Con.C0) {
        return links;
      }
      throw new AssertionError(
          "walk hit " + (current == null ? "null" : current.getClass().getName()));
    }
  }

  /** Every reference slot of a copy, payload or closure alike. */
  private static Object[] conRefs(Con con) {
    if (con instanceof Con.C0 || con instanceof Con.W1 || con instanceof Con.W2) {
      return new Object[0];
    }
    if (con instanceof Con.R1 c) {
      return new Object[] {c.r0};
    }
    if (con instanceof Con.R2 c) {
      return new Object[] {c.r0, c.r1};
    }
    if (con instanceof Con.W1R1 c) {
      return new Object[] {c.r0};
    }
    if (con instanceof Con.R3 c) {
      return new Object[] {c.r0, c.r1, c.r2};
    }
    if (con instanceof Con.R4 c) {
      return new Object[] {c.r0, c.r1, c.r2, c.r3};
    }
    if (con instanceof Con.W1R2 c) {
      return new Object[] {c.r0, c.r1};
    }
    if (con instanceof Con.W2R1 c) {
      return new Object[] {c.r0};
    }
    if (con instanceof Con.W2R2 c) {
      return new Object[] {c.r0, c.r1};
    }
    if (con instanceof Con.W2R3 c) {
      return new Object[] {c.r0, c.r1, c.r2};
    }
    if (con instanceof Con.ConN c) {
      int refs = 0;
      for (int i = 0; i < c.info.fieldCount(); i++) {
        if (!Abi.isWord(c.info.fieldRep(i))) {
          refs++;
        }
      }
      Object[] out = new Object[refs];
      for (int i = 0; i < refs; i++) {
        out[i] = c.r(i);
      }
      return out;
    }
    throw new AssertionError("unknown shape " + con.getClass().getName());
  }

  /**
   * Holder-hygiene sweep over reachable copies: every link holder found
   * must be published and resolvable. Returns the holder count.
   */
  private static int sweepHolders(Object root) {
    IdentityHashMap<Object, Boolean> seen = new IdentityHashMap<>();
    ArrayDeque<Object> work = new ArrayDeque<>();
    work.push(root);
    int holders = 0;
    while (!work.isEmpty()) {
      Object current = work.pop();
      if (current == null || seen.containsKey(current)) {
        continue;
      }
      seen.put(current, Boolean.TRUE);
      if (Thunk.isLinkHolder(current)) {
        holders++;
        Thunk holder = (Thunk) current;
        check("holder published", holder.stateAcquire() == Thunk.INDIRECTION);
        check("holder resolvable", holder.payload() != null);
        work.push(holder.payload());
        continue;
      }
      if (current instanceof Con con) {
        for (Object ref : conRefs(con)) {
          work.push(ref);
        }
      }
    }
    return holders;
  }

  /** Thunk code that fails loud if the copy ever enters it. */
  private static final class NeverEntered extends Code {
    @Override
    public int run(int label, Fiber f) {
      throw new AssertionError("CompactGraphCheck: thunk entered");
    }

    @Override
    public Info info(int label) {
      throw new AssertionError("CompactGraphCheck: thunk info read");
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

  private static void sharingIdentity() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con shared = leaf(11);
    Con root = pair(pair(shared, leaf(1)), pair(shared, leaf(2)));
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    check("sharing status", status == Abi.RETURN);
    check("sharing root fresh", f.r[0] != root);
    Con.R2 top = (Con.R2) f.r[0];
    check("sharing canonical info", top.info == PAIR);
    Con.R2 left = (Con.R2) Thunk.derefLinkHolder(top.r0);
    Con.R2 right = (Con.R2) Thunk.derefLinkHolder(top.r1);
    check("sharing one copy", left.r0 == right.r0);
    check("sharing copy fresh", left.r0 != shared);
    check("sharing root member", CompactGraphOps.regionOf(f.r[0]) == region);
    check("sharing leaf member", CompactGraphOps.regionOf(left.r0) == region);
    check("sharing original unowned", CompactGraphOps.regionOf(shared) == null);
    check("sharing acyclic holders", sweepHolders(f.r[0]) == 0);
    check("sharing words charged", storage.usedWords() == 3 + 3 + 3 + 2 + 2 + 2);
    check("sharing members", storage.memberCount() == 6);
  }

  private static void noSharingDuplication() {
    Object region = freshRegion();
    attached(region);
    Con shared = leaf(11);
    Con root = pair(pair(shared, leaf(1)), pair(shared, leaf(2)));
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, root, 0);
    check("duplication status", status == Abi.RETURN);
    Con.R2 top = (Con.R2) f.r[0];
    Con.R2 left = (Con.R2) Thunk.derefLinkHolder(top.r0);
    Con.R2 right = (Con.R2) Thunk.derefLinkHolder(top.r1);
    check("duplication distinct", left.r0 != right.r0);
    check("duplication fresh a", left.r0 != shared);
    check("duplication fresh b", right.r0 != shared);
    check("duplication both owned", CompactGraphOps.regionOf(left.r0) == region
        && CompactGraphOps.regionOf(right.r0) == region);
    check("duplication acyclic holders", sweepHolders(f.r[0]) == 0);
  }

  private static void selfCycle() {
    Object region = freshRegion();
    attached(region);
    Thunk back = Thunk.linkHolder();
    Con self = Con.make(NODE, new long[0], new Object[] {back});
    back.publish(self);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, self, CompactGraphOps.FLAG_SHARING);
    check("self-cycle status", status == Abi.RETURN);
    check("self-cycle fresh", f.r[0] != self);
    Con.R1 copy = (Con.R1) f.r[0];
    check("self-cycle resolves", Thunk.derefLinkHolder(copy.r0) == copy);
    check("self-cycle backedge holder", Thunk.isLinkHolder(copy.r0));
    check("self-cycle holder published",
        ((Thunk) copy.r0).stateAcquire() == Thunk.INDIRECTION);
    check("self-cycle member", CompactGraphOps.regionOf(copy) == region);
    check("self-cycle one holder", sweepHolders(copy) == 1);
  }

  private static void mutualCycle() {
    Object region = freshRegion();
    attached(region);
    Thunk toB = Thunk.linkHolder();
    Thunk toA = Thunk.linkHolder();
    Con a = Con.make(NODE, new long[0], new Object[] {toB});
    Con b = Con.make(NODE, new long[0], new Object[] {toA});
    toB.publish(b);
    toA.publish(a);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, a, CompactGraphOps.FLAG_SHARING);
    check("mutual status", status == Abi.RETURN);
    Con.R1 copyA = (Con.R1) f.r[0];
    Object edgeA = Thunk.derefLinkHolder(copyA.r0);
    check("mutual edge fresh", edgeA != a && edgeA != b);
    Con.R1 copyB = (Con.R1) edgeA;
    check("mutual round trip", Thunk.derefLinkHolder(copyB.r0) == copyA);
    check("mutual both owned", CompactGraphOps.regionOf(copyA) == region
        && CompactGraphOps.regionOf(copyB) == region);
    check("mutual originals unowned",
        CompactGraphOps.regionOf(a) == null && CompactGraphOps.regionOf(b) == null);
    int holders = sweepHolders(copyA);
    check("mutual holders staged", holders >= 1);
  }

  private static void noSharingCycleDivergesBounded() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Thunk toB = Thunk.linkHolder();
    Thunk toA = Thunk.linkHolder();
    Con a = Con.make(NODE, new long[0], new Object[] {toB});
    Con b = Con.make(NODE, new long[0], new Object[] {toA});
    toB.publish(b);
    toA.publish(a);
    Fiber f = fiber();
    f.r[0] = a;
    int status = CompactGraphOps.copyInto(f, region, a, 0);
    expectFault("diverge", status, f, "cycle");
    check("diverge no <<loop>> value",
        f.faultMessage() != null && !f.faultMessage().contains("<<loop>>"));
    check("diverge words rolled back", storage.usedWords() == 0);
    check("diverge members rolled back", storage.memberCount() == 0);
  }

  private static void staticElision() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con scalar = leaf(7);
    publishStaticForTest(scalar);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, scalar, CompactGraphOps.FLAG_SHARING);
    check("elision status", status == Abi.RETURN);
    check("elision same object", f.r[0] == scalar);
    check("elision unowned", CompactGraphOps.regionOf(scalar) == null);
    check("elision no charge", storage.usedWords() == 0);
    check("elision no members", storage.memberCount() == 0);
    Con nil = unit();
    publishStaticForTest(nil);
    Fiber g = fiber();
    int nilStatus = CompactGraphOps.copyInto(g, region, nil, CompactGraphOps.FLAG_SHARING);
    check("elision nullary status", nilStatus == Abi.RETURN);
    check("elision nullary same object", g.r[0] == nil);
  }

  private static void pointerBearingStaticCopies() {
    Object region = freshRegion();
    attached(region);
    Con left = leaf(1);
    Con right = leaf(2);
    Con statik = pair(left, right);
    publishStaticForTest(statik);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, statik, CompactGraphOps.FLAG_SHARING);
    check("static-copy status", status == Abi.RETURN);
    check("static-copy fresh", f.r[0] != statik);
    check("static-copy canonical info", ((Con) f.r[0]).info == PAIR);
    check("static-copy owned", CompactGraphOps.regionOf(f.r[0]) == region);
    check("static-copy original unowned", CompactGraphOps.regionOf(statik) == null);
    Con.R2 copy = (Con.R2) f.r[0];
    check("static-copy children fresh", copy.r0 != left && copy.r1 != right);
    check("static-copy holders", sweepHolders(copy) == 0);
  }

  private static void elidedChildUnderCopyingParent() {
    Object region = freshRegion();
    attached(region);
    Con statik = leaf(9);
    publishStaticForTest(statik);
    Con dynamic = leaf(10);
    Con root = pair(statik, dynamic);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    check("mixed status", status == Abi.RETURN);
    Con.R2 copy = (Con.R2) f.r[0];
    check("mixed static child elided", copy.r0 == statik);
    check("mixed dynamic child copied", copy.r1 != dynamic);
    check("mixed ownership",
        CompactGraphOps.regionOf(copy.r0) == null
            && CompactGraphOps.regionOf(copy.r1) == region);
  }

  private static void nullaryAndPayload() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con nil = unit();
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, nil, CompactGraphOps.FLAG_SHARING);
    check("nullary status", status == Abi.RETURN);
    check("nullary fresh", f.r[0] != nil);
    check("nullary canonical info", ((Con) f.r[0]).info == UNIT);
    check("nullary owned", CompactGraphOps.regionOf(f.r[0]) == region);
    check("nullary two words", storage.usedWords() == 2);
    Object payload = "opaque-payload";
    Con box = Con.make(PAYLOAD_BOX, new long[0], new Object[] {payload});
    Fiber g = fiber();
    int boxStatus = CompactGraphOps.copyInto(g, region, box, CompactGraphOps.FLAG_SHARING);
    check("payload status", boxStatus == Abi.RETURN);
    check("payload carried as-is", ((Con.R1) g.r[0]).r0 == payload);
  }

  private static void membership() {
    Object region = freshRegion();
    attached(region);
    Con original = leaf(3);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, original, CompactGraphOps.FLAG_SHARING);
    check("membership status", status == Abi.RETURN);
    check("membership copy", CompactGraphOps.regionOf(f.r[0]) == region);
    check("membership original", CompactGraphOps.regionOf(original) == null);
    check("membership unrelated", CompactGraphOps.regionOf(new Object()) == null);
    check("membership null", CompactGraphOps.regionOf(null) == null);
    check("membership non-con", CompactGraphOps.regionOf("x") == null);
    check("membership holder",
        CompactGraphOps.regionOf(Thunk.linkHolder()) == null);
  }

  private static void resizeGrowthAndPastCapacity() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    check("capacity initial blocks", storage.capacityWords() == 512);
    // Parent-RED reproducer, source preserved: chain(300, unit) needs 602
    // words against 499 usable first-group words (512 minus the 13-word
    // header). Pre-autogrow this copy faulted past capacity; with
    // auto-growth it appends one 1-block group (max(4096, roundUp(2*8+24))).
    Con chain300 = chain(300, unit());
    Fiber f = fiber();
    int over = CompactGraphOps.copyInto(f, region, chain300, CompactGraphOps.FLAG_SHARING);
    check("grown-copy status", over == Abi.RETURN);
    check("grown-copy size", CompactRegionOps.size(region) == 8192);
    check("grown-copy capacity", storage.capacityWords() == 1024);
    check("grown-copy depth", walkChain(f.r[0]) == 300);
    check("grown-copy words", storage.usedWords() == 300 * 2 + 2);
    check("grown-copy members", storage.memberCount() == 301);
    check("grown-copy holders", sweepHolders(f.r[0]) == 0);
    // Rollback pins preserved through a still-faulting refusal (unevaluated
    // thunks still refuse): the failed session restores logical words and
    // members exactly, leaving earlier copies untouched.
    long keptWords = storage.usedWords();
    int keptMembers = storage.memberCount();
    Con doomed = pair(leaf(1), thunk("Check.doomed"));
    Fiber h = fiber();
    int doomedStatus =
        CompactGraphOps.copyInto(h, region, doomed, CompactGraphOps.FLAG_SHARING);
    expectFault("grown-rollback", doomedStatus, h, "thunk");
    check("grown-rollback words", storage.usedWords() == keptWords);
    check("grown-rollback members", storage.memberCount() == keptMembers);
    // Explicit resize keeps append + autosize-change semantics on top of
    // grown capacity: resize(4096) appends one 2-block group (+1024 words).
    CompactRegionOps.resize(region, 4096);
    check("capacity grown blocks", storage.capacityWords() == 2048);
    check("grown-resize size", CompactRegionOps.size(region) == 16384);
    Fiber g = fiber();
    int fit = CompactGraphOps.copyInto(g, region, chain(10, unit()), CompactGraphOps.FLAG_SHARING);
    check("grown-resize copy status", fit == Abi.RETURN);
    check("grown-resize copy depth", walkChain(g.r[0]) == 10);
    check("grown-resize copy holders", sweepHolders(g.r[0]) == 0);
  }

  private static void deepChain() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    CompactRegionOps.resize(region, 160000);
    check("deep capacity fits", storage.capacityWords() >= 10000 * 2 + 2);
    Con deep = chain(10000, unit());
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, deep, CompactGraphOps.FLAG_SHARING);
    check("deep status", status == Abi.RETURN);
    check("deep depth", walkChain(f.r[0]) == 10000);
    check("deep fresh spine", f.r[0] != deep);
    check("deep words", storage.usedWords() == 10000 * 2 + 2);
    check("deep holders", sweepHolders(f.r[0]) == 0);
    Object region2 = freshRegion();
    CompactGraphStorage storage2 = attached(region2);
    CompactRegionOps.resize(region2, 160000);
    Fiber g = fiber();
    int plain = CompactGraphOps.copyInto(g, region2, deep, 0);
    check("deep no-sharing status", plain == Abi.RETURN);
    check("deep no-sharing depth", walkChain(g.r[0]) == 10000);
  }

  private static void refusals() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Thunk unevaluated = thunk("Check.suspended");
    Fiber f = fiber();
    int thunkRoot = CompactGraphOps.copyInto(f, region, unevaluated, CompactGraphOps.FLAG_SHARING);
    expectFault("thunk-root", thunkRoot, f, "thunk");
    Con thunkChild = pair(unevaluated, leaf(1));
    Fiber g = fiber();
    int thunkField =
        CompactGraphOps.copyInto(g, region, thunkChild, CompactGraphOps.FLAG_SHARING);
    expectFault("thunk-field", thunkField, g, "thunk");
    Con legacy = Con.make(LEGACY, new long[0], new Object[] {leaf(1)});
    Fiber h = fiber();
    int legacyStatus = CompactGraphOps.copyInto(h, region, legacy, CompactGraphOps.FLAG_SHARING);
    expectFault("legacy", legacyStatus, h, "closureSize#");
    check("legacy names cause",
        h.faultMessage() != null && h.faultMessage().contains("legacy"));
    Con weird = Con.make(UNKNOWN_LANE, new long[] {7}, new Object[0]);
    Fiber i = fiber();
    int laneStatus = CompactGraphOps.copyInto(i, region, weird, CompactGraphOps.FLAG_SHARING);
    expectFault("unknown-lane", laneStatus, i, "unknown lane");
    Thunk unpublished = Thunk.linkHolder();
    Con dangling = Con.make(NODE, new long[0], new Object[] {unpublished});
    Fiber j = fiber();
    int danglingStatus =
        CompactGraphOps.copyInto(j, region, dangling, CompactGraphOps.FLAG_SHARING);
    expectFault("unpublished-holder", danglingStatus, j, "unpublished");
    check("refusals no charge", storage.usedWords() == 0);
    check("refusals no members", storage.memberCount() == 0);
  }

  private static void badRootsRegionsAndFlags() {
    Object region = freshRegion();
    attached(region);
    Fiber f = fiber();
    expectFault("null-root",
        CompactGraphOps.copyInto(f, region, null, CompactGraphOps.FLAG_SHARING), f, "null");
    Fiber g = fiber();
    expectFault("non-con-root",
        CompactGraphOps.copyInto(g, region, 5, CompactGraphOps.FLAG_SHARING), g, "non-constructor");
    Fiber h = fiber();
    expectFault("null-region",
        CompactGraphOps.copyInto(h, null, leaf(1), CompactGraphOps.FLAG_SHARING), h, "null region");
    Fiber k = fiber();
    expectFault("unattached-region",
        CompactGraphOps.copyInto(k, freshRegion(), leaf(1), CompactGraphOps.FLAG_SHARING),
        k, "no CompactGraphStorage");
    Fiber m = fiber();
    expectFault("unknown-flags",
        CompactGraphOps.copyInto(m, region, leaf(1), 2), m, "flag");
  }

  private static void attachOnce() {
    Object region = freshRegion();
    attached(region);
    boolean refused = false;
    try {
      attached(region);
    } catch (IllegalStateException expected) {
      refused = expected.getMessage() != null && expected.getMessage().contains("already attached");
    }
    check("attach-once refuses", refused);
    Object other = freshRegion();
    CompactGraphStorage second = attached(other);
    check("attach distinct region", second.region() == other);
  }

  private static void sessionStepsAndResume() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con root = pair(leaf(1), leaf(2));
    CompactCopySession session = new CompactCopySession(storage, root, true);
    CompactCopyResume resume = session.advance(2);
    check("resume suspends", resume != null && !session.isTerminal());
    check("resume rooted", resume.session() == session);
    while (resume != null) {
      resume = resume.resume(2);
    }
    check("resume completes", session.isTerminal() && !session.isFault());
    check("resume result", session.result() instanceof Con.R2);
    check("resume owned", CompactGraphOps.regionOf(session.result()) == region);
    CompactCopySession faulted = new CompactCopySession(storage, thunk("Check.t"), true);
    check("resume fault terminal", faulted.advance(16) == null && faulted.isFault());
    check("resume fault names", faulted.faultMessage() != null
        && faulted.faultMessage().contains("thunk"));
  }

  /**
   * Real-seam static provenance: the {@link Con#isGuestStatic()} mark alone
   * decides elision. A {@link Con} built by hand reads false and copies
   * (never elides); copies stay dynamic.
   */
  private static void realStaticBit() {
    Object region = freshRegion();
    attached(region);
    Con scalar = leaf(7);
    check("static-bit hand-built reads false", !scalar.isGuestStatic());
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, scalar, CompactGraphOps.FLAG_SHARING);
    check("static-bit hand-built copies", status == Abi.RETURN && f.r[0] != scalar);
    Con copy = (Con) f.r[0];
    check("static-bit copy dynamic", !copy.isGuestStatic());
    check("static-bit copy owned", CompactGraphOps.regionOf(copy) == region);
    check("static-bit original untouched", scalar.compactOwner() == null);
  }

  /**
   * Real-seam ownership roundtrip through the copy path: the copied root
   * and every member point their {@link Con#compactOwner()} edge at the
   * region carrier, originals (and elided statics) stay untouched, the
   * members map agrees with the edge, and a fault rolls back exactly the
   * failed session's additions.
   */
  private static void compactOwnerRoundtrip() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con left = leaf(1);
    Con right = leaf(2);
    Con root = pair(left, right);
    Fiber f = fiber();
    int status = CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    check("owner status", status == Abi.RETURN);
    Con.R2 copy = (Con.R2) f.r[0];
    check("owner root edge", copy.compactOwner() == region);
    check("owner member edges",
        ((Con) Thunk.derefLinkHolder(copy.r0)).compactOwner() == region
            && ((Con) Thunk.derefLinkHolder(copy.r1)).compactOwner() == region);
    check("owner originals untouched",
        root.compactOwner() == null && left.compactOwner() == null && right.compactOwner() == null);
    check("owner map agrees",
        storage.isMember(copy) && !storage.isMember(root) && !storage.isMember(left));
    Con statik = leaf(5);
    publishStaticForTest(statik);
    Fiber s = fiber();
    int elided = CompactGraphOps.copyInto(s, region, statik, CompactGraphOps.FLAG_SHARING);
    check("owner elision status", elided == Abi.RETURN);
    check("owner elided identical", s.r[0] == statik);
    check("owner elided untouched", statik.compactOwner() == null);
    Con keep = leaf(9);
    Fiber g = fiber();
    check("owner keep status",
        CompactGraphOps.copyInto(g, region, keep, CompactGraphOps.FLAG_SHARING) == Abi.RETURN);
    Con keptCopy = (Con) g.r[0];
    long keptWords = storage.usedWords();
    int keptMembers = storage.memberCount();
    Con doomed = pair(leaf(3), thunk("Check.doomed"));
    Fiber h = fiber();
    int doomedStatus =
        CompactGraphOps.copyInto(h, region, doomed, CompactGraphOps.FLAG_SHARING);
    expectFault("owner rollback", doomedStatus, h, "thunk");
    check("owner rollback keeps prior edge", keptCopy.compactOwner() == region);
    check("owner rollback keeps prior member", storage.isMember(keptCopy));
    check("owner rollback restores words", storage.usedWords() == keptWords);
    check("owner rollback restores members", storage.memberCount() == keptMembers);
  }

  /**
   * Real-seam resize notification: driving {@link CompactRegionOps#resize}
   * on the attached region reaches storage (exact capacity agreement with
   * {@link CompactRegionOps#size}, never copied arithmetic). Listener
   * snapshot semantics run on a separate probe-only region, so the
   * attached region keeps exactly the storage's one listener.
   */
  private static void realResizeNotification() {
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    check("resize-notify initial agreement",
        storage.capacityWords() == CompactRegionOps.size(region) / 8);
    CompactRegionOps.resize(region, 4096);
    check("resize-notify capacity observed", storage.capacityWords() == 1536);
    check("resize-notify exact agreement",
        storage.capacityWords() == CompactRegionOps.size(region) / 8);
    CompactRegionOps.resize(region, 0);
    check("resize-notify second resize exact",
        storage.capacityWords() == CompactRegionOps.size(region) / 8);
    Object probe = freshRegion();
    CompactRegion carrier = (CompactRegion) probe;
    int[] first = {0};
    int[] late = {0};
    CompactRegion.ResizeListener adder = notified -> {
      first[0]++;
      notified.addResizeListener(joined -> late[0]++);
    };
    carrier.addResizeListener(adder);
    CompactRegionOps.resize(probe, 0);
    check("resize-notify snapshot adder fired", first[0] == 1);
    check("resize-notify snapshot late silent", late[0] == 0);
    CompactRegionOps.resize(probe, 0);
    check("resize-notify snapshot adder fired twice", first[0] == 2);
    check("resize-notify snapshot late joins next round", late[0] == 1);
  }

  /**
   * Real-seam size agreement: placement charges {@link
   * HeapClosureOps#constructorSizeWords} per node. The pinned counts (a
   * 4xInt8 payload packs into one word; a nullary is CONSTR_0_1) pin the
   * totals; the mixed shape asserts pure API agreement with no copied
   * arithmetic.
   */
  private static void sizeWordAgreement() {
    check("sizewords 4xInt8 two words", HeapClosureOps.constructorSizeWords(FOUR_INT8) == 2);
    check("sizewords nullary CONSTR_0_1", HeapClosureOps.constructorSizeWords(UNIT) == 2);
    Object region = freshRegion();
    CompactGraphStorage storage = attached(region);
    Con four = Con.make(FOUR_INT8, new long[] {1, 2, 3, 4}, new Object[0]);
    Fiber f = fiber();
    check("sizewords 4xInt8 copy status",
        CompactGraphOps.copyInto(f, region, four, CompactGraphOps.FLAG_SHARING) == Abi.RETURN);
    check("sizewords 4xInt8 charge agrees",
        storage.usedWords() == HeapClosureOps.constructorSizeWords(FOUR_INT8));
    Con mixed = Con.make(MIXED_NARROW, new long[] {9}, new Object[] {leaf(1)});
    long before = storage.usedWords();
    Fiber g = fiber();
    check("sizewords mixed copy status",
        CompactGraphOps.copyInto(g, region, mixed, CompactGraphOps.FLAG_SHARING) == Abi.RETURN);
    check("sizewords mixed charge agrees", storage.usedWords() - before
        == HeapClosureOps.constructorSizeWords(MIXED_NARROW)
            + HeapClosureOps.constructorSizeWords(LEAF));
  }

  /** Attach validation for the real-carrier constructor. */
  private static void attachValidation() {
    boolean nullRefused = false;
    try {
      new CompactGraphStorage(null);
    } catch (NullPointerException expected) {
      nullRefused = true;
    }
    check("attach null refuses", nullRefused);
    boolean carrierRefused = false;
    try {
      new CompactGraphStorage(new Object());
    } catch (IllegalStateException expected) {
      carrierRefused = expected.getMessage() != null
          && expected.getMessage().contains("carrier");
    }
    check("attach non-carrier refuses", carrierRefused);
  }

  public static void main(String[] args) {
    sharingIdentity();
    noSharingDuplication();
    selfCycle();
    mutualCycle();
    noSharingCycleDivergesBounded();
    staticElision();
    pointerBearingStaticCopies();
    elidedChildUnderCopyingParent();
    nullaryAndPayload();
    membership();
    resizeGrowthAndPastCapacity();
    deepChain();
    refusals();
    badRootsRegionsAndFlags();
    attachOnce();
    sessionStepsAndResume();
    realStaticBit();
    compactOwnerRoundtrip();
    realResizeNotification();
    sizeWordAgreement();
    attachValidation();
    System.out.println("CompactGraphCheck: " + checks + " checks passed");
  }
}
