// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Compact-region lifetime probes for the {@link WeakTrace} semantic tracer
 * (Goal 0028 HIGH2 repair): region/membership retention through the
 * copy-written {@link Con#compactOwner()} edge.
 *
 * <p>Probes (all use real region carriers, real {@link CompactGraphStorage}
 * attaches, and real {@link CompactGraphOps#copyInto} copies):
 * <ol>
 *   <li>Two disconnected graphs copied into the same region; only one copy
 *       is rooted and the other is a weak key: the key stays alive (one
 *       reachable member retains the whole region, native parity).
 *   <li>A directly rooted {@code Compact#} carrier is classified, never an
 *       abort, and retains members; a bare unattached region roots cleanly.
 *   <li>With all region roots dropped, member-keyed weaks die (no semantic
 *       leak; the physical member map is not a root).
 *   <li>Adjacent negative: ordinary non-member weak keys still die when
 *       unrooted and still live when rooted.
 * </ol>
 *
 * <p>Run: {@code timeout 300 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.CompactRegionLifetimeCheck}. Prints one PASS/FAIL line per probe
 * plus a deterministic summary line; exits nonzero on any failure.
 */
public final class CompactRegionLifetimeCheck {
  private CompactRegionLifetimeCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();
  private static int passed;

  /** Scalar leaf: one word payload, zero GC-pointer fields. */
  private static final Info LEAF =
      Info.constructor("Check.Leaf", 1, new byte[] {Abi.REP_INT}, new String[] {"int"});
  /** Pair: two closure fields. */
  private static final Info PAIR = Info.constructor("Check.Pair", 1,
      new byte[] {Abi.REP_REF, Abi.REP_REF}, new String[] {"lifted", "lifted"});
  /** Chain link: one closure field. */
  private static final Info NODE = Info.constructor(
      "Check.Node", 1, new byte[] {Abi.REP_REF}, new String[] {"lifted"});
  /** Ordinary weak-value box (legacy descriptor: never compact-copied). */
  private static final Info BOX_INFO =
      Info.constructor("LifetimeCheck.Box", 1, new byte[] {Abi.REP_REF});

  private static Con leaf(long v) {
    return Con.make(LEAF, new long[] {v}, new Object[0]);
  }

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " : "FAIL ") + name + (ok ? "" : ": " + detail));
    if (ok) {
      passed++;
    } else {
      FAILURES.add(name);
    }
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber copyFiber() {
    return new Fiber(1000, 1000, false);
  }

  /** Park a fiber on an empty MVar through the real park path. */
  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  /** Copy one graph into an attached region; asserts RETURN and fresh ownership. */
  private static Con copyInto(Object region, Object root) {
    Fiber f = copyFiber();
    int status =
        CompactGraphOps.copyInto(f, region, root, CompactGraphOps.FLAG_SHARING);
    if (status != Abi.RETURN) {
      throw new AssertionError("copyInto status=" + status + " fault=" + f.faultMessage());
    }
    if (!(f.r[0] instanceof Con copy)) {
      throw new AssertionError("copyInto root is not a Con");
    }
    if (copy == root) {
      throw new AssertionError("copyInto elided a dynamic root");
    }
    if (CompactGraphOps.regionOf(copy) != region) {
      throw new AssertionError("copyInto copy unowned");
    }
    return copy;
  }

  private static void probeSiblingRetention() throws Exception {
    Weak.resetForTest();
    Object region = CompactRegionOps.newRegion(0);
    CompactGraphStorage storage = new CompactGraphStorage(region);
    Con a = Con.make(PAIR, new long[0], new Object[] {leaf(1), leaf(2)});
    Con b = Con.make(NODE, new long[0], new Object[] {leaf(3)});
    Con copiedA = copyInto(region, a);
    Con copiedB = copyInto(region, b);
    boolean sameRegion = CompactGraphOps.regionOf(copiedA) == region
        && CompactGraphOps.regionOf(copiedB) == region;
    check("probe1.same-region", sameRegion, "copies disagree on owner");
    check("probe1.members", storage.memberCount() == 5,
        "memberCount=" + storage.memberCount());
    check("probe1.originals-unowned",
        CompactGraphOps.regionOf(a) == null && CompactGraphOps.regionOf(b) == null,
        "an original gained an owner");

    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Object val = box("v1");
    int mk = Weak.mkNoFinalizer(mut, copiedB, val);
    check("probe1.mk", mk == Abi.RETURN, "status=" + mk);
    Weak w = (Weak) mut.r[0];
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(copiedA)).build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("probe1.no-abort", !pass.aborted, String.valueOf(pass.abortReason));
    check("probe1.sibling-alive", !pass.aborted && pass.deaths == 0,
        "deaths=" + pass.deaths);
    int d = Weak.deRef(mut, w);
    check("probe1.deref-live", d == Abi.RETURN && mut.w[0] == 1 && mut.r[0] == val,
        "w0=" + mut.w[0]);
    System.out.println(pass.aborted || pass.deaths != 0 || FAILURES.stream().anyMatch(
        s -> s.startsWith("probe1.")) ? "probe1 FAIL" : "probe1 PASS");
  }

  private static void probeDirectRegionRoot() throws Exception {
    Weak.resetForTest();
    Object region = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(region);
    Con copiedA = copyInto(region, Con.make(NODE, new long[0], new Object[] {leaf(11)}));
    Con copiedB = copyInto(region, Con.make(NODE, new long[0], new Object[] {leaf(12)}));

    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Object val = box("v2");
    int mk = Weak.mkNoFinalizer(mut, copiedB, val);
    check("probe2.mk", mk == Abi.RETURN, "status=" + mk);
    Weak w = (Weak) mut.r[0];
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(region)).build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("probe2.no-abort", !pass.aborted, String.valueOf(pass.abortReason));
    check("probe2.region-retains-members", !pass.aborted && pass.deaths == 0,
        "deaths=" + pass.deaths);
    int d = Weak.deRef(mut, w);
    check("probe2.deref-live", d == Abi.RETURN && mut.w[0] == 1 && mut.r[0] == val,
        "w0=" + mut.w[0]);
    check("probe2.root-copy-untouched", copiedA.compactOwner() == region,
        "root copy lost its owner");

    Weak.resetForTest();
    Object bare = CompactRegionOps.newRegion(0);
    Object key = box("k2b");
    Fiber mut2 = fresh();
    int mk2 = Weak.mkNoFinalizer(mut2, key, box("v2b"));
    check("probe2.bare-mk", mk2 == Abi.RETURN, "status=" + mk2);
    RootSnapshot bareSnap = new RootSnapshot.Builder()
        .addFiber(parked).statics(List.of(bare, key)).build();
    WeakTrace.PassResult barePass = WeakTrace.runPass(parked, bareSnap);
    check("probe2.bare-no-abort", !barePass.aborted, String.valueOf(barePass.abortReason));
    check("probe2.bare-no-deaths", !barePass.aborted && barePass.deaths == 0,
        "deaths=" + barePass.deaths);
    System.out.println(FAILURES.stream().anyMatch(s -> s.startsWith("probe2."))
        ? "probe2 FAIL" : "probe2 PASS");
  }

  private static void probeDropRootsCollects() throws Exception {
    Weak.resetForTest();
    Object region = CompactRegionOps.newRegion(0);
    new CompactGraphStorage(region);
    Con copiedA = copyInto(region, Con.make(NODE, new long[0], new Object[] {leaf(21)}));
    Con copiedB = copyInto(region, Con.make(NODE, new long[0], new Object[] {leaf(22)}));

    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    int mkA = Weak.mkNoFinalizer(mut, copiedA, box("v3a"));
    check("probe3.mk-a", mkA == Abi.RETURN, "status=" + mkA);
    Weak wA = (Weak) mut.r[0];
    int mkB = Weak.mkNoFinalizer(mut, copiedB, box("v3b"));
    check("probe3.mk-b", mkB == Abi.RETURN, "status=" + mkB);
    Weak wB = (Weak) mut.r[0];
    RootSnapshot snap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("probe3.no-abort", !pass.aborted, String.valueOf(pass.abortReason));
    check("probe3.members-die", !pass.aborted && pass.deaths == 2,
        "deaths=" + pass.deaths);
    int dA = Weak.deRef(mut, wA);
    check("probe3.deref-a-dead",
        dA == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY, "w0=" + mut.w[0]);
    int dB = Weak.deRef(mut, wB);
    check("probe3.deref-b-dead",
        dB == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY, "w0=" + mut.w[0]);
    check("probe3.swept", Weak.registrySize() == 0, "size=" + Weak.registrySize());
    System.out.println(FAILURES.stream().anyMatch(s -> s.startsWith("probe3."))
        ? "probe3 FAIL" : "probe3 PASS");
  }

  private static void probeNonMemberNegative() throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Object key = box("k4");
    Object val = box("v4");
    int mk = Weak.mkNoFinalizer(mut, key, val);
    check("probe4.mk", mk == Abi.RETURN, "status=" + mk);
    Weak w = (Weak) mut.r[0];
    RootSnapshot deadSnap = new RootSnapshot.Builder().addFiber(parked).build();
    WeakTrace.PassResult dead = WeakTrace.runPass(parked, deadSnap);
    check("probe4.unrooted-dies", !dead.aborted && dead.deaths == 1,
        "aborted=" + dead.aborted + " deaths=" + dead.deaths);
    int dd = Weak.deRef(mut, w);
    check("probe4.deref-dead",
        dd == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY, "w0=" + mut.w[0]);

    Weak.resetForTest();
    Object key2 = box("k4b");
    Object val2 = box("v4b");
    int mk2 = Weak.mkNoFinalizer(mut, key2, val2);
    check("probe4.mk-live", mk2 == Abi.RETURN, "status=" + mk2);
    Weak w2 = (Weak) mut.r[0];
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(key2)).build();
    WeakTrace.PassResult live = WeakTrace.runPass(parked, liveSnap);
    check("probe4.rooted-lives", !live.aborted && live.deaths == 0,
        "aborted=" + live.aborted + " deaths=" + live.deaths);
    int dl = Weak.deRef(mut, w2);
    check("probe4.deref-live", dl == Abi.RETURN && mut.w[0] == 1 && mut.r[0] == val2,
        "w0=" + mut.w[0]);
    System.out.println(FAILURES.stream().anyMatch(s -> s.startsWith("probe4."))
        ? "probe4 FAIL" : "probe4 PASS");
  }

  /**
   * Copy two disconnected graphs into one region, then drop every direct
   * local to the region and its storage. Forced {@code System.gc()} cycles
   * must NOT collect the region while any member is rooted: with the
   * strong per-member owner edge, rooting ONLY {@code copiedB} keeps the
   * {@code Weak} on {@code copiedA} live, and dropping {@code copiedB}
   * lets the whole cycle die.
   */
  private static Con[] copyDisconnectedPair() {
    Object region = CompactRegionOps.newRegion(0);
    // Attached storage dies with this frame: only the returned members
    // (and, through their owner edges, the region) survive.
    new CompactGraphStorage(region);
    Con copiedA = copyInto(region, Con.make(NODE, new long[0], new Object[] {leaf(31)}));
    Con copiedB = copyInto(region, Con.make(NODE, new long[0], new Object[] {leaf(32)}));
    return new Con[] {copiedA, copiedB};
  }

  private static void probeStrongOwnerSurvivesGc() throws Exception {
    Weak.resetForTest();
    Con[] pair = copyDisconnectedPair();
    Con copiedA = pair[0];
    Con copiedB = pair[1];
    for (int round = 0; round < 5; round++) {
      System.gc();
      try {
        Thread.sleep(20);
      } catch (InterruptedException ignored) {
        Thread.currentThread().interrupt();
      }
    }
    check("probe5.owner-survives-gc", copiedB.compactOwner() != null,
        "owner collected while a member is reachable");

    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);
    Object val = box("v5");
    int mk = Weak.mkNoFinalizer(mut, copiedA, val);
    check("probe5.mk", mk == Abi.RETURN, "status=" + mk);
    Weak w = (Weak) mut.r[0];
    RootSnapshot snap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(copiedB)).build();
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("probe5.no-abort", !pass.aborted, String.valueOf(pass.abortReason));
    check("probe5.sibling-alive", !pass.aborted && pass.deaths == 0,
        "deaths=" + pass.deaths);
    int d = Weak.deRef(mut, w);
    check("probe5.deref-live", d == Abi.RETURN && mut.w[0] == 1 && mut.r[0] == val,
        "w0=" + mut.w[0]);

    copiedB = null;
    pair[1] = null;
    snap = new RootSnapshot.Builder().addFiber(parked).build();
    for (int round = 0; round < 5; round++) {
      System.gc();
      try {
        Thread.sleep(20);
      } catch (InterruptedException ignored) {
        Thread.currentThread().interrupt();
      }
    }
    WeakTrace.PassResult pass2 = WeakTrace.runPass(parked, snap);
    check("probe5.unrooted-no-abort", !pass2.aborted, String.valueOf(pass2.abortReason));
    check("probe5.unrooted-dies", !pass2.aborted && pass2.deaths == 1,
        "deaths=" + pass2.deaths);
    int d2 = Weak.deRef(mut, w);
    check("probe5.deref-dead",
        d2 == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY, "w0=" + mut.w[0]);
    System.out.println(FAILURES.stream().anyMatch(s -> s.startsWith("probe5."))
        ? "probe5 FAIL" : "probe5 PASS");
  }

  public static void main(String[] args) throws Exception {
    probeSiblingRetention();
    probeDirectRegionRoot();
    probeDropRootsCollects();
    probeNonMemberNegative();
    probeStrongOwnerSurvivesGc();
    if (!FAILURES.isEmpty()) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
    System.out.println("compact-region-lifetime-cases " + passed);
  }
}
