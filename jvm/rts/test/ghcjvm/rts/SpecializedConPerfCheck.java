// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

/**
 * Shape-specialized {@link Con} regression probes (worker slice
 * {@code perf/specialized-con}): anonymous nullary singletons, the
 * tag-keyed factories, empty-payload canonicalization, the virtual
 * field accessors, and a {@link WeakTrace}/{@link ThreadCensus} pass
 * over a factory-built constructor graph.
 *
 * <p>Run: {@code timeout 120 java -Xmx1g -Xverify:all -cp <rts>:<rts-test>
 * ghcjvm.rts.SpecializedConPerfCheck}.
 *
 * <p>Sections: nullary singletons, factory delegation, factory shapes,
 * canonical empties, accessor/direct agreement, reachability tracing.
 */
public final class SpecializedConPerfCheck {
  private SpecializedConPerfCheck() {}

  private static final List<String> FAILURES = new ArrayList<>();

  private static void check(String name, boolean ok, String detail) {
    System.out.println((ok ? "ok " + name : "FAIL " + name + ": " + detail));
    if (!ok) {
      FAILURES.add(name);
    }
  }

  private static void expectIobe(String name, Runnable body) {
    try {
      body.run();
    } catch (IndexOutOfBoundsException expected) {
      check(name, true, "");
      return;
    } catch (Throwable t) {
      check(name, false, "wrong throw " + t);
      return;
    }
    check(name, false, "no throw");
  }

  /** Runs every section; returns the failure count. */
  public static int run() {
    FAILURES.clear();
    try {
      nullarySingletons();
    } catch (Throwable t) {
      check("specialized-con-singletons-ran", false, t.toString());
    }
    try {
      factoryDelegation();
    } catch (Throwable t) {
      check("specialized-con-delegation-ran", false, t.toString());
    }
    try {
      factoryShapes();
    } catch (Throwable t) {
      check("specialized-con-shapes-ran", false, t.toString());
    }
    try {
      connBoundaries();
    } catch (Throwable t) {
      check("specialized-con-conn-boundaries-ran", false, t.toString());
    }
    try {
      flatBoundaries();
    } catch (Throwable t) {
      check("specialized-con-flat-boundaries-ran", false, t.toString());
    }
    try {
      canonicalEmpties();
    } catch (Throwable t) {
      check("specialized-con-empties-ran", false, t.toString());
    }
    try {
      accessorAgreement();
    } catch (Throwable t) {
      check("specialized-con-accessors-ran", false, t.toString());
    }
    try {
      traceFactoryGraph();
    } catch (Throwable t) {
      check("specialized-con-trace-ran", false, t.toString());
    }
    return FAILURES.size();
  }

  public static void main(String[] args) {
    int n = run();
    if (n != 0) {
      System.out.println("failed: " + FAILURES);
      System.exit(1);
    }
  }

  private static void nullarySingletons() {
    boolean cached = true;
    for (int tag = 0; tag < 64; tag++) {
      cached &= Con.of0(tag) == Con.of0(tag);
    }
    check("singletons-table-64",
        cached && Con.of0(64) != Con.of0(63) && Con.of0(64).tag() == 64,
        "cache range is not exactly tags 0..63");
    boolean identical = true;
    boolean tagged = true;
    boolean anonymous = true;
    for (int tag = 0; tag < 64; tag++) {
      Con a = Con.of0(tag);
      Con b = Con.of0(tag);
      identical &= a == b;
      tagged &= a.tag() == tag && a instanceof Con.C0;
      anonymous &= a.info.name == null && a.info.heapInfo() == null;
      identical &= a.refCount() == 0 && a.wordCount() == 0;
    }
    check("singletons-identical", identical, "of0(a) != of0(a) or cache mismatch");
    check("singletons-tagged-c0", tagged, "wrong tag or shape");
    check("singletons-anonymous", anonymous, "singleton carries a name or heap descriptor");
    boolean distinct = true;
    for (int tag = 0; tag < 63; tag++) {
      distinct &= Con.of0(tag) != Con.of0(tag + 1);
    }
    check("singletons-distinct", distinct, "two tags share a carrier");
    Con fresh = Con.of0(64);
    check("singletons-overflow-fresh",
        fresh != Con.of0(64 - 1) && fresh.tag() == 64 && fresh instanceof Con.C0,
        "tag 64 did not allocate a fresh C0");
    final Con c0 = Con.of0(3);
    expectIobe("singletons-ref-throws", () -> c0.ref(0));
    expectIobe("singletons-word-throws", () -> c0.word(0));
  }

  private static void factoryDelegation() {
    boolean delegated = true;
    for (int tag = 0; tag < 64; tag++) {
      delegated &= Con.of(tag, Con.EMPTY_REFS, Con.EMPTY_WORDS) == Con.of0(tag);
      delegated &= Con.of(tag, null, null) == Con.of0(tag);
      delegated &= Con.of(tag, new Object[0], new long[0]) == Con.of0(tag);
    }
    check("delegation-empty-routes-to-of0", delegated, "of(tag, empty, empty) != of0(tag)");
    boolean makeAnon = true;
    for (int tag = 0; tag < 64; tag++) {
      Info anon = Info.constructor(null, tag, new byte[0]);
      makeAnon &= Con.make(anon, null, null) == Con.of0(tag);
      makeAnon &= Con.make(anon, new long[0], new Object[0]) == Con.of0(tag);
    }
    check("delegation-make-anon-nullary", makeAnon,
        "make(anonymous, empty, empty) != of0(tag)");
    Info named = Info.constructor("SC.K", 1, new byte[0]);
    Con namedNullary = Con.make(named, null, null);
    check("delegation-make-named-keeps-carrier",
        namedNullary instanceof Con.C0 && namedNullary != Con.of0(1),
        "named nullary aliased the anonymous singleton");
    Con shaped = Con.of(9, new Object[] {"x"}, new long[] {5L});
    check("delegation-shaped",
        shaped instanceof Con.W1R1 && shaped.tag() == 9
            && "x".equals(shaped.ref0()) && shaped.word0() == 5L,
        "of(refs, words) picked the wrong shape or payload");
  }

  private static void factoryShapes() {
    Con r1 = Con.ofRef1(7, "a");
    check("factory-r1",
        r1 instanceof Con.R1 && r1.tag() == 7 && r1.refCount() == 1 && r1.wordCount() == 0
            && "a".equals(r1.ref(0)) && "a".equals(r1.ref0()),
        "ofRef1 payload mismatch");
    expectIobe("factory-r1-ref1-throws", () -> r1.ref1());
    expectIobe("factory-r1-word-throws", () -> r1.word0());

    Con r2 = Con.ofRef2(8, "a", "b");
    check("factory-r2",
        r2 instanceof Con.R2 && r2.tag() == 8 && r2.refCount() == 2
            && "a".equals(r2.ref(0)) && "b".equals(r2.ref(1))
            && "a".equals(r2.ref0()) && "b".equals(r2.ref1()),
        "ofRef2 payload mismatch");

    Con r3 = Con.ofRef3(9, "a", "b", "c");
    check("factory-r3",
        r3 instanceof Con.R3 && r3.tag() == 9 && r3.refCount() == 3 && r3.wordCount() == 0
            && "a".equals(r3.ref(0)) && "b".equals(r3.ref(1)) && "c".equals(r3.ref(2)),
        "ofRef3 payload mismatch");

    Con w1 = Con.ofWord1(3, 42L);
    check("factory-w1",
        w1 instanceof Con.W1 && w1.tag() == 3 && w1.wordCount() == 1 && w1.refCount() == 0
            && w1.word(0) == 42L && w1.word0() == 42L,
        "ofWord1 payload mismatch");

    Con w2 = Con.ofWord2(4, 1L, 2L);
    check("factory-w2",
        w2 instanceof Con.W2 && w2.tag() == 4 && w2.word(0) == 1L && w2.word(1) == 2L,
        "ofWord2 payload mismatch");

    Con r1w1 = Con.ofRef1Word1(5, "k", 7L);
    check("factory-r1w1",
        r1w1 instanceof Con.W1R1 && r1w1.tag() == 5 && r1w1.refCount() == 1
            && r1w1.wordCount() == 1 && "k".equals(r1w1.ref0()) && r1w1.word0() == 7L,
        "ofRef1Word1 payload mismatch");

    Con r2w1 = Con.ofRef2Word1(6, "k1", "k2", 9L);
    check("factory-r2w1",
        r2w1 instanceof Con.W1R2 && r2w1.tag() == 6 && r2w1.refCount() == 2
            && r2w1.wordCount() == 1 && "k1".equals(r2w1.ref(0))
            && "k2".equals(r2w1.ref(1)) && r2w1.word(0) == 9L,
        "ofRef2Word1 payload mismatch");

    Object[] refs = new Object[] {"m1", "m2", "m3"};
    long[] words = new long[] {11L};
    Con snap = Con.of(12, refs, words);
    refs[0] = "mutated";
    words[0] = -1L;
    // W21-1: (1,3) is the flat W1R3 now (was ConN); the factory still
    // takes ownership of the values, never the caller arrays.
    check("factory-w1r3-copies",
        snap instanceof Con.W1R3 && "m1".equals(snap.ref(0)) && snap.word(0) == 11L
            && snap.tag() == 12 && snap.refCount() == 3 && snap.wordCount() == 1,
        "W1R3 aliases the caller arrays: " + snap.getClass());
    Object[] refsN = new Object[] {"n1", "n2", "n3"};
    long[] wordsN = new long[] {11L, 12L, 13L};
    Con snapN = Con.of(13, refsN, wordsN);
    refsN[0] = "mutated";
    wordsN[0] = -1L;
    check("factory-conn-copies",
        snapN instanceof Con.ConN && "n1".equals(snapN.ref(0)) && snapN.word(0) == 11L,
        "ConN aliases the caller arrays");
  }

  /**
   * Beyond-flat legs stay {@link Con.ConN}: nine reference fields, three
   * word fields plus two references, and two word fields plus four
   * references all miss the flat tier and keep exact payloads, while W25
   * shapes {@code R5} and {@code W3R1} now land on their flat subclasses.
   */
  private static void connBoundaries() {
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    Object d = new Object();
    // W25: (0,5) and (3,1) are flat R5 and W3R1 now (were ConN); beyond-flat
    // boundaries (0,9) and (3,2) verify ConN fallback.
    Con r5 = Con.of(40, new Object[] {a, b, c, d, a}, new long[0]);
    check("flat-r5",
        r5 instanceof Con.R5 && r5.tag() == 40 && r5.refCount() == 5 && r5.wordCount() == 0
            && r5.ref(0) == a && r5.ref(3) == d && r5.ref(4) == a,
        "R5 missed the flat tier: " + r5.getClass());
    Con r9 = Con.of(43, new Object[] {a, b, c, d, a, b, c, d, a}, new long[0]);
    check("conn-r9",
        r9 instanceof Con.ConN && r9.tag() == 43 && r9.refCount() == 9 && r9.wordCount() == 0
            && r9.ref(0) == a && r9.ref(3) == d && r9.ref(8) == a,
        "R9 missed the ConN fallback: " + r9.getClass());
    Con w3r1 = Con.of(41, new Object[] {b}, new long[] {1L, 2L, 3L});
    check("flat-w3r1",
        w3r1 instanceof Con.W3R1 && w3r1.tag() == 41 && w3r1.refCount() == 1
            && w3r1.wordCount() == 3 && w3r1.ref(0) == b
            && w3r1.word(0) == 1L && w3r1.word(2) == 3L,
        "W3R1 missed the flat tier: " + w3r1.getClass());
    Con w3r2 = Con.of(44, new Object[] {a, b}, new long[] {1L, 2L, 3L});
    check("conn-w3r2",
        w3r2 instanceof Con.ConN && w3r2.tag() == 44 && w3r2.refCount() == 2
            && w3r2.wordCount() == 3 && w3r2.ref(0) == a && w3r2.ref(1) == b
            && w3r2.word(0) == 1L && w3r2.word(2) == 3L,
        "W3R2 missed the ConN fallback: " + w3r2.getClass());
    Con w2r4 = Con.of(42, new Object[] {a, b, c, d}, new long[] {7L, 8L});
    check("conn-w2r4",
        w2r4 instanceof Con.ConN && w2r4.tag() == 42 && w2r4.refCount() == 4
            && w2r4.wordCount() == 2 && w2r4.ref(1) == b && w2r4.ref(3) == d
            && w2r4.word(0) == 7L && w2r4.word(1) == 8L,
        "W2R4 missed the ConN fallback: " + w2r4.getClass());
  }

  /**
   * W21-1 cliff shapes allocate flat with exact payloads: three/four word
   * fields and one word plus three/four reference fields never touch
   * {@link Con.ConN} or any lane array.
   */
  private static void flatBoundaries() {
    Object a = new Object();
    Object b = new Object();
    Object c = new Object();
    Object d = new Object();
    Con w3 = Con.of(50, new Object[0], new long[] {1L, 2L, 3L});
    check("flat-w3",
        w3 instanceof Con.W3 && w3.tag() == 50 && w3.refCount() == 0 && w3.wordCount() == 3
            && w3.word(0) == 1L && w3.word(1) == 2L && w3.word(2) == 3L,
        "W3 missed the flat tier: " + w3.getClass());
    Con w4 = Con.of(51, new Object[0], new long[] {1L, 2L, 3L, 4L});
    check("flat-w4",
        w4 instanceof Con.W4 && w4.tag() == 51 && w4.refCount() == 0 && w4.wordCount() == 4
            && w4.word(0) == 1L && w4.word(3) == 4L,
        "W4 missed the flat tier: " + w4.getClass());
    Con w1r3 = Con.of(52, new Object[] {a, b, c}, new long[] {9L});
    check("flat-w1r3",
        w1r3 instanceof Con.W1R3 && w1r3.tag() == 52 && w1r3.refCount() == 3
            && w1r3.wordCount() == 1 && w1r3.ref(0) == a && w1r3.ref(2) == c
            && w1r3.word(0) == 9L,
        "W1R3 missed the flat tier: " + w1r3.getClass());
    Con w1r4 = Con.of(53, new Object[] {a, b, c, d}, new long[] {9L});
    check("flat-w1r4",
        w1r4 instanceof Con.W1R4 && w1r4.tag() == 53 && w1r4.refCount() == 4
            && w1r4.wordCount() == 1 && w1r4.ref(0) == a && w1r4.ref(3) == d
            && w1r4.word(0) == 9L,
        "W1R4 missed the flat tier: " + w1r4.getClass());
  }

  private static void canonicalEmpties() {
    Info info = Info.constructor("SC.K", 1, new byte[0]);
    Con nulled = Con.make(info, null, null);
    check("empties-make-null",
        nulled instanceof Con.C0 && nulled.refCount() == 0 && nulled.wordCount() == 0,
        "make(null, null) threw or mis-shaped");
    Info wide = Info.constructor("SC.W", 2,
        new byte[] {Abi.REP_WORD, Abi.REP_REF, Abi.REP_REF, Abi.REP_WORD});
    Con.ConN nn = new Con.ConN(wide, null, null);
    check("empties-conn-null", nn.refCount() == 0 && nn.wordCount() == 0,
        "ConN(null, null) not canonicalized");
    Con.ConN empty = new Con.ConN(wide, new long[0], new Object[0]);
    check("empties-conn-empty", empty.refCount() == 0 && empty.wordCount() == 0,
        "ConN(empty, empty) not canonicalized");
  }

  private static void accessorAgreement() {
    Info w1i = Info.constructor("SC.W1", 1, new byte[] {Abi.REP_WORD});
    Con.W1 w1 = (Con.W1) Con.make(w1i, new long[] {13L}, new Object[0]);
    Info w2i = Info.constructor("SC.W2", 2, new byte[] {Abi.REP_WORD, Abi.REP_WORD});
    Con.W2 w2 = (Con.W2) Con.make(w2i, new long[] {1L, 2L}, new Object[0]);
    Info r1i = Info.constructor("SC.R1", 3, new byte[] {Abi.REP_REF});
    Con.R1 r1 = (Con.R1) Con.make(r1i, new long[0], new Object[] {"r"});
    Info r2i = Info.constructor("SC.R2", 4, new byte[] {Abi.REP_REF, Abi.REP_REF});
    Con.R2 r2 = (Con.R2) Con.make(r2i, new long[0], new Object[] {"a", "b"});
    Info mxi = Info.constructor("SC.MX", 5, new byte[] {Abi.REP_WORD, Abi.REP_REF});
    Con.W1R1 mx = (Con.W1R1) Con.make(mxi, new long[] {9L}, new Object[] {"z"});
    Info nni = Info.constructor("SC.N", 6,
        new byte[] {Abi.REP_REF, Abi.REP_REF, Abi.REP_WORD});
    Con.W1R2 nn = (Con.W1R2) Con.make(nni, new long[] {3L}, new Object[] {"p", "q"});
    check("accessors-w1", w1.word0() == w1.w0 && w1.refCount() == 0, "W1 mismatch");
    check("accessors-w2", w2.word(0) == w2.w0 && w2.word(1) == w2.w1, "W2 mismatch");
    check("accessors-r1", r1.ref0() == r1.r0, "R1 mismatch");
    check("accessors-r2", r2.ref0() == r2.r0 && r2.ref1() == r2.r1, "R2 mismatch");
    check("accessors-w1r1", mx.ref0() == mx.r0 && mx.word0() == mx.w0, "W1R1 mismatch");
    check("accessors-w1r2",
        nn.ref(0) == nn.r0 && nn.ref(1) == nn.r1 && nn.word(0) == nn.w0
            && nn.refCount() == 2 && nn.wordCount() == 1,
        "W1R2 mismatch");
  }

  /** Distinct nullary leaf: a heap object for one constructor reference lane. */
  private static Con leaf(String name) {
    return new Con.C0(Info.constructor(name, 1, new byte[0]));
  }

  /**
   * One factory-built graph covering every reference-carrying shape, rooted
   * for tracing. Each live leaf is reachable exclusively through its named
   * reference lane ({@code R1.r0}, {@code R2.r0}/{@code R2.r1}, {@code
   * W1R1.r0}, {@code R3} lanes, and the {@code ConN} root fan-out);
   * {@link #leafControl} is reachable through no lane.
   */
  private static final class LaneGraph {
    final Con leafR1 = leaf("SC.LeafR1");
    final Con leafR2a = leaf("SC.LeafR2a");
    final Con leafR2b = leaf("SC.LeafR2b");
    final Con leafW1R1 = leaf("SC.LeafW1R1");
    final Con leafN0 = leaf("SC.LeafN0");
    final Con leafN1 = leaf("SC.LeafN1");
    final Con leafN2 = leaf("SC.LeafN2");
    final Con leafControl = leaf("SC.LeafControl");
    final Con r1 = Con.ofRef1(21, leafR1);
    final Con r2 = Con.ofRef2(22, leafR2a, leafR2b);
    final Con w1r1 = Con.ofRef1Word1(23, leafW1R1, 77L);
    final Con n3 = Con.ofRef3(24, leafN0, leafN1, leafN2);
    final Con root = Con.of(30, new Object[] {r1, r2, w1r1, n3}, new long[] {1L, 2L});

    List<Con> liveLeaves() {
      return List.of(leafR1, leafR2a, leafR2b, leafW1R1, leafN0, leafN1, leafN2);
    }

    boolean wired() {
      return r1.ref(0) == leafR1
          && r2.ref(0) == leafR2a
          && r2.ref(1) == leafR2b
          && w1r1.ref(0) == leafW1R1
          && n3.ref(0) == leafN0
          && n3.ref(1) == leafN1
          && n3.ref(2) == leafN2;
    }
  }

  /** A BLOCKED fiber with a resume descriptor, parked through the real path. */
  private static Fiber parkedFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    f.next = ReEnter.frame();
    MVar gate = new MVar();
    int st = gate.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  /** A mutator fiber for Weak registration (never part of a snapshot). */
  private static Fiber mutFiber() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /**
   * Register one key==value weak per live leaf plus the unreachable control.
   * Returns the wrappers parallel to {@code leaves} with the control wrapper
   * last.
   */
  private static List<Weak> registerLeafWeaks(Fiber mut, List<Con> leaves, Con control) {
    List<Weak> weaks = new ArrayList<>();
    List<Con> keys = new ArrayList<>(leaves);
    keys.add(control);
    for (Con leafCon : keys) {
      int st = Weak.mkNoFinalizer(mut, leafCon, leafCon);
      if (st != Abi.RETURN || !(mut.r[0] instanceof Weak)) {
        throw new AssertionError("weak registration status=" + st);
      }
      weaks.add((Weak) mut.r[0]);
    }
    return weaks;
  }

  /**
   * Discriminating per-lane assertions for one pass over a {@link LaneGraph}:
   * every constructor-child leaf must be marked (its weak alive, absent from
   * the death records) while the unreachable control must be collected. A
   * pass that skips any constructor child edge ({@code R1}/{@code R2}/
   * {@code W1R1}/{@code R3}/{@code ConN} lanes) leaves that lane's leaf unmarked, so
   * its weak dies alongside the control and the single-death, lanes-retained
   * and deref checks fail.
   */
  private static void checkLaneDeaths(
      String prefix, WeakTrace.PassResult pass, LaneGraph g, List<Weak> weaks) {
    check(prefix + "-not-aborted", !pass.aborted, String.valueOf(pass.abortReason));
    if (pass.aborted) {
      return;
    }
    check(prefix + "-marked", pass.markedCount > 0, "marked=" + pass.markedCount);
    check(prefix + "-single-death",
        pass.deaths == 1 && pass.deathRecords.size() == 1,
        "deaths=" + pass.deaths + " records=" + pass.deathRecords.size());
    List<Con> live = g.liveLeaves();
    boolean controlDead = false;
    String unexpected = "";
    for (WeakTrace.Death d : pass.deathRecords) {
      if (d.key == g.leafControl) {
        controlDead = true;
      } else {
        unexpected += (unexpected.isEmpty() ? "" : ",") + "lane" + live.indexOf(d.key);
      }
    }
    check(prefix + "-control-collected", controlDead, "control leaf survived the pass");
    check(prefix + "-lanes-retained", unexpected.isEmpty(),
        "dead constructor child " + unexpected);
    Fiber probe = mutFiber();
    boolean liveOk = true;
    String liveMiss = "";
    for (int i = 0; i < live.size(); i++) {
      int st = Weak.deRef(probe, weaks.get(i));
      if (st != Abi.RETURN || probe.w[0] != 1 || probe.r[0] != live.get(i)) {
        liveOk = false;
        liveMiss = "lane" + i + " w0=" + probe.w[0];
      }
    }
    check(prefix + "-lanes-deref-live", liveOk, liveMiss);
    int cst = Weak.deRef(probe, weaks.get(live.size()));
    check(prefix + "-control-deref-dead",
        cst == Abi.RETURN && probe.w[0] == 0 && probe.r[0] == Weak.DUMMY,
        "w0=" + probe.w[0]);
  }

  private static void traceFactoryGraph() {
    Weak.resetForTest();
    LaneGraph g = new LaneGraph();
    check("trace-lanes-wired", g.wired(), "a leaf is not behind its reference lane");
    Fiber mut = mutFiber();
    List<Weak> weaks = registerLeafWeaks(mut, g.liveLeaves(), g.leafControl);
    Fiber parked = parkedFiber();
    RootSnapshot snap;
    try {
      snap = new RootSnapshot.Builder().addFiber(parked).statics(List.of(g.root)).build();
    } catch (RootSnapshot.SnapshotFailedException e) {
      check("trace-weak-snapshot", false, e.toString());
      return;
    }
    checkLaneDeaths("trace-weak", WeakTrace.runPass(parked, snap), g, weaks);

    LaneGraph g2 = new LaneGraph();
    check("trace-census-lanes-wired", g2.wired(), "a leaf is not behind its reference lane");
    Scheduler s;
    try {
      s = collectingScheduler();
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError(e);
    }
    Fiber main = s.newFiber(0);
    main.next = ReEnter.frame();
    main.r[0] = g2.root;
    MVar gate = new MVar();
    Fiber child = s.newFiber(0);
    child.next = ReEnter.frame();
    int st = gate.take(child);
    check("trace-census-parked", st == Abi.BLOCK && child.state == FiberState.BLOCKED,
        "status=" + st);
    Fiber mut2 = mutFiber();
    List<Weak> weaks2 = registerLeafWeaks(mut2, g2.liveLeaves(), g2.leafControl);
    Fiber gateFiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    gateFiber.pushInfo(Stop.frame(0, 1));
    gateFiber.state = FiberState.BLOCKED;
    gateFiber.next = ReEnter.frame();
    // The production performGC route: earlier SelfCheck sections leave ambient
    // unevaluated CAF thunks behind, which abort the non-runtime pass
    // (U-THUNK-ENV); the runtime pass traces those closures instead, so only
    // the constructor-lane reachability decides the per-leaf verdicts below.
    ThreadCensus.CollectResult r = ThreadCensus.collectRuntime(s, gateFiber);
    check("trace-census-published", r.outcome == ThreadCensus.Outcome.PUBLISHED,
        String.valueOf(r.outcome) + (r.reason == null ? "" : ": " + r.reason));
    if (r.pass != null) {
      checkLaneDeaths("trace-census", r.pass, g2, weaks2);
    } else {
      check("trace-census-not-aborted", false, "no pass ran");
    }
  }

  /** A scheduler ready for real collections: program attached, weak registry reset. */
  private static Scheduler collectingScheduler() throws Linker.Refused, Json.Refused {
    Scheduler s = new Scheduler(1);
    s.attachProgram(new Linker(Map.of()));
    Weak.resetForTest();
    return s;
  }
}
