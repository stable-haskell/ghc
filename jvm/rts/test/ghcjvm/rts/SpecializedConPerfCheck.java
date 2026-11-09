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
    check("singletons-table-64", Con.OF0_CACHE.length == 64,
        "length=" + Con.OF0_CACHE.length);
    boolean identical = true;
    boolean tagged = true;
    boolean anonymous = true;
    for (int tag = 0; tag < 64; tag++) {
      Con a = Con.of0(tag);
      Con b = Con.of0(tag);
      identical &= a == b && a == Con.OF0_CACHE[tag];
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
        r3 instanceof Con.ConN && r3.tag() == 9 && r3.refCount() == 3 && r3.wordCount() == 0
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
        r2w1 instanceof Con.ConN && r2w1.tag() == 6 && r2w1.refCount() == 2
            && r2w1.wordCount() == 1 && "k1".equals(r2w1.ref(0))
            && "k2".equals(r2w1.ref(1)) && r2w1.word(0) == 9L,
        "ofRef2Word1 payload mismatch");

    Object[] refs = new Object[] {"m1", "m2", "m3"};
    long[] words = new long[] {11L};
    Con snap = Con.of(12, refs, words);
    refs[0] = "mutated";
    words[0] = -1L;
    check("factory-conn-copies",
        snap instanceof Con.ConN && "m1".equals(snap.ref(0)) && snap.word(0) == 11L,
        "ConN aliases the caller arrays");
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
    Con.ConN nn = (Con.ConN) Con.make(nni, new long[] {3L}, new Object[] {"p", "q"});
    check("accessors-w1", w1.word0() == w1.w0 && w1.refCount() == 0, "W1 mismatch");
    check("accessors-w2", w2.word(0) == w2.w0 && w2.word(1) == w2.w1, "W2 mismatch");
    check("accessors-r1", r1.ref0() == r1.r0, "R1 mismatch");
    check("accessors-r2", r2.ref0() == r2.r0 && r2.ref1() == r2.r1, "R2 mismatch");
    check("accessors-w1r1", mx.ref0() == mx.r0 && mx.word0() == mx.w0, "W1R1 mismatch");
    check("accessors-conn",
        nn.ref(0) == nn.r(0) && nn.ref(1) == nn.r(1) && nn.word(0) == nn.w(0)
            && nn.refCount() == 2 && nn.wordCount() == 1,
        "ConN mismatch");
  }

  /** One factory-built graph covering every shape, rooted for tracing. */
  private static Con graphRoot() {
    Con inner = Con.ofRef2(5, Con.ofWord1(1, 11L), Con.of0(2));
    Con wide = Con.ofRef3(9, Con.ofWord2(4, 1L, 2L), Con.ofRef1(7, "leaf"), inner);
    return Con.ofRef2Word1(6, wide, inner, 99L);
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

  private static void traceFactoryGraph() {
    Con root = graphRoot();
    Fiber parked = parkedFiber();
    RootSnapshot snap;
    try {
      snap = new RootSnapshot.Builder().addFiber(parked).statics(List.of(root)).build();
    } catch (RootSnapshot.SnapshotFailedException e) {
      check("trace-weak-snapshot", false, e.toString());
      return;
    }
    WeakTrace.PassResult pass = WeakTrace.runPass(parked, snap);
    check("trace-weak-not-aborted", !pass.aborted, String.valueOf(pass.abortReason));
    check("trace-weak-marked", pass.markedCount > 0, "marked=" + pass.markedCount);

    Scheduler s;
    try {
      s = collectingScheduler();
    } catch (Linker.Refused | Json.Refused e) {
      throw new AssertionError(e);
    }
    Fiber main = s.newFiber(0);
    main.next = ReEnter.frame();
    main.r[0] = root;
    MVar gate = new MVar();
    Fiber child = s.newFiber(0);
    child.next = ReEnter.frame();
    int st = gate.take(child);
    check("trace-census-parked", st == Abi.BLOCK && child.state == FiberState.BLOCKED,
        "status=" + st);
    Fiber gateFiber = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    gateFiber.pushInfo(Stop.frame(0, 1));
    gateFiber.state = FiberState.BLOCKED;
    gateFiber.next = ReEnter.frame();
    ThreadCensus.CollectResult r = ThreadCensus.collect(s, gateFiber);
    check("trace-census-published", r.outcome == ThreadCensus.Outcome.PUBLISHED,
        String.valueOf(r.outcome) + (r.reason == null ? "" : ": " + r.reason));
  }

  /** A scheduler ready for real collections: program attached, weak registry reset. */
  private static Scheduler collectingScheduler() throws Linker.Refused, Json.Refused {
    Scheduler s = new Scheduler(1);
    s.attachProgram(new Linker(Map.of()));
    Weak.resetForTest();
    return s;
  }
}
