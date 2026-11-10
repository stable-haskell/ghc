// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.util.ArrayList;
import java.util.List;

/**
 * Flat-thunk regression probes (worker slice {@code perf/w3-flat-thunks}).
 *
 * <p>Covers the inline environment representation in {@link Thunk}: the
 * zero-allocation {@code of0}/{@code ofRef1}/{@code ofRef2}/{@code
 * ofWord1}/{@code ofWord1Ref1} factories and the shape-matching
 * {@code of(info, words, refs)} path, register loading in
 * {@code beginEvaluation}, environment release in {@code publish} /
 * {@code publishRaise} (INV-HEAP-002), zero-allocation {@link WeakTrace}
 * scanning of unevaluated flat thunks, and the negative/regression legs
 * ({@code setEnv} overwrite + post-claim refusal, accessor bounds, factory
 * validation).
 *
 * <p>Run: {@code java -cp <rts>:<rts-test> ghcjvm.rts.FlatThunkPerfCheck}.
 * The coordinator wires {@link #run} into {@code SelfCheck} at merge time.
 */
public final class FlatThunkPerfCheck {
  private FlatThunkPerfCheck() {}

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

  private static void expectIae(String name, Runnable body) {
    try {
      body.run();
    } catch (IllegalArgumentException expected) {
      check(name, true, "");
      return;
    } catch (Throwable t) {
      check(name, false, "wrong throw " + t);
      return;
    }
    check(name, false, "no throw");
  }

  /** Runs every section; throws {@link AssertionError} when any check fails. */
  public static void run() {
    FAILURES.clear();
    try {
      shapeAccessors();
    } catch (Throwable t) {
      check("flat-thunk-accessors-ran", false, t.toString());
    }
    try {
      enterLoads();
    } catch (Throwable t) {
      check("flat-thunk-enter-ran", false, t.toString());
    }
    try {
      publishClears();
    } catch (Throwable t) {
      check("flat-thunk-publish-ran", false, t.toString());
    }
    try {
      weakTraceFlat();
    } catch (Throwable t) {
      check("flat-thunk-weaktrace-ran", false, t.toString());
    }
    try {
      setEnvLeg();
    } catch (Throwable t) {
      check("flat-thunk-setenv-ran", false, t.toString());
    }
    try {
      nullArrayLanes();
    } catch (Throwable t) {
      check("flat-thunk-nulllane-ran", false, t.toString());
    }
    try {
      boundsLeg();
    } catch (Throwable t) {
      check("flat-thunk-bounds-ran", false, t.toString());
    }
    try {
      validationLeg();
    } catch (Throwable t) {
      check("flat-thunk-validation-ran", false, t.toString());
    }
    if (!FAILURES.isEmpty()) {
      throw new AssertionError("FlatThunkPerfCheck failed: " + FAILURES);
    }
  }

  public static void main(String[] args) {
    try {
      run();
    } catch (AssertionError e) {
      System.out.println(e.getMessage());
      System.exit(1);
    }
    System.out.println("flat-thunk cases passed");
  }

  /** Fieldless body shared by every probe thunk entry. */
  private static final class Body extends Code {
    @Override
    public int run(int label, Fiber f) {
      return Abi.DONE;
    }

    @Override
    public Info info(int label) {
      return THUNK_BODY_INFO;
    }
  }

  private static final Body BODY = new Body();
  private static final Info THUNK_BODY_INFO = Info.thunk(BODY, 0, "flat-thunk-probe");

  private static Info thunkInfo() {
    return THUNK_BODY_INFO;
  }

  private static final Info BOX_INFO =
      Info.constructor("FlatThunkPerfCheck.Box", 1, new byte[] {Abi.REP_REF});
  private static final Info UNIT_INFO = Info.constructor("FlatThunkPerfCheck.Unit", 1, new byte[0]);

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static Con unit() {
    return new Con.C0(UNIT_INFO);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during flat-thunk weak-trace check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final FailCode ACT_BODY = new FailCode();
  private static final Info ACT_FUN =
      Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "flat-thunk-act", 0, 0, 1, 0, 0);

  private static Pap act() {
    return Pap.ofFunction(ACT_FUN);
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  /** Accessor agreement across every factory and the shape-matching {@code of}. */
  private static void shapeAccessors() {
    Info info = thunkInfo();
    Con a = box("a");
    Con b = box("b");

    Thunk e = Thunk.of0(info);
    check("acc.empty-counts", e.refCount() == 0 && e.wordCount() == 0,
        "refs=" + e.refCount() + " words=" + e.wordCount());
    check("acc.empty-arrays", e.refs().length == 0 && e.words().length == 0, "non-empty lanes");

    Thunk r1 = Thunk.ofRef1(info, a);
    check("acc.r1-counts", r1.refCount() == 1 && r1.wordCount() == 0, "counts");
    check("acc.r1-at", r1.refAt(0) == a, "refAt");
    check("acc.r1-lanes", r1.refs().length == 1 && r1.refs()[0] == a && r1.words().length == 0,
        "lanes");

    Thunk r2 = Thunk.ofRef2(info, a, b);
    check("acc.r2-counts", r2.refCount() == 2 && r2.wordCount() == 0, "counts");
    check("acc.r2-at", r2.refAt(0) == a && r2.refAt(1) == b, "refAt");
    check("acc.r2-lanes",
        r2.refs().length == 2 && r2.refs()[0] == a && r2.refs()[1] == b && r2.words().length == 0,
        "lanes");

    Thunk w1 = Thunk.ofWord1(info, 7L);
    check("acc.w1-counts", w1.refCount() == 0 && w1.wordCount() == 1, "counts");
    check("acc.w1-at", w1.wordAt(0) == 7L, "wordAt");
    check("acc.w1-lanes", w1.words().length == 1 && w1.words()[0] == 7L && w1.refs().length == 0,
        "lanes");

    Thunk w1r1 = Thunk.ofWord1Ref1(info, 9L, a);
    check("acc.w1r1-counts", w1r1.refCount() == 1 && w1r1.wordCount() == 1, "counts");
    check("acc.w1r1-at", w1r1.wordAt(0) == 9L && w1r1.refAt(0) == a, "at");
    check("acc.w1r1-lanes",
        w1r1.words().length == 1 && w1r1.words()[0] == 9L && w1r1.refs().length == 1
            && w1r1.refs()[0] == a,
        "lanes");

    // The array-taking factory flattens matching shapes and empties.
    Thunk flat = Thunk.of(info, new long[] {11L}, new Object[] {b});
    check("acc.of-flat", flat.refCount() == 1 && flat.wordCount() == 1
        && flat.wordAt(0) == 11L && flat.refAt(0) == b, "of(1w,1r) not flat");
    Thunk nul = Thunk.of(info, null, null);
    check("acc.of-null", nul.refCount() == 0 && nul.wordCount() == 0, "of(null,null) not empty");
    Thunk emp = Thunk.of(info, new long[0], new Object[0]);
    check("acc.of-empty", emp.refCount() == 0 && emp.wordCount() == 0, "of(empty) not empty");

    // General shape keeps the defensive copy: mutating the source arrays
    // after construction must not move the thunk environment.
    long[] sw = new long[] {1L, 2L};
    Object[] sr = new Object[] {a, b};
    Thunk arr = Thunk.of(info, sw, sr);
    sw[0] = 99L;
    sr[0] = unit();
    check("acc.array-copy",
        arr.refCount() == 2 && arr.wordCount() == 2 && arr.wordAt(0) == 1L && arr.refAt(0) == a,
        "array shape aliases the caller arrays");

    // Flat lanes are inline: mutating a materialized array must not move
    // the thunk environment.
    Thunk f = Thunk.ofRef1(info, a);
    f.refs()[0] = null;
    check("acc.flat-isolated", f.refAt(0) == a, "flat env aliases refs()");
  }

  /** {@code enter} installs the captured words/refs on the fiber registers. */
  private static void enterLoads() {
    Info info = thunkInfo();
    Con a = box("a");
    Con b = box("b");
    Con sentinel = box("sentinel");

    Fiber fe = fresh();
    fe.r[0] = sentinel;
    check("enter.empty-status", Thunk.of0(info).enter(fe) == Abi.CONTINUE, "status");
    check("enter.empty-r0", fe.r[0] == null, "r0 not nulled");

    Thunk r1 = Thunk.ofRef1(info, a);
    Fiber f1 = fresh();
    f1.r[0] = sentinel;
    check("enter.r1-status", r1.enter(f1) == Abi.CONTINUE, "status");
    check("enter.r1-r0", f1.r[0] == a, "r0");

    Thunk r2 = Thunk.ofRef2(info, a, b);
    Fiber f2 = fresh();
    f2.r[0] = sentinel;
    f2.r[1] = sentinel;
    check("enter.r2-status", r2.enter(f2) == Abi.CONTINUE, "status");
    check("enter.r2-lanes", f2.r[0] == a && f2.r[1] == b, "r0/r1");

    Thunk w1 = Thunk.ofWord1(info, 7L);
    Fiber f3 = fresh();
    f3.w[0] = 0xdeadL;
    f3.r[0] = sentinel;
    check("enter.w1-status", w1.enter(f3) == Abi.CONTINUE, "status");
    check("enter.w1-lanes", f3.w[0] == 7L && f3.r[0] == null, "w0/r0");

    Thunk w1r1 = Thunk.ofWord1Ref1(info, 9L, b);
    Fiber f4 = fresh();
    f4.w[0] = 0xdeadL;
    f4.r[0] = sentinel;
    check("enter.w1r1-status", w1r1.enter(f4) == Abi.CONTINUE, "status");
    check("enter.w1r1-lanes", f4.w[0] == 9L && f4.r[0] == b, "w0/r0");

    Thunk arr = Thunk.of(info, new long[] {3L, 4L}, new Object[] {a, b});
    Fiber f5 = fresh();
    check("enter.array-status", arr.enter(f5) == Abi.CONTINUE, "status");
    check("enter.array-lanes",
        f5.w[0] == 3L && f5.w[1] == 4L && f5.r[0] == a && f5.r[1] == b, "lanes");
  }

  /** {@code publish} and {@code publishRaise} release the captured environment. */
  private static void publishClears() {
    Info info = thunkInfo();
    Con a = box("a");
    Con b = box("b");

    Thunk r1 = Thunk.ofRef1(info, a);
    r1.publish(unit());
    check("pub.r1-state", r1.stateAcquire() == Thunk.INDIRECTION, "state");
    check("pub.r1-cleared",
        r1.refCount() == 0 && r1.wordCount() == 0 && r1.refs().length == 0
            && r1.words().length == 0,
        "env retained");

    Thunk w1r1 = Thunk.ofWord1Ref1(info, 42L, b);
    w1r1.publishRaise(new HsException(HsException.USER, RtsExceptions.nonTermination()));
    check("pub.w1r1-state", w1r1.stateAcquire() == Thunk.INDIRECTION, "state");
    check("pub.w1r1-cleared",
        w1r1.refCount() == 0 && w1r1.wordCount() == 0 && w1r1.refs().length == 0
            && w1r1.words().length == 0,
        "env retained");

    Thunk arr = Thunk.of(info, new long[] {1L, 2L}, new Object[] {a, b});
    arr.publish(unit());
    check("pub.array-cleared",
        arr.refCount() == 0 && arr.wordCount() == 0 && arr.refs().length == 0
            && arr.words().length == 0,
        "env retained");
  }

  /**
   * The runtime pass traces unevaluated flat thunks with zero allocation
   * and releases the key once the thunk publishes to an unrelated result.
   */
  private static void weakTraceFlat() throws Exception {
    flatWeakRound("r1", Thunk.ofRef1(thunkInfo(), null));
    flatWeakRound("r2", Thunk.ofRef2(thunkInfo(), null, null));
    flatWeakRound("w1r1", Thunk.ofWord1Ref1(thunkInfo(), 0L, null));
  }

  private static void flatWeakRound(String tag, Thunk shapeProbe) throws Exception {
    Weak.resetForTest();
    Fiber mut = fresh();
    MVar gate = new MVar();
    Fiber parked = parkOn(gate);

    Con key = box("k-" + tag);
    Con val = box("v-" + tag);
    int mkSt = Weak.mk(mut, key, val, act());
    Weak w = (Weak) mut.r[0];
    check("weak." + tag + "-mk", mkSt == Abi.RETURN && w != null, "status=" + mkSt);

    Thunk t;
    if (shapeProbe.refCount() == 2) {
      t = Thunk.ofRef2(thunkInfo(), box("pad-" + tag), key);
    } else if (shapeProbe.wordCount() == 1 && shapeProbe.refCount() == 1) {
      t = Thunk.ofWord1Ref1(thunkInfo(), 77L, key);
    } else {
      t = Thunk.ofRef1(thunkInfo(), key);
    }
    RootSnapshot liveSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(t)).build();
    WeakTrace.PassResult live = WeakTrace.runRuntimePass(parked, liveSnap, null);
    check("weak." + tag + "-live",
        !live.aborted && live.deaths == 0,
        "aborted=" + live.aborted + " deaths=" + live.deaths + " reason=" + live.abortReason);

    t.publish(unit());
    RootSnapshot deadSnap =
        new RootSnapshot.Builder().addFiber(parked).statics(List.of(t)).build();
    WeakTrace.PassResult dead = WeakTrace.runRuntimePass(parked, deadSnap, null);
    check("weak." + tag + "-dead",
        !dead.aborted && dead.deaths == 1,
        "aborted=" + dead.aborted + " deaths=" + dead.deaths + " reason=" + dead.abortReason);
    int dd = Weak.deRef(mut, w);
    check("weak." + tag + "-deref",
        dd == Abi.RETURN && mut.w[0] == 0 && mut.r[0] == Weak.DUMMY, "w0=" + mut.w[0]);
    Weak.resetForTest();
  }

  /** {@code setEnv} overwrites the shape; it refuses after the claim. */
  private static void setEnvLeg() {
    Info info = thunkInfo();
    Con a = box("a");

    Thunk t = new Thunk(info);
    check("setenv.empty", t.refCount() == 0 && t.wordCount() == 0, "fresh carrier not empty");
    t.setEnv(new long[] {7L}, new Object[] {a});
    check("setenv.overwrite",
        t.refCount() == 1 && t.wordCount() == 1 && t.wordAt(0) == 7L && t.refAt(0) == a,
        "env not replaced");
    Fiber f = fresh();
    check("setenv.enter-status", t.enter(f) == Abi.CONTINUE, "status");
    check("setenv.enter-lanes", f.w[0] == 7L && f.r[0] == a, "lanes");

    Thunk u = new Thunk(info);
    u.setEnv(null, null);
    check("setenv.null-empty", u.refCount() == 0 && u.wordCount() == 0, "not empty");

    Thunk c = Thunk.ofRef1(info, a);
    check("setenv.claimed", c.tryClaimForTest(), "claim failed");
    try {
      c.setEnv(new long[] {1L}, new Object[] {a});
      check("setenv.post-claim", false, "no throw");
    } catch (IllegalStateException expected) {
      check("setenv.post-claim", true, "");
    }
  }

  /**
   * Null-lane normalization into {@code ENV_ARRAY}: one lane {@code null}
   * while the other lane reaches the general shape. Neither the constructor
   * path ({@code of}, {@code new Thunk}, {@code cafThunk}) nor {@code
   * setEnv} may throw, retain {@code null}, or alias the caller array; the
   * empty lane canonicalizes to the shared empty instance.
   */
  private static void nullArrayLanes() {
    Info info = thunkInfo();
    Con a = box("a");
    Con b = box("b");
    Con c = box("c");

    checkNullWordsThunk("of", Thunk.of(info, null, new Object[] {a, b, c}), a, b, c);
    checkNullWordsThunk(
        "ctor", new Thunk(info, null, new Object[] {a, b, c}), a, b, c);
    checkNullWordsThunk(
        "caf", Thunk.cafThunk(info, null, new Object[] {a, b, c}), a, b, c);

    checkNullRefsThunk("of", Thunk.of(info, new long[] {1L, 2L}, null));
    checkNullRefsThunk("ctor", new Thunk(info, new long[] {1L, 2L}, null));
    checkNullRefsThunk("caf", Thunk.cafThunk(info, new long[] {1L, 2L}, null));

    Thunk s1 = new Thunk(info);
    s1.setEnv(null, new Object[] {a, b, c});
    checkNullWordsThunk("setenv", s1, a, b, c);

    Thunk s2 = new Thunk(info);
    s2.setEnv(new long[] {1L, 2L}, null);
    checkNullRefsThunk("setenv", s2);
  }

  private static void checkNullWordsThunk(String tag, Thunk t, Con a, Con b, Con c) {
    check("nulllane." + tag + "-nullwords-counts",
        t.wordCount() == 0 && t.refCount() == 3,
        "words=" + t.wordCount() + " refs=" + t.refCount());
    Object[] refs = t.refs();
    long[] words = t.words();
    check("nulllane." + tag + "-nullwords-lanes",
        words != null && words.length == 0 && refs != null && refs.length == 3
            && refs[0] == a && refs[1] == b && refs[2] == c,
        "lanes");
    Fiber f = fresh();
    f.r[0] = unit();
    f.r[1] = unit();
    f.r[2] = unit();
    check("nulllane." + tag + "-nullwords-enter-status", t.enter(f) == Abi.CONTINUE, "status");
    check("nulllane." + tag + "-nullwords-enter-lanes",
        f.r[0] == a && f.r[1] == b && f.r[2] == c, "registers");
  }

  private static void checkNullRefsThunk(String tag, Thunk t) {
    check("nulllane." + tag + "-nullrefs-counts",
        t.wordCount() == 2 && t.refCount() == 0,
        "words=" + t.wordCount() + " refs=" + t.refCount());
    Object[] refs = t.refs();
    long[] words = t.words();
    check("nulllane." + tag + "-nullrefs-lanes",
        words != null && words.length == 2 && words[0] == 1L && words[1] == 2L
            && refs != null && refs.length == 0,
        "lanes");
    Fiber f = fresh();
    f.w[0] = 0xdeadL;
    f.w[1] = 0xdeadL;
    f.r[0] = box("sentinel");
    check("nulllane." + tag + "-nullrefs-enter-status", t.enter(f) == Abi.CONTINUE, "status");
    check("nulllane." + tag + "-nullrefs-enter-lanes",
        f.w[0] == 1L && f.w[1] == 2L && f.r[0] == null, "registers");
  }

  /** Accessor bounds on every shape, flat and general. */
  private static void boundsLeg() {
    Info info = thunkInfo();
    Con a = box("a");
    Con b = box("b");
    Thunk e = Thunk.of0(info);
    Thunk r1 = Thunk.ofRef1(info, a);
    Thunk r2 = Thunk.ofRef2(info, a, b);
    Thunk w1 = Thunk.ofWord1(info, 1L);
    Thunk w1r1 = Thunk.ofWord1Ref1(info, 2L, a);
    Thunk arr = Thunk.of(info, new long[] {1L, 2L}, new Object[] {a, b});

    expectIobe("bounds.empty-ref-neg", () -> e.refAt(-1));
    expectIobe("bounds.empty-ref-0", () -> e.refAt(0));
    expectIobe("bounds.empty-word-neg", () -> e.wordAt(-1));
    expectIobe("bounds.empty-word-0", () -> e.wordAt(0));

    expectIobe("bounds.r1-ref-neg", () -> r1.refAt(-1));
    expectIobe("bounds.r1-ref-1", () -> r1.refAt(1));
    expectIobe("bounds.r1-word-0", () -> r1.wordAt(0));

    expectIobe("bounds.r2-ref-neg", () -> r2.refAt(-1));
    expectIobe("bounds.r2-ref-2", () -> r2.refAt(2));
    expectIobe("bounds.r2-word-0", () -> r2.wordAt(0));

    expectIobe("bounds.w1-ref-0", () -> w1.refAt(0));
    expectIobe("bounds.w1-word-neg", () -> w1.wordAt(-1));
    expectIobe("bounds.w1-word-1", () -> w1.wordAt(1));

    expectIobe("bounds.w1r1-ref-neg", () -> w1r1.refAt(-1));
    expectIobe("bounds.w1r1-ref-1", () -> w1r1.refAt(1));
    expectIobe("bounds.w1r1-word-1", () -> w1r1.wordAt(1));

    expectIobe("bounds.array-ref-neg", () -> arr.refAt(-1));
    expectIobe("bounds.array-ref-2", () -> arr.refAt(2));
    expectIobe("bounds.array-word-neg", () -> arr.wordAt(-1));
    expectIobe("bounds.array-word-2", () -> arr.wordAt(2));
  }

  /** Factory validation: null or non-THUNK descriptors are refused. */
  private static void validationLeg() {
    Info bad = Info.constructor("FlatThunkPerfCheck.Bad", 1, new byte[] {Abi.REP_REF});
    Con a = box("a");
    expectIae("valid.of0-null", () -> Thunk.of0(null));
    expectIae("valid.of0-kind", () -> Thunk.of0(bad));
    expectIae("valid.ofRef1-null", () -> Thunk.ofRef1(null, a));
    expectIae("valid.ofRef1-kind", () -> Thunk.ofRef1(bad, a));
    expectIae("valid.ofRef2-null", () -> Thunk.ofRef2(null, a, a));
    expectIae("valid.ofRef2-kind", () -> Thunk.ofRef2(bad, a, a));
    expectIae("valid.ofWord1-null", () -> Thunk.ofWord1(null, 1L));
    expectIae("valid.ofWord1-kind", () -> Thunk.ofWord1(bad, 1L));
    expectIae("valid.ofWord1Ref1-null", () -> Thunk.ofWord1Ref1(null, 1L, a));
    expectIae("valid.ofWord1Ref1-kind", () -> Thunk.ofWord1Ref1(bad, 1L, a));
    expectIae("valid.of-null", () -> Thunk.of(null, new long[] {1L}, new Object[] {a}));
    expectIae("valid.of-kind", () -> Thunk.of(bad, new long[] {1L}, new Object[] {a}));
    expectIae("valid.ctor-null", () -> new Thunk(null));
    expectIae("valid.ctor-kind", () -> new Thunk(bad));
  }
}
