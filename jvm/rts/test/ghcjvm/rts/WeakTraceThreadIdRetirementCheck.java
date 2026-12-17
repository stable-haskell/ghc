// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.lang.reflect.Constructor;
import java.util.List;

/**
 * WeakTrace ThreadId retirement triad (INV-QUAL-007).
 *
 * <p>The pass decides ThreadId weak liveness and holder edges from the
 * immutable {@link RootSnapshot}, never from the holder's live {@code
 * retired} flag: a snapshot naming the holder's exact generation predates
 * any later retirement/recycle and keeps frozen semantics; a snapshot
 * naming a replacement generation resolves only authentic-retired holders
 * (dead key, terminal label only), while forged or uncaptured holders
 * abort fail-closed. See Note [ThreadId Lifetime Retirement] in {@link
 * ThreadId}.
 *
 * <p>Run: {@code java -Xmx1g -cp <rts>:<rts-test> ghcjvm.rts.WeakTraceThreadIdRetirementCheck}
 */
public final class WeakTraceThreadIdRetirementCheck {
  private WeakTraceThreadIdRetirementCheck() {}

  private static int failures;

  private static void check(String leg, boolean cond, String detail) {
    if (cond) {
      System.out.println("ok " + leg);
    } else {
      failures++;
      System.out.println("NOT OK " + leg + ": " + detail);
    }
  }

  private static final Info BOX_INFO =
      Info.constructor("WeakTraceThreadIdRetirement.Box", 1, new byte[] {Abi.REP_REF});

  private static Con box(Object payload) {
    return new Con.R1(BOX_INFO, payload);
  }

  private static final class FailCode extends Code {
    @Override
    public int run(int label, Fiber f) {
      return f.fault("entered during weak-trace-threadid-retirement check");
    }

    @Override
    public Info info(int label) {
      return null;
    }
  }

  private static final FailCode ACT_BODY = new FailCode();

  private static Pap act() {
    return Pap.ofFunction(
        Info.blockWithFormal(ACT_BODY, 0, Abi.FUNCTION, "weak-trace-tid-act", 0, 0, 1, 0, 0));
  }

  private static Fiber fresh() {
    Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, false);
    f.pushInfo(Stop.frame(0, 1));
    return f;
  }

  /** Park a fiber on an empty MVar through the real take path. */
  private static Fiber parkOn(MVar m) {
    Fiber f = fresh();
    f.next = ReEnter.frame();
    int st = m.take(f);
    if (st != Abi.BLOCK || f.state != FiberState.BLOCKED) {
      throw new AssertionError("park setup status=" + st + " state=" + f.state);
    }
    return f;
  }

  /** RUNNING (STRONG-park) fiber carrying the given scheduler id. */
  private static Fiber strongFiber(int id) {
    Fiber f = fresh();
    f.id = id;
    f.next = ReEnter.frame();
    return f;
  }

  private static ThreadId forge(Fiber f) throws Exception {
    Constructor<ThreadId> ctor = ThreadId.class.getDeclaredConstructor(Fiber.class);
    ctor.setAccessible(true);
    return ctor.newInstance(f);
  }

  private static Weak mkWeak(Fiber mut, Object key) {
    Weak.mk(mut, key, box("v"), act());
    return (Weak) mut.r[0];
  }

  private static boolean live(Weak w) {
    return w.stateAcquire() == Weak.LIVE;
  }

  // ---------------------------------------------------------- regression

  /**
   * Failing-first: the snapshot is built while gen-1 is live, the holder
   * retires and the shell's live id advances only afterwards. Frozen
   * semantics must win: the ThreadId-keyed weak and the snapshot-label
   * weak stay live; the live terminal label is never credited.
   */
  private static void snapshotPredatesRetirement() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      Fiber trigger = parkOn(new MVar());
      Fiber g = strongFiber(4101);
      ByteArray snapLabel = new ByteArray(8);
      g.label = snapLabel;
      ThreadId h1 = forge(g);
      RootSnapshot snap =
          new RootSnapshot.Builder()
              .addFiber(trigger)
              .addFiber(g)
              .rtsRoots(List.<Object>of(box(h1)))
              .build();
      ByteArray termLabel = new ByteArray(8);
      h1.retire(ThreadOps.FINISHED, 0, false, termLabel, 0L, 0L);
      check("reg.setup-authentic-retired",
          h1.isAuthenticRetiredFor(g) && snap.fibers().get(1).fiberId == 4101,
          "retired=" + h1.retired + " frozenId=" + snap.fibers().get(1).fiberId);
      g.id = 4102;
      Weak wKey = mkWeak(mut, h1);
      Weak wSnap = mkWeak(mut, snapLabel);
      Weak wTerm = mkWeak(mut, termLabel);
      WeakTrace.PassResult r = WeakTrace.runPass(trigger, snap);
      check("reg.no-abort", !r.aborted, "reason=" + r.abortReason);
      check("reg.key-live-frozen", live(wKey), "state=" + wKey.stateAcquire());
      check("reg.snap-label-live", live(wSnap), "state=" + wSnap.stateAcquire());
      check("reg.term-label-dead",
          !live(wTerm) && r.deaths == 1,
          "state=" + wTerm.stateAcquire() + " deaths=" + r.deaths);
    } finally {
      Weak.resetForTest();
    }
    System.out.println("ok weak-trace-threadid-regression");
  }

  // -------------------------------------------------------------- positive

  /**
   * Genuine authentic-retired holder against a post-recycle snapshot: the
   * old weak key dies (no credit to the replacement occupant), the frozen
   * terminal label is the only holder-edge contribution, and the
   * replacement's own label still roots normally.
   */
  private static void genuineRetiredAfterRecycle() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      Fiber trigger = parkOn(new MVar());
      Fiber g = strongFiber(4201);
      ThreadId h1 = forge(g);
      ByteArray termLabel = new ByteArray(8);
      h1.retire(ThreadOps.FINISHED, 0, false, termLabel, 0L, 0L);
      g.id = 4202;
      ByteArray gen2Label = new ByteArray(8);
      g.label = gen2Label;
      RootSnapshot snap =
          new RootSnapshot.Builder()
              .addFiber(trigger)
              .addFiber(g)
              .rtsRoots(List.<Object>of(box(h1)))
              .build();
      Weak wKey = mkWeak(mut, h1);
      Weak wTerm = mkWeak(mut, termLabel);
      Weak wGen2 = mkWeak(mut, gen2Label);
      WeakTrace.PassResult r = WeakTrace.runPass(trigger, snap);
      check("pos.no-abort", !r.aborted, "reason=" + r.abortReason);
      check("pos.old-key-dead", !live(wKey), "state=" + wKey.stateAcquire());
      check("pos.term-label-live", live(wTerm), "state=" + wTerm.stateAcquire());
      check("pos.gen2-label-live", live(wGen2), "state=" + wGen2.stateAcquire());
      check("pos.one-death", r.deaths == 1, "deaths=" + r.deaths);
    } finally {
      Weak.resetForTest();
    }
    System.out.println("ok weak-trace-threadid-positive");
  }

  // -------------------------------------------------------------- negative

  /**
   * A forged duplicate with a hand-set retired flag against a snapshot
   * naming the replacement generation is not authentic-retired: the pass
   * aborts fail-closed with zero deaths instead of silently killing the
   * forged weak or crediting its hand-set terminal label.
   */
  private static void forgedRetiredMismatchAborts() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      Fiber trigger = parkOn(new MVar());
      Fiber g = strongFiber(4301);
      ThreadId h1 = forge(g);
      h1.retire(ThreadOps.FINISHED, 0, false, new ByteArray(8), 0L, 0L);
      ThreadId forged = forge(g);
      forged.retired = true;
      forged.terminalLabel = new ByteArray(8);
      check("neg.setup-not-authentic",
          h1.isAuthenticRetiredFor(g) && !forged.isAuthenticRetiredFor(g),
          "h1=" + h1.isAuthenticRetiredFor(g) + " forged=" + forged.isAuthenticRetiredFor(g));
      g.id = 4302;
      RootSnapshot snap =
          new RootSnapshot.Builder()
              .addFiber(trigger)
              .addFiber(g)
              .rtsRoots(List.<Object>of(box(forged)))
              .build();
      Weak wForged = mkWeak(mut, forged);
      Weak wOther = mkWeak(mut, box("unrooted"));
      WeakTrace.PassResult r = WeakTrace.runPass(trigger, snap);
      check("neg.mismatch-aborts",
          r.aborted && r.deaths == 0
              && r.abortReason != null && r.abortReason.contains("mismatch"),
          "aborted=" + r.aborted + " deaths=" + r.deaths + " reason=" + r.abortReason);
      check("neg.zero-deaths-pristine",
          live(wForged) && live(wOther),
          "forged=" + wForged.stateAcquire() + " other=" + wOther.stateAcquire());
    } finally {
      Weak.resetForTest();
    }
    System.out.println("ok weak-trace-threadid-negative");
  }

  /**
   * A hand-retired holder whose fiber is not captured at all must not be
   * silently resolved through its terminal label: the holder edge aborts
   * fail-closed (uncaptured), with zero deaths.
   */
  private static void forgedRetiredUncapturedAborts() throws Exception {
    Weak.resetForTest();
    try {
      Fiber mut = fresh();
      Fiber trigger = parkOn(new MVar());
      Fiber outsider = strongFiber(4401);
      ThreadId forged = forge(outsider);
      forged.retired = true;
      forged.terminalLabel = new ByteArray(8);
      RootSnapshot snap =
          new RootSnapshot.Builder()
              .addFiber(trigger)
              .rtsRoots(List.<Object>of(box(forged)))
              .build();
      Weak wOther = mkWeak(mut, box("unrooted-outsider"));
      WeakTrace.PassResult r = WeakTrace.runPass(trigger, snap);
      check("neg.uncaptured-aborts",
          r.aborted && r.deaths == 0
              && r.abortReason != null && r.abortReason.contains("uncaptured"),
          "aborted=" + r.aborted + " deaths=" + r.deaths + " reason=" + r.abortReason);
      check("neg.uncaptured-pristine", live(wOther), "state=" + wOther.stateAcquire());
    } finally {
      Weak.resetForTest();
    }
    System.out.println("ok weak-trace-threadid-negative-uncaptured");
  }

  public static void main(String[] args) throws Exception {
    snapshotPredatesRetirement();
    genuineRetiredAfterRecycle();
    forgedRetiredMismatchAborts();
    forgedRetiredUncapturedAborts();
    if (failures != 0) {
      System.out.println("weak-trace-threadid-retirement-cases FAILURES=" + failures);
      System.exit(1);
    }
    System.out.println("weak-trace-threadid-retirement-cases ok");
  }
}
